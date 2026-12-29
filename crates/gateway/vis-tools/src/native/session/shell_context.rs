use super::{ActorCall, Command, Dispatcher};
use crate::native::processes::{ResourceRegistry, ResourceRoot, ShellWatcher, TaskChange};
use crate::shell::context::{Live, Samples};
use std::{
    collections::BTreeMap,
    sync::{
        Arc, Mutex, MutexGuard, PoisonError,
        atomic::{AtomicU64, Ordering},
        mpsc,
    },
    time::{Duration, Instant},
};
use vis_contract::{
    context::{MoreShells, Shell},
    task::Task,
};
use vis_gateway_core::{
    ApiError,
    services::{ShellUpdate, Shells, WorkAnswer, WorkCall},
};

static OWNERS: AtomicU64 = AtomicU64::new(0);
const MAX_ENTRIES: usize = 16;
type Sessions = BTreeMap<String, Session>;

#[derive(Debug)]
struct Owner {
    sender: mpsc::Sender<Command>,
    running: Vec<Live>,
    model: bool,
}

#[derive(Debug, Default)]
struct Session {
    owners: BTreeMap<u64, Owner>,
    had_running: bool,
    finished: BTreeMap<String, Option<i32>>,
}

/// The session view outlives individual shell actors, including a reaped worker.
#[derive(Clone, Debug, Default)]
pub struct ShellContext(Arc<Mutex<Sessions>>, ResourceRegistry);

pub(super) struct Registration(ShellContext, String, u64, bool);

/// The shells of the worker of a session.
#[derive(Clone, Debug)]
pub struct WorkerShells(mpsc::Sender<Command>);

impl WorkerShells {
    pub async fn work(&self, call: WorkCall) -> Result<WorkAnswer, ApiError> {
        Dispatcher::ask(&self.0, ActorCall::Work(call))
            .await?
            .work()
    }
}

impl ShellContext {
    /// `watcher` hears about the processes of all sessions. A shell that ends before `settle`
    /// sends no task event.
    pub fn watched(watcher: Arc<dyn ShellWatcher>, settle: Duration) -> Self {
        Self(Arc::default(), ResourceRegistry::watched(watcher, settle))
    }

    /// The tasks of all shells of a session, oldest first. This waits for no actor.
    pub fn tasks(&self, session: &str) -> Vec<Task> {
        self.1.tasks(session)
    }

    /// The task changes since the last call, oldest first, and the time of the next look.
    pub fn task_changes(&self) -> (Vec<TaskChange>, Option<Instant>) {
        self.1.task_changes()
    }

    pub fn workers(&self, session: &str) -> Vec<WorkerShells> {
        let owners = self.owners(session, true);
        owners.into_iter().map(WorkerShells).collect()
    }

    pub(in crate::native) fn registry(&self) -> &ResourceRegistry {
        &self.1
    }

    pub(crate) fn resource_roots(&self) -> Vec<ResourceRoot> {
        self.1.roots()
    }

    fn sessions(&self) -> MutexGuard<'_, Sessions> {
        self.0.lock().unwrap_or_else(PoisonError::into_inner)
    }

    pub(super) fn register(
        &self,
        session: &str,
        sender: &mpsc::Sender<Command>,
        model: bool,
    ) -> Registration {
        let id = OWNERS.fetch_add(1, Ordering::Relaxed);
        self.sessions()
            .entry(session.into())
            .or_default()
            .owners
            .insert(
                id,
                Owner {
                    sender: sender.clone(),
                    running: Vec::new(),
                    model,
                },
            );
        Registration(self.clone(), session.into(), id, model)
    }

    fn owners(&self, session: &str, model_only: bool) -> Vec<mpsc::Sender<Command>> {
        self.sessions()
            .get(session)
            .into_iter()
            .flat_map(|s| s.owners.values())
            .filter(|owner| !model_only || owner.model)
            .map(|owner| owner.sender.clone())
            .collect()
    }

    pub async fn owner_ended(&self, session: &str) -> Result<WorkAnswer, ApiError> {
        self.stop(session, WorkCall::OwnerEnded).await
    }

    /// Give each actor of the session a call that stops its tasks. Task IDs are unique in
    /// a session.
    pub async fn stop(&self, session: &str, call: WorkCall) -> Result<WorkAnswer, ApiError> {
        let mut failure = None;
        for owner in self.owners(session, false) {
            // A closing actor settles its own tasks before it unregisters.
            if let Err(error) = Dispatcher::ask(&owner, ActorCall::Work(call.clone())).await
                && error.status != 503
            {
                failure.get_or_insert(error);
            }
        }
        failure.map_or(Ok(WorkAnswer::Ended), Err)
    }

    pub async fn sample(&self, session: &str) {
        for owner in self.owners(session, true) {
            drop(Dispatcher::ask(&owner, ActorCall::SampleShells).await);
        }
    }

    pub fn update(&self, session: &str) -> ShellUpdate {
        self.sessions()
            .get(session)
            .map(|state| ShellUpdate {
                had_running: state.had_running,
                shells: state.prompt(),
                finished: state
                    .finished
                    .iter()
                    .take(MAX_ENTRIES)
                    .map(|(id, exit)| (id.clone(), *exit))
                    .collect(),
            })
            .unwrap_or_default()
    }

    pub fn sent(&self, session: &str, update: &ShellUpdate) {
        self.change(session, |state| {
            state.had_running = !update.shells.rows.is_empty();
            for owner in state.owners.values_mut() {
                owner
                    .running
                    .retain(|row| !update.finished.contains_key(&row.id));
            }
            for id in update.finished.keys() {
                state.finished.remove(id);
            }
        });
    }

    pub fn current(&self, session: &str) -> BTreeMap<String, Shell> {
        self.sessions()
            .get(session)
            .into_iter()
            .flat_map(Session::live)
            .map(|row| (row.id.clone(), row.shell.clone()))
            .collect()
    }

    fn change(&self, id: &str, f: impl FnOnce(&mut Session)) {
        let mut sessions = self.sessions();
        if let Some(state) = sessions.get_mut(id) {
            f(state);
            if state.owners.is_empty() && !state.had_running && state.finished.is_empty() {
                sessions.remove(id);
            }
        }
    }
}

impl Registration {
    pub(super) fn resources(&self) -> ResourceRegistry {
        self.0.1.clone()
    }

    pub(super) fn record(&self, collect: impl FnOnce() -> Samples) {
        // Extension actors register for cleanup, not for model context.
        if !self.3 {
            return;
        }
        let samples = collect();
        self.0.change(&self.1, |state| {
            state.finished.extend(samples.finished);
            if let Some(owner) = state.owners.get_mut(&self.2) {
                owner.running = samples.running;
            }
        });
    }
}

impl Drop for Registration {
    fn drop(&mut self) {
        self.0.change(&self.1, |state| {
            state.owners.remove(&self.2);
        });
    }
}

impl Session {
    fn live(&self) -> impl Iterator<Item = &Live> {
        self.owners
            .values()
            .flat_map(|owner| &owner.running)
            .filter(|row| !self.finished.contains_key(&row.id))
    }

    fn prompt(&self) -> Shells {
        let mut live: Vec<_> = self.live().filter(|row| row.prompt).collect();
        live.sort_by_key(|row| {
            std::cmp::Reverse((
                row.shell.started_at,
                vis_contract::refs::Ref::parse(&row.id),
            ))
        });
        let (shown, others) = live.split_at(live.len().min(MAX_ENTRIES));
        // The model gets only the names of the other tasks.
        let more = (!others.is_empty()).then(|| MoreShells {
            count: u64::try_from(others.len()).unwrap_or(u64::MAX),
            ids: others
                .iter()
                .take(MAX_ENTRIES)
                .map(|row| row.id.clone())
                .collect(),
        });
        let rows = shown
            .iter()
            .map(|row| (row.id.clone(), row.shell.clone()))
            .collect();
        Shells { rows, more }
    }
}

#[cfg(test)]
mod tests {
    use super::super::ActorAnswer;
    use super::*;
    use std::{
        future::Future,
        pin::pin,
        task::{Context, Poll, Waker},
    };

    fn live(id: u64) -> Live {
        Live {
            id: format!("p{id}"),
            prompt: true,
            shell: Shell {
                command: "test".into(),
                shell: vis_contract::shell::Interpreter::Bash,
                started_at: 42,
                uptime_ms: 30_000,
                idle_ms: 0,
                new_bytes: 0,
                is_tty: false,
            },
        }
    }

    #[test]
    fn shutdown_wins_over_a_stale_sample_and_delivery_keeps_later_exits() {
        let registry = ShellContext::default();
        let (sender, _) = mpsc::channel();
        let running = registry.register("s", &sender, true);
        let closing = registry.register("s", &sender, true);
        running.record(|| Samples {
            running: vec![live(1)],
            ..Samples::default()
        });
        registry.sent("s", &registry.update("s"));
        let finish = |id| Samples {
            finished: [(format!("p{id}"), Some(7))].into(),
            ..Samples::default()
        };
        closing.record(|| finish(1));
        drop(closing);
        let draft = registry.update("s");
        assert!(draft.shells.rows.is_empty());
        assert!(draft.had_running);
        assert!(draft.finished.contains_key("p1"));
        assert_eq!(registry.update("s").finished, draft.finished);
        assert!(registry.update("other").finished.is_empty());
        running.record(|| finish(2));
        registry.sent("s", &draft);
        let next = registry.update("s");
        assert!(!next.finished.contains_key("p1"));
        assert!(next.finished.contains_key("p2"));
        registry.sent("s", &next);
        assert!(registry.update("s").finished.is_empty());
        assert_eq!(registry.update("s").shells, Shells::default());
    }

    #[test]
    fn extension_shells_stay_private_even_after_a_long_exit() {
        let registry = ShellContext::default();
        let (sender, _) = mpsc::channel();
        let extension = registry.register("s", &sender, false);
        extension.record(|| Samples {
            running: vec![live(1)],
            ..Samples::default()
        });
        assert!(registry.current("s").is_empty());
        extension.record(|| Samples {
            finished: [("p1".into(), Some(0))].into(),
            ..Samples::default()
        });
        assert!(registry.update("s").finished.is_empty());
        assert_eq!(registry.owners("s", false).len(), 1);
    }

    #[test]
    fn sampling_skips_private_actors() {
        let registry = ShellContext::default();
        let (private, skipped) = mpsc::channel();
        let (model, sampled) = mpsc::channel();
        let _extension = registry.register("s", &private, false);
        let _model = registry.register("s", &model, true);
        let mut sample = pin!(registry.sample("s"));
        let mut cx = Context::from_waker(Waker::noop());
        assert!(sample.as_mut().poll(&mut cx).is_pending());
        assert!(skipped.try_recv().is_err());
        let Command::Sdk(reply) = sampled.try_recv().unwrap() else {
            panic!("expected a sample");
        };
        assert!(matches!(reply.call, ActorCall::SampleShells));
    }

    #[test]
    fn finished_notices_drain_in_bounded_batches() {
        let registry = ShellContext::default();
        let (sender, _) = mpsc::channel();
        let owner = registry.register("s", &sender, true);
        owner.record(|| Samples {
            finished: (0..=MAX_ENTRIES)
                .map(|id| (format!("p{id}"), Some(0)))
                .collect(),
            ..Samples::default()
        });
        let first = registry.update("s");
        assert_eq!(first.finished.len(), MAX_ENTRIES);
        assert_eq!(registry.update("s").finished, first.finished);
        registry.sent("s", &first);
        let next = registry.update("s");
        assert_eq!(next.finished.len(), 1);
        assert!(
            next.finished
                .keys()
                .all(|id| !first.finished.contains_key(id))
        );
        registry.sent("s", &next);
        assert!(registry.update("s").finished.is_empty());
    }

    #[test]
    fn resource_roots_include_private_actors_without_sending_commands() {
        let registry = ShellContext::default();
        let (first, a) = mpsc::channel();
        let (second, b) = mpsc::channel();
        let model = registry.register("a", &first, true);
        let extension = registry.register("b", &second, false);
        let _model = model.resources().test_watch("a", "p1");
        let _private = extension.resources().test_watch("b", "p2");
        let _busy = registry.sessions();
        let roots = registry.resource_roots();
        assert_eq!(roots.len(), 2);
        assert_eq!(roots[0].session_id, "a");
        assert_eq!(roots[1].session_id, "b");
        assert_eq!(roots[1].label, "Node.js REPL");
        assert!(roots[1].is_tty);
        assert!(a.try_recv().is_err());
        assert!(b.try_recv().is_err());
    }

    #[test]
    fn owner_end_calls_every_actor_after_an_error() {
        let registry = ShellContext::default();
        let (first, failed) = mpsc::channel();
        let (second, stopped) = mpsc::channel();
        let _first = registry.register("s", &first, true);
        let _second = registry.register("s", &second, false);
        let mut stop = pin!(registry.owner_ended("s"));
        let mut cx = Context::from_waker(Waker::noop());
        assert!(stop.as_mut().poll(&mut cx).is_pending());
        let Command::Sdk(reply) = failed.try_recv().unwrap() else {
            panic!("expected a shell call");
        };
        assert!(matches!(reply.call, ActorCall::Work(WorkCall::OwnerEnded)));
        reply.reply.lock().unwrap().answer = Some(Err(ApiError::new(500, "first", "failed")));
        drop(reply);
        assert!(stop.as_mut().poll(&mut cx).is_pending());
        let Command::Sdk(reply) = stopped.try_recv().unwrap() else {
            panic!("expected a shell call");
        };
        assert!(matches!(reply.call, ActorCall::Work(WorkCall::OwnerEnded)));
        reply.reply.lock().unwrap().answer = Some(Ok(ActorAnswer::Work(WorkAnswer::Ended)));
        drop(reply);
        let Poll::Ready(Err(error)) = stop.as_mut().poll(&mut cx) else {
            panic!("expected the first error");
        };
        assert_eq!(error.status, 500);
    }

    #[test]
    fn short_shells_are_live_only() {
        let registry = ShellContext::default();
        let (sender, _) = mpsc::channel();
        let owner = registry.register("s", &sender, true);
        owner.record(|| Samples {
            running: vec![Live {
                prompt: false,
                ..live(1)
            }],
            ..Samples::default()
        });
        assert_eq!(registry.current("s")["p1"].command, "test");
        assert_eq!(registry.update("s").shells, Shells::default());
        owner.record(Samples::default);
        assert!(registry.current("s").is_empty());
    }

    #[test]
    fn newest_sixteen_survive_and_overflow_is_small() {
        let registry = ShellContext::default();
        let (sender, _) = mpsc::channel();
        let owner = registry.register("s", &sender, true);
        owner.record(|| Samples {
            running: (1..=18).map(live).collect(),
            ..Samples::default()
        });
        let current = registry.current("s");
        assert_eq!(current.len(), 18);
        assert_eq!(current["p1"].command, "test");
        let Shells { rows, more } = registry.update("s").shells;
        assert_eq!(rows.len(), MAX_ENTRIES);
        assert!(rows.contains_key("p18"));
        assert!(!rows.contains_key("p2"));
        assert_eq!(
            more,
            Some(MoreShells {
                count: 2,
                ids: vec!["p2".into(), "p1".into()],
            })
        );
        owner.record(|| Samples {
            running: (1..=17).map(live).collect(),
            ..Samples::default()
        });
        assert!(registry.update("s").shells.rows.contains_key("p2"));
        owner.record(|| Samples {
            running: (1..=100).map(live).collect(),
            ..Samples::default()
        });
        let more = registry.update("s").shells.more.unwrap();
        assert_eq!(more.count, 84);
        assert_eq!(more.ids.len(), MAX_ENTRIES);
    }
}
