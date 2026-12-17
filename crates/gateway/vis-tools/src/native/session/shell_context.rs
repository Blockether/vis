use super::{ActorCall, Command, Dispatcher};
use crate::shell::context::{Live, Samples};
use serde_json::{Map, Value, json};
use std::{
    collections::BTreeMap,
    sync::{
        Arc, Mutex, MutexGuard, PoisonError,
        atomic::{AtomicU64, Ordering},
        mpsc,
    },
};
use vis_gateway_core::{
    ApiError,
    services::{ShellUpdate, WorkCall},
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
    finished: BTreeMap<String, Value>,
}

/// The session view outlives individual shell actors, including a reaped worker.
#[derive(Clone, Debug, Default)]
pub struct ShellContext(Arc<Mutex<Sessions>>);

pub(super) struct Registration(ShellContext, String, u64, bool);

impl ShellContext {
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

    /// Copy the senders before awaiting any actor. Include non-model owners too.
    pub async fn processes(&self) -> Result<Value, ApiError> {
        let owners: Vec<_> = self
            .sessions()
            .values()
            .flat_map(|session| session.owners.values())
            .map(|owner| owner.sender.clone())
            .collect();
        let mut processes = Vec::new();
        for owner in owners {
            match Dispatcher::ask(&owner, ActorCall::Work(WorkCall::Processes)).await {
                Ok(mut answer) => {
                    if let Some(rows) = answer["processes"].as_array_mut() {
                        processes.append(rows);
                    }
                }
                Err(error) if error.status == 503 => continue,
                Err(error) => return Err(error),
            }
        }
        Ok(json!({"processes":processes}))
    }

    pub async fn owner_ended(&self, session: &str) -> Result<Value, ApiError> {
        let mut failure = None;
        for owner in self.owners(session, false) {
            // A closing actor settles its own tasks before it unregisters.
            if let Err(error) = Dispatcher::ask(&owner, ActorCall::Work(WorkCall::OwnerEnded)).await
                && error.status != 503
            {
                failure.get_or_insert(error);
            }
        }
        failure.map_or_else(|| Ok(json!({})), Err)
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
                    .map(|(id, notice)| (id.clone(), notice.clone()))
                    .collect(),
            })
            .unwrap_or_default()
    }

    pub fn sent(&self, session: &str, update: &ShellUpdate) {
        self.change(session, |state| {
            state.had_running = !update.shells.is_empty();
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

    pub fn current(&self, session: &str) -> Value {
        Value::Object(
            self.sessions()
                .get(session)
                .map(|state| {
                    state
                        .live()
                        .map(|row| (row.id.clone(), row.row.clone()))
                        .collect()
                })
                .unwrap_or_default(),
        )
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

    fn prompt(&self) -> Map<String, Value> {
        let mut rows: Vec<_> = self.live().filter(|row| row.prompt).collect();
        rows.sort_by_key(|row| {
            std::cmp::Reverse((
                row.started_at,
                row.id.trim_start_matches('t').parse::<u64>().ok(),
            ))
        });
        let mut shells = Map::new();
        let count = rows.len().saturating_sub(MAX_ENTRIES);
        let mut more = Vec::new();
        for (index, row) in rows.into_iter().enumerate() {
            if index < MAX_ENTRIES {
                shells.insert(row.id.clone(), row.row.clone());
            } else if more.len() < MAX_ENTRIES {
                // A summary names the task only; the log stays with the host.
                more.push(json!({"id":row.id}));
            }
        }
        if !more.is_empty() {
            shells.insert("_more".into(), json!({"count":count,"items":more}));
        }
        shells
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::{
        future::Future,
        pin::pin,
        task::{Context, Poll, Waker},
    };

    fn live(id: u64) -> Live {
        Live {
            id: format!("t{id}"),
            started_at: 42,
            prompt: true,
            row: json!({"command":"test"}),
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
            finished: [(format!("t{id}"), json!({"exit": 7}))].into(),
            ..Samples::default()
        };
        closing.record(|| finish(1));
        drop(closing);
        let draft = registry.update("s");
        assert!(draft.shells.is_empty());
        assert!(draft.had_running);
        assert!(draft.finished.contains_key("t1"));
        assert_eq!(registry.update("s").finished, draft.finished);
        assert!(registry.update("other").finished.is_empty());
        running.record(|| finish(2));
        registry.sent("s", &draft);
        let next = registry.update("s");
        assert!(!next.finished.contains_key("t1"));
        assert!(next.finished.contains_key("t2"));
        registry.sent("s", &next);
        assert!(registry.update("s").finished.is_empty());
        assert!(registry.update("s").shells.is_empty());
    }

    #[test]
    fn extension_shells_stay_private_even_after_a_long_exit() {
        let registry = ShellContext::default();
        let (sender, _) = mpsc::channel();
        let extension = registry.register("s", &sender, false);
        extension.record(|| Samples {
            running: vec![Live {
                row: json!({"command":"private command","uptime_s":30}),
                ..live(1)
            }],
            ..Samples::default()
        });
        assert_eq!(registry.current("s"), json!({}));
        extension.record(|| Samples {
            finished: [("t1".into(), json!({"tail":"private output"}))].into(),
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
                .map(|id| (format!("t{id}"), json!({"exit":0})))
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
    fn processes_include_every_session_and_non_model_owner() {
        let registry = ShellContext::default();
        let (first, a) = mpsc::channel();
        let (second, b) = mpsc::channel();
        let _first = registry.register("a", &first, true);
        let _second = registry.register("b", &second, false);
        let mut read = pin!(registry.processes());
        let mut cx = Context::from_waker(Waker::noop());
        for (sid, actor) in [("a", a), ("b", b)] {
            assert!(read.as_mut().poll(&mut cx).is_pending());
            let Command::Sdk(reply) = actor.try_recv().unwrap() else {
                panic!("expected a shell call");
            };
            assert!(matches!(reply.call, ActorCall::Work(WorkCall::Processes)));
            reply.reply.lock().unwrap().answer =
                Some(Ok(json!({"processes":[{"session_id":sid}]})));
        }
        let Poll::Ready(Ok(answer)) = read.as_mut().poll(&mut cx) else {
            panic!("expected both owners");
        };
        assert_eq!(
            answer["processes"],
            json!([{"session_id":"a"},{"session_id":"b"}])
        );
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
        reply.reply.lock().unwrap().answer = Some(Ok(Value::Null));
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
        assert_eq!(registry.current("s")["t1"]["command"], "test");
        assert!(registry.update("s").shells.is_empty());
        owner.record(Samples::default);
        assert_eq!(registry.current("s"), json!({}));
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
        assert_eq!(current.as_object().unwrap().len(), 18);
        assert!(current.get("_more").is_none());
        assert_eq!(current["t1"]["command"], "test");
        let view = registry.update("s").shells;
        assert_eq!(view.len(), MAX_ENTRIES + 1);
        assert!(view.contains_key("t18"));
        assert!(!view.contains_key("t2"));
        assert_eq!(
            view["_more"],
            json!({"count":2,"items":[{"id":"t2"},{"id":"t1"}]})
        );
        assert!(!view["_more"].to_string().contains("log_path"));
        owner.record(|| Samples {
            running: (1..=17).map(live).collect(),
            ..Samples::default()
        });
        assert!(registry.update("s").shells.contains_key("t2"));
        owner.record(|| Samples {
            running: (1..=100).map(live).collect(),
            ..Samples::default()
        });
        let overflow = &registry.update("s").shells["_more"];
        assert_eq!(overflow["count"], 84);
        assert_eq!(overflow["items"].as_array().unwrap().len(), MAX_ENTRIES);
    }
}
