//! Keep a confined worker between turns of one session.

use super::{AttachmentOwner, Object, Policy, Session, TaskHandles};
#[cfg(windows)]
use crate::compat::fs::MetadataExt;
use serde_json::Value;
#[cfg(unix)]
use std::os::unix::fs::MetadataExt;
use std::{
    cell::RefCell,
    collections::BTreeMap,
    fs, io,
    ops::{Deref, DerefMut},
    path::{Path, PathBuf},
    rc::{Rc, Weak},
    sync::{Arc, Mutex, OnceLock},
    time::Duration,
};
use tokio::time::Instant;
use vis_guest::native::{CallbackCancel, HostCalls, HostFailure, HostRequest};
use vis_guest::{HostResult, runtime::ToolBinding};

const DEFAULT_TTL_MS: i64 = 30_000;
const DEFAULT_REAPER_MS: u64 = 1_000;

fn idle_ttl() -> Option<Duration> {
    static TTL: OnceLock<Option<Duration>> = OnceLock::new();
    *TTL.get_or_init(|| {
        let ms = std::env::var("VIS_ENV_IDLE_TTL_MS")
            .ok()
            .and_then(|ms| ms.trim().parse::<i64>().ok())
            .unwrap_or(DEFAULT_TTL_MS);
        (ms > 0).then(|| Duration::from_millis(ms as u64))
    })
}

#[derive(Default)]
pub(super) struct Cache(Rc<RefCell<State>>);

#[derive(Default)]
struct State {
    current: BTreeMap<String, Weak<()>>,
    idle: BTreeMap<String, Entry>,
    reaping: bool,
}

#[derive(Clone)]
pub(super) struct Lease {
    state: Weak<RefCell<State>>,
    id: String,
    mark: Rc<()>,
}

impl Cache {
    pub fn checkout(&self, id: &str) -> (Lease, Option<Entry>) {
        let mut state = self.0.borrow_mut();
        state.current.retain(|_, mark| mark.strong_count() > 0);
        let mark = Rc::new(());
        state.current.insert(id.into(), Rc::downgrade(&mark));
        let lease = Lease {
            state: Rc::downgrade(&self.0),
            id: id.into(),
            mark,
        };
        let entry = state.idle.remove(id).filter(Entry::live);
        (lease, entry)
    }

    pub fn prompt(&self, facts: &vis_core::store::SessionFacts) -> Option<String> {
        let state = self.0.borrow();
        let entry = state
            .idle
            .get(&facts.session.id)
            .filter(|entry| entry.live())?;
        let saved = entry.worker.continuity.as_ref()?;
        let session = &facts.session;
        if Some(saved.key.pin.as_str()) != session.runtime_artifact_digest.as_deref()
            || saved.key.runtime_id != session.runtime_id
            || saved.key.session_root.as_deref() != facts.root.as_deref()
        {
            return None;
        }
        saved.capabilities.clone()
    }

    pub fn release(&self, id: &str) {
        let mut state = self.0.borrow_mut();
        state.current.remove(id);
        state.idle.remove(id);
    }

    /// Idle sandboxes kept for their next turn.
    pub(super) fn idle(&self) -> usize {
        self.0
            .borrow()
            .idle
            .values()
            .filter(|entry| entry.live())
            .count()
    }

    pub fn clear(&self) {
        let mut state = self.0.borrow_mut();
        state.current.clear();
        state.idle.clear();
    }
}

impl Lease {
    pub fn current(&self) -> bool {
        self.state.upgrade().is_some_and(|s| {
            s.borrow()
                .current
                .get(&self.id)
                .is_some_and(|mark| std::ptr::eq(mark.as_ptr(), Rc::as_ptr(&self.mark)))
        })
    }

    pub fn park(&self, entry: Entry) {
        if !self.current() || !entry.live() {
            return;
        }
        let Some(state) = self.state.upgrade() else {
            return;
        };
        let mut state = state.borrow_mut();
        // A text-only turn can return an older entry without using it.
        if state
            .idle
            .values()
            .any(|old| old.idle_since > entry.idle_since && old.live())
        {
            return;
        }
        state.idle.clear();
        state.idle.insert(self.id.clone(), entry);
    }

    pub fn arm(&self) {
        let Some(state) = self.state.upgrade() else {
            return;
        };
        let mut state = state.borrow_mut();
        if !state.reaping && !state.idle.is_empty() && idle_ttl().is_some() {
            state.reaping = true;
            crate::server::spawn_local(Box::pin(reap(self.state.clone())));
        }
    }
}

async fn reap(state: Weak<RefCell<State>>) {
    let ms = std::env::var("VIS_ENV_REAPER_INTERVAL_MS")
        .ok()
        .and_then(|ms| ms.trim().parse::<u64>().ok())
        .filter(|ms| *ms != 0)
        .unwrap_or(DEFAULT_REAPER_MS);
    loop {
        tokio::time::sleep(Duration::from_millis(ms)).await;
        let Some(state) = state.upgrade() else { break };
        let mut state = state.borrow_mut();
        state.idle.retain(|_, entry| entry.live());
        if state.idle.is_empty() {
            state.reaping = false;
            break;
        }
    }
}

pub(super) struct Key {
    pub home: PathBuf,
    /// The canonical session root.
    pub root: PathBuf,
    /// The stored session root. A root change makes a new key.
    pub session_root: Option<String>,
    pub root_inode: Option<(u64, u64)>,
    pub policy: Policy,
    pub pin: String,
    pub runtime_id: String,
    pub interpreter: Option<PathBuf>,
    pub tool: String,
    pub declarations: Vec<ToolBinding>,
    /// The `bash` setting when the worker started; a change starts a new worker.
    pub shell_on: bool,
}

pub(super) fn inode(path: &Path) -> io::Result<(u64, u64)> {
    let meta = fs::metadata(path)?;
    Ok((meta.dev(), meta.ino()))
}

impl Key {
    pub fn permits(&self, home: &Path, root: &Path, policy: &Policy) -> bool {
        self.home == home && self.root == root && self.policy == *policy
            // A literal and a glob can have the same canonical spelling.
            && [&policy.deny_read, &policy.deny_write, &policy.deny_exec]
                .into_iter()
                .zip([&self.policy.deny_read, &self.policy.deny_write, &self.policy.deny_exec])
                .chain(policy.write_rules.iter().zip(&self.policy.write_rules))
                .all(|(a, b)| a.iter().zip(b).all(|(a, b)| a.is_glob() == b.is_glob()))
    }
}

pub(super) struct Entry {
    pub worker: Worker,
    pub owner: AttachmentOwner,
    idle_since: Instant,
}

impl Entry {
    pub fn live(&self) -> bool {
        self.live_at(Instant::now(), idle_ttl())
    }

    fn live_at(&self, now: Instant, ttl: Option<Duration>) -> bool {
        ttl.is_none_or(|ttl| now.saturating_duration_since(self.idle_since) < ttl)
            && self.worker.can_park()
    }
}

pub(super) struct Continuity {
    pub key: Key,
    pub relay: Arc<Relay>,
    pub handles: Rc<TaskHandles>,
    pub context: Value,
    pub bound_tools: Object,
    pub capabilities: Option<String>,
}

pub(super) struct Worker {
    pub session: Session,
    pub continuity: Option<Continuity>,
    pub saved: bool,
    #[cfg(any(target_os = "macos", target_os = "linux", windows))]
    pub peer: Option<super::session_peer::live::Live>,
}

impl Worker {
    pub(super) fn has_context(&self) -> bool {
        #[cfg(any(target_os = "macos", target_os = "linux", windows))]
        if self.peer.is_some() {
            return true;
        }
        self.package_capabilities()
            .is_some_and(|cap| cap.supports(vis_guest::runtime::SESSION_CONTEXT))
    }

    pub(super) async fn configure_context(&self, data: Value) -> io::Result<()> {
        use vis_guest::runtime::{Operation, SESSION_CONTEXT};
        #[cfg(any(target_os = "macos", target_os = "linux", windows))]
        if let Some(peer) = &self.peer {
            return peer.peer.configure(data).await;
        }
        self.worker()
            .request(Operation::BindData {
                slots: Object::from_iter([(SESSION_CONTEXT.into(), data)]),
            })
            .await
            .map_err(|fault| io::Error::other(fault.message))?;
        Ok(())
    }

    pub fn retire(self, owner: AttachmentOwner) -> Option<Entry> {
        let c = self.continuity.as_ref()?;
        c.relay.replace(None);
        #[cfg(any(target_os = "macos", target_os = "linux", windows))]
        if let Some(peer) = &self.peer {
            peer.peer.unbind();
        }
        if !self.can_park() {
            return None;
        }
        Some(Entry {
            worker: self,
            owner,
            idle_since: Instant::now(),
        })
    }

    fn can_park(&self) -> bool {
        self.saved && !self.is_stopped() && self.worker().is_active()
    }
}

impl Deref for Worker {
    type Target = Session;
    fn deref(&self) -> &Session {
        &self.session
    }
}

impl DerefMut for Worker {
    fn deref_mut(&mut self) -> &mut Session {
        &mut self.session
    }
}

/// The session guard still owns Eval admission. An idle relay cannot answer calls.
#[derive(Default)]
pub(super) struct Relay(Mutex<Option<Arc<dyn HostCalls>>>);

impl Relay {
    pub fn replace(&self, bridge: Option<Arc<dyn HostCalls>>) {
        if let Ok(mut current) = self.0.lock() {
            *current = bridge;
        }
    }

    fn bridge(&self) -> Option<Arc<dyn HostCalls>> {
        self.0.lock().ok()?.clone()
    }
}

impl HostCalls for Relay {
    fn claims(&self, request: &HostRequest) -> bool {
        self.bridge().is_some_and(|bridge| bridge.claims(request))
    }

    fn parks_session_eval(&self, request: &HostRequest) -> bool {
        self.bridge()
            .is_some_and(|bridge| bridge.parks_session_eval(request))
    }

    fn call(
        &self,
        request: HostRequest,
        cancel: CallbackCancel,
    ) -> Result<HostResult, HostFailure> {
        self.bridge().ok_or(HostFailure)?.call(request, cancel)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_guest::{CallId, Namespace};

    #[test]
    fn release_and_reload_invalidate_checked_out_workers() {
        let cache = Cache::default();
        let (old, _) = cache.checkout("leader");
        let (child, _) = cache.checkout("child");
        let (leader, _) = cache.checkout("leader");
        assert!(!old.current());
        assert!(leader.current());
        cache.release("leader");
        assert!(!leader.current());
        assert!(child.current());
        cache.clear();
        assert!(!child.current());
        assert!(cache.checkout("leader").0.current());
    }

    #[tokio::test]
    async fn warm_worker_without_task_handles_starts_once_until_it_exits() {
        use super::super::{NativeRandom, Scope, ToolClock, ToolPorts, WorkerAuthority};
        use std::cell::Cell;
        use vis_guest::runtime::{
            Descriptor, Operation, Role, Runtime, RuntimeFuture, RuntimeWorker,
        };

        struct Process(Rc<Cell<bool>>);
        impl RuntimeWorker for Process {
            fn abort(&self) {
                self.0.set(false);
            }
            fn is_active(&self) -> bool {
                self.0.get()
            }
            fn request(&self, _: Operation) -> RuntimeFuture<'_, Value> {
                panic!("Use only the worker lifetime.")
            }
        }
        struct Start(Rc<Cell<bool>>);
        impl Runtime for Start {
            fn start(&self, _: Descriptor, _: Role) -> RuntimeFuture<'_, Box<dyn RuntimeWorker>> {
                Box::pin(async {
                    Ok(Box::new(Process(Rc::clone(&self.0))) as Box<dyn RuntimeWorker>)
                })
            }
        }

        let cache = Cache::default();
        let mut alive = Rc::new(Cell::new(true));
        let mut starts = 0;
        let root = std::env::temp_dir();
        for turn in 0usize..6 {
            if turn == 3 {
                alive.set(false);
            }
            let id = if turn == 4 { "other" } else { "session" };
            let (lease, prior) = cache.checkout(id);
            let mut worker = if let Some(entry) = prior {
                entry.worker
            } else {
                starts += 1;
                alive = Rc::new(Cell::new(true));
                let live = Rc::clone(&alive);
                let session = Session::start(
                    Scope {
                        session: "session".into(),
                        namespace: Namespace("worker".into()),
                        root: root.clone(),
                        scratch: None,
                        home: root.clone(),
                    },
                    ToolPorts {
                        authority: Arc::new(WorkerAuthority::new(Policy::default(), None)),
                        random: Box::new(NativeRandom),
                        clock: Box::new(ToolClock(std::time::Instant::now())),
                        shell: None,
                        bridge: None,
                        shell_logs: None,
                        task_number: None,
                        shell_context: None,
                        attachments: None,
                        other_callbacks: None,
                        skills: None,
                    },
                    Box::new(move |_| Box::new(Start(live))),
                    Descriptor {
                        descriptor_version: 1,
                        id: "fixture".into(),
                        version: "0.1.0".into(),
                        display_name: "Fixture".into(),
                        language: "fixture".into(),
                        protocol_version: Some(vis_guest::runtime::PROTOCOL_VERSION),
                        protocols: None,
                        roles: vec![Role::Session],
                        commands: None,
                        interpreter: None,
                        browser: None,
                        platforms: None,
                        sandbox: None,
                        session: None,
                        cli: None,
                        docs: None,
                        discovery: None,
                    },
                    "eval".into(),
                    Object::new(),
                    |_, _| {},
                )
                .await
                .unwrap();
                Worker {
                    session,
                    continuity: Some(Continuity {
                        key: Key {
                            home: root.clone(),
                            root: root.clone(),
                            session_root: None,
                            root_inode: None,
                            policy: Policy::default(),
                            pin: "pin".into(),
                            runtime_id: "runtime".into(),
                            interpreter: None,
                            tool: "eval".into(),
                            declarations: vec![],
                            shell_on: true,
                        },
                        relay: Arc::default(),
                        handles: Rc::default(),
                        context: Value::Null,
                        bound_tools: Object::new(),
                        capabilities: None,
                    }),
                    saved: false,
                    #[cfg(any(target_os = "macos", target_os = "linux", windows))]
                    peer: None,
                }
            };
            worker.saved = true;
            let owner = AttachmentOwner::default();
            let entry = worker.retire(owner.clone()).unwrap();
            assert!(entry.owner.same(&owner));
            // User report: after extension workers restarted, every attach said
            // "Attachments require an active session block".
            assert!(!entry.owner.same(&AttachmentOwner::default()));
            let ttl = Duration::from_millis(DEFAULT_TTL_MS as u64);
            let expires = entry.idle_since + ttl;
            assert!(entry.live_at(expires - Duration::from_millis(1), Some(ttl)));
            assert!(!entry.live_at(expires, Some(ttl)));
            assert!(entry.live_at(expires, None));
            lease.park(entry);
            assert_eq!(starts, 1 + turn.saturating_sub(2));
            if turn == 4 {
                assert!(cache.checkout("session").1.is_none());
            }
        }
    }

    #[cfg(unix)]
    #[test]
    fn reuse_checks_the_rule_type_and_scope() {
        use vis_policy::Rule;
        let root_dir = PathBuf::from("/project");
        let home = PathBuf::from("/home");
        let policy = Policy {
            enabled: true,
            deny_write: vec![Rule::glob(root_dir.clone(), "secret*").unwrap()],
            ..Policy::default()
        };
        let key = Key {
            home: home.clone(),
            root: root_dir.clone(),
            session_root: None,
            root_inode: None,
            policy: policy.clone(),
            pin: String::new(),
            runtime_id: String::new(),
            interpreter: None,
            tool: String::new(),
            declarations: vec![],
            shell_on: true,
        };
        assert!(key.permits(&home, &root_dir, &policy));
        assert!(!key.permits(&home, Path::new("/other"), &policy));
        let mut next = policy;
        next.deny_write[0] = Rule::literal(root_dir.join("secret*")).unwrap();
        assert!(!key.permits(&home, &root_dir, &next));
        next.read_only.push(PathBuf::from("/outside"));
        assert!(!key.permits(&home, &root_dir, &next));
    }

    struct Bound(&'static str);
    impl HostCalls for Bound {
        fn claims(&self, req: &HostRequest) -> bool {
            req.tool == self.0
        }
        fn parks_session_eval(&self, req: &HostRequest) -> bool {
            self.claims(req)
        }
        fn call(&self, _: HostRequest, _: CallbackCancel) -> Result<HostResult, HostFailure> {
            Err(HostFailure)
        }
    }

    #[test]
    fn idle_worker_has_no_previous_turn_bridge() {
        let request = |name: &str| HostRequest {
            caller: Namespace("worker".into()),
            active_block: CallId("eval".into()),
            id: vis_guest::FrameId::new(1).unwrap(),
            tool: name.into(),
            arguments: vis_guest::HostArguments {
                session: None,
                args: vec![],
                kwargs: None,
                tool_args: None,
                call_display: None,
            },
        };
        let relay = Relay::default();
        relay.replace(Some(Arc::new(Bound("old"))));
        assert!(relay.claims(&request("old")));
        assert!(relay.parks_session_eval(&request("old")));
        relay.replace(None);
        assert!(!relay.claims(&request("old")));
        assert!(!relay.parks_session_eval(&request("old")));
        relay.replace(Some(Arc::new(Bound("new"))));
        assert!(!relay.claims(&request("old")));
        assert!(relay.claims(&request("new")));
    }
}
