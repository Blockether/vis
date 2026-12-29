//! Keep a confined worker while a client has its session open, then for a short time.

use super::{AttachmentOwner, Policy, Session};
#[cfg(windows)]
use crate::compat::fs::MetadataExt;
use crate::host::callbacks::TaskHandles;
#[cfg(unix)]
use std::os::unix::fs::MetadataExt;
use std::{
    collections::{BTreeMap, HashSet},
    fs, io,
    ops::{Deref, DerefMut},
    path::{Path, PathBuf},
    sync::{
        Arc, OnceLock, Weak,
        atomic::{AtomicBool, Ordering},
    },
    time::Duration,
};
use tokio::time::Instant;
use vis_codec::lock::Lock;
use vis_contract::{env::Var, session_peer::context::Context};

const DEFAULT_TTL_MS: i64 = 60_000;
const DEFAULT_REAPER_MS: i64 = 1_000;

fn idle_ttl() -> Option<Duration> {
    static TTL: OnceLock<Option<Duration>> = OnceLock::new();
    *TTL.get_or_init(|| {
        Some(crate::host::retention_duration(
            Var::WorkerIdleTtlMs,
            DEFAULT_TTL_MS,
        ))
        .filter(|ttl| !ttl.is_zero())
    })
}

#[derive(Default)]
pub(super) struct Cache(Arc<Lock<State>>);

type Watched = Arc<dyn Fn() -> HashSet<String> + Send + Sync>;

#[derive(Default)]
struct State {
    #[cfg(feature = "identity-bootstrap")]
    directory: std::sync::OnceLock<Arc<dyn super::space_agents::WorkerDirectory>>,
    /// The sessions that a client has open.
    watched: Option<Watched>,
    current: BTreeMap<String, Weak<AtomicBool>>,
    idle: BTreeMap<String, Entry>,
    /// The release mark of each lease. A newer lease does not release an older one.
    leases: Vec<(String, Weak<AtomicBool>)>,
    reaping: bool,
}

#[derive(Clone)]
pub(super) struct Lease {
    state: Weak<Lock<State>>,
    id: String,
    reusable: Arc<AtomicBool>,
    released: Arc<AtomicBool>,
}

impl State {
    /// The idle time starts when the last client leaves.
    fn sweep(&mut self, now: Instant, ttl: Option<Duration>) {
        if self.idle.is_empty() {
            return;
        }
        let watched = self.watched.as_ref().map(|watched| watched());
        self.idle.retain(|id, entry| {
            if watched.as_ref().is_some_and(|watched| watched.contains(id)) {
                entry.idle_since = now;
            }
            entry.live_at(now, ttl)
        });
    }
}

impl Cache {
    #[cfg(feature = "identity-bootstrap")]
    pub(super) fn install_worker_directory(
        &self,
        directory: Arc<dyn super::space_agents::WorkerDirectory>,
    ) -> Result<(), Arc<dyn super::space_agents::WorkerDirectory>> {
        self.0.lock().directory.set(directory)
    }

    #[cfg(feature = "identity-bootstrap")]
    pub(super) fn worker_directory(&self) -> Option<Arc<dyn super::space_agents::WorkerDirectory>> {
        self.0.lock().directory.get().cloned()
    }

    pub(super) fn watch(&self, watched: impl Fn() -> HashSet<String> + Send + Sync + 'static) {
        self.0.lock().watched = Some(Arc::new(watched));
    }

    pub fn checkout(&self, id: &str) -> (Lease, Option<Entry>) {
        let mut state = self.0.lock();
        state.current.retain(|_, mark| mark.strong_count() > 0);
        let reusable = Arc::new(AtomicBool::new(true));
        state.current.insert(id.into(), Arc::downgrade(&reusable));
        let released = Arc::new(AtomicBool::new(false));
        state.leases.retain(|(_, mark)| mark.strong_count() > 0);
        state.leases.push((id.into(), Arc::downgrade(&released)));
        let lease = Lease {
            state: Arc::downgrade(&self.0),
            id: id.into(),
            reusable,
            released,
        };
        let entry = state.idle.remove(id).filter(Entry::live);
        (lease, entry)
    }

    pub fn prompt(&self, facts: &vis_gateway_core::store::SessionFacts) -> Option<String> {
        let state = self.0.lock();
        let entry = state
            .idle
            .get(&facts.session.id)
            .filter(|entry| entry.live())?;
        let saved = entry.worker.continuity.as_ref()?;
        let session = &facts.session;
        if saved.key.runtime_id != session.runtime_id
            || saved.key.session_root.as_deref() != facts.root.as_deref()
        {
            return None;
        }
        saved.capabilities.clone()
    }

    pub fn release(&self, id: &str) {
        let mut state = self.0.lock();
        state.current.remove(id);
        state.idle.remove(id);
        for (_, mark) in state.leases.iter().filter(|(owner, _)| owner == id) {
            if let Some(mark) = mark.upgrade() {
                mark.store(true, Ordering::SeqCst);
            }
        }
    }

    /// Idle sandboxes kept for their next turn.
    pub(super) fn idle(&self) -> usize {
        self.0
            .lock()
            .idle
            .values()
            .filter(|entry| entry.live())
            .count()
    }

    pub(super) fn reload_session(&self, sid: &str) {
        let mut state = self.0.lock();
        if let Some(reusable) = state.current.get(sid).and_then(Weak::upgrade) {
            reusable.store(false, Ordering::SeqCst);
        }
        state.idle.remove(sid);
    }

    pub fn clear(&self) {
        let mut state = self.0.lock();
        // Reload also runs after startup restores pending turns. Keep their calls
        // live, but never give the next turn a worker with the old bindings.
        for reusable in state.current.values().filter_map(Weak::upgrade) {
            reusable.store(false, Ordering::SeqCst);
        }
        state.idle.clear();
    }
}

impl Lease {
    /// True when the session closed or moved after this checkout.
    pub(crate) fn released(&self) -> bool {
        self.released.load(Ordering::SeqCst)
    }

    fn is_current(&self, state: &State) -> bool {
        state
            .current
            .get(&self.id)
            .is_some_and(|mark| std::ptr::eq(mark.as_ptr(), Arc::as_ptr(&self.reusable)))
    }

    pub fn current(&self) -> bool {
        self.state
            .upgrade()
            .is_some_and(|state| self.is_current(&state.lock()))
    }

    #[cfg(feature = "identity-bootstrap")]
    pub(super) fn if_current(&self, send: &mut dyn FnMut()) {
        let Some(state) = self.state.upgrade() else {
            return;
        };
        let guard = state.lock();
        if self.is_current(&guard) && !self.released() {
            send();
        }
    }

    /// Keep the worker, unless a release, a reload or a newer lease came first.
    pub fn park(&self, entry: Entry) {
        let Some(state) = self.state.upgrade() else {
            return;
        };
        let mut state = state.lock();
        if self.reusable.load(Ordering::SeqCst) && self.is_current(&state) && entry.live() {
            state.idle.retain(|_, entry| entry.live());
            state.idle.insert(self.id.clone(), entry);
        }
    }

    pub fn arm(&self) {
        let Some(state) = self.state.upgrade() else {
            return;
        };
        let mut state = state.lock();
        if !state.reaping && !state.idle.is_empty() && idle_ttl().is_some() {
            state.reaping = true;
            crate::server::spawn(Box::pin(reap(self.state.clone())));
        }
    }
}

async fn reap(state: Weak<Lock<State>>) {
    let given = Var::WorkerReaperIntervalMs.number().filter(|ms| *ms > 0);
    let ms = given.unwrap_or(DEFAULT_REAPER_MS).unsigned_abs();
    loop {
        tokio::time::sleep(Duration::from_millis(ms)).await;
        let Some(state) = state.upgrade() else { break };
        let mut state = state.lock();
        state.sweep(Instant::now(), idle_ttl());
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
    pub policy: Arc<Policy>,
    pub runtime_id: String,
    pub interpreter: Option<super::interpreter::WorkerIdentity>,
    pub tool: String,
    pub declarations: Arc<super::catalog::Declarations>,
    /// The `bash` setting when the worker started; a change starts a new worker.
    pub shell_on: bool,
}

pub(super) fn inode(path: &Path) -> io::Result<(u64, u64)> {
    let meta = fs::metadata(path)?;
    Ok((meta.dev(), meta.ino()))
}

impl Key {
    pub fn permits(&self, home: &Path, root: &Path, policy: &Policy) -> bool {
        self.home == home && self.root == root && *self.policy == *policy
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
    pub context: vis_engine::context::SessionContext,
    pub capabilities: Option<String>,
}

/// What a worker keeps when new extensions replace the old ones.
#[derive(Clone, Default)]
pub(super) struct Link {
    /// The worker reads attachments through the owner it started with.
    pub owner: AttachmentOwner,
    pub handles: Arc<TaskHandles>,
    pub mcp_roots: Vec<vis_gateway_core::mcp::Root>,
    pub mcp_help: Arc<crate::host::mcp::Help>,
    pub shell: bool,
}

pub(super) struct Worker {
    pub session: Session,
    pub link: Link,
    pub continuity: Option<Continuity>,
    pub saved: bool,
    #[cfg(any(target_os = "macos", target_os = "linux", windows))]
    pub peer: Option<super::session_peer::live::Live>,
}

impl Worker {
    pub(super) async fn configure_context(
        &self,
        data: Context,
        #[cfg(feature = "identity-bootstrap")] projection: Option<super::space_agents::Projection>,
    ) -> io::Result<()> {
        let peer = self
            .peer
            .as_ref()
            .ok_or_else(|| io::Error::other("Missing session peer."))?;
        peer.peer
            .configure(
                data,
                #[cfg(feature = "identity-bootstrap")]
                projection,
            )
            .await
    }

    pub(crate) fn retire(self) -> Option<Entry> {
        self.continuity.as_ref()?;
        #[cfg(any(target_os = "macos", target_os = "linux", windows))]
        if let Some(peer) = &self.peer {
            peer.peer.unbind();
        }
        if !self.can_park() {
            return None;
        }
        Some(Entry {
            worker: self,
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

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::{Arc, atomic::Ordering};
    use vis_contract::worker::Namespace;
    use vis_contract::{
        package::{Descriptor, Role},
        worker::Operation,
    };
    use vis_tools::worker::runtime::{Runtime, RuntimeFuture, RuntimeWorker};

    #[test]
    fn release_revokes_calls_but_reload_preserves_running_turns() {
        let cache = Cache::default();
        let (old, _) = cache.checkout("leader");
        let (child, _) = cache.checkout("child");
        let (leader, _) = cache.checkout("leader");
        assert!(!old.current());
        assert!(leader.current());
        cache.reload_session("leader");
        assert!(leader.current());
        assert!(!leader.reusable.load(Ordering::SeqCst));
        assert!(child.current() && child.reusable.load(Ordering::SeqCst));
        // A manual block takes the lease, but the turn can still take new extensions.
        assert!(!old.released() && !leader.released());
        cache.release("leader");
        assert!(old.released() && leader.released() && !child.released());
        assert!(!leader.current());
        assert!(child.current());
        cache.clear();
        assert!(child.current());
        let (next, _) = cache.checkout("child");
        assert!(!child.current());
        assert!(next.current());
        assert!(cache.checkout("leader").0.current());
    }

    type Probe = Box<dyn FnOnce() + Send>;

    /// A worker process that lives while `alive` is set. `probe` runs once when somebody
    /// asks whether it lives.
    #[derive(Clone)]
    struct Process {
        alive: Arc<AtomicBool>,
        probe: Arc<Lock<Option<Probe>>>,
    }
    impl Default for Process {
        fn default() -> Self {
            Self {
                alive: Arc::new(AtomicBool::new(true)),
                probe: Arc::default(),
            }
        }
    }
    impl RuntimeWorker for Process {
        fn abort(&self) {
            self.alive.store(false, Ordering::SeqCst);
        }
        fn is_active(&self) -> bool {
            if let Some(probe) = self.probe.take() {
                probe();
            }
            self.alive.load(Ordering::SeqCst)
        }
        fn request(&self, _: Operation) -> RuntimeFuture<'_, serde_json::Value> {
            panic!("Use only the worker lifetime.")
        }
    }
    impl Runtime for Process {
        fn start(&self, _: Descriptor, _: Role) -> RuntimeFuture<'_, Box<dyn RuntimeWorker>> {
            Box::pin(async { Ok(Box::new(self.clone()) as Box<dyn RuntimeWorker>) })
        }
    }

    async fn worker(process: Process) -> Worker {
        use super::super::{NativeRandom, Scope, ToolClock, ToolPorts, WorkerAuthority};

        let root = std::env::temp_dir();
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
                extension: None,
                attachments: None,
                skills: None,
            },
            Box::new(move |_| Box::new(process)),
            Descriptor {
                descriptor_version: 1,
                id: "fixture".into(),
                version: "0.1.0".into(),
                display_name: "Fixture".into(),
                language: "fixture".into(),
                protocol_version: Some(vis_contract::worker::PROTOCOL_VERSION),
                protocols: None,
                roles: vec![Role::Session],
                commands: None,
                interpreter: None,
                browser: None,
                platforms: None,
                sandbox: None,
                session: None,
                docs: None,
                discovery: None,
            },
            "eval".into(),
        )
        .await
        .unwrap();
        Worker {
            session,
            link: Link::default(),
            continuity: Some(Continuity {
                key: Key {
                    home: root.clone(),
                    root,
                    session_root: None,
                    root_inode: None,
                    policy: Arc::default(),
                    runtime_id: "runtime".into(),
                    interpreter: None,
                    tool: "eval".into(),
                    declarations: Arc::default(),
                    shell_on: true,
                },
                context: Default::default(),
                capabilities: None,
            }),
            saved: true,
            #[cfg(any(target_os = "macos", target_os = "linux", windows))]
            peer: None,
        }
    }

    #[tokio::test]
    async fn warm_worker_without_task_handles_starts_once_until_it_exits() {
        let cache = Cache::default();
        let mut process = Process::default();
        let mut starts = 0;
        for turn in 0usize..6 {
            if turn == 3 {
                process.abort();
            }
            let id = if turn == 4 { "other" } else { "session" };
            let (lease, prior) = cache.checkout(id);
            let mut worker = if let Some(entry) = prior {
                entry.worker
            } else {
                starts += 1;
                process = Process::default();
                worker(process.clone()).await
            };
            worker.saved = true;
            let owner = worker.link.owner.clone();
            let entry = worker.retire().unwrap();
            // User report: after extension workers restarted, every attach said
            // "Attachments require an active session block". A block begins this owner.
            assert!(entry.worker.link.owner.same(&owner));
            let ttl = Duration::from_millis(DEFAULT_TTL_MS as u64);
            let expires = entry.idle_since + ttl;
            assert!(entry.live_at(expires - Duration::from_millis(1), Some(ttl)));
            assert!(!entry.live_at(expires, Some(ttl)));
            assert!(entry.live_at(expires, None));
            if turn == 5 {
                cache.clear();
                assert!(lease.current());
            }
            lease.park(entry);
            if turn == 5 {
                assert_eq!(cache.idle(), 0);
            }
            assert_eq!(starts, 1 + turn.saturating_sub(2).min(2));
            if turn == 4 {
                assert_eq!(cache.idle(), 2);
                // An open session keeps its worker. The other one ends on time.
                cache.watch(|| HashSet::from(["session".to_owned()]));
                let mut state = cache.0.lock();
                state.sweep(expires, Some(ttl));
                assert!(state.idle.keys().eq(["session"]));
            }
        }
    }

    #[tokio::test]
    async fn a_worker_is_not_kept_when_a_reload_comes_while_it_is_parked() {
        let cache = Cache::default();
        let (lease, _) = cache.checkout("session");
        let process = Process::default();
        let entry = worker(process.clone()).await.retire().unwrap();
        // The reload comes on another thread in the middle of the last check.
        let shared = Cache(Arc::clone(&cache.0));
        let (send, reloaded) = std::sync::mpsc::channel();
        process.probe.set(Some(Box::new(move || {
            let (done, wait) = std::sync::mpsc::channel();
            let reload = std::thread::spawn(move || {
                shared.clear();
                let _ = done.send(());
            });
            let _ = wait.recv_timeout(Duration::from_millis(100));
            send.send(reload).unwrap();
        })));
        lease.park(entry);
        reloaded.recv().unwrap().join().unwrap();
        assert!(cache.checkout("session").1.is_none());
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
            policy: policy.clone().into(),
            runtime_id: String::new(),
            interpreter: None,
            tool: String::new(),
            declarations: Arc::default(),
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
}
