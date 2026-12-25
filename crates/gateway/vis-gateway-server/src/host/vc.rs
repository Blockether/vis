//! The version-control state of session roots.
//!
//! No route waits for a version-control process. `GET /v1/sessions/:sid/vc`
//! answers from a cache. Each work tree root has one refresher: a task
//! that reads `git status` on a blocking thread, one process at a time. A file
//! system watcher and each turn end start a new read after a short quiet time.
//! When the state changes, each session that read the root gets `session.vc`.
//! A refresher stops when no session used its root for [`IDLE`] and no client
//! has one of its sessions open. A client reads the cache only when it opens a
//! session, so a stopped refresher leaves an open footer on old counts.

use crate::events::NativeEvents;
use std::{
    collections::{BTreeSet, HashMap},
    io::Read,
    path::{Path, PathBuf},
    process::{Command, Stdio},
    sync::{Arc, Weak},
    time::{Duration, Instant},
};
use tokio::sync::mpsc::{UnboundedReceiver, UnboundedSender, unbounded_channel};
use vis_codec::lock::Lock;
use vis_contract::event::{Payload, SessionVc};

/// Quiet time after a file change before a new status read.
const QUIET: Duration = Duration::from_millis(300);
/// Longest wait for quiet time while files keep changing.
const QUIET_LIMIT: Duration = Duration::from_secs(2);
/// Age of a result that a root without a watcher reads again.
const FRESH: Duration = Duration::from_secs(2);
/// A refresher with no open client stops after this time without a read or turn end.
const IDLE: Duration = Duration::from_secs(600);
/// Longest time for one git status.
const LIMIT: Duration = Duration::from_secs(10);

#[derive(Clone, Copy, Debug, Eq, Ord, PartialEq, PartialOrd)]
enum Kick {
    /// A client read a cold or old cache: read the status now.
    Read,
    /// A file or a turn changed the work tree: read after the quiet time.
    Changed,
}

#[derive(Default)]
struct Snapshot {
    /// The facts of the last read, without its age. `kind` is `none` when it failed.
    state: Option<SessionVc>,
    computed_at: Option<u64>,
    at: Option<Instant>,
    /// The read that is still to come. After a change the kept state is stale.
    next: Option<Kick>,
    /// Sessions that read this root.
    sessions: BTreeSet<String>,
    /// The last read or turn end.
    used: Option<Instant>,
    watched: bool,
}

struct Root {
    kick: UnboundedSender<Kick>,
    snapshot: Lock<Snapshot>,
}

impl Root {
    /// Ask for a new read. The refresher looks for a waiting kick under the same
    /// lock, so `next` never stays set without a read to come.
    fn send(&self, snapshot: &mut Snapshot, kick: Kick) {
        snapshot.next = snapshot.next.max(Some(kick));
        let _ = self.kick.send(kick);
    }
}

#[derive(Default)]
struct Roots {
    by_top: HashMap<PathBuf, Arc<Root>>,
    /// The root that each session read last.
    of_session: HashMap<String, PathBuf>,
}

/// The shared version-control cache of one gateway. Lock order: `roots`, then the
/// snapshot of a root, then the hub.
pub(crate) struct VcWatch {
    events: Arc<NativeEvents>,
    roots: Lock<Roots>,
}

impl VcWatch {
    pub(crate) fn new(events: Arc<NativeEvents>) -> Arc<Self> {
        Arc::new(Self {
            events,
            roots: Lock::default(),
        })
    }

    /// Answer at once. Start a refresher on a cold root.
    pub(crate) fn read(self: &Arc<Self>, sid: &str, root: &str) -> SessionVc {
        let Some(top) = work_tree(root) else {
            return unread("none");
        };
        let (entry, kicks) = self.enter(sid, top);
        if let Some(kicks) = kicks {
            crate::server::spawn(Box::pin(refresh(
                Arc::downgrade(self),
                top.to_path_buf(),
                Arc::downgrade(&entry),
                kicks,
            )));
        }
        let mut snapshot = entry.snapshot.lock();
        let old = !snapshot.watched && snapshot.at.is_some_and(|at| at.elapsed() >= FRESH);
        if (snapshot.state.is_none() || old) && snapshot.next.is_none() {
            entry.send(&mut snapshot, Kick::Read);
        }
        answer(&snapshot)
    }

    /// A turn of the session ended: its tools can have changed the work tree.
    pub(crate) fn turn_ended(&self, sid: &str) {
        let roots = self.roots.lock();
        if let Some(entry) = roots
            .of_session
            .get(sid)
            .and_then(|top| roots.by_top.get(top))
        {
            let mut snapshot = entry.snapshot.lock();
            snapshot.used = Some(Instant::now());
            entry.send(&mut snapshot, Kick::Changed);
        }
    }

    /// Mark a read of `top` by the session. The first reader of a root also gets
    /// the kicks and starts the refresher.
    fn enter(&self, sid: &str, top: &Path) -> (Arc<Root>, Option<UnboundedReceiver<Kick>>) {
        let mut roots = self.roots.lock();
        let mut kicks = None;
        let entry = roots.by_top.entry(top.to_path_buf()).or_insert_with(|| {
            let (kick, receive) = unbounded_channel();
            kicks = Some(receive);
            Arc::new(Root {
                kick,
                snapshot: Lock::default(),
            })
        });
        let entry = entry.clone();
        {
            let mut snapshot = entry.snapshot.lock();
            snapshot.used = Some(Instant::now());
            snapshot.sessions.insert(sid.to_owned());
        }
        roots.of_session.insert(sid.to_owned(), top.to_path_buf());
        drop(roots);
        (entry, kicks)
    }

    /// Drop an idle root. False when a session still uses it.
    fn forget_idle(&self, top: &Path) -> bool {
        let mut roots = self.roots.lock();
        if roots
            .by_top
            .get(top)
            .is_some_and(|entry| !idle(&entry.snapshot.lock(), self.events.hub()))
        {
            return false;
        }
        roots.by_top.remove(top);
        roots.of_session.retain(|_, root| root != top);
        true
    }

    async fn publish(&self, entry: &Root) {
        let (facts, sessions) = {
            let snapshot = entry.snapshot.lock();
            (answer(&snapshot), snapshot.sessions.clone())
        };
        let hub = self.events.hub();
        for sid in sessions.iter().filter(|sid| hub.head(sid).is_some()) {
            let payload = Payload::SessionVc(facts.clone());
            let _ = self.events.publish(sid, payload, false).await;
        }
    }
}

use vis_gateway_core::services::Events as _;

/// The answer for a root that nobody read yet.
pub(crate) fn unread(kind: &str) -> SessionVc {
    SessionVc::new(kind.into(), None, false, false)
}

/// The `session_vc` answer: the facts of the last read with its age.
fn answer(snapshot: &Snapshot) -> SessionVc {
    SessionVc {
        computed_at: snapshot.computed_at,
        stale: snapshot.next == Some(Kick::Changed),
        computing: snapshot.next.is_some(),
        ..snapshot.state.clone().unwrap_or_else(|| unread("git"))
    }
}

async fn refresh(
    watch: Weak<VcWatch>,
    top: PathBuf,
    entry: Weak<Root>,
    mut receive: UnboundedReceiver<Kick>,
) {
    let Some(kick) = entry.upgrade().map(|entry| entry.kick.clone()) else {
        return;
    };
    // A watcher of a large work tree can start slowly. It starts before the first read,
    // so no change is lost between them. It runs until this task ends.
    let dir = top.clone();
    let watcher = crate::host::spawn_blocking(move || self::watch(&dir, kick)).await;
    let watcher = watcher.ok().flatten();
    if let Some(entry) = entry.upgrade() {
        entry.snapshot.lock().watched = watcher.is_some();
    }
    loop {
        let kick = match tokio::time::timeout(Duration::from_secs(60), receive.recv()).await {
            Ok(Some(kick)) => kick,
            Ok(None) => return,
            Err(_) if watch.upgrade().is_none_or(|watch| watch.forget_idle(&top)) => return,
            Err(_) => continue,
        };
        let Some(alive) = entry.upgrade() else { return };
        let first = alive.snapshot.lock().state.is_none();
        drop(alive);
        if kick == Kick::Changed && !first && !quiet(&mut receive).await {
            return;
        }
        // This read sees each change until now. A build sends thousands of them.
        while receive.try_recv().is_ok() {}
        let dir = top.clone();
        let state = crate::host::spawn_blocking(move || status(&dir))
            .await
            .unwrap_or_else(|_| unread("none"));
        let (Some(watch), Some(entry)) = (watch.upgrade(), entry.upgrade()) else {
            return;
        };
        let changed = {
            let mut snapshot = entry.snapshot.lock();
            let changed = snapshot.state.as_ref() != Some(&state);
            snapshot.state = Some(state);
            snapshot.computed_at = Some(crate::server::wall_ms());
            snapshot.at = Some(Instant::now());
            // A kick that came during the read starts the next read.
            snapshot.next = (!receive.is_empty()).then_some(Kick::Changed);
            changed
        };
        if changed {
            watch.publish(&entry).await;
        }
    }
}

/// No read or turn end for [`IDLE`], and no client has a session of the root open.
fn idle(root: &Snapshot, hub: &vis_events::Hub) -> bool {
    root.used.is_none_or(|used| used.elapsed() >= IDLE)
        && !root.sessions.iter().any(|sid| hub.is_watched(sid))
}

/// Wait for [`QUIET`] without a change, at most for [`QUIET_LIMIT`]. False when
/// the channel closed.
async fn quiet(receive: &mut UnboundedReceiver<Kick>) -> bool {
    let started = Instant::now();
    while started.elapsed() < QUIET_LIMIT {
        match tokio::time::timeout(QUIET, receive.recv()).await {
            Ok(Some(_)) => {}
            Ok(None) => return false,
            Err(_) => return true,
        }
    }
    true
}

/// Watch the work tree. Changes under `.git` count only for HEAD, the index and refs.
fn watch(top: &Path, kick: UnboundedSender<Kick>) -> Option<notify::RecommendedWatcher> {
    use notify::{EventKind, RecursiveMode, Watcher};
    let git = top.join(".git");
    let mut watcher = notify::recommended_watcher(move |event: notify::Result<notify::Event>| {
        let Ok(event) = event else { return };
        if matches!(event.kind, EventKind::Access(_)) {
            return;
        }
        if event.paths.iter().any(|path| counts(&git, path)) {
            let _ = kick.send(Kick::Changed);
        }
    })
    .ok()?;
    watcher.watch(top, RecursiveMode::Recursive).ok()?;
    Some(watcher)
}

fn counts(git: &Path, path: &Path) -> bool {
    let Ok(inner) = path.strip_prefix(git) else {
        return true;
    };
    let name = inner.to_string_lossy();
    if name.ends_with(".lock") {
        return false;
    }
    name == "HEAD" || name == "index" || name == "packed-refs" || inner.starts_with("refs")
}

/// The nearest folder at or above `root` that holds `.git`. It reads the file
/// system only and starts no process.
fn work_tree(root: &str) -> Option<&Path> {
    Path::new(root)
        .ancestors()
        .find(|dir| dir.join(".git").exists())
}

/// `git` when the root is in a Git work tree, else `none`. It starts no process.
pub(crate) fn vcs_kind(root: &str) -> &'static str {
    if work_tree(root).is_some() {
        "git"
    } else {
        "none"
    }
}

/// On macOS the file system takes one look at a time, so Git's own threads for the index only
/// wait for each other: 127 ms of CPU time and not 34 ms, for the same 35 ms.
const ONE_THREAD: &[&str] = if cfg!(target_os = "macos") {
    &["-c", "core.preloadIndex=false"]
} else {
    &[]
};

/// Run one git status on this blocking thread. The repository configuration
/// decides about core.fsmonitor: a repository with a file system monitor gets
/// a fast status, others a plain status.
fn status(top: &Path) -> SessionVc {
    let failed = || unread("none");
    let Some(repo) = top.file_name().and_then(|name| name.to_str()) else {
        return failed();
    };
    let child = Command::new("git")
        .env_remove("GIT_DIR")
        .env_remove("GIT_WORK_TREE")
        .env_remove("GIT_INDEX_FILE")
        .arg("--no-optional-locks")
        .arg("-C")
        .arg(top)
        .args(ONE_THREAD)
        .args(["status", "--porcelain=v2", "--branch", "-z"])
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::null())
        .spawn();
    let Ok(mut child) = child else {
        return failed();
    };
    let reader = child.stdout.take().and_then(|mut stdout| {
        let read = move || {
            let mut text = Vec::new();
            stdout.read_to_end(&mut text).map(|_| text)
        };
        std::thread::Builder::new().spawn(read).ok()
    });
    let Some(reader) = reader else {
        drop(child.kill());
        drop(child.wait());
        return failed();
    };
    let started = Instant::now();
    let success = loop {
        match child.try_wait() {
            Ok(Some(status)) => break status.success(),
            Ok(None) if started.elapsed() < LIMIT => {
                std::thread::sleep(Duration::from_millis(5));
            }
            _ => {
                let _ = child.kill();
                let _ = child.wait();
                break false;
            }
        }
    };
    match reader.join() {
        Ok(Ok(text)) if success => facts(repo, &String::from_utf8_lossy(&text)),
        _ => failed(),
    }
}

/// The number behind the sign, as in `+3`.
fn signed(field: Option<&str>, sign: char) -> Option<u64> {
    field?.strip_prefix(sign)?.parse().ok()
}

fn branch_label(branch: &str, oid: &str) -> String {
    if branch == "(detached)" {
        format!("detached:{}", oid.get(..8).unwrap_or(oid))
    } else {
        branch.to_owned()
    }
}

fn facts(repo: &str, status: &str) -> SessionVc {
    let (mut branch, mut oid) = ("unknown", "unknown");
    let (mut upstream, mut ahead, mut behind) = (false, 0, 0);
    let (mut modified, mut created, mut deleted) = (0, 0, 0);
    let mut records = status.split('\0');
    while let Some(record) = records.next() {
        if let Some(head) = record.strip_prefix("# branch.head ") {
            branch = head;
        } else if let Some(head) = record.strip_prefix("# branch.oid ") {
            oid = head;
        } else if record.starts_with("# branch.upstream ") {
            upstream = true;
        } else if let Some(counts) = record.strip_prefix("# branch.ab ") {
            let mut fields = counts.split_ascii_whitespace();
            ahead = signed(fields.next(), '+').unwrap_or(ahead);
            behind = signed(fields.next(), '-').unwrap_or(behind);
        } else {
            match record.as_bytes() {
                [b'?', b' ', ..] => created += 1,
                [kind @ (b'1' | b'2'), b' ', x, y, ..] => {
                    match x {
                        b'A' => created += 1,
                        b'D' => deleted += 1,
                        b'.' => (),
                        _ => modified += 1,
                    }
                    match y {
                        b'D' => deleted += 1,
                        b'.' => (),
                        _ => modified += 1,
                    }
                    if *kind == b'2' {
                        records.next(); // The original path follows a rename record.
                    }
                }
                _ => (),
            }
        }
    }
    SessionVc {
        repo: Some(repo.into()),
        branch: Some(branch_label(branch, oid)),
        modified: Some(modified),
        created: Some(created),
        deleted: Some(deleted),
        is_upstream: Some(upstream),
        ahead: Some(ahead),
        behind: Some(behind),
        ..unread("git")
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::atomic::{AtomicUsize, Ordering};
    use vis_gateway_core::testing::race;

    fn events() -> Arc<NativeEvents> {
        let home = std::env::temp_dir();
        let (store, ..) = crate::store::NativeStore::start(":memory:".into(), home.clone())
            .expect("a store in memory");
        Arc::new(NativeEvents::new(
            Arc::new(store),
            Arc::new(vis_gateway_core::testing::ManualClock::new(1)),
        ))
    }

    #[test]
    fn an_open_session_keeps_its_refresher() {
        // User report: the footer kept "14 changes" while the work tree had 28.
        // The refresher stopped after ten quiet minutes, and the open client
        // never read the cache again.
        let mut root = Snapshot {
            sessions: BTreeSet::from(["s1".to_owned()]),
            used: Some(long_ago()),
            ..Snapshot::default()
        };
        let hub = vis_events::Hub::default();
        hub.ensure_session("s1");
        let open = hub.subscribe_raw(("s1".into(), 0), 0, None);
        assert!(!idle(&root, &hub));
        drop(open);
        assert!(idle(&root, &hub));
        root.used = Some(Instant::now());
        assert!(!idle(&root, &hub));
    }

    fn long_ago() -> Instant {
        Instant::now()
            .checked_sub(IDLE + Duration::from_secs(1))
            .expect("the clock reaches back")
    }

    #[tokio::test]
    async fn two_first_readers_start_one_refresher() {
        let (top, events) = (Path::new("/work"), events());
        let first = |(watch, starts): &(Arc<VcWatch>, AtomicUsize), sid| {
            if watch.enter(sid, top).1.is_some() {
                starts.fetch_add(1, Ordering::SeqCst);
            }
        };
        race(
            || (VcWatch::new(events.clone()), AtomicUsize::new(0)),
            |state| first(state, "s1"),
            |state| first(state, "s2"),
            |(watch, starts)| {
                assert_eq!(starts.into_inner(), 1);
                let roots = watch.roots.lock();
                let sessions = roots.by_top[top].snapshot.lock().sessions.len();
                assert_eq!(sessions, 2);
            },
        );
    }

    #[tokio::test]
    async fn an_idle_root_never_ends_under_a_new_reader() {
        let (top, events) = (Path::new("/work"), events());
        race(
            || {
                let watch = VcWatch::new(events.clone());
                let (entry, kicks) = watch.enter("s1", top);
                entry.snapshot.lock().used = Some(long_ago());
                (watch, kicks, Lock::new(None))
            },
            |(watch, _, reader)| {
                reader.replace(Some(watch.enter("s1", top).0));
            },
            |(watch, ..)| {
                watch.forget_idle(top);
            },
            |(watch, _, reader)| {
                let entry = reader.take().expect("the reader has a root");
                let roots = watch.roots.lock();
                assert!(Arc::ptr_eq(&entry, &roots.by_top[top]));
                assert_eq!(roots.of_session["s1"], top);
            },
        );
    }

    #[tokio::test]
    async fn a_burst_of_changes_waits_once() {
        // A cargo build changes thousands of files. Each seven of them started a git status.
        let (kick, mut receive) = unbounded_channel();
        for _ in 0..1000 {
            kick.send(Kick::Changed).unwrap();
        }
        assert!(quiet(&mut receive).await);
        assert!(receive.is_empty());
    }

    #[test]
    fn counts_staged_and_worktree_changes_without_parsing_paths() {
        let text = concat!(
            "# branch.oid fedcba9876543210\0# branch.head (detached)\0",
            "# branch.upstream origin/main\0# branch.ab +4 -3\0",
            "2 RM rename info\0? source\0",
            "1 AD staged and missing\0? untracked\0"
        );
        assert_eq!(
            facts("project", text),
            SessionVc {
                repo: Some("project".into()),
                branch: Some("detached:fedcba98".into()),
                modified: Some(2),
                created: Some(2),
                deleted: Some(1),
                is_upstream: Some(true),
                ahead: Some(4),
                behind: Some(3),
                ..unread("git")
            }
        );
    }
}
