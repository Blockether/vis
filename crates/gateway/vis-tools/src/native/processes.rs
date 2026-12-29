use super::{
    bridge::Bridge,
    process_usage::{self, Sample},
};
use crate::{
    Caller, ContextSnapshot, Error, ProcessSnapshot, ProcessState, Processes, Removal,
    ShellRequest, Started, StreamLog,
    shell::{Canceller, work},
};
mod tasks;
mod workers;
use crate::worker::host::exit;
#[cfg(unix)]
use rustix::process::{Pid, getpgid, kill_process_group};
use std::{
    collections::BTreeMap,
    fmt,
    fs::File,
    io::{self, Read, Write},
    path::PathBuf,
    process::{Child, ExitStatus},
    sync::{
        Arc, Mutex,
        atomic::{AtomicU64, Ordering},
        mpsc::{self, Receiver},
    },
    thread::{self, JoinHandle},
    time::{Duration, Instant, SystemTime, UNIX_EPOCH},
};
use tasks::Board;
pub use tasks::TaskChange;
use vis_codec::{
    future::wait_at_most,
    signal::{Signal, first},
};
use vis_contract::{history::HistoryShellState, task::Task};
use vis_gateway_core::services::ShellEnd;
pub use workers::track_workers;
pub(in crate::native) use workers::workers;

#[cfg(unix)]
use std::{
    fs::OpenOptions,
    os::unix::{fs::OpenOptionsExt, process::ExitStatusExt},
};

const GRACE: Duration = Duration::from_secs(2);
const COPY_GRACE: Duration = Duration::from_millis(500);
const USAGE_TTL: Duration = Duration::from_secs(2);
static IDS: AtomicU64 = AtomicU64::new(0);

/// Start one child in a new process group after applying live jail policy.
/// Treat `allow_read_write` as untrusted requests, never as grants.
/// The launcher must write the child's output to `output`, use the requested
/// `cwd` and resolve environment sources before launch. The child must own a
/// private process group. The adapter will reap the child.
pub trait Launcher {
    fn launch(
        &self,
        caller: &Caller,
        request: &ShellRequest,
        output: Output,
    ) -> Result<ShellChild, Error>;
}

/// The files of one child's output. `log` gets both streams in the order they
/// arrive; `stdout` and `stderr` get one stream each. A terminal merges its
/// streams, so a launcher with a terminal writes `log` only.
#[derive(Debug)]
pub struct Output {
    pub log: File,
    pub stdout: File,
    pub stderr: File,
}

impl Output {
    /// Create the log and the stream files next to it, for a test.
    #[cfg(test)]
    pub(crate) fn create(log: &std::path::Path) -> io::Result<Self> {
        Ok(Self {
            log: File::create(log)?,
            stdout: File::create(log.with_extension("stdout"))?,
            stderr: File::create(log.with_extension("stderr"))?,
        })
    }

    /// The files of each stream: the log and the stream's own file.
    pub fn sinks(self) -> io::Result<(Vec<File>, Vec<File>)> {
        Ok((
            vec![self.log.try_clone()?, self.stdout],
            vec![self.log, self.stderr],
        ))
    }

    /// Copy two pipes of a child into their files, each on its own thread.
    pub fn copy(
        self,
        stdout: impl Read + Send + 'static,
        stderr: impl Read + Send + 'static,
    ) -> io::Result<Vec<Receiver<()>>> {
        let (out, err) = self.sinks()?;
        Ok(vec![tee(stdout, out)?, tee(stderr, err)?])
    }
}

/// Start `command` with a pipe for each output stream and copy the pipes into
/// `output`. `spawn` starts the command; the pipes close here after it.
pub fn spawn_copied(
    command: &mut std::process::Command,
    output: Output,
    spawn: impl FnOnce(&mut std::process::Command) -> Result<ShellChild, Error>,
) -> Result<ShellChild, Error> {
    use std::process::Stdio;
    let failed = |error: io::Error| Error::tool(error.to_string());
    let (stdout, stdout_write) = io::pipe().map_err(failed)?;
    let (stderr, stderr_write) = io::pipe().map_err(failed)?;
    command.stdout(stdout_write).stderr(stderr_write);
    let started = spawn(command);
    // Drop the write ends that the command still holds, so the copies end.
    command.stdout(Stdio::null()).stderr(Stdio::null());
    let mut child = started?;
    match output.copy(stdout, stderr) {
        Ok(copies) => Ok(child.with_copies(copies)),
        Err(error) => {
            child.child.signal_tree(true).ok();
            child.child.wait().ok();
            Err(failed(error))
        }
    }
}

/// Copy `source` to every sink until end of file. The receiver hears when the
/// copy is done.
pub(crate) fn tee(
    mut source: impl Read + Send + 'static,
    mut sinks: Vec<File>,
) -> io::Result<Receiver<()>> {
    let (done, finished) = mpsc::channel();
    thread::Builder::new()
        .name("vis-bash-output".into())
        .spawn(move || {
            let mut buffer = [0; 8192];
            loop {
                match source.read(&mut buffer) {
                    Ok(0) => break,
                    Ok(count) => write_all(&mut sinks, buffer.get(..count).unwrap_or_default()),
                    Err(error) if error.kind() == io::ErrorKind::Interrupted => {}
                    Err(_) => break,
                }
            }
            done.send(()).ok();
        })?;
    Ok(finished)
}

/// Write one chunk to every sink. A failed sink does not stop the others.
fn write_all(sinks: &mut [File], chunk: &[u8]) {
    for sink in sinks {
        sink.write_all(chunk).ok();
    }
}

/// A child whose output threads must finish before its exit counts. A
/// descendant can keep a pipe open; then the copy goes on after the grace.
struct Copied {
    child: Box<dyn OwnedShell>,
    copies: Vec<Receiver<()>>,
}

impl Copied {
    fn finish(&mut self) {
        let end = Instant::now().checked_add(COPY_GRACE);
        for copy in self.copies.drain(..) {
            let left = end.map_or(COPY_GRACE, |end| {
                end.saturating_duration_since(Instant::now())
            });
            copy.recv_timeout(left).ok();
        }
    }
}

impl OwnedShell for Copied {
    fn reaped(&self) -> bool {
        self.child.reaped()
    }
    fn id(&self) -> u32 {
        self.child.id()
    }
    fn signal_tree(&mut self, force: bool) -> io::Result<()> {
        self.child.signal_tree(force)
    }
    fn wait(&mut self) -> io::Result<ExitStatus> {
        let status = self.child.wait()?;
        self.finish();
        Ok(status)
    }
    fn try_wait(&mut self) -> io::Result<Option<ExitStatus>> {
        let status = self.child.try_wait()?;
        if status.is_some() {
            self.finish();
        }
        Ok(status)
    }
}

/// The launcher holds enough authority to stop the whole owned process group.
pub trait OwnedShell: Send {
    /// A reaped leader may still have output in flight.
    fn reaped(&self) -> bool {
        false
    }
    fn id(&self) -> u32;
    fn signal_tree(&mut self, force: bool) -> io::Result<()>;
    fn wait(&mut self) -> io::Result<ExitStatus>;
    fn try_wait(&mut self) -> io::Result<Option<ExitStatus>>;
}

#[expect(
    missing_debug_implementations,
    reason = "trait object fields have no Debug"
)]
pub struct ShellChild {
    pub child: Box<dyn OwnedShell>,
    /// A bounded, non-blocking input writer when the terminal accepts input.
    pub stdin: Option<Box<dyn Write + Send>>,
}

impl ShellChild {
    /// Count the exit only after these output copies are done.
    #[must_use]
    pub fn with_copies(self, copies: Vec<Receiver<()>>) -> Self {
        Self {
            child: Box::new(Copied {
                child: self.child,
                copies,
            }),
            stdin: self.stdin,
        }
    }
}

#[cfg(unix)]
struct GroupChild(Child, Pid);
#[cfg(unix)]
impl OwnedShell for GroupChild {
    fn id(&self) -> u32 {
        self.0.id()
    }
    fn signal_tree(&mut self, force: bool) -> io::Result<()> {
        use rustix::process::Signal;
        let signal = if force { Signal::KILL } else { Signal::TERM };
        kill_process_group(self.1, signal).map_err(Into::into)
    }
    fn wait(&mut self) -> io::Result<ExitStatus> {
        self.0.wait()
    }
    fn try_wait(&mut self) -> io::Result<Option<ExitStatus>> {
        self.0.try_wait()
    }
}

#[cfg(unix)]
impl ShellChild {
    /// For a host launcher that can return a standard child. Check the group
    /// before accepting it; the standard child does not own detached children.
    pub fn from_group(mut child: Child) -> Result<Self, Error> {
        let group = Pid::from_child(&child);
        let is_leader = match getpgid(Some(group)) {
            Ok(id) => id == group,
            // macOS: the child already ended and waits for its reap.
            Err(error) => error == rustix::io::Errno::SRCH,
        };
        if !is_leader {
            let _ = child.kill();
            let _ = child.wait();
            return Err(Error::tool(
                "The bash launcher did not supply a private process group.",
            ));
        }
        let stdin = child
            .stdin
            .take()
            .map(|input| Box::new(input) as Box<dyn Write + Send>);
        Ok(Self {
            child: Box::new(GroupChild(child, group)),
            stdin,
        })
    }
}

#[cfg(windows)]
impl ShellChild {
    /// A standard child does not own a job. Use a launcher that owns its job.
    pub fn from_group(mut child: Child) -> Result<Self, Error> {
        let _ = child.kill();
        let _ = child.wait();
        Err(Error::tool(
            "The PowerShell launcher did not supply a private job.",
        ))
    }
}

#[derive(Clone, Debug)]
enum Life {
    Running,
    Draining,
    StopRequested,
    Settled(ProcessState),
}
type Writer = Box<dyn Write + Send>;
type Input = Arc<Mutex<Option<Writer>>>;
type UsageCache = Mutex<Option<(Instant, Option<Sample>)>>;

/// A PID alone cannot identify a child after the supervisor reaps it.
#[derive(Clone, Debug)]
pub(crate) struct ResourceRoot {
    pub(crate) pid: u32,
    pub(crate) session_id: String,
    pub(crate) id: String,
    pub(crate) label: String,
    pub(crate) is_tty: bool,
    generation: std::sync::Weak<Mutex<Life>>,
}

impl ResourceRoot {
    pub(crate) fn live(&self) -> bool {
        // try_wait holds this lock through reap and the state change. Skip a busy
        // generation rather than wait or attribute a reused PID to it.
        self.generation.upgrade().is_some_and(|state| {
            state
                .try_lock()
                .is_ok_and(|life| matches!(*life, Life::Running))
        })
    }
}

/// The host that hears about the processes of a registry. Both calls must return at once.
pub trait ShellWatcher: Send + Sync {
    /// A process of any session has ended.
    fn process_ended(&self);
    /// The task changes have news, or an earlier time for the next look.
    fn tasks_changed(&self);
}

#[derive(Default)]
struct Rows {
    roots: BTreeMap<String, ResourceRoot>,
    board: Board,
}

/// The processes of a gateway and their tasks. Lock the state of a process before the rows,
/// never after.
#[derive(Clone, Default)]
pub(super) struct ResourceRegistry {
    rows: Arc<Mutex<Rows>>,
    watcher: Option<Arc<dyn ShellWatcher>>,
    /// A shell that ends sooner sends no task event.
    settle: Duration,
}

impl fmt::Debug for ResourceRegistry {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("ResourceRegistry")
            .field("roots", &self.rows().roots)
            .finish_non_exhaustive()
    }
}

impl ResourceRegistry {
    pub(super) fn watched(watcher: Arc<dyn ShellWatcher>, settle: Duration) -> Self {
        Self {
            rows: Arc::default(),
            watcher: Some(watcher),
            settle,
        }
    }

    fn rows(&self) -> std::sync::MutexGuard<'_, Rows> {
        self.rows
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
    }

    /// Change the tasks. `change` gives whether the host must look at them.
    fn change(&self, change: impl FnOnce(&mut Board) -> bool) {
        let has_news = change(&mut self.rows().board);
        if let Some(watcher) = self.watcher.as_ref().filter(|_| has_news) {
            watcher.tasks_changed();
        }
    }

    fn watch(&self, process: &str, root: ResourceRoot) -> ResourceWatch {
        let life = root.generation.clone();
        self.rows().roots.insert(process.into(), root);
        ResourceWatch {
            registry: self.clone(),
            process: process.into(),
            life,
        }
    }

    // The task number is reserved after launch. A fast exit must not let
    // publication recreate a root already removed by the supervisor.
    /// Show the task of a running process. It comes back when the process has ended.
    fn publish(&self, process: &str, task: Task) -> Option<Task> {
        let at = Instant::now().checked_add(self.settle);
        let is_first = {
            let mut rows = self.rows();
            let Rows { roots, board } = &mut *rows;
            let Some(root) = roots.get_mut(process) else {
                return Some(task);
            };
            root.id.clone_from(&task.id);
            board.add(process, task, at?)
        };
        self.change(|_| is_first);
        None
    }

    pub(super) fn tasks(&self, session: &str) -> Vec<Task> {
        self.rows().board.list(session)
    }

    pub(super) fn task_changes(&self) -> (Vec<TaskChange>, Option<Instant>) {
        self.rows().board.changes(Instant::now())
    }

    pub(super) fn unchanged(&self, roots: &[ResourceRoot]) -> bool {
        let entries = &self.rows().roots;
        entries.len() == roots.len()
            && entries
                .values()
                .zip(roots)
                .all(|(now, then)| now.id == then.id && now.generation.ptr_eq(&then.generation))
    }

    pub(super) fn roots(&self) -> Vec<ResourceRoot> {
        self.rows()
            .roots
            .values()
            .filter(|root| !root.id.is_empty())
            .cloned()
            .collect()
    }
}

struct ResourceWatch {
    registry: ResourceRegistry,
    process: String,
    life: std::sync::Weak<Mutex<Life>>,
}

impl Drop for ResourceWatch {
    fn drop(&mut self) {
        // The rows come after the state, so read the state first.
        let end = self.life.upgrade().and_then(|life| {
            let life = life.lock().ok()?;
            if let Life::Settled(state) = &*life {
                Some(state.clone())
            } else {
                None
            }
        });
        self.registry.rows().roots.remove(&self.process);
        if let Some(watcher) = &self.registry.watcher {
            watcher.process_ended();
        }
        if let Some(state) = end {
            self.registry
                .change(|board| board.end(&self.process, &state));
        }
    }
}

struct Active {
    state: Arc<Mutex<Life>>,
    stop_asked: Signal,
    /// Set when the state is settled.
    ended: Signal,
    pid: u32,
    tty: bool,
    usage: Arc<UsageCache>,
    stdin: Option<Input>,
    log: PathBuf,
    streams: [PathBuf; 2],
    thread: Option<JoinHandle<()>>,
}

struct PendingRemoval {
    state: ProcessState,
    files: Vec<PathBuf>,
}

fn remove_files(
    files: &mut Vec<PathBuf>,
    retry: bool,
    mut delete: impl FnMut(&std::path::Path) -> io::Result<()>,
) -> Removal {
    // Never retry a deleted path. It may belong to another generation now.
    let mut partial = retry;
    files.retain(|file| match delete(file) {
        Ok(()) => {
            partial = true;
            false
        }
        Err(error) if error.kind() == io::ErrorKind::NotFound => false,
        Err(error) => {
            partial |= error.kind() != io::ErrorKind::PermissionDenied;
            true
        }
    });
    if files.is_empty() {
        Removal::Gone
    } else if partial {
        Removal::Partial
    } else {
        Removal::Retained
    }
}

/// Allocate the output file for a host-owned Bash generation.
pub type ProcessLog = dyn Fn(&Caller, &str, u64) -> io::Result<(PathBuf, File)> + Send;

pub struct NativeProcesses<'a> {
    launcher: &'a dyn Launcher,
    logs: PathBuf,
    log_files: Option<&'a ProcessLog>,
    bridge: Option<PathBuf>,
    resources: Option<ResourceRegistry>,
    active: Mutex<BTreeMap<String, Active>>,
    pending: Mutex<BTreeMap<String, PendingRemoval>>,
}

impl fmt::Debug for NativeProcesses<'_> {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("NativeProcesses").finish_non_exhaustive()
    }
}

impl<'a> NativeProcesses<'a> {
    /// `logs` is a private directory managed by the host. The adapter leaves the
    /// log of each command there for the host's retention policy.
    pub fn new(launcher: &'a dyn Launcher, logs: PathBuf) -> Self {
        Self {
            launcher,
            logs,
            log_files: None,
            bridge: None,
            resources: None,
            active: Mutex::new(BTreeMap::new()),
            pending: Mutex::new(BTreeMap::new()),
        }
    }

    pub fn with_log_files(mut self, files: Option<&'a ProcessLog>) -> Self {
        self.log_files = files;
        self
    }

    pub(super) fn with_resources(mut self, resources: Option<ResourceRegistry>) -> Self {
        self.resources = resources;
        self
    }

    pub fn with_bridge(mut self, directory: Option<PathBuf>) -> Self {
        self.bridge = directory;
        self
    }
}

fn now() -> u64 {
    epoch_ms(SystemTime::now())
}

fn epoch_ms(time: SystemTime) -> u64 {
    u64::try_from(
        time.duration_since(UNIX_EPOCH)
            .unwrap_or_default()
            .as_millis(),
    )
    .unwrap_or(u64::MAX)
}
#[cfg(unix)]
fn exit(status: ExitStatus) -> i32 {
    status
        .code()
        .or_else(|| status.signal().map(|n| 128 + n))
        .unwrap_or(1)
}
#[cfg(windows)]
fn exit(status: ExitStatus) -> i32 {
    status.code().unwrap_or(1)
}
fn missing() -> Error {
    Error::tool("This bash handle has no process generation.")
}
fn stdin_closed() -> Error {
    Error::tool("Shell process stdin is closed.")
}
fn unavailable() -> Error {
    Error::tool("The process registry is not available.")
}
fn log_error(e: io::Error) -> Error {
    Error::tool(format!("Bash log is not available: {e}"))
}

/// Give the processes time to clean up, and go on as soon as the last one ended.
#[cfg(unix)]
fn await_group(leader: u32, grace: Duration) {
    let started = Instant::now();
    let left = || grace.saturating_sub(started.elapsed());
    // Mostly the leader ends last. A list of the processes takes 10 ms, so it comes second.
    let mut next = Some(leader);
    while let Some(member) = next
        && exit::wait(member, left()).unwrap_or_default()
    {
        next = process_usage::group_member(leader).ok().flatten();
    }
}

/// The first signal already ended the whole job.
#[cfg(windows)]
fn await_group(_leader: u32, _grace: Duration) {}

fn stop(child: &mut dyn OwnedShell, timed_out: bool) -> ProcessState {
    stop_within(child, timed_out, GRACE)
}

fn stop_within(child: &mut dyn OwnedShell, timed_out: bool, grace: Duration) -> ProcessState {
    if child.signal_tree(false).is_ok() {
        await_group(child.id(), grace);
    }
    // Do not reap the leader before the group signals. Its PID still owns the
    // group identity even if the leader exited while its children were live.
    let _ = child.signal_tree(true);
    let status = child.wait().ok();
    ProcessState::Stopped {
        exit: status.map(exit),
        finished_at: now(),
        timed_out,
    }
}

fn poll_shell(child: &mut dyn OwnedShell, life: &mut Life) -> io::Result<Option<ExitStatus>> {
    let status = child.try_wait()?;
    if status.is_none() && child.reaped() {
        *life = Life::Draining;
    }
    Ok(status)
}

/// Wait for the end of the process, and say how it ended. The caller settles the state.
fn supervise(
    mut child: Box<dyn OwnedShell>,
    state: &Mutex<Life>,
    stop_asked: &Signal,
    timeout_ms: Option<u64>,
    mut bridge: Option<(Bridge, Input)>,
) -> ProcessState {
    let started = Instant::now();
    let mut drain = DRAIN;
    let ended = exit::watch(child.id()).ok();
    loop {
        {
            let Ok(mut current) = state.lock() else {
                return stop(child.as_mut(), false);
            };
            let cancelled = matches!(*current, Life::StopRequested);
            let timed = !cancelled
                && timeout_ms.is_some_and(|ms| started.elapsed() >= Duration::from_millis(ms));
            if timed || cancelled {
                *current = Life::StopRequested;
                drop(current);
                return stop(child.as_mut(), timed);
            }
            match poll_shell(child.as_mut(), &mut current) {
                Ok(None) => {}
                Ok(Some(status)) => {
                    *current = Life::Draining;
                    return ProcessState::Exited {
                        exit: exit(status),
                        finished_at: now(),
                    };
                }
                Err(error) => {
                    *current = Life::StopRequested;
                    drop(current);
                    let _ = stop(child.as_mut(), false);
                    return ProcessState::Failed {
                        message: error.to_string(),
                        finished_at: now(),
                    };
                }
            }
        }
        if let Some((bridge, input)) = &mut bridge
            && let Ok(mut input) = input.lock()
            && let Some(input) = input.as_deref_mut()
        {
            bridge.tick(input);
        }
        let left = timeout_ms.map(|ms| Duration::from_millis(ms).saturating_sub(started.elapsed()));
        let mut pause = left.unwrap_or(Duration::MAX);
        if bridge.is_some() {
            pause = pause.min(BRIDGE_TICK);
        }
        let mut wakes = vec![stop_asked.wait()];
        match &ended {
            Some(ended) if !ended.is_set() => wakes.push(ended.wait()),
            // The output of the process can still be on its way.
            _ => {
                pause = pause.min(drain);
                drain = drain.saturating_mul(2).min(LONGEST_DRAIN);
            }
        }
        wait_at_most(first(wakes), pause);
    }
}

fn is_empty_file(path: &std::path::Path) -> bool {
    std::fs::symlink_metadata(path).is_ok_and(|meta| meta.len() == 0)
}

/// Drop the output files that an ended process left empty. A file that is gone reads as empty.
fn drop_empty_files(files: &[PathBuf]) {
    for file in files.iter().filter(|file| is_empty_file(file)) {
        std::fs::remove_file(file).ok();
    }
}

/// Write how a process ended next to its log: `{"state": ..., "exit": ..., "is_silent": ...}`.
/// The log of a silent process goes, so this file is all that stays of it.
fn record_exit(path: &std::path::Path, state: &ProcessState, is_silent: bool) {
    let (state, exit) = match state {
        ProcessState::Running => return,
        ProcessState::Exited { exit, .. } => (HistoryShellState::Exited, Some(*exit)),
        ProcessState::Stopped {
            exit,
            timed_out: true,
            ..
        } => (HistoryShellState::TimedOut, *exit),
        ProcessState::Stopped { exit, .. } => (HistoryShellState::Stopped, *exit),
        ProcessState::Failed { .. } => (HistoryShellState::Failed, None),
    };
    let end = ShellEnd {
        state: Some(state),
        exit: exit.map(Into::into),
        is_silent,
    };
    if let Ok(row) = vis_codec::json::to_vec(&end) {
        let _ = std::fs::write(path, row);
    }
}

/// A terminal bridge moves typed input at this pace.
const BRIDGE_TICK: Duration = Duration::from_millis(10);
/// The looks for the last output of an ended process, first and at most.
const DRAIN: Duration = Duration::from_millis(1);
const LONGEST_DRAIN: Duration = Duration::from_millis(250);

/// `tell` runs before the process can end, so its news comes before the end.
fn request_stop(entry: &Active, tell: impl FnOnce()) -> Result<bool, Error> {
    let mut life = entry.state.lock().map_err(|_| unavailable())?;
    if matches!(*life, Life::Running) {
        *life = Life::StopRequested;
        tell();
        entry.stop_asked.set();
        Ok(true)
    } else {
        Ok(false)
    }
}

/// Feed the initial bytes without waiting on the child to read. The feeder
/// takes the lock before the handle is published, so sends cannot overtake it.
fn feed(input: Option<Writer>, request: &ShellRequest) -> Option<Input> {
    let input = Arc::new(Mutex::new(Some(input?)));
    let keep = request.tty || request.stdin_open;
    if let Some(data) = request.stdin.clone().filter(|data| !data.is_empty()) {
        let shared = Arc::clone(&input);
        let (ready, locked) = mpsc::channel();
        let _ = thread::Builder::new()
            .name("vis-bash-stdin".into())
            .spawn(move || {
                let Ok(mut input) = shared.lock() else {
                    return;
                };
                let _ready = ready.send(());
                if let Some(writer) = input.as_deref_mut() {
                    drop(write_patiently(writer, &data));
                }
            });
        let _locked = locked.recv();
    }
    keep.then_some(input)
}

/// Write all bytes to a writer that may be non-blocking. Stop when the reader is gone.
fn write_patiently(input: &mut (dyn Write + Send), mut data: &[u8]) -> io::Result<()> {
    while !data.is_empty() {
        match input.write(data) {
            Ok(0) => return Err(io::Error::from(io::ErrorKind::WriteZero)),
            Ok(n) => data = data.get(n..).unwrap_or_default(),
            Err(error) if error.kind() == io::ErrorKind::WouldBlock => {
                thread::sleep(Duration::from_millis(5));
            }
            Err(error) if error.kind() == io::ErrorKind::Interrupted => {}
            Err(error) => return Err(error),
        }
    }
    input.flush()
}

impl Active {
    fn stop(&mut self) -> Option<JoinHandle<()>> {
        drop(request_stop(self, || ()));
        self.thread.take()
    }
}

/// End the process and drop its stream files. Only an active entry can read them, and the
/// log has both streams.
fn retire(mut entry: Active) {
    entry
        .stop()
        .into_iter()
        .for_each(|thread| drop(thread.join()));
    for stream in &entry.streams {
        std::fs::remove_file(stream).ok();
    }
}

/// Open the file of one output stream next to the log, as `<log>.<stream>`.
fn stream_file(log: &std::path::Path, stream: &str) -> io::Result<(PathBuf, File)> {
    let (Some(dir), Some(name)) = (log.parent(), log.file_name().and_then(|n| n.to_str())) else {
        return Err(io::Error::new(
            io::ErrorKind::InvalidInput,
            "The bash log has no file name.",
        ));
    };
    super::open_process_log(dir, &[], &format!("{name}.{stream}"))
}

/// A file that is gone reads as empty: the end of a process drops its empty files.
fn stream_log(path: &std::path::Path) -> Result<StreamLog, Error> {
    match open_log(path) {
        Ok(file) => StreamLog::file(file, path.to_owned()).map_err(log_error),
        Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(StreamLog::empty()),
        Err(error) => Err(log_error(error)),
    }
}

fn open_log(path: &std::path::Path) -> io::Result<File> {
    #[cfg(unix)]
    return File::open(path);
    #[cfg(windows)]
    return super::file_windows::read_regular(path);
}

impl NativeProcesses<'_> {
    fn read_snapshot(&self, process: &str) -> Result<ProcessSnapshot, Error> {
        let (path, streams, state, pid, tty, usage) = {
            let active = self.active.lock().map_err(|_| unavailable())?;
            let found = active.get(process).ok_or_else(missing)?;
            (
                found.log.clone(),
                found.streams.clone(),
                Arc::clone(&found.state),
                found.pid,
                found.tty,
                Arc::clone(&found.usage),
            )
        };
        let mut usage = usage.lock().map_err(|_| unavailable())?;
        let live = matches!(*state.lock().map_err(|_| unavailable())?, Life::Running);
        if live
            && usage
                .as_ref()
                .is_none_or(|(sampled, _)| sampled.elapsed() >= USAGE_TTL)
        {
            *usage = Some((Instant::now(), process_usage::sample(pid, tty)));
        }
        // The supervisor can reap during ps. Never expose a sample from a PID
        // that is no longer owned by this generation.
        let (state, sample) = match &*state.lock().map_err(|_| unavailable())? {
            Life::Settled(state) => (state.clone(), None),
            Life::Draining | Life::StopRequested if live => (ProcessState::Running, None),
            _ => (
                ProcessState::Running,
                usage.as_ref().and_then(|(_, sample)| sample.as_ref()),
            ),
        };
        let waiting_for_input = live && sample.is_some_and(Sample::waiting_for_input);
        let usage = sample.map(|sample| sample.usage);
        let last_output_at = std::fs::metadata(&path)
            .and_then(|meta| meta.modified())
            .ok()
            .map(epoch_ms);
        let log = stream_log(&path)?;
        // A terminal merges both streams into the log.
        let (stdout, stderr) = if tty {
            (log.clone(), StreamLog::empty())
        } else {
            let [out, err] = &streams;
            (stream_log(out)?, stream_log(err)?)
        };
        Ok(ProcessSnapshot {
            state,
            last_output_at: last_output_at.filter(|_| !log.is_empty()),
            log,
            stdout,
            stderr,
            cpu_ms: usage.map(|s| s.cpu_ms),
            cpu_percent: usage.map(|s| s.cpu_percent),
            rss_bytes: usage.map(|s| s.rss_bytes),
            waiting_for_input,
        })
    }

    /// A stop request is not an exit. Do not read logs or sample process usage.
    fn forget_task(&self, process: &str) {
        if let Some(resources) = &self.resources {
            resources.change(|board| {
                board.forget(process);
                false
            });
        }
    }

    pub(super) fn is_idle(&self) -> bool {
        self.active.lock().is_ok_and(|active| {
            active.values().all(|entry| {
                entry
                    .state
                    .lock()
                    .is_ok_and(|state| matches!(*state, Life::Settled(_)))
            })
        })
    }

    /// Keep the final process state and log available until the actor has reported them.
    pub(super) fn settle(&self) {
        let threads = self
            .active
            .lock()
            .map(|mut active| {
                active
                    .values_mut()
                    .filter_map(Active::stop)
                    .collect::<Vec<_>>()
            })
            .unwrap_or_default();
        threads.into_iter().for_each(|thread| drop(thread.join()));
    }
}

impl Processes for NativeProcesses<'_> {
    fn start(&self, caller: &Caller, request: &ShellRequest) -> Result<Started, Error> {
        let mut active = self.active.lock().map_err(|_| unavailable())?;
        let n = IDS.fetch_add(1, Ordering::Relaxed);
        let id = format!("{}-{n}", std::process::id());
        let (path, output) = if let Some(files) = self.log_files {
            files(caller, &request.id, now()).map_err(log_error)?
        } else {
            #[cfg(unix)]
            {
                let path = self.logs.join(format!("bash-{id}.log"));
                let output = OpenOptions::new()
                    .create_new(true)
                    .write(true)
                    .mode(0o600)
                    .open(&path)
                    .map_err(log_error)?;
                (path, output)
            }
            #[cfg(windows)]
            {
                super::open_process_log(&self.logs, &[], &format!("bash-{id}.log"))
                    .map_err(log_error)?
            }
        };
        let opened = stream_file(&path, "stdout").and_then(|stdout| {
            let stderr = stream_file(&path, "stderr");
            if stderr.is_err() {
                std::fs::remove_file(&stdout.0).ok();
            }
            Ok((stdout, stderr?))
        });
        let ((stdout_path, stdout), (stderr_path, stderr)) = match opened {
            Ok(files) => files,
            Err(error) => {
                std::fs::remove_file(&path).ok();
                return Err(log_error(error));
            }
        };
        let streams = [stdout_path, stderr_path];
        let remove = |streams: &[PathBuf; 2]| {
            for file in [&path, &streams[0], &streams[1]] {
                std::fs::remove_file(file).ok();
            }
        };
        let output = Output {
            log: output,
            stdout,
            stderr,
        };
        // Both stream copies write the log; appends keep their writes whole.
        #[cfg(unix)]
        if let Err(error) = rustix::fs::fcntl_getfl(&output.log).and_then(|flags| {
            rustix::fs::fcntl_setfl(&output.log, flags | rustix::fs::OFlags::APPEND)
        }) {
            remove(&streams);
            return Err(log_error(error.into()));
        }
        // Read before the launch. A short command can end before the launcher returns.
        let started_at = now();
        let ShellChild { child, stdin } = match self.launcher.launch(caller, request, output) {
            Ok(child) => child,
            Err(error) => {
                remove(&streams);
                return Err(error);
            }
        };
        let stdin = feed(stdin, request);
        let bridge = self
            .bridge
            .as_deref()
            .filter(|_| request.tty)
            .zip(stdin.as_ref())
            .and_then(|(dir, input)| {
                Bridge::start(dir, &id, &request.id, &path)
                    .map(|bridge| (bridge, Arc::clone(input)))
            });
        let has_bridge = bridge.is_some();
        let pid = child.id();
        let state = Arc::new(Mutex::new(Life::Running));
        let watch = self.resources.as_ref().map(|registry| {
            registry.watch(
                &id,
                ResourceRoot {
                    pid,
                    session_id: caller.session.clone(),
                    id: String::new(),
                    label: work::task_label(request, 120),
                    is_tty: request.tty,
                    generation: Arc::downgrade(&state),
                },
            )
        });
        let worker = Arc::clone(&state);
        let (stop_asked, ended) = (Signal::default(), Signal::default());
        let (asked, done) = (stop_asked.clone(), ended.clone());
        // A kept log gets its outcome beside it, for read_session.
        let exit_file = self.log_files.map(|_| path.with_extension("exit"));
        let files = [path.clone(), streams[0].clone(), streams[1].clone()];
        let timeout = request.timeout_ms;
        // Keep ownership if a process cannot create its supervisor thread.
        let slot = Arc::new(Mutex::new(Some(child)));
        let thread_slot = Arc::clone(&slot);
        let thread = thread::Builder::new()
            .name("vis-bash-watch".into())
            .spawn(move || {
                let _watch = watch;
                let child = thread_slot.lock().ok().and_then(|mut slot| slot.take());
                if let Some(child) = child {
                    let state = supervise(child, &worker, &asked, timeout, bridge);
                    if let Some(path) = &exit_file {
                        record_exit(path, &state, is_empty_file(&files[0]));
                    }
                    drop_empty_files(&files);
                    // Its files are ready before anybody sees the end.
                    if let Ok(mut current) = worker.lock() {
                        *current = Life::Settled(state);
                    }
                }
                done.set();
            });
        let thread = match thread {
            Ok(thread) => thread,
            Err(error) => {
                if let Ok(mut slot) = slot.lock()
                    && let Some(mut child) = slot.take()
                {
                    let _ = stop(child.as_mut(), false);
                }
                remove(&streams);
                return Err(Error::tool(format!(
                    "Could not start the bash supervisor: {error}"
                )));
            }
        };
        active.insert(
            id.clone(),
            Active {
                state,
                stop_asked,
                ended,
                pid,
                tty: request.tty,
                usage: Arc::new(Mutex::new(None)),
                stdin,
                log: path,
                streams,
                thread: Some(thread),
            },
        );
        Ok(Started {
            process: id,
            pid,
            started_at,
            has_bridge,
        })
    }

    fn snapshot(&self, process: &str) -> Result<ProcessSnapshot, Error> {
        self.read_snapshot(process)
    }

    fn publish_task(&self, process: &str, task: Task) {
        if let Some(resources) = &self.resources
            && let Some(mut task) = resources.publish(process, task)
            && let Ok(state) = self.process_state(process)
        {
            work::settle(&mut task, &state);
            resources.change(|board| board.add(process, task, Instant::now()));
        }
    }

    fn read_end(&self, process: &str) {
        if let Some(resources) = &self.resources {
            resources.change(|board| {
                board.read(process);
                false
            });
        }
    }

    fn process_state(&self, process: &str) -> Result<ProcessState, Error> {
        let active = self.active.lock().map_err(|_| unavailable())?;
        let Some(found) = active.get(process) else {
            drop(active);
            return self
                .pending
                .lock()
                .map_err(|_| unavailable())?
                .get(process)
                .map(|pending| pending.state.clone())
                .ok_or_else(missing);
        };
        Ok(match &*found.state.lock().map_err(|_| unavailable())? {
            Life::Settled(state) => state.clone(),
            Life::Running | Life::Draining | Life::StopRequested => ProcessState::Running,
        })
    }

    fn context_snapshot(&self, process: &str) -> Result<ContextSnapshot, Error> {
        let state = self.process_state(process)?;
        let meta = if matches!(state, ProcessState::Running) {
            let log = {
                let active = self.active.lock().map_err(|_| unavailable())?;
                active.get(process).ok_or_else(missing)?.log.clone()
            };
            std::fs::symlink_metadata(log)
                .ok()
                .filter(std::fs::Metadata::is_file)
        } else {
            None
        };
        let bytes = meta.as_ref().map_or(0, std::fs::Metadata::len);
        let last_output_at = meta
            .filter(|_| bytes != 0)
            .and_then(|meta| meta.modified().ok())
            .map(epoch_ms);
        Ok(ContextSnapshot {
            state,
            bytes,
            last_output_at,
        })
    }

    fn cancel(&self, process: &str, by: Canceller) -> Result<bool, Error> {
        let active = self.active.lock().map_err(|_| unavailable())?;
        request_stop(active.get(process).ok_or_else(missing)?, || {
            if let Some((resources, reason)) = self.resources.as_ref().zip(by.reason()) {
                resources.change(|board| board.stopping(process, reason));
            }
        })
    }

    fn send(&self, process: &str, data: &[u8], last: bool) -> Result<(), Error> {
        let (input, tty) = {
            let active = self.active.lock().map_err(|_| unavailable())?;
            let entry = active.get(process).ok_or_else(missing)?;
            (entry.stdin.clone().ok_or_else(stdin_closed)?, entry.tty)
        };
        let mut input = input.lock().map_err(|_| unavailable())?;
        let writer = input.as_deref_mut().ok_or_else(stdin_closed)?;
        let result = if tty {
            writer.write_all(data).and_then(|_| writer.flush())
        } else {
            write_patiently(writer, data)
        };
        if last && !tty {
            drop(input.take());
        }
        result.map_err(|e| Error::tool(format!("Could not write bash input: {e}")))
    }

    fn await_end(&self, processes: &[&str], cancel: &[Signal], millis: u64) {
        let mut wakes: Vec<_> = cancel.iter().map(Signal::wait).collect();
        if let Ok(active) = self.active.lock() {
            let found = processes.iter().filter_map(|process| active.get(*process));
            wakes.extend(found.map(|entry| entry.ended.wait()));
        }
        wait_at_most(first(wakes), Duration::from_millis(millis));
    }

    fn retire(&self, process: &str) {
        if let Ok(mut pending) = self.pending.lock() {
            pending.remove(process);
        }
        let entry = self
            .active
            .lock()
            .ok()
            .and_then(|mut active| active.remove(process));
        if let Some(entry) = entry {
            retire(entry);
        }
        self.forget_task(process);
    }

    fn remove(&self, process: &str) -> Result<Removal, Error> {
        let mut pending = self.pending.lock().map_err(|_| unavailable())?;
        let previous = pending.remove(process);
        let retry = previous.is_some();
        let mut removal = if let Some(removal) = previous {
            removal
        } else {
            let mut active = self.active.lock().map_err(|_| unavailable())?;
            let state = match active.get(process) {
                // A process this port does not hold keeps its files. Never
                // signal a stranger through a stale record.
                None => return Ok(Removal::Retained),
                Some(found) => match &*found.state.lock().map_err(|_| unavailable())? {
                    Life::Running | Life::Draining | Life::StopRequested => {
                        return Ok(Removal::Live);
                    }
                    Life::Settled(state) => state.clone(),
                },
            };
            let entry = active.remove(process).ok_or_else(missing)?;
            drop(active);
            let files = vec![
                entry.log.clone(),
                entry.log.with_extension("exit"),
                entry.streams[0].clone(),
                entry.streams[1].clone(),
            ];
            retire(entry);
            self.forget_task(process);
            PendingRemoval { state, files }
        };
        let result = remove_files(&mut removal.files, retry, |path| std::fs::remove_file(path));
        if result == Removal::Partial {
            pending.insert(process.to_owned(), removal);
        }
        Ok(result)
    }
}

impl Drop for NativeProcesses<'_> {
    fn drop(&mut self) {
        let active = self.active.get_mut();
        let active = std::mem::take(active.unwrap_or_else(std::sync::PoisonError::into_inner));
        // No agent is left to read an end, so each row leaves together with the event of its end.
        for process in active.keys() {
            self.read_end(process);
        }
        for entry in active.values() {
            let _ = request_stop(entry, || ());
        }
        for (process, entry) in active {
            retire(entry);
            self.forget_task(&process);
        }
    }
}

#[cfg(test)]
mod wait_tests {
    use super::*;

    // read_session shows how a block's shell ended from this file.
    #[test]
    fn a_settled_process_records_its_exit_beside_its_log() {
        let path = std::env::temp_dir().join(format!("vis-exit-{}.exit", std::process::id()));
        let read = || -> serde_json::Value {
            serde_json::from_str(&std::fs::read_to_string(&path).unwrap()).unwrap()
        };
        let cases = [
            (
                ProcessState::Exited {
                    exit: 101,
                    finished_at: 1,
                },
                "exited",
                Some(101),
            ),
            (
                ProcessState::Stopped {
                    exit: None,
                    finished_at: 1,
                    timed_out: true,
                },
                "timed_out",
                None,
            ),
            (
                ProcessState::Failed {
                    message: "x".into(),
                    finished_at: 1,
                },
                "failed",
                None,
            ),
        ];
        for (state, name, exit) in cases {
            record_exit(&path, &state, exit.is_none());
            assert_eq!(
                read(),
                serde_json::json!({"state": name, "exit": exit, "is_silent": exit.is_none()})
            );
        }
        std::fs::remove_file(&path).unwrap();
        record_exit(&path, &ProcessState::Running, false);
        assert!(!path.exists());
    }

    fn resource(state: &Arc<Mutex<Life>>) -> ResourceRoot {
        ResourceRoot {
            pid: 42,
            session_id: "session".into(),
            id: String::new(),
            label: "Node.js REPL".into(),
            is_tty: true,
            generation: Arc::downgrade(state),
        }
    }

    /// A running task as a client sees it.
    pub(super) fn task(session: &str, id: &str) -> Task {
        let mut task: Task = serde_json::from_value(vis_testkit::load_fixture("task")).unwrap();
        task.session_id = session.into();
        task.id = id.into();
        task.state = vis_contract::task::TaskState::Running;
        task.ended_at = None;
        task
    }

    impl ResourceRegistry {
        pub(in crate::native) fn test_watch(&self, session: &str, id: &str) -> impl Sized + use<> {
            let state = Arc::new(Mutex::new(Life::Running));
            let mut root = resource(&state);
            root.session_id = session.into();
            let watch = self.watch(id, root);
            self.publish(id, task(session, id));
            (watch, state)
        }
    }

    #[test]
    fn resource_reaped_leader_is_not_live_while_output_drains() {
        struct Draining(bool);
        impl OwnedShell for Draining {
            fn id(&self) -> u32 {
                42
            }
            fn signal_tree(&mut self, _: bool) -> io::Result<()> {
                unreachable!()
            }
            fn wait(&mut self) -> io::Result<ExitStatus> {
                unreachable!()
            }
            fn try_wait(&mut self) -> io::Result<Option<ExitStatus>> {
                self.0 = true;
                Ok(None)
            }
            fn reaped(&self) -> bool {
                self.0
            }
        }
        let state = Arc::new(Mutex::new(Life::Running));
        let root = resource(&state);
        let mut child = Draining(false);
        assert!(
            poll_shell(&mut child, &mut state.lock().unwrap())
                .unwrap()
                .is_none()
        );
        assert!(!root.live());
    }

    #[cfg(unix)]
    #[test]
    fn a_stop_waits_for_the_cleanup_and_no_longer() {
        use std::os::unix::process::CommandExt as _;
        let shell = |script: &str| {
            let mut command = std::process::Command::new("/bin/sh");
            command
                .args(["-c", script])
                .stdout(std::process::Stdio::piped());
            let mut child = command.process_group(0).spawn().unwrap();
            // The script writes one byte when it is ready for the signal.
            let mut output = child.stdout.take().unwrap();
            output.read_exact(&mut [0]).unwrap();
            (ShellChild::from_group(child).unwrap().child, output)
        };
        let stopped = |script: &str, grace: Duration| {
            let (mut child, mut output) = shell(script);
            let started = Instant::now();
            let state = stop_within(child.as_mut(), false, grace);
            let is_early = started.elapsed() < grace;
            let mut rest = String::new();
            output.read_to_string(&mut rest).unwrap();
            let ProcessState::Stopped { exit, .. } = state else {
                panic!("{state:?}");
            };
            (exit, rest, is_early)
        };
        let long = Duration::from_secs(60);
        let ends = "printf r; exec sleep 90";
        assert_eq!(stopped(ends, long), (Some(143), String::new(), true));
        // The leader ends at once. Its child still cleans up.
        let cleans = "trap 'exit 7' TERM; \
                      (trap 'sleep 0.1; printf bye; exit' TERM; printf r; while :; do sleep 0.01; done) & \
                      wait";
        assert_eq!(stopped(cleans, long), (Some(7), "bye".into(), true));
        let ignores = "trap '' TERM; printf r; while :; do sleep 0.01; done";
        let short = Duration::from_millis(50);
        assert_eq!(stopped(ignores, short), (Some(137), String::new(), false));
    }

    /// Start a command in `logs`. The launcher of the test decides what runs.
    #[cfg(unix)]
    fn start(processes: &NativeProcesses<'_>, logs: &std::path::Path) -> Started {
        let caller = Caller {
            session: "s".into(),
            namespace: vis_contract::worker::Namespace("ns".into()),
            call: None,
        };
        let request = ShellRequest {
            mode: crate::ShellMode::Script,
            door: crate::ShellDoor::Sandbox,
            id: "1".into(),
            command: "exit 0".into(),
            cwd: crate::PathGrant {
                path: logs.to_string_lossy().into_owned(),
                display: String::new(),
            },
            environment: crate::ShellEnvironment::Inherit,
            env: std::collections::BTreeMap::new(),
            allow_read_write: Vec::new(),
            tty: false,
            session: crate::ShellSession::Default,
            stdin: None,
            stdin_open: false,
            args: Vec::new(),
            timeout_ms: None,
            launch_ops: Vec::new(),
            pass_fds: Vec::new(),
        };
        processes.start(&caller, &request).unwrap()
    }

    // A short command under load could end before its start time was read, and then it took 0 ms.
    #[cfg(unix)]
    #[test]
    fn a_process_starts_before_its_launcher_runs_it() {
        struct Slow(Mutex<u64>);
        impl Launcher for Slow {
            fn launch(&self, _: &Caller, _: &ShellRequest, _: Output) -> Result<ShellChild, Error> {
                use std::os::unix::process::CommandExt as _;
                *self.0.lock().unwrap() = now();
                let child = std::process::Command::new("/bin/sh")
                    .args(["-c", "exit 0"])
                    .process_group(0)
                    .spawn()
                    .unwrap();
                let child = ShellChild::from_group(child)?;
                thread::sleep(Duration::from_millis(100));
                Ok(child)
            }
        }
        let logs = std::env::temp_dir().join(format!("vis-start-{}", std::process::id()));
        std::fs::create_dir_all(&logs).unwrap();
        let launcher = Slow(Mutex::new(0));
        let processes = NativeProcesses::new(&launcher, logs.clone());
        let started = start(&processes, &logs);
        let launched = *launcher.0.lock().unwrap();
        drop(processes);
        std::fs::remove_dir_all(logs).unwrap();
        assert!(
            started.started_at <= launched,
            "started {} ms after the launch",
            started.started_at - launched
        );
    }

    // A client that read the tasks right after the event still got the shells of a closed agent.
    #[cfg(unix)]
    #[test]
    fn a_closed_agent_leaves_no_row_when_a_client_hears_the_end() {
        struct Sleeper;
        impl Launcher for Sleeper {
            fn launch(&self, _: &Caller, _: &ShellRequest, _: Output) -> Result<ShellChild, Error> {
                use std::os::unix::process::CommandExt as _;
                let child = std::process::Command::new("/bin/sleep")
                    .arg("90")
                    .process_group(0)
                    .spawn()
                    .unwrap();
                ShellChild::from_group(child)
            }
        }
        /// Reads the tasks at each news, like a client.
        #[derive(Default)]
        struct Host(std::sync::OnceLock<ResourceRegistry>, Mutex<Vec<usize>>);
        impl ShellWatcher for Host {
            fn process_ended(&self) {}
            fn tasks_changed(&self) {
                let count = self.0.get().unwrap().tasks("s").len();
                self.1.lock().unwrap().push(count);
            }
        }
        let logs = std::env::temp_dir().join(format!("vis-close-{}", std::process::id()));
        std::fs::create_dir_all(&logs).unwrap();
        let host = Arc::new(Host::default());
        let registry = ResourceRegistry::watched(host.clone(), Duration::ZERO);
        host.0.set(registry.clone()).unwrap();
        let processes =
            NativeProcesses::new(&Sleeper, logs.clone()).with_resources(Some(registry.clone()));
        let started = start(&processes, &logs);
        assert!(
            registry
                .publish(&started.process, task("s", "p1"))
                .is_none()
        );
        drop(processes);
        std::fs::remove_dir_all(logs).unwrap();
        // One row at the start, and none when the end comes.
        assert_eq!(*host.1.lock().unwrap(), [1, 0]);
    }

    #[test]
    fn a_registry_tells_each_end_after_the_process_is_gone() {
        #[derive(Default)]
        struct Host {
            registry: std::sync::OnceLock<ResourceRegistry>,
            /// How many processes the registry has at each call.
            ends: Mutex<Vec<usize>>,
            news: Mutex<Vec<usize>>,
        }
        impl Host {
            fn tell(&self, seen: &Mutex<Vec<usize>>) {
                let count = self.registry.get().unwrap().rows().roots.len();
                seen.lock().unwrap().push(count);
            }
        }
        impl ShellWatcher for Host {
            fn process_ended(&self) {
                self.tell(&self.ends);
            }
            fn tasks_changed(&self) {
                self.tell(&self.news);
            }
        }
        let host = Arc::new(Host::default());
        let registry = ResourceRegistry::watched(host.clone(), Duration::ZERO);
        host.registry.set(registry.clone()).unwrap();
        let life = Arc::new(Mutex::new(Life::Running));
        let watch = registry.watch("first", resource(&life));
        assert!(registry.publish("first", task("session", "p1")).is_none());
        assert_eq!(*host.news.lock().unwrap(), [1]);
        assert_eq!(registry.task_changes().0.len(), 1);
        assert!(host.ends.lock().unwrap().is_empty());
        *life.lock().unwrap() = Life::Settled(ProcessState::Exited {
            exit: 0,
            finished_at: 1,
        });
        drop(watch);
        assert_eq!(*host.ends.lock().unwrap(), [0]);
        assert_eq!(*host.news.lock().unwrap(), [1, 0]);
        assert_eq!(registry.task_changes().0.len(), 1);
        // Publication after the end gives the task back, to be shown as ended.
        let late = registry.publish("first", task("session", "p1"));
        assert_eq!(late.unwrap().id, "p1");
    }

    #[test]
    fn resource_registry_rechecks_the_generation_not_the_pid() {
        let registry = ResourceRegistry::default();
        let first = Arc::new(Mutex::new(Life::Running));
        let watch = registry.watch("first", resource(&first));
        assert!(registry.roots().is_empty());
        registry.publish("first", task("session", "p1"));
        let old = registry.roots().pop().unwrap();
        assert!(old.live());
        let mut reaping = first.lock().unwrap();
        assert!(!old.live());
        // Keep the candidate so the sampler can mark a partial report.
        assert_eq!(registry.roots().len(), 1);
        *reaping = Life::StopRequested;
        drop(reaping);
        assert!(!old.live());
        let second = Arc::new(Mutex::new(Life::Running));
        let _watch = registry.watch("second", resource(&second));
        registry.publish("second", task("session", "p2"));
        drop(watch);
        let rows = registry.roots();
        assert_eq!(rows.len(), 1);
        assert_eq!(rows[0].pid, old.pid);
        assert_eq!(rows[0].id, "p2");
        assert!(!old.live());
        assert!(rows[0].live());
    }

    #[test]
    fn resource_registry_never_resurrects_a_fast_exit() {
        let registry = ResourceRegistry::default();
        let state = Arc::new(Mutex::new(Life::Running));
        thread::scope(|scope| {
            for i in 0..32 {
                let process = i.to_string();
                let watch = registry.watch(&process, resource(&state));
                scope.spawn(move || drop(watch));
                registry.publish(&process, task("session", "p1"));
            }
        });
        assert!(registry.rows().roots.is_empty());
    }

    #[test]
    fn denied_stream_remains_retryable_after_log_deletion() {
        let mut files = vec![PathBuf::from("log"), PathBuf::from("stdout")];
        let denied = || io::Error::from(io::ErrorKind::PermissionDenied);
        let result = remove_files(&mut files, false, |path| {
            if path.ends_with("log") {
                Ok(())
            } else {
                Err(denied())
            }
        });
        assert_eq!(result, Removal::Partial);
        assert_eq!(files, [PathBuf::from("stdout")]);
        assert_eq!(
            remove_files(&mut files, true, |_| Err(denied())),
            Removal::Partial
        );
        assert_eq!(remove_files(&mut files, true, |_| Ok(())), Removal::Gone);
        let mut untouched = vec![PathBuf::from("log")];
        assert_eq!(
            remove_files(&mut untouched, false, |_| Err(denied())),
            Removal::Retained
        );
    }
}
