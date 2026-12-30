use crate::{
    Access, Caller, Error, PathGrant, ShellEnvironment, ShellMode, ShellSession, shell_log,
};
use serde_json::Value;
use std::collections::{BTreeMap, BTreeSet};
use vis_codec::{lock::Lock, signal::Signal};
use vis_contract::{
    base64::base64_encode,
    nullable::Nullable,
    refs::Ref,
    runtime::FileErrorKind,
    services::{
        self,
        shell::{
            EnvValue, Input, Launch, STREAM_CHUNK, ShellAnswer, ShellTask, Snapshot, bad_offset,
        },
    },
    shell::{
        ByteRange, ByteStream, LaunchOp, ListedShell, ListedStatus, LostShell, LostShellStage,
        LostShellStatus, SettledShells, ShellListOptions, ShellOperation, ShellRange, ShellResult,
        ShellStage, ShellState, ShellStatus, ShellStream, ShellText, StreamBytes, TaskHandle,
    },
    task::{self as contract, TaskCancelReason},
};

pub(crate) mod context;
pub mod powershell;
pub(crate) mod sdk;
mod stream_log;
pub(crate) mod work;

pub use stream_log::StreamLog;

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ShellDoor {
    Sandbox,
    TrustedExtension,
    JailedExtension,
}

#[derive(Clone, Debug)]
pub struct ShellRequest {
    /// A callback door granted by policy, not a value from the argument map.
    pub door: ShellDoor,
    pub id: String,
    pub command: String,
    pub mode: ShellMode,
    pub cwd: PathGrant,
    pub environment: ShellEnvironment,
    /// Whether to request a new POSIX session before exec.
    pub session: ShellSession,
    pub env: BTreeMap<String, EnvValue>,
    /// Extra writable paths that a jailed extension asks for.
    pub allow_read_write: Vec<String>,
    /// Run the command on a real terminal (a PTY or ConPTY, 40 rows by 120 columns).
    pub tty: bool,
    /// Initial bytes for stdin.
    pub stdin: Option<Vec<u8>>,
    /// Keep a non-terminal stdin pipe open after the initial bytes.
    pub stdin_open: bool,
    /// Words after the command, as `"$@"` in Bash. They are not quoted again.
    pub args: Vec<String>,
    pub timeout_ms: Option<u64>,
    /// POSIX steps the jail runs in the child before exec, in order.
    pub launch_ops: Vec<LaunchOp>,
    /// Child descriptor numbers for descriptors the runtime sends with SCM_RIGHTS.
    pub pass_fds: Vec<i32>,
}

#[derive(Clone, Debug)]
pub struct Started {
    pub process: String,
    pub pid: u32,
    pub started_at: u64,
    pub has_bridge: bool,
}

#[derive(Clone, Debug)]
pub enum ProcessState {
    Running,
    Exited {
        exit: i32,
        finished_at: u64,
    },
    Stopped {
        exit: Option<i32>,
        finished_at: u64,
        timed_out: bool,
    },
    Failed {
        message: String,
        finished_at: u64,
    },
}

#[derive(Clone, Debug)]
pub struct ProcessSnapshot {
    pub state: ProcessState,
    /// Both streams in the order they arrived.
    pub log: StreamLog,
    /// Only standard output; for a terminal, the whole log.
    pub stdout: StreamLog,
    /// Only standard error; empty for a terminal.
    pub stderr: StreamLog,
    pub cpu_ms: Option<u64>,
    pub cpu_percent: Option<f64>,
    pub rss_bytes: Option<u64>,
    pub waiting_for_input: bool,
    pub last_output_at: Option<u64>,
}

impl ProcessSnapshot {
    const fn stream(&self, stream: ByteStream) -> &StreamLog {
        match stream {
            ByteStream::Out => &self.log,
            ByteStream::Stdout => &self.stdout,
            ByteStream::Stderr => &self.stderr,
        }
    }
}

/// Light process state for the iteration boundary.
#[derive(Debug)]
pub struct ContextSnapshot {
    pub state: ProcessState,
    pub bytes: u64,
    pub last_output_at: Option<u64>,
}

/// What the host did with the record and the log of one shell task.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Removal {
    /// The record and every owned file are gone.
    Gone,
    /// The task runs, or it is still stopping. Nothing changed.
    Live,
    /// The host keeps the files: it no longer holds the process, or its
    /// retention rules refuse the delete.
    Retained,
    /// Some owned files remain. Retry the same id.
    Partial,
}

/// Only a native launcher with the right jail and environment may admit a
/// process. The process port owns the timeout and tree lifetime even if there
/// are no pending callbacks. A wait here is an observation, never a kill.
pub trait Processes {
    fn start(&self, caller: &Caller, request: &ShellRequest) -> Result<Started, Error>;
    fn snapshot(&self, process: &str) -> Result<ProcessSnapshot, Error>;
    /// Show the task of a process that just started.
    fn publish_task(&self, _process: &str, _task: contract::Task) {}
    /// The agent has read the end of the process.
    fn read_end(&self, _process: &str) {}
    fn process_state(&self, process: &str) -> Result<ProcessState, Error> {
        Ok(self.context_snapshot(process)?.state)
    }
    fn context_snapshot(&self, process: &str) -> Result<ContextSnapshot, Error> {
        let snap = self.snapshot(process)?;
        Ok(ContextSnapshot {
            state: snap.state,
            bytes: u64::try_from(snap.log.len()).unwrap_or(u64::MAX),
            last_output_at: snap.last_output_at,
        })
    }
    /// Ask the process to stop. True for the request that begins the stop.
    fn cancel(&self, process: &str, by: Canceller) -> Result<bool, Error>;
    fn send(&self, process: &str, data: &[u8], last: bool) -> Result<(), Error>;
    /// Wait until one of the processes ends, a signal is set, or `millis` are over.
    fn await_end(&self, processes: &[&str], cancel: &[Signal], millis: u64);
    fn retire(&self, process: &str);
    /// Drop the host's record and the files it owns for a finished process.
    /// The port owns the log location, so only the port deletes a file.
    fn remove(&self, _process: &str) -> Result<Removal, Error> {
        Ok(Removal::Retained)
    }
}

/// Who asked for the stop of a process.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Canceller {
    Model,
    Person,
    Turn,
    Owner,
}

impl Canceller {
    /// The reason that a client shows. The model needs none for its own stop.
    pub(crate) const fn reason(self) -> Option<TaskCancelReason> {
        match self {
            Self::Model => None,
            Self::Person => Some(TaskCancelReason::Person),
            Self::Turn => Some(TaskCancelReason::Turn),
            Self::Owner => Some(TaskCancelReason::OwnerEnded),
        }
    }
}

#[derive(Clone, Debug)]
struct Task {
    alias: String,
    id: String,
    key: (String, u64),
    token: String,
    owner: String,
    namespace: vis_contract::worker::Namespace,
    request: ShellRequest,
    started: Started,
    observed: bool,
    read_stdout: u64,
    read_stderr: u64,
    /// Who asked to cancel the process, once someone did.
    cancel: Option<Canceller>,
    resource_stopped: bool,
}

#[derive(Default)]
pub(crate) struct Tasks(
    Lock<BTreeMap<(String, u64), Task>>,
    Lock<BTreeMap<String, u64>>,
    Lock<BTreeSet<(String, u64)>>,
);

impl Tasks {
    pub fn close(&self, adapter: &dyn Processes) {
        self.2.lock().clear();
        for (_, task) in std::mem::take(&mut *self.0.lock()) {
            adapter.retire(&task.started.process);
        }
    }

    fn get(&self, caller: &Caller, id: &str) -> Option<Task> {
        let Some(Ref::Process(number)) = Ref::parse(id) else {
            return None;
        };
        self.0
            .lock()
            .get(&(caller.session.clone(), number))
            .filter(|task| task.id == id && task.namespace == caller.namespace)
            .cloned()
    }

    /// Drop one record for good, so its ID and token stay dead.
    fn forget(&self, task: &Task) {
        let mut rows = self.0.lock();
        if rows
            .get(&task.key)
            .is_some_and(|entry| entry.token == task.token)
        {
            rows.remove(&task.key);
            self.2.lock().remove(&task.key);
        }
    }

    fn next_number(&self, session: &str) -> Option<u64> {
        let mut sequence = self.1.lock();
        let number = sequence.entry(session.into()).or_default();
        *number = number.checked_add(1)?;
        Some(*number)
    }

    fn alias(
        &self,
        caller: &Caller,
        alias: &str,
        door: ShellDoor,
        adapter: &dyn Processes,
    ) -> Result<Option<Task>, Error> {
        let tasks: Vec<_> = self
            .0
            .lock()
            .values()
            .filter(|task| {
                task.owner == caller.session
                    && task.namespace == caller.namespace
                    && task.alias == alias
            })
            .cloned()
            .collect();
        for task in tasks {
            if matches!(
                adapter.process_state(&task.started.process)?,
                ProcessState::Running
            ) {
                if task.request.door != door {
                    return Err(Error::tool(format!(
                        "Shell process '{alias}' was started by a different trust origin."
                    )));
                }
                if task.cancel.is_some() {
                    return Err(Error::tool(format!(
                        "Shell process '{alias}' is stopping. Wait for it to finish or use a different id."
                    )));
                }
                return Ok(Some(task));
            }
        }
        Ok(None)
    }

    /// The task of a handle that this caller got.
    fn admit(&self, caller: &Caller, handle: &TaskHandle) -> Option<Task> {
        self.get(caller, &handle.id)
            .filter(|task| task.token == handle.token)
    }

    /// Mark the end of the process as reported. Only the first call gives true.
    fn first_end(&self, task: &Task, adapter: &dyn Processes) -> bool {
        let is_first = self
            .0
            .lock()
            .get_mut(&task.key)
            .is_some_and(|entry| !std::mem::replace(&mut entry.observed, true));
        if is_first {
            adapter.read_end(&task.started.process);
        }
        is_first
    }

    /// A reader has seen `stream` up to the byte `next`.
    fn mark_read(&self, task: &Task, stream: ShellStream, next: u64) {
        if let Some(entry) = self.0.lock().get_mut(&task.key) {
            let read = match stream {
                ShellStream::Stdout => &mut entry.read_stdout,
                ShellStream::Stderr => &mut entry.read_stderr,
            };
            *read = next.max(*read);
        }
    }
}

fn command_label(command: &str, max: usize) -> String {
    command
        .split_whitespace()
        .collect::<Vec<_>>()
        .join(" ")
        .chars()
        .filter(|c| !c.is_control())
        .take(max)
        .collect()
}

fn command_slug(command: &str) -> String {
    let segments = command.replace("&&", ";").replace("||", ";");
    let first = segments
        .split([';', '\n'])
        .filter_map(|s| s.split_whitespace().find(|word| !word.contains('=')))
        .find(|word| {
            !matches!(
                *word,
                "cd" | "export" | "source" | "." | "env" | "sudo" | "exec" | "set" | "nohup"
            )
        })
        .unwrap_or("bash");
    let word = first.rsplit('/').next().unwrap_or("bash");
    let mut name = String::new();
    let mut hyphen = false;
    for c in word.chars() {
        if c.is_ascii_alphanumeric() {
            if hyphen && !name.is_empty() {
                name.push('-');
            }
            name.push(c.to_ascii_lowercase());
            hyphen = false;
        } else {
            hyphen = true;
        }
    }
    if name.is_empty() {
        name.push_str("bash");
    }
    name.truncate(24);
    name
}

/// A count of bytes or characters on the wire.
pub(crate) fn wide(count: usize) -> u64 {
    u64::try_from(count).unwrap_or(u64::MAX)
}

fn log_error(error: &std::io::Error) -> Error {
    Error::tool(format!("Bash log is not available: {error}"))
}

/// Name the file of a log that a result does not hold as a whole.
fn long_log(log: &StreamLog) -> Option<String> {
    if log.len() <= shell_log::FINAL_BYTES {
        return None;
    }
    let size = crate::language::presentation::size(wide(log.len()));
    let file = log
        .path()
        .map(|path| format!(" Full log: {}", path.display()));
    Some(format!("Output: {size}.{}", file.unwrap_or_default()))
}

fn stage(
    task: &Task,
    snapshot: &ProcessSnapshot,
    clock: &dyn crate::Clock,
    stage: ShellStage,
) -> ShellResult {
    let (status, is_timeout, note) = match &snapshot.state {
        ProcessState::Running => (ShellStatus::Running, false, None),
        ProcessState::Exited { .. } => (ShellStatus::Exited, false, None),
        ProcessState::Stopped { timed_out, .. } => (ShellStatus::Stopped, *timed_out, None),
        ProcessState::Failed { message, .. } => (ShellStatus::Failed, false, Some(message.clone())),
    };
    let (finished_at, exit) = context::end_and_exit(&snapshot.state);
    let is_live = finished_at.is_none();
    let started_at = task.started.started_at;
    let now = finished_at.unwrap_or_else(|| clock.wall_ms());
    let uptime_ms = now.saturating_sub(started_at);
    let last_output = snapshot.last_output_at.unwrap_or(started_at);
    let mut notes: Vec<String> = note.into_iter().collect();
    if status == ShellStatus::Stopped && !is_timeout && task.cancel == Some(Canceller::Person) {
        notes.push("The person stopped this command.".into());
    }
    // A running process has more text later. Its reader asks for the text itself.
    let is_final = !is_live && stage == ShellStage::Run;
    let mut final_text = |log: &StreamLog| {
        if !is_final {
            return (None, None);
        }
        // The state and the exit code are still true when the log cannot be read.
        let (text, omitted) = shell_log::bounded(log).unwrap_or_else(|error| {
            notes.push(log_error(&error).message);
            (String::new(), log.len())
        });
        (Some(text), Some(wide(omitted)))
    };
    let (stdout, stdout_omitted) = final_text(&snapshot.stdout);
    let (stderr, stderr_omitted) = final_text(&snapshot.stderr);
    if is_final {
        notes.extend(long_log(&snapshot.log));
    }
    let has_limit = !is_live || stage != ShellStage::Run;
    let limit = task.request.timeout_ms.filter(|_| is_timeout);
    ShellResult {
        already_running: false,
        attach: (is_live && task.started.has_bridge)
            .then(|| format!("vis-agent extension bash attach {}", task.alias)),
        command: task.request.command.clone(),
        cpu_ms: snapshot.cpu_ms,
        cpu_percent: snapshot.cpu_percent,
        cwd: task.request.cwd.path.clone(),
        duration_ms: finished_at.map(|_| uptime_ms),
        exit: exit.map(i64::from),
        finished_at,
        id: task.alias.clone(),
        idle_ms: now.saturating_sub(last_output.max(started_at)),
        keys: None,
        note: (!notes.is_empty()).then(|| notes.join(" ")),
        stdout,
        stdout_omitted_chars: stdout_omitted,
        stderr,
        stderr_omitted_chars: stderr_omitted,
        pid: task.started.pid.into(),
        rss_bytes: snapshot.rss_bytes,
        shell: powershell::INTERPRETER,
        stage,
        started_at,
        status,
        timed_out: has_limit.then_some(is_timeout),
        timeout_ms: if has_limit {
            limit.map_or(Nullable::Null, Nullable::Value)
        } else {
            Nullable::Absent
        },
        uptime_ms,
        waiting_for_input: snapshot.waiting_for_input,
        op: None,
    }
}

fn title(task: &Task) -> String {
    let command = command_label(&task.request.command, 72);
    format!("{}({})", services::SHELL, Value::from(command))
}

fn wall_and_processes<'a>(
    tools: &'a crate::Tools<'_>,
) -> Result<(&'a dyn crate::Clock, &'a dyn Processes), Error> {
    tools
        .clock
        .zip(tools.processes)
        .ok_or_else(|| Error::tool("Bash is not available on this host."))
}

fn cancel_error() -> Error {
    Error::tool("The block was cancelled.")
}

fn observe(
    tools: &crate::Tools<'_>,
    tasks: &[Task],
    millis: u64,
) -> Result<Vec<ProcessSnapshot>, Error> {
    settle_first(tools, tasks, millis)?;
    let (_, processes) = wall_and_processes(tools)?;
    tasks
        .iter()
        .map(|t| processes.snapshot(&t.started.process))
        .collect()
}

/// Wait until one process ends or the time is over. Tell for each process if it still runs.
/// This reads states alone: a snapshot reads whole logs.
fn settle_first(tools: &crate::Tools<'_>, tasks: &[Task], millis: u64) -> Result<Vec<bool>, Error> {
    let (clock, processes) = wall_and_processes(tools)?;
    let end = clock.monotonic_ms().saturating_add(millis);
    let names: Vec<_> = tasks
        .iter()
        .map(|task| task.started.process.as_str())
        .collect();
    loop {
        if tools.cancelled() {
            return Err(cancel_error());
        }
        let running = tasks
            .iter()
            .map(|task| {
                let state = processes.process_state(&task.started.process)?;
                Ok(matches!(state, ProcessState::Running))
            })
            .collect::<Result<Vec<_>, Error>>()?;
        if running.contains(&false) || clock.monotonic_ms() >= end {
            return Ok(running);
        }
        let left = end.saturating_sub(clock.monotonic_ms());
        processes.await_end(&names, &tools.cancel, left);
    }
}

fn observe_one(
    tools: &crate::Tools<'_>,
    task: &Task,
    millis: u64,
) -> Result<ProcessSnapshot, Error> {
    // observe returns one snapshot for each task.
    observe(tools, std::slice::from_ref(task), millis)?
        .into_iter()
        .next()
        .ok_or_else(|| Error::tool("The shell task has no snapshot."))
}

impl Task {
    fn activity_row(&self, result: &ShellResult, output: &str) -> vis_contract::activity::Row {
        // A script receives positional parameters, not words of the command.
        let args = match self.request.mode {
            ShellMode::Program => self.request.args.as_slice(),
            ShellMode::Script => &[],
        };
        crate::activity_rows::shell(result, output, args)
    }
}

/// Give Activity the end of a process once. A person reads both streams in the order they came.
fn report(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    task: &Task,
    snapshot: &ProcessSnapshot,
    result: &ShellResult,
) {
    if result.status != ShellStatus::Running
        && let Some(adapter) = tools.processes
        && tools.tasks.first_end(task, adapter)
        && let Some(activity) = tools.activity
    {
        let output = shell_log::bounded(&snapshot.log).unwrap_or_default().0;
        activity.call(caller, task.activity_row(result, &output));
    }
}

/// One call that starts a process, or joins a running one that it names or repeats.
struct Call {
    door: ShellDoor,
    launch: Box<Launch>,
    /// Without an id, join a running process that does the same.
    can_join: bool,
}

/// The running process that a start names or repeats.
fn running(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    door: ShellDoor,
    launch: &Launch,
    cwd: &PathGrant,
    can_join: bool,
) -> Result<Option<Task>, Error> {
    let (_, adapter) = wall_and_processes(tools)?;
    if let Some(id) = &launch.id {
        return tools.tasks.alias(caller, id, door, adapter);
    }
    let repeats = |task: &&Task| {
        can_join
            && task.owner == caller.session
            && task.namespace == caller.namespace
            && task.request.door == door
            && task.cancel.is_none()
            && task.request.mode == ShellMode::Script
            && task.request.command == launch.command
            && task.request.cwd.path == cwd.path
            // One wrapper runs many programs: its words and env tell them apart.
            && task.request.args == launch.args
            && task.request.env == launch.env
    };
    let rows = tools.tasks.0.lock();
    let aliases: Vec<_> = rows
        .values()
        .filter(repeats)
        .map(|t| t.alias.clone())
        .collect();
    drop(rows);
    for alias in aliases {
        if let Some(task) = tools.tasks.alias(caller, &alias, door, adapter)? {
            return Ok(Some(task));
        }
    }
    Ok(None)
}

/// A start joins a running process only when it asks for the same.
fn joined(active: Task, launch: &Launch, cwd: &PathGrant) -> Result<Task, Error> {
    let difference =
        if active.request.mode == ShellMode::Program || active.request.command != launch.command {
            let command = command_label(&active.request.command, 60);
            format!("running a different command ({command})")
        } else if active.request.cwd.path == cwd.path {
            return Ok(active);
        } else {
            format!(
                "running in a different directory ({})",
                active.request.cwd.path
            )
        };
    Err(Error::tool(format!(
        "Shell process '{}' is already running and it is {difference} — nothing was started. Cancel it first with sh.cancel(), or start this command under a different id.",
        active.alias
    )))
}

/// The name of a process that the call does not name.
fn free_alias(tools: &crate::Tools<'_>, caller: &Caller, command: &str, token: &str) -> String {
    let base = command_slug(command);
    let rows = tools.tasks.0.lock();
    let is_used = |id: &str| {
        rows.values()
            .any(|task| task.owner == caller.session && task.alias == id)
    };
    if !is_used(&base) {
        return base;
    }
    (2..100)
        .map(|n| format!("{base}-{n}"))
        .find(|candidate| !is_used(candidate))
        .unwrap_or_else(|| format!("{base}-{token}"))
}

fn launch(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    door: ShellDoor,
    launch: Launch,
    cwd: PathGrant,
) -> Result<Task, Error> {
    let (_, adapter) = wall_and_processes(tools)?;
    if tools.cancelled() {
        return Err(cancel_error());
    }
    let token = tools
        .random
        .uuid()
        .ok_or_else(|| Error::tool("The host could not make a bash generation."))?;
    let alias = launch
        .id
        .unwrap_or_else(|| free_alias(tools, caller, &launch.command, &token));
    let request = ShellRequest {
        door,
        id: alias.clone(),
        command: launch.command,
        mode: launch.mode,
        cwd,
        environment: launch.environment,
        session: launch.session,
        env: launch.env,
        allow_read_write: launch.allow_read_write,
        tty: launch.is_tty,
        stdin: launch.stdin,
        stdin_open: launch.is_stdin_open,
        args: launch.args,
        timeout_ms: launch.timeout_ms,
        launch_ops: launch.launch_ops,
        pass_fds: launch.pass_fds,
    };
    let started = adapter.start(caller, &request)?;
    let Some(number) = tools.task_number.map_or_else(
        || tools.tasks.next_number(&caller.session),
        |reserve| reserve(&caller.session),
    ) else {
        adapter.retire(&started.process);
        return Err(Error::tool("No Shell task id is available."));
    };
    let task = Task {
        alias,
        id: Ref::Process(number).to_string(),
        key: (caller.session.clone(), number),
        token,
        owner: caller.session.clone(),
        namespace: caller.namespace.clone(),
        request,
        started,
        observed: false,
        read_stdout: 0,
        read_stderr: 0,
        cancel: None,
        resource_stopped: false,
    };
    let shown = work::row(tools, &task, &ProcessState::Running);
    adapter.publish_task(&task.started.process, shown);
    tools.tasks.2.lock().insert(task.key.clone());
    tools.tasks.0.lock().insert(task.key.clone(), task.clone());
    Ok(task)
}

/// The initial state, for a start that does not look at the process.
const fn just_started() -> ProcessSnapshot {
    ProcessSnapshot {
        state: ProcessState::Running,
        log: StreamLog::empty(),
        stdout: StreamLog::empty(),
        stderr: StreamLog::empty(),
        cpu_ms: None,
        cpu_percent: None,
        rss_bytes: None,
        waiting_for_input: false,
        last_output_at: None,
    }
}

fn start(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    call: Call,
) -> Result<(Task, ShellResult), Error> {
    let (clock, _) = wall_and_processes(tools)?;
    let Call {
        door,
        launch: options,
        can_join,
    } = call;
    let cwd = options.cwd.as_deref().unwrap_or(".");
    let cwd = tools.policy.path(caller, Access::Execute, cwd)?;
    let (task, is_new) = match running(tools, caller, door, &options, &cwd, can_join)? {
        Some(active) => (joined(active, &options, &cwd)?, false),
        None => (launch(tools, caller, door, *options, cwd)?, true),
    };
    let mut snapshot = just_started();
    // A real task now exists. Report it before observe can block, without
    // consuming the one terminal report guarded by Task::observed.
    if is_new && let Some(activity) = tools.activity {
        let started = stage(&task, &snapshot, clock, ShellStage::Run);
        activity.call(caller, task.activity_row(&started, ""));
    }
    if !is_new {
        snapshot = observe_one(tools, &task, 0)?;
    }
    let mut result = stage(&task, &snapshot, clock, ShellStage::Run);
    result.already_running = !is_new;
    if result.status == ShellStatus::Running {
        result.duration_ms = Some(0);
        result.note = (!is_new).then(|| "This process was already running.".into());
    }
    report(tools, caller, &task, &snapshot, &result);
    Ok((task, result))
}

/// Wait in a test until one of the shells ends. A session waits on the server.
#[cfg(test)]
pub(crate) fn await_first(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    handles: &[TaskHandle],
    millis: u64,
) -> Result<(), Error> {
    let admitted = handles
        .iter()
        .map(|handle| tools.tasks.admit(caller, handle));
    let tasks: Vec<_> = admitted.flatten().collect();
    settle_first(tools, &tasks, millis).map(|_| ())
}

/// Which of the shells ended, without a wait. The result of each of them comes along.
pub(crate) fn look_at(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    handles: &[TaskHandle],
) -> Result<ShellAnswer, Error> {
    let task = |handle| {
        tools.tasks.admit(caller, handle).ok_or_else(|| {
            Error::file(
                FileErrorKind::ValueError,
                "The Task does not belong to this session.",
            )
        })
    };
    let tasks = handles.iter().map(task).collect::<Result<Vec<_>, _>>()?;
    let states = settle_first(tools, &tasks, 0)?;
    let mut settled = SettledShells::new(Vec::new(), Vec::new(), Vec::new());
    for (i, (task, running)) in (0..).zip(tasks.iter().zip(states)) {
        if running {
            settled.pending.push(i);
        } else {
            settled.done.push(i);
            settled.finished.push(look(tools, caller, task)?);
        }
    }
    Ok(ShellAnswer::Settled(settled))
}

fn keys_label(payload: &[u8]) -> Option<String> {
    let mut keys = Vec::new();
    let mut literal = String::new();
    for c in String::from_utf8_lossy(payload).chars() {
        let token = match c {
            '\n' | '\r' => "↵".into(),
            '\t' => "⇥".into(),
            '\u{1b}' => "Esc".into(),
            '\u{7f}' => "Del".into(),
            '\0' => "C-@".into(),
            '\u{1}'..='\u{1a}' => format!("C-{}", ((c as u8) + b'`') as char),
            '\u{1c}'..='\u{1f}' => format!("C-{}", ((c as u8) + 64) as char),
            '\u{80}'..='\u{9f}' => format!("\\u{:04x}", c as u32),
            c => {
                literal.push(c);
                continue;
            }
        };
        if !literal.is_empty() {
            keys.push(format!("\"{literal}\""));
            literal.clear();
        }
        keys.push(token);
    }
    if !literal.is_empty() {
        keys.push(format!("\"{literal}\""));
    }
    (!keys.is_empty()).then(|| keys.join(" "))
}

/// The launch error of a program that is not on the child `PATH`.
pub(crate) const PROGRAM_NOT_FOUND: &str = "Program not found.";

/// One part of stdout or stderr.
fn read_text(
    tools: &crate::Tools<'_>,
    task: &Task,
    range: &ShellRange,
) -> Result<ShellText, Error> {
    let (_, adapter) = wall_and_processes(tools)?;
    let snapshot = adapter.snapshot(&task.started.process)?;
    let log = snapshot.stream(range.stream.into());
    let part = shell_log::part(log, range).map_err(|error| log_error(&error))?;
    tools.tasks.mark_read(task, range.stream, part.next);
    Ok(part)
}

fn read_bytes(
    tools: &crate::Tools<'_>,
    task: &Task,
    range: &ByteRange,
) -> Result<StreamBytes, Error> {
    let (_, adapter) = wall_and_processes(tools)?;
    let snapshot = adapter.snapshot(&task.started.process)?;
    let stream = snapshot.stream(range.stream);
    let offset = usize::try_from(range.offset).map_err(|_| bad_offset())?;
    if offset > stream.len() {
        return Err(bad_offset());
    }
    let chunk = stream
        .read(offset, STREAM_CHUNK)
        .map_err(|error| log_error(&error))?;
    let next = offset.saturating_add(chunk.len());
    let is_ended = !matches!(snapshot.state, ProcessState::Running);
    Ok(StreamBytes {
        base64: base64_encode(&chunk),
        next: next as u64,
        eof: is_ended && next == stream.len(),
    })
}

fn cancel(tools: &crate::Tools<'_>, task: &Task) -> Result<bool, Error> {
    let (_, adapter) = wall_and_processes(tools)?;
    let mut rows = tools.tasks.0.lock();
    let entry = rows
        .get_mut(&task.key)
        .ok_or_else(|| Error::tool("The shell task is gone."))?;
    stop(adapter, entry, Canceller::Model)
}

/// Each stop of a shell goes through here.
fn stop(adapter: &dyn Processes, task: &mut Task, by: Canceller) -> Result<bool, Error> {
    let is_accepted = adapter.cancel(&task.started.process, by)?;
    if is_accepted {
        task.cancel.get_or_insert(by);
    }
    Ok(is_accepted)
}

/// The state of a process now, for the model.
fn look(tools: &crate::Tools<'_>, caller: &Caller, task: &Task) -> Result<ShellState, Error> {
    let (clock, adapter) = wall_and_processes(tools)?;
    let snapshot = adapter.snapshot(&task.started.process)?;
    let result = stage(task, &snapshot, clock, ShellStage::Run);
    report(tools, caller, task, &snapshot, &result);
    Ok(ShellState { snapshot: result })
}

fn send(tools: &crate::Tools<'_>, task: &Task, input: Input) -> Result<ShellResult, Error> {
    let (clock, adapter) = wall_and_processes(tools)?;
    let snap = adapter.snapshot(&task.started.process)?;
    if !matches!(snap.state, ProcessState::Running) {
        return Err(Error::tool(format!(
            "Shell process '{}' has exited — nothing to send to.",
            task.alias
        )));
    }
    if !task.request.tty && !task.request.stdin_open {
        return Err(Error::tool(format!(
            "Shell process '{}' stdin is closed. Start the command with is_stdin_open=True for a pipe or is_tty=True for a terminal.",
            task.alias
        )));
    }
    // A terminal has no end of input. Enter goes to a text, but not to a call that only closes.
    let is_last = input.is_last && !task.request.tty;
    let mut data = input.data;
    if input.is_enter && !(is_last && data.is_empty()) {
        data.push(b'\n');
    }
    adapter.send(&task.started.process, &data, is_last)?;
    Ok(ShellResult {
        keys: input.is_text.then(|| keys_label(&data)).flatten(),
        ..stage(task, &snap, clock, ShellStage::Send)
    })
}

/// The handle of a task with what the host knows of its process.
fn described(task: Task, snapshot: Snapshot) -> ShellAnswer {
    ShellAnswer::Task(ShellTask {
        snapshot,
        name: title(&task),
        id: task.id,
        token: task.token,
    })
}

fn lost(task: &Task) -> LostShell {
    LostShell {
        stage: LostShellStage::Get,
        shell: powershell::INTERPRETER,
        id: task.alias.clone(),
        cwd: task.request.cwd.path.clone(),
        command: task.request.command.clone(),
        status: LostShellStatus::Unavailable,
        pid: 0,
        exit: None,
        duration_ms: None,
        uptime_ms: 0,
        started_at: task.started.started_at,
        finished_at: None,
        already_running: false,
        note: "This host no longer holds the process. Its log stays. Nothing can be read, sent, waited for or cancelled.".into(),
    }
}

/// Task keys sort by session and numeric id. Page after filtering.
fn list_shells(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    options: &ShellListOptions,
) -> Result<ShellAnswer, Error> {
    let tasks = tools.tasks.0.lock();
    let own = tasks
        .values()
        .filter(|task| task.owner == caller.session && task.namespace == caller.namespace);
    let is_summary = options.summary.unwrap_or_default();
    let count = |count: Option<u64>| count.map(|n| usize::try_from(n).unwrap_or(usize::MAX));
    let offset = count(options.offset).unwrap_or_default();
    let limit = count(options.limit).unwrap_or(usize::MAX);
    if !is_summary && options.status.is_none() {
        let ids = own.skip(offset).take(limit).map(|task| task.id.clone());
        return Ok(ShellAnswer::Ids(ids.collect()));
    }
    let (_, adapter) = wall_and_processes(tools)?;
    let rows = own.map(|task| listed(adapter, task));
    let is_wanted = |row: &Result<ListedShell, Error>| {
        let wanted = options.status;
        row.as_ref()
            .map_or(true, |row| wanted.is_none_or(|wanted| wanted == row.status))
    };
    let rows = rows.filter(is_wanted).skip(offset).take(limit);
    let rows = rows.collect::<Result<Vec<_>, _>>()?;
    Ok(if is_summary {
        ShellAnswer::List(rows)
    } else {
        ShellAnswer::Ids(rows.into_iter().map(|row| row.id).collect())
    })
}

fn listed(adapter: &dyn Processes, task: &Task) -> Result<ListedShell, Error> {
    let (end, exit) = context::end_and_exit(&adapter.process_state(&task.started.process)?);
    Ok(ListedShell {
        id: task.id.clone(),
        status: if end.is_some() {
            ListedStatus::Finished
        } else {
            ListedStatus::Running
        },
        started_at: task.started.started_at,
        exit: exit.map(i64::from),
    })
}

/// Drop a finished task. Gives whether the host deleted its files too.
fn remove(tools: &crate::Tools<'_>, task: &Task) -> Result<bool, Error> {
    let (_, adapter) = wall_and_processes(tools)?;
    let removal = adapter.remove(&task.started.process)?;
    match removal {
        Removal::Gone | Removal::Retained => {
            tools.tasks.forget(task);
            Ok(removal == Removal::Gone)
        }
        Removal::Live => Err(Error::tool(format!(
            "Shell '{}' is still running. Cancel it, wait for it to finish, then remove it.",
            task.id
        ))),
        Removal::Partial => Err(Error::tool(format!(
            "Shell '{}' was only partly removed. Retry the same id when the host can delete its files.",
            task.id
        ))),
    }
}

/// Start a process, or join a running one by its name.
pub(crate) fn open(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    launch: Box<Launch>,
) -> Result<ShellAnswer, Error> {
    let call = Call {
        door: ShellDoor::Sandbox,
        launch,
        can_join: false,
    };
    let (task, result) = start(tools, caller, call)?;
    Ok(described(task, Snapshot::Process(Box::new(result))))
}

pub(crate) fn operate(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    operation: ShellOperation,
) -> Result<ShellAnswer, Error> {
    // No alias, no list position and no other session.
    let named = |id: &str| {
        let task = tools.tasks.get(caller, id);
        task.ok_or_else(|| Error::tool(format!("No shell '{id}' in this session.")))
    };
    let held = |handle: &TaskHandle| {
        let task = tools.tasks.admit(caller, handle);
        task.ok_or_else(|| Error::tool("The bash handle does not belong to this session."))
    };
    match operation {
        ShellOperation::List(list) => list_shells(tools, caller, &list.options.unwrap_or_default()),
        ShellOperation::Get(get) => {
            let task = named(&get.options.id)?;
            let (clock, adapter) = wall_and_processes(tools)?;
            let snapshot = adapter.snapshot(&task.started.process).map_or_else(
                |_| Snapshot::Lost(lost(&task)),
                |snap| Snapshot::Process(Box::new(stage(&task, &snap, clock, ShellStage::Run))),
            );
            Ok(described(task, snapshot))
        }
        ShellOperation::Remove(removal) => {
            remove(tools, &named(&removal.options.id)?).map(ShellAnswer::Is)
        }
        ShellOperation::Snapshot(on) => {
            look(tools, caller, &held(&on.handle)?).map(ShellAnswer::State)
        }
        ShellOperation::ReadText(on) => {
            read_text(tools, &held(&on.handle)?, &on.options).map(ShellAnswer::Text)
        }
        ShellOperation::ReadBytes(on) => {
            read_bytes(tools, &held(&on.handle)?, &on.options).map(ShellAnswer::Bytes)
        }
        ShellOperation::Cancel(on) => cancel(tools, &held(&on.handle)?).map(ShellAnswer::Is),
        ShellOperation::Send(on) => {
            let (task, input) = (held(&on.handle)?, Input::try_from(on.options)?);
            send(tools, &task, input).map(|sent| ShellAnswer::Sent(Box::new(sent)))
        }
    }
}

fn sdk_error(error: Error) -> vis_gateway_core::ApiError {
    let status = if error.kind == Some(FileErrorKind::PermissionError) {
        403
    } else {
        400
    };
    let code = if status == 403 {
        "permission-denied"
    } else {
        "invalid-request"
    };
    vis_gateway_core::ApiError::new(status, code, error.message)
}
