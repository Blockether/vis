use crate::{Access, Caller, Error, Page, PathGrant, Replay, Window, page_count, shell_log};
use options::{Ask, ByteRange, Handle, Input, Launch, ListRange, LogRange, STREAM_CHUNK, seconds};
use serde::{Deserialize as _, Serialize};
use serde_json::{Map, Value, json};
use std::collections::{BTreeMap, BTreeSet};
use vis_codec::lock::Lock;
use vis_contract::{
    nullable::Nullable,
    refs::Ref,
    shell::{LaunchOp, ShellResult, ShellStage, ShellStatus},
    task::TaskState,
};

pub(crate) mod context;
pub(crate) mod options;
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

#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub enum ShellMode {
    #[default]
    Script,
    Program,
}

#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub enum ShellEnvironment {
    #[default]
    Inherit,
    Replace,
}

#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub enum ShellSession {
    #[default]
    Default,
    New,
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
    pub env: Map<String, Value>,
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
    fn publish_task(&self, _process: &str, _id: &str) {}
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
    fn cancel(&self, process: &str) -> Result<bool, Error>;
    fn send(&self, process: &str, data: &[u8], last: bool) -> Result<(), Error>;
    fn pause(&self, millis: u64);
    fn retire(&self, process: &str);
    /// Drop the host's record and the files it owns for a finished process.
    /// The port owns the log location, so only the port deletes a file.
    fn remove(&self, _process: &str) -> Result<Removal, Error> {
        Ok(Removal::Retained)
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Canceller {
    Model,
    Person,
    Turn,
    Owner,
}

#[derive(Clone, Debug)]
struct Task {
    alias: String,
    id: String,
    key: (String, u64),
    token: String,
    owner: String,
    namespace: crate::Namespace,
    request: ShellRequest,
    started: Started,
    observed: bool,
    read_offset: u64,
    /// Who asked to cancel the process, once someone did.
    cancel: Option<Canceller>,
    resource_stopped: bool,
    ack: bool,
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

    fn admit(&self, caller: &Caller, handle: &Value) -> Result<Task, Error> {
        Handle::deserialize(handle)
            .ok()
            .and_then(|handle| {
                self.get(caller, handle.id)
                    .filter(|task| task.token == handle.token)
            })
            .ok_or_else(|| Error::tool("The bash handle does not belong to this session."))
    }

    /// Mark the end of the process as reported. Only the first call gives true.
    fn first_end(&self, task: &Task) -> bool {
        self.0
            .lock()
            .get_mut(&task.key)
            .is_some_and(|entry| !std::mem::replace(&mut entry.observed, true))
    }

    /// Move the read cursor of the model.
    fn mark_read(&self, task: &Task, next: u64) {
        if let Some(entry) = self.0.lock().get_mut(&task.key) {
            entry.read_offset = entry.read_offset.max(next);
        }
    }
}

fn command_label(command: &str, max: usize) -> String {
    command
        .split_whitespace()
        .collect::<Vec<_>>()
        .join(" ")
        .chars()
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
fn wide(count: usize) -> u64 {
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
    let mut final_text = |log: &StreamLog| {
        if is_live || stage != ShellStage::Run {
            return (String::new(), 0);
        }
        // The state and the exit code are still true when the log cannot be read.
        let (text, omitted) = shell_log::bounded(log).unwrap_or_else(|error| {
            notes.push(log_error(&error).message);
            (String::new(), log.len())
        });
        (text, wide(omitted))
    };
    let (out, out_omitted_chars) = final_text(&snapshot.log);
    let (stdout, stdout_omitted) = final_text(&snapshot.stdout);
    let (stderr, stderr_omitted) = final_text(&snapshot.stderr);
    if !is_live && stage == ShellStage::Run {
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
        is_eof: !is_live,
        keys: None,
        next_offset: if is_live { 0 } else { wide(snapshot.log.len()) },
        note: (!notes.is_empty()).then(|| notes.join(" ")),
        offset: 0,
        out,
        out_omitted_chars,
        stdout: Some(stdout),
        stdout_omitted_chars: Some(stdout_omitted),
        stderr: Some(stderr),
        stderr_omitted_chars: Some(stderr_omitted),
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
    format!("{}({})", powershell::VERB, json!(command))
}

const fn task_state(status: ShellStatus) -> TaskState {
    match status {
        ShellStatus::Running => TaskState::Running,
        ShellStatus::Exited => TaskState::Done,
        ShellStatus::Stopped => TaskState::Cancelled,
        ShellStatus::Failed => TaskState::Failed,
    }
}

/// The answer of a wait: the state, and the result of a process that ended.
#[derive(Serialize)]
struct TaskReply<'a> {
    state: TaskState,
    #[serde(skip_serializing_if = "Option::is_none")]
    value: Option<&'a ShellResult>,
    #[serde(skip_serializing_if = "Option::is_none")]
    error: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    snapshot: Option<&'a ShellResult>,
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
        processes.pause(end.saturating_sub(clock.monotonic_ms()).min(250));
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

/// Give Activity the end of a process once.
fn report(tools: &crate::Tools<'_>, caller: &Caller, task: &Task, result: &ShellResult) {
    if result.status != ShellStatus::Running
        && tools.tasks.first_end(task)
        && let Some(activity) = tools.activity
    {
        activity.shell(caller, result);
    }
}

/// One call that starts a process or joins a running one.
struct Call {
    door: ShellDoor,
    ask: Ask,
    wait_ms: u64,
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
        read_offset: 0,
        cancel: None,
        resource_stopped: false,
        ack: false,
    };
    adapter.publish_task(&task.started.process, &task.id);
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
    let (clock, adapter) = wall_and_processes(tools)?;
    let Call {
        door,
        ask,
        wait_ms,
        can_join,
    } = call;
    let (task, is_new) = match ask {
        Ask::Attach(alias) => {
            let task = tools.tasks.alias(caller, &alias, door, adapter)?;
            let missing = || {
                Error::tool(format!(
                    "No running Shell process '{alias}' in this session."
                ))
            };
            (task.ok_or_else(missing)?, false)
        }
        Ask::Start(options) => {
            let cwd = options.cwd.as_deref().unwrap_or(".");
            let cwd = tools.policy.path(caller, Access::Execute, cwd)?;
            match running(tools, caller, door, &options, &cwd, can_join)? {
                Some(active) => (joined(active, &options, &cwd)?, false),
                None => (launch(tools, caller, door, *options, cwd)?, true),
            }
        }
    };
    let mut snapshot = just_started();
    // A real task now exists. Report it before observe can block, without
    // consuming the one terminal report guarded by Task::observed.
    if is_new && let Some(activity) = tools.activity {
        activity.shell(caller, &stage(&task, &snapshot, clock, ShellStage::Run));
    }
    if wait_ms > 0 || !is_new {
        snapshot = observe_one(tools, &task, wait_ms)?;
    }
    let mut result = stage(&task, &snapshot, clock, ShellStage::Run);
    result.already_running = !is_new;
    if result.status == ShellStatus::Running {
        result.duration_ms = Some(if wait_ms > 0 { result.uptime_ms } else { 0 });
        result.note = Some(if is_new {
            format!(
                "Shell process '{}' is running. Use its handle to read logs, send input, wait or cancel.",
                task.alias
            )
        } else {
            "This process is already running. Use the existing handle to read logs or wait for completion."
                .into()
        });
    }
    tools.tasks.mark_read(&task, result.next_offset);
    report(tools, caller, &task, &result);
    Ok((task, result))
}

fn log_page(
    task: &Task,
    snapshot: &ProcessSnapshot,
    clock: &dyn crate::Clock,
    range: &LogRange,
    reader: &mut shell_log::Reader,
) -> Result<ShellResult, Error> {
    let source = range.stream.of(snapshot);
    let window = reader
        .chunk(source, range.offset, range.lines, range.limit)
        .map_err(|error| log_error(&error))?;
    Ok(ShellResult {
        out: window.text,
        offset: wide(window.offset),
        next_offset: wide(window.next),
        is_eof: window.eof,
        ..stage(task, snapshot, clock, ShellStage::Logs)
    })
}

/// The most log text in one answer. The wire refuses a result over 1 MiB.
const LOG_TEXT_BYTES: usize = 1_000_000;

/// The size of `text` in JSON. A log window has no other characters that JSON escapes.
fn json_bytes(text: &str) -> usize {
    let escaped = |b: &u8| matches!(b, b'"' | b'\\' | b'\n' | b'\t');
    let escapes = text.as_bytes().iter().filter(|b| escaped(b)).count();
    text.len().saturating_add(escapes)
}

fn logs(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    task: &Task,
    mut options: Map<String, Value>,
) -> Result<Window, Error> {
    let (clock, processes) = wall_and_processes(tools)?;
    let count = page_count(options.get("max_pages"))?;
    let is_text = options.remove("max_pages").is_some();
    let mut range = LogRange::read(&options)?;
    let snap = processes.snapshot(&task.started.process)?;
    let mut reader = shell_log::Reader::default();
    let mut read = |range: &LogRange| log_page(task, &snap, clock, range, &mut reader);
    let page = read(&range)?;
    tools.tasks.mark_read(task, page.next_offset);
    let mut cursor = range.after(&page);
    if is_text {
        let mut room = LOG_TEXT_BYTES.saturating_sub(json_bytes(&page.out));
        let mut text = page.out;
        let mut pages = 1;
        while let Some(at) = cursor.filter(|_| count.is_none_or(|n| pages < n)) {
            range.offset = Some(i64::try_from(at).unwrap_or(i64::MAX));
            let page = read(&range)?;
            let bytes = json_bytes(&page.out);
            if bytes > room {
                let rest = wide(range.stream.of(&snap).len()).saturating_sub(at);
                let rest = crate::language::presentation::size(rest);
                text.push_str(&format!("\n… {rest} more. Go on from offset {at}."));
                break;
            }
            room = room.saturating_sub(bytes);
            tools.tasks.mark_read(task, page.next_offset);
            text.push_str(&page.out);
            cursor = range.after(&page);
            pages += 1;
        }
        return Ok(Window::Value(Value::String(text)));
    }
    let handle = json!({"id":task.id,"token":task.token});
    let all = Replay::new("logs", vec![handle.clone()], options.clone());
    let next = cursor.map(|next| {
        options.insert("offset".into(), json!(next));
        Replay::new("logs", vec![handle], options)
    });
    if !matches!(snap.state, ProcessState::Running)
        && tools.tasks.first_end(task)
        && let Some(activity) = tools.activity
    {
        activity.shell(caller, &stage(task, &snap, clock, ShellStage::Run));
    }
    Ok(Window::Page(Box::new(Page {
        text: page.out.clone(),
        cursor: json!(cursor),
        next,
        all,
        data: json!(page),
    })))
}

/// What a wait for the first process gives.
#[derive(Serialize)]
struct Settled {
    /// Positions in the list of handles.
    done: Vec<usize>,
    pending: Vec<usize>,
    #[serde(skip_serializing_if = "Option::is_none")]
    finished: Option<Vec<Shown>>,
}

/// The service also gives the result of each process that ended.
fn wait_first(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    handles: &Value,
    timeout: &Value,
    is_service: bool,
) -> Result<Settled, Error> {
    let typed = |kind, msg| Error::file(kind, msg);
    let list = handles
        .as_array()
        .filter(|list| !list.is_empty())
        .ok_or_else(|| {
            typed(
                "TypeError",
                "wait takes a host handle or a nonempty list of host handles",
            )
        })?;
    let tasks = list
        .iter()
        .map(|handle| {
            tools
                .tasks
                .admit(caller, handle)
                .map_err(|_| typed("ValueError", "The Task does not belong to this session."))
        })
        .collect::<Result<Vec<_>, _>>()?;
    if timeout.is_null() {
        return Err(typed(
            "TypeError",
            "wait needs a timeout for a shell handle: wait(sh, timeout=seconds)",
        ));
    }
    let message = if is_service {
        "wait: timeout must be a finite nonnegative number of seconds or None"
    } else {
        "Give a time limit in seconds or nil."
    };
    let millis = seconds(timeout, message).map_err(|e| Error::file("ValueError", e.message))?;
    let (clock, processes) = wall_and_processes(tools)?;
    let states = settle_first(tools, &tasks, millis)?;
    let mut settled = Settled {
        done: Vec::new(),
        pending: Vec::new(),
        finished: is_service.then(Vec::new),
    };
    for (i, (task, running)) in tasks.iter().zip(states).enumerate() {
        if running {
            settled.pending.push(i);
            continue;
        }
        settled.done.push(i);
        let snapshot = processes.snapshot(&task.started.process)?;
        let result = stage(task, &snapshot, clock, ShellStage::Run);
        report(tools, caller, task, &result);
        if let Some(finished) = &mut settled.finished {
            tools.tasks.mark_read(task, result.next_offset);
            finished.push(Shown::of(tools, result));
        }
    }
    Ok(settled)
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

/// One window of the text of a stream.
#[derive(Serialize)]
struct TextPage {
    text: String,
    /// The offset after this window.
    next: u64,
    /// The bytes of the whole stream.
    size: u64,
}

fn read_text(snap: &ProcessSnapshot, range: &LogRange) -> Result<TextPage, Error> {
    let log = range.stream.of(snap);
    let page = shell_log::Reader::default()
        .chunk(log, range.offset, range.lines, range.limit)
        .map_err(|error| log_error(&error))?;
    Ok(TextPage {
        text: page.text,
        next: wide(page.next),
        size: wide(log.len()),
    })
}

fn read_bytes(snap: &ProcessSnapshot, range: &ByteRange) -> Result<Value, Error> {
    use base64::Engine as _;
    let stream = range.stream.of(snap);
    if range.offset > stream.len() {
        return Err(options::bad_offset());
    }
    let chunk = stream
        .read(range.offset, STREAM_CHUNK)
        .map_err(|error| log_error(&error))?;
    let next = range.offset.saturating_add(chunk.len());
    let eof = next == stream.len() && !matches!(snap.state, ProcessState::Running);
    let encoded = base64::engine::general_purpose::STANDARD.encode(chunk);
    Ok(json!({"base64":encoded,"next":next,"eof":eof}))
}

fn cancel(tools: &crate::Tools<'_>, task: &Task) -> Result<bool, Error> {
    let (_, adapter) = wall_and_processes(tools)?;
    let accepted = adapter.cancel(&task.started.process)?;
    if accepted && let Some(entry) = tools.tasks.0.lock().get_mut(&task.key) {
        entry.cancel.get_or_insert(Canceller::Model);
    }
    Ok(accepted)
}

/// The state of a process now, for the model.
fn look(tools: &crate::Tools<'_>, caller: &Caller, task: &Task) -> Result<ShellResult, Error> {
    let (clock, adapter) = wall_and_processes(tools)?;
    let snapshot = adapter.snapshot(&task.started.process)?;
    let result = stage(task, &snapshot, clock, ShellStage::Run);
    tools.tasks.mark_read(task, result.next_offset);
    report(tools, caller, task, &result);
    Ok(result)
}

fn send(tools: &crate::Tools<'_>, task: &Task, input: Input) -> Result<ShellResult, Error> {
    let (clock, adapter) = wall_and_processes(tools)?;
    let snap = adapter.snapshot(&task.started.process)?;
    if !matches!(snap.state, ProcessState::Running) {
        return Err(Error::tool(format!(
            "Shell process '{}' has exited — nothing to send to. Read its logs from offset 0.",
            task.alias
        )));
    }
    if !task.request.tty && !task.request.stdin_open {
        return Err(Error::tool(format!(
            "Shell process '{}' stdin is closed. Start the command with is_stdin_open=True for a pipe or is_tty=True for a terminal.",
            task.alias
        )));
    }
    adapter.send(&task.started.process, &input.data, input.is_last)?;
    Ok(ShellResult {
        keys: input.keys,
        ..stage(task, &snap, clock, ShellStage::Send)
    })
}

pub(crate) const SESSION_SERVICES: &[(&str, &[&str], &str)] = &[
    (
        "session.shell",
        &["options"],
        "Start a confined shell process or attach to a live alias.",
    ),
    (
        "session.shell_operation",
        &["handle", "operation", "options"],
        "List, get, remove, read, cancel or send to a shell task. Only a started task takes a handle.",
    ),
    (
        "session.shell_wait",
        &["handles", "timeout", "steerable"],
        "Wait for the first shell to exit. Do not stop pending shells.",
    ),
];

pub(crate) fn session_service(name: &str) -> bool {
    SESSION_SERVICES
        .iter()
        .any(|(service, _, _)| *service == name)
}

fn write_bounded(out: &mut String, text: &str, field: &str, limit: usize) {
    use std::fmt::Write;
    let text = text.trim_end_matches('\n');
    let count = text.chars().count();
    if count <= limit {
        out.push_str(text);
    } else {
        let half = limit / 2;
        // count > limit, so both character positions exist.
        let at = |n: usize| text.char_indices().nth(n).map_or(text.len(), |(i, _)| i);
        let (head, tail) = (at(half), at(count - half));
        let _ = write!(
            out,
            "{}\n… {} chars omitted; full field on this result: ['{field}']\n{}",
            text.get(..head).unwrap_or_default(),
            count - limit,
            text.get(tail..).unwrap_or_default()
        );
    }
}

/// The text that the model reads for a result.
fn display(result: &ShellResult, home: Option<&std::path::Path>) -> String {
    use std::fmt::Write;
    let preview = |text| {
        home.map_or(std::borrow::Cow::Borrowed(text), |home| {
            std::borrow::Cow::Owned(crate::tilde(text, home))
        })
    };
    let mut display = format!("shell {}: {}", result.id, result.status.wire());
    if let Some(exit) = result.exit {
        let _ = write!(display, "; exit={exit}");
    }
    if let Some(duration) = result.duration_ms {
        if duration < 1000 {
            let _ = write!(display, "; {duration}ms");
        } else {
            let _ = write!(display, "; {}s", duration as f64 / 1000.0);
        }
    }
    if result.timed_out == Some(true) {
        display.push_str("; timed_out");
    }
    if !result.out.is_empty() {
        display.push('\n');
        write_bounded(&mut display, &preview(&result.out), "out", 4000);
    }
    if let Some(note) = result.note.as_deref().filter(|note| !note.is_empty()) {
        display.push_str("\nnote: ");
        write_bounded(&mut display, &preview(note), "note", 600);
    }
    if result.out_omitted_chars > 0 {
        let _ = write!(
            display,
            "\n{} log chars omitted by the host. Read logs from offset 0 using the saved shell handle.",
            result.out_omitted_chars
        );
    }
    if !result.is_eof {
        let _ = write!(
            display,
            "\nUse the saved shell handle to read logs from offset {}.",
            result.next_offset
        );
    }
    display
}

/// An exact result beside the text that the model reads.
#[derive(Serialize)]
struct Shown {
    snapshot: ShellResult,
    display: String,
}

impl Shown {
    fn of(tools: &crate::Tools<'_>, snapshot: ShellResult) -> Self {
        let display = display(&snapshot, tools.display_home);
        Self { snapshot, display }
    }
}

/// The answer `session.shell` gives for a task, reused by `get`.
fn described(tools: &crate::Tools<'_>, task: &Task, result: ShellResult) -> Value {
    let Shown { snapshot, display } = Shown::of(tools, result);
    json!({"snapshot":snapshot,"display":display,"id":task.id,"name":title(task),"token":task.token})
}

/// Show the home as `~` in a result that has no text beside it.
fn shortened(tools: &crate::Tools<'_>, mut result: ShellResult) -> ShellResult {
    if let Some(home) = tools.display_home {
        result.out = crate::tilde(&result.out, home);
        result.note = result.note.map(|note| crate::tilde(&note, home));
    }
    result
}

/// One shell task by its exact ID: no alias, no list position, no other session.
fn named(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    options: &Map<String, Value>,
) -> Result<Task, Error> {
    let id = options::named(options)?;
    tools
        .tasks
        .get(caller, id)
        .ok_or_else(|| Error::tool(format!("No shell '{id}' in this session.")))
}

/// A finished task whose process the host no longer holds, usually after a restart.
fn unavailable(task: &Task) -> Value {
    let note = "This host no longer holds the process. Its log stays. Nothing can be read, sent, waited for or cancelled.";
    json!({
        "snapshot":{
            "stage":"get","shell":powershell::INTERPRETER,"id":task.alias,"cwd":task.request.cwd.path,
            "command":task.request.command,"status":"unavailable","pid":0,"exit":null,
            "duration_ms":null,"uptime_ms":0,"started_at":task.started.started_at,"finished_at":null,
            "already_running":false,"is_eof":true,"offset":0,"next_offset":0,"note":note
        },
        "display":format!("shell {}: unavailable\nnote: {note}", task.alias),
        "id":task.id,"name":title(task),"token":task.token
    })
}

/// Task keys sort by session and numeric id. Page after filtering.
fn list_shells(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    range: &ListRange,
) -> Result<Value, Error> {
    let tasks = tools.tasks.0.lock();
    let mut rows = Vec::new();
    let mut skipped = 0;
    for task in tasks
        .values()
        .filter(|task| task.owner == caller.session && task.namespace == caller.namespace)
    {
        let mut row = json!(task.id);
        if range.is_summary || range.is_running.is_some() {
            let (_, adapter) = wall_and_processes(tools)?;
            let (end, exit) = context::end_and_exit(&adapter.process_state(&task.started.process)?);
            if range
                .is_running
                .is_some_and(|wanted| wanted != end.is_none())
            {
                continue;
            }
            if range.is_summary {
                let status = if end.is_some() { "finished" } else { "running" };
                row = json!({"id":task.id,"status":status,"started_at":task.started.started_at,"exit":exit});
            }
        }
        if skipped < range.offset {
            skipped = skipped.saturating_add(1);
            continue;
        }
        rows.push(row);
        if rows.len() == range.limit {
            break;
        }
    }
    Ok(Value::Array(rows))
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

fn by_id_operation(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    operation: Option<&str>,
    options: &Map<String, Value>,
) -> Result<Value, Error> {
    match operation {
        Some("list") => list_shells(tools, caller, &ListRange::read(options)?),
        Some("get") => {
            let task = named(tools, caller, options)?;
            let (clock, adapter) = wall_and_processes(tools)?;
            Ok(adapter.snapshot(&task.started.process).map_or_else(
                |_| unavailable(&task),
                |snap| described(tools, &task, stage(&task, &snap, clock, ShellStage::Run)),
            ))
        }
        Some("remove") => remove(tools, &named(tools, caller, options)?).map(Value::Bool),
        _ => Err(Error::tool("Name a shell operation: list, get or remove.")),
    }
}

/// An operation on the shell that a handle names.
fn handle_operation(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    task: &Task,
    operation: Option<&str>,
    options: Map<String, Value>,
) -> Result<Window, Error> {
    let value = match operation {
        Some("logs") => return logs(tools, caller, task, options),
        Some("snapshot") => json!(Shown::of(tools, look(tools, caller, task)?)),
        Some("read_text") => {
            let range = LogRange::read(&options)?;
            let (_, adapter) = wall_and_processes(tools)?;
            let page = read_text(&adapter.snapshot(&task.started.process)?, &range)?;
            tools.tasks.mark_read(task, page.next);
            json!(page)
        }
        Some("read_bytes") => {
            let range = ByteRange::read(&options)?;
            let (_, adapter) = wall_and_processes(tools)?;
            read_bytes(&adapter.snapshot(&task.started.process)?, &range)?
        }
        Some("cancel") => json!(cancel(tools, task)?),
        Some("send") => {
            let input = Input::read(&options, task)?;
            json!(send(tools, task, input)?)
        }
        _ => return Err(Error::tool("Unknown shell handle operation.")),
    };
    Ok(Window::Value(value))
}

fn session_service_call(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    request: &Replay,
) -> Result<Window, Error> {
    let get = |key| request.options.get(key).unwrap_or(&Value::Null);
    let value = match request.tool.as_str() {
        "session.shell" => {
            let options = get("options")
                .as_object()
                .filter(|opts| !opts.contains_key("wait"))
                .ok_or_else(|| {
                    Error::tool("Supply shell options. Use the wait service to wait for exit.")
                })?;
            let call = Call {
                door: ShellDoor::Sandbox,
                ask: Ask::service(options.clone())?,
                wait_ms: 0,
                can_join: false,
            };
            let (task, result) = start(tools, caller, call)?;
            described(tools, &task, result)
        }
        "session.shell_operation" => {
            let options = get("options").as_object().cloned().unwrap_or_default();
            let operation = get("operation").as_str();
            let handle = get("handle");
            if handle.is_null() {
                by_id_operation(tools, caller, operation, &options)?
            } else {
                let task = tools.tasks.admit(caller, handle)?;
                return handle_operation(tools, caller, &task, operation, options);
            }
        }
        "session.shell_wait" => {
            let handles = get("handles");
            if !handles
                .as_array()
                .is_some_and(|rows| (1..=64).contains(&rows.len()))
            {
                return Err(Error::tool("Give one to 64 shell handles."));
            }
            json!(wait_first(tools, caller, handles, get("timeout"), true)?)
        }
        _ => return Err(Error::tool("Unknown session shell service.")),
    };
    Ok(Window::Value(value))
}

pub(crate) fn owns(name: &str) -> bool {
    name == powershell::VERB
        || session_service(name)
        || matches!(
            name,
            "bash" | "logs" | "send" | "snapshot" | "cancel" | "wait" | "result" | "wait_first"
        )
}

/// The time that `wait` and `result` give a process to end.
fn verb_wait(request: &Replay) -> Result<u64, Error> {
    match request.arg(1) {
        Value::Null => Ok(request
            .options
            .get("timeout_ms")
            .and_then(Value::as_u64)
            .unwrap_or_default()),
        limit => seconds(limit, "Give a time limit in seconds or nil."),
    }
}

/// `result` refuses a process that did not end by itself.
fn settle(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    task: &Task,
    request: &Replay,
) -> Result<Value, Error> {
    let millis = verb_wait(request)?;
    let (clock, _) = wall_and_processes(tools)?;
    let snapshot = observe_one(tools, task, millis)?;
    let result = stage(task, &snapshot, clock, ShellStage::Run);
    let (state, is_result) = (task_state(result.status), request.tool == "result");
    let is_refused = is_result && state != TaskState::Done;
    if !is_refused {
        tools.tasks.mark_read(task, result.next_offset);
    }
    report(tools, caller, task, &result);
    if is_refused {
        return Err(Error::tool(format!("Task state: {}", state.wire())));
    }
    let error = result.note.clone().filter(|_| state == TaskState::Failed);
    let result = shortened(tools, result);
    if is_result {
        return Ok(json!(result));
    }
    Ok(json!(TaskReply {
        state,
        value: (state == TaskState::Done).then_some(&result),
        error,
        snapshot: (state != TaskState::Running).then_some(&result),
    }))
}

pub(crate) fn invoke(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    request: &Replay,
) -> Result<Window, Error> {
    let name = request.tool.as_str();
    if session_service(name) {
        return session_service_call(tools, caller, request);
    }
    let value = if name == "bash" || name == powershell::VERB {
        let (ask, wait_ms) = Ask::verb(request)?;
        let call = Call {
            door: ShellDoor::Sandbox,
            ask,
            wait_ms,
            can_join: true,
        };
        let (task, result) = start(tools, caller, call)?;
        let snapshot = shortened(tools, result);
        json!({"id":task.id,"kind":"shell","name":title(&task),"snapshot":snapshot,"token":task.token,"restore_key":task.token})
    } else if name == "wait_first" {
        json!(wait_first(
            tools,
            caller,
            request.arg(0),
            request.arg(1),
            false
        )?)
    } else {
        let task = tools.tasks.admit(caller, request.arg(0))?;
        match name {
            "logs" => return logs(tools, caller, &task, request.options_after(1)),
            "wait" | "result" => settle(tools, caller, &task, request)?,
            "snapshot" => json!(shortened(tools, look(tools, caller, &task)?)),
            "cancel" => json!(cancel(tools, &task)?),
            "send" => {
                let input = Input::read(&request.options_after(1), &task)?;
                json!(send(tools, &task, input)?)
            }
            _ => return Err(Error::tool("Unknown Shell Task operation.")),
        }
    };
    Ok(Window::Value(value))
}

fn sdk_error(error: Error) -> vis_gateway_core::ApiError {
    let status = if error.kind == Some("PermissionError") {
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
