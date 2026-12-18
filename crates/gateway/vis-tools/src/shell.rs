use crate::{Access, Caller, Error, Page, PathGrant, Replay, Window, page_count, shell_log};
use serde_json::{Map, Value, json};
use std::{
    cell::RefCell,
    collections::{BTreeMap, BTreeSet},
};
use vis_contract::refs::Ref;

pub(crate) mod context;
pub mod powershell;
pub(crate) mod work;

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ShellDoor {
    Sandbox,
    TrustedExtension,
    JailedExtension,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ShellMode {
    Script,
    Program,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ShellEnvironment {
    Inherit,
    Replace,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ShellSession {
    Default,
    New,
}

/// Whether a running task has the words that a new start asks for.
fn same_words(running: &[String], asked: Option<&Value>) -> bool {
    let asked = asked
        .and_then(Value::as_array)
        .map_or(&[][..], Vec::as_slice);
    running.len() == asked.len()
        && running
            .iter()
            .zip(asked)
            .all(|(a, b)| b.as_str() == Some(a))
}

/// The environment a start asks for, as the task keeps it.
fn env_map(asked: Option<&Value>) -> Map<String, Value> {
    asked
        .and_then(Value::as_object)
        .cloned()
        .unwrap_or_default()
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
    pub jail_requests: Map<String, Value>,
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
    pub launch_ops: Vec<ShellLaunchOp>,
    /// Child descriptor numbers for descriptors the runtime sends with SCM_RIGHTS.
    pub pass_fds: Vec<i32>,
}

/// A resource that a `setrlimit` launch step names.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum RlimitResource {
    As,
    Core,
    Cpu,
    Data,
    Fsize,
    Memlock,
    Nofile,
    Nproc,
    Stack,
}

impl RlimitResource {
    fn parse(name: &str) -> Option<Self> {
        Some(match name {
            "as" => Self::As,
            "core" => Self::Core,
            "cpu" => Self::Cpu,
            "data" => Self::Data,
            "fsize" => Self::Fsize,
            "memlock" => Self::Memlock,
            "nofile" => Self::Nofile,
            "nproc" => Self::Nproc,
            "stack" => Self::Stack,
            _ => return None,
        })
    }
}

/// One POSIX step the jail runs in the child before exec.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ShellLaunchOp {
    Setpgid,
    Umask(u32),
    /// Raise niceness by 1 to 19.
    Nice(i32),
    /// `None` means unlimited.
    Setrlimit {
        resource: RlimitResource,
        soft: Option<u64>,
        hard: Option<u64>,
    },
    ResetSignal(i32),
}

pub(crate) const MAX_LAUNCH_OPS: usize = 16;
pub(crate) const MAX_PASS_FDS: usize = 64;

fn launch_ops(value: Option<&Value>) -> Result<Vec<ShellLaunchOp>, Error> {
    let Some(value) = value.filter(|v| !v.is_null()) else {
        return Ok(Vec::new());
    };
    let items = value
        .as_array()
        .filter(|items| items.len() <= MAX_LAUNCH_OPS)
        .ok_or_else(|| {
            Error::tool(format!(
                "bash: launch_ops must be a list of at most {MAX_LAUNCH_OPS} steps."
            ))
        })?;
    items.iter().map(launch_op).collect()
}

fn launch_op(item: &Value) -> Result<ShellLaunchOp, Error> {
    let bad = || Error::tool(format!("bash: invalid launch step {item}."));
    let fields = item.as_object().ok_or_else(bad)?;
    let only = |keys: &[&str]| {
        fields
            .keys()
            .all(|key| key == "op" || keys.contains(&key.as_str()))
    };
    let whole = |key: &str, low: i64, high: i64| {
        fields
            .get(key)
            .and_then(Value::as_i64)
            .filter(|n| (low..=high).contains(n))
            .ok_or_else(bad)
    };
    let limit = |key: &str| match fields.get(key) {
        Some(Value::Null) => Ok(None),
        Some(value) => value.as_u64().map(Some).ok_or_else(bad),
        None => Err(bad()),
    };
    let op = match fields.get("op").and_then(Value::as_str) {
        Some("setpgid") if only(&[]) => ShellLaunchOp::Setpgid,
        Some("umask") if only(&["value"]) => {
            ShellLaunchOp::Umask(u32::try_from(whole("value", 0, 0o777)?).map_err(|_| bad())?)
        }
        Some("nice") if only(&["value"]) => {
            ShellLaunchOp::Nice(i32::try_from(whole("value", 1, 19)?).map_err(|_| bad())?)
        }
        Some("reset_signal") if only(&["signal"]) => {
            ShellLaunchOp::ResetSignal(i32::try_from(whole("signal", 1, 128)?).map_err(|_| bad())?)
        }
        Some("setrlimit") if only(&["resource", "soft", "hard"]) => {
            let resource = fields
                .get("resource")
                .and_then(Value::as_str)
                .and_then(RlimitResource::parse)
                .ok_or_else(bad)?;
            let (soft, hard) = (limit("soft")?, limit("hard")?);
            if let (Some(soft), Some(hard)) = (soft, hard)
                && soft > hard
            {
                return Err(bad());
            }
            if soft.is_none() && hard.is_some() {
                return Err(bad());
            }
            ShellLaunchOp::Setrlimit {
                resource,
                soft,
                hard,
            }
        }
        _ => return Err(bad()),
    };
    Ok(op)
}

/// Child descriptor numbers: ascending, unique, 3 or more, at most 64.
fn pass_fds(value: Option<&Value>) -> Result<Vec<i32>, Error> {
    let Some(value) = value.filter(|v| !v.is_null()) else {
        return Ok(Vec::new());
    };
    let bad = || {
        Error::tool(format!(
            "bash: pass_fds must be at most {MAX_PASS_FDS} ascending, unique descriptor numbers of 3 or more."
        ))
    };
    let fds = value
        .as_array()
        .filter(|items| items.len() <= MAX_PASS_FDS)
        .ok_or_else(bad)?
        .iter()
        .map(|fd| {
            fd.as_i64()
                .filter(|fd| *fd >= 3)
                .and_then(|fd| i32::try_from(fd).ok())
                .ok_or_else(bad)
        })
        .collect::<Result<Vec<_>, _>>()?;
    if !fds.is_sorted_by(|a, b| a < b) {
        return Err(bad());
    }
    Ok(fds)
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
    pub log: Vec<u8>,
    /// Only standard output; for a terminal, the whole log.
    pub stdout: Vec<u8>,
    /// Only standard error; empty for a terminal.
    pub stderr: Vec<u8>,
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
    fn detach(&self, caller: &Caller, request: &ShellRequest) -> Result<(), Error>;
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
    RefCell<BTreeMap<(String, u64), Task>>,
    RefCell<BTreeMap<String, u64>>,
    RefCell<BTreeSet<(String, u64)>>,
);

impl Tasks {
    pub fn close(&self, adapter: &dyn Processes) {
        self.2.borrow_mut().clear();
        for (_, task) in std::mem::take(&mut *self.0.borrow_mut()) {
            adapter.retire(&task.started.process);
        }
    }

    fn get(&self, caller: &Caller, id: &str) -> Option<Task> {
        let Some(Ref::Process(number)) = Ref::parse(id) else {
            return None;
        };
        self.0
            .borrow()
            .get(&(caller.session.clone(), number))
            .filter(|task| task.id == id && task.namespace == caller.namespace)
            .cloned()
    }

    /// Drop one record for good, so its ID and token stay dead.
    fn forget(&self, task: &Task) {
        let mut rows = self.0.borrow_mut();
        if rows
            .get(&task.key)
            .is_some_and(|entry| entry.token == task.token)
        {
            rows.remove(&task.key);
            self.2.borrow_mut().remove(&task.key);
        }
    }

    fn next_number(&self, session: &str) -> Option<u64> {
        let mut sequence = self.1.borrow_mut();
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
            .borrow()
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
        let task = handle["id"].as_str().and_then(|id| self.get(caller, id));
        task.filter(|task| handle["token"] == task.token)
            .ok_or_else(|| Error::tool("The bash handle does not belong to this session."))
    }
}

/// Stdin bytes from a string, or from `{"base64": string}` for binary data.
fn stdin_bytes(value: &Value) -> Option<Vec<u8>> {
    use base64::Engine as _;
    match value {
        Value::String(text) => Some(text.as_bytes().to_vec()),
        Value::Object(map) if map.len() == 1 => map
            .get("base64")
            .and_then(Value::as_str)
            .and_then(|text| base64::engine::general_purpose::STANDARD.decode(text).ok()),
        Value::Null | Value::Bool(_) | Value::Number(_) | Value::Array(_) | Value::Object(_) => {
            None
        }
    }
}

fn seconds(value: &Value, message: &'static str) -> Result<u64, Error> {
    if value.is_null() {
        return Ok(0);
    }
    value
        .as_f64()
        .filter(|n| n.is_finite() && *n >= 0.0)
        .map(|n| (n * 1000.0).ceil() as u64)
        .ok_or_else(|| Error::tool(message))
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

fn stage(
    task: &Task,
    snapshot: &ProcessSnapshot,
    clock: &dyn crate::Clock,
    operation: &str,
) -> Value {
    let (state, exit, finished, timed, note) = match &snapshot.state {
        ProcessState::Running => ("running", None, None, false, None),
        ProcessState::Exited { exit, finished_at } => {
            ("exited", Some(*exit), Some(*finished_at), false, None)
        }
        ProcessState::Stopped {
            exit,
            finished_at,
            timed_out,
        } => ("stopped", *exit, Some(*finished_at), *timed_out, None),
        ProcessState::Failed {
            message,
            finished_at,
        } => ("failed", None, Some(*finished_at), false, Some(message)),
    };
    let duration = finished.map(|at| at.saturating_sub(task.started.started_at));
    let uptime =
        duration.unwrap_or_else(|| clock.wall_ms().saturating_sub(task.started.started_at));
    let idle = finished.unwrap_or_else(|| clock.wall_ms()).saturating_sub(
        snapshot
            .last_output_at
            .unwrap_or(task.started.started_at)
            .max(task.started.started_at),
    );
    let live = state == "running";
    let final_text = |bytes: &[u8]| {
        if live || operation != "run" {
            (String::new(), 0)
        } else {
            shell_log::bounded(bytes)
        }
    };
    let (out, omitted) = final_text(&snapshot.log);
    let (stdout, stdout_omitted) = final_text(&snapshot.stdout);
    let (stderr, stderr_omitted) = final_text(&snapshot.stderr);
    let mut row = json!({
        "stage":operation,"shell":powershell::INTERPRETER,"id":task.alias,"cwd":task.request.cwd.path,"command":task.request.command,
        "status":state,"pid":task.started.pid,"exit":exit,"duration_ms":duration,"uptime_ms":uptime,
        "started_at":task.started.started_at,"finished_at":finished,
        "cpu_ms":snapshot.cpu_ms,"cpu_percent":snapshot.cpu_percent,"rss_bytes":snapshot.rss_bytes,
        "waiting_for_input":snapshot.waiting_for_input,"idle_ms":idle,"out":out,"out_omitted_chars":omitted,
        "offset":0,"next_offset":if live { 0 } else { snapshot.log.len() },"is_eof":!live,
        "attach":(live && task.started.has_bridge).then(|| format!("vis-agent extension bash attach {}", task.alias)),"already_running":false,"keys":null,"note":note,
        "stdout":stdout,"stdout_omitted_chars":stdout_omitted,"stderr":stderr,"stderr_omitted_chars":stderr_omitted
    });
    if !live || operation != "run" {
        row["timed_out"] = json!(timed);
        row["timeout_ms"] = json!(task.request.timeout_ms.filter(|_| timed));
    }
    row
}

fn descriptor(task: &Task, snapshot: Value) -> Value {
    let command = command_label(&task.request.command, 72);
    json!({"id":task.id,"kind":"shell","name":format!("{}({})",powershell::VERB,json!(command)),"snapshot":snapshot,"token":task.token,"restore_key":task.token})
}

fn state(snapshot: &Value) -> &'static str {
    match snapshot["status"].as_str() {
        Some("exited") => "done",
        Some("stopped") => "cancelled",
        Some("failed") => "failed",
        _ => "running",
    }
}

fn task_reply(snapshot: Value) -> Value {
    match state(&snapshot) {
        "done" => json!({"state":"done","value":snapshot,"snapshot":snapshot}),
        "cancelled" => json!({"state":"cancelled","snapshot":snapshot}),
        "failed" => json!({"state":"failed","error":snapshot["note"],"snapshot":snapshot}),
        _ => json!({"state":"running"}),
    }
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
    let (clock, processes) = wall_and_processes(tools)?;
    let end = clock.monotonic_ms().saturating_add(millis);
    loop {
        if tools.cancelled() {
            return Err(cancel_error());
        }
        // Poll the state alone. A snapshot reads whole logs, so take it once.
        let mut done = false;
        for task in tasks {
            done |= !matches!(
                processes.process_state(&task.started.process)?,
                ProcessState::Running
            );
        }
        if done || clock.monotonic_ms() >= end {
            return tasks
                .iter()
                .map(|t| processes.snapshot(&t.started.process))
                .collect();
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

fn mark_read(tools: &crate::Tools<'_>, task: &Task, result: &Value) {
    if let Some(next) = result["next_offset"].as_u64()
        && let Some(entry) = tools.tasks.0.borrow_mut().get_mut(&task.key)
    {
        entry.read_offset = entry.read_offset.max(next);
    }
}

fn report(tools: &crate::Tools<'_>, caller: &Caller, task: &Task, result: &Value) {
    if state(result) == "running" {
        return;
    }
    let mut rows = tools.tasks.0.borrow_mut();
    if let Some(entry) = rows.get_mut(&task.key)
        && !entry.observed
    {
        entry.observed = true;
        drop(rows);
        if let Some(activity) = tools.activity {
            activity.shell(caller, result);
        }
    }
}

fn command_mode(session: bool, opts: &mut Map<String, Value>) -> Result<ShellMode, Error> {
    if !session || !opts.contains_key("argv") {
        return Ok(ShellMode::Script);
    }
    if ["command", "args", "id", "op"]
        .iter()
        .any(|key| opts.contains_key(*key))
    {
        return Err(Error::tool(
            "argv starts a new process and takes no command, args, id or op.",
        ));
    }
    let Some(Value::Array(mut argv)) = opts.remove("argv") else {
        return Err(Error::tool("argv must be a nonempty array of strings."));
    };
    if argv.is_empty()
        || argv
            .iter()
            .any(|v| v.as_str().is_none_or(|s| s.contains('\0')))
    {
        return Err(Error::tool(
            "argv must contain strings without NUL bytes and a program name.",
        ));
    }
    opts.insert("command".into(), argv.remove(0));
    opts.insert("args".into(), Value::Array(argv));
    Ok(ShellMode::Program)
}

fn start(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    request: &Replay,
) -> Result<(Task, Value), Error> {
    launch(tools, caller, request)?.ok_or_else(|| Error::tool("A managed shell was required."))
}

fn launch(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    request: &Replay,
) -> Result<Option<(Task, Value)>, Error> {
    let (clock, adapter) = wall_and_processes(tools)?;
    let invalid = || Error::tool("bash takes one command and keyword options.");
    if request.args.len() > 2
        || request
            .args
            .get(1)
            .is_some_and(|v| !v.is_null() && !v.is_object())
    {
        return Err(invalid());
    }
    let options = || {
        let options = request.arg(0).as_object().cloned();
        options.ok_or_else(|| Error::tool("bash options must be a map."))
    };
    let (door, mut opts) = match request.tool.as_str() {
        "__vis_host_shell__" => (ShellDoor::TrustedExtension, options()?),
        "__vis_host_jailed_shell__" => (ShellDoor::JailedExtension, options()?),
        _ => (ShellDoor::Sandbox, request.options_after(1)),
    };
    if door == ShellDoor::Sandbox && !request.arg(0).is_null() {
        if opts.contains_key("command") {
            return Err(Error::tool("bash command is named twice."));
        }
        opts.insert("command".into(), request.arg(0).clone());
    }
    let wait = if door == ShellDoor::Sandbox {
        seconds(
            &opts.remove("wait").unwrap_or(Value::Null),
            "bash `wait` is a finite, nonnegative number of seconds.",
        )?
    } else {
        0
    };
    let session = request.tool == "session.shell";
    let detach = session
        && match opts.remove("detach") {
            None | Some(Value::Bool(false)) => false,
            Some(Value::Bool(true)) => true,
            _ => return Err(Error::tool("detach must be a boolean.")),
        };
    let mut launch_flag = |key: &str, default| match opts.remove(key) {
        None => Ok(default),
        Some(_) if opts.contains_key("op") => {
            Err(Error::tool(format!("{key} only applies at launch.")))
        }
        Some(Value::Bool(value)) => Ok(value),
        Some(_) => Err(Error::tool(format!("bash: {key} must be a boolean."))),
    };
    let inherit_env = launch_flag("inherit_env", true)?;
    let start_new_session = launch_flag("start_new_session", false)?;
    if detach
        && opts
            .keys()
            .any(|key| !matches!(key.as_str(), "command" | "cwd" | "args" | "env"))
    {
        return Err(Error::tool(
            "detach takes only command, cwd, args, env, inherit_env and start_new_session.",
        ));
    }
    let mode = command_mode(session, &mut opts)?;
    let attach = opts.get("op");
    if let Some(op) = attach
        && op != "attach"
    {
        return Err(Error::tool(format!(
            "Unknown bash op {op}; use 'attach' or omit op."
        )));
    }
    let allowed: &[&str] = if attach.is_some() {
        &["op", "id"]
    } else if door == ShellDoor::JailedExtension {
        &[
            "command",
            "cwd",
            "id",
            "env",
            "stdin",
            "is_tty",
            "is_stdin_open",
            "args",
            "timeout",
            "allow_read_write",
            "unix_connect",
            "launch_ops",
            "pass_fds",
        ]
    } else {
        &[
            "command",
            "cwd",
            "id",
            "env",
            "stdin",
            "is_tty",
            "is_stdin_open",
            "args",
            "timeout",
            "launch_ops",
            "pass_fds",
        ]
    };
    for (key, value) in &opts {
        if !allowed.contains(&key.as_str()) {
            return Err(Error::tool(if key == "wait" {
                "bash: there is no `wait` option; wait on the returned handle.".into()
            } else {
                format!("Unknown bash option {}.", json!(key))
            }));
        }
        let valid = value.is_null()
            || match key.as_str() {
                "cwd" | "id" | "command" => value.is_string(),
                "env" => value.is_object(),
                // The old modes are refused, so an old caller does not send them as data.
                "stdin" => {
                    !matches!(value.as_str(), Some("tty" | "null")) && stdin_bytes(value).is_some()
                }
                "is_tty" | "is_stdin_open" => value.is_boolean(),
                "args" => value
                    .as_array()
                    .is_some_and(|items| items.iter().all(Value::is_string)),
                "timeout" => value.as_f64().is_some_and(|n| n > 0.0 && n.is_finite()),
                _ => true,
            };
        if !valid {
            return Err(Error::tool(if key == "stdin" {
                "bash: stdin must be a string or {\"base64\": string}. Use is_tty=True for a terminal.".into()
            } else {
                format!("Invalid value for bash `{key}`.")
            }));
        }
    }
    let launch_ops = launch_ops(opts.get("launch_ops"))?;
    let pass_fds = pass_fds(opts.get("pass_fds"))?;
    if opts.get("is_tty").and_then(Value::as_bool) == Some(true)
        && launch_ops.contains(&ShellLaunchOp::Setpgid)
    {
        return Err(Error::tool(
            "bash: setpgid cannot run with is_tty; a terminal gets its own session.",
        ));
    }
    let id = opts
        .get("id")
        .and_then(Value::as_str)
        .map(str::trim)
        .filter(|s| !s.is_empty());
    let (task, existing) = if attach.is_some() {
        let alias = id.ok_or_else(|| Error::tool("bash op 'attach' requires a non-blank id."))?;
        (
            tools
                .tasks
                .alias(caller, alias, door, adapter)?
                .ok_or_else(|| {
                    Error::tool(format!(
                        "No running Shell process '{alias}' in this session."
                    ))
                })?,
            true,
        )
    } else {
        let command = opts
            .get("command")
            .and_then(Value::as_str)
            .filter(|s| !s.trim().is_empty())
            .ok_or_else(|| Error::tool("A shell command is required."))?;
        let cwd = opts
            .get("cwd")
            .and_then(Value::as_str)
            .filter(|s| !s.trim().is_empty())
            .unwrap_or(".");
        let grant = tools.policy.path(caller, Access::Execute, cwd)?;
        let active = if let Some(id) = id {
            tools.tasks.alias(caller, id, door, adapter)?
        } else if session {
            None
        } else {
            let aliases: Vec<_> = tools
                .tasks
                .0
                .borrow()
                .values()
                .filter(|task| {
                    task.owner == caller.session
                        && task.namespace == caller.namespace
                        && task.request.door == door
                        && task.cancel.is_none()
                        && task.request.mode == ShellMode::Script
                        && task.request.command == command
                        && task.request.cwd.path == grant.path
                        // One wrapper runs many programs: its words and env tell them apart.
                        && same_words(&task.request.args, opts.get("args"))
                        && task.request.env == env_map(opts.get("env"))
                })
                .map(|task| task.alias.clone())
                .collect();
            let mut active = None;
            for alias in aliases {
                if let Some(task) = tools.tasks.alias(caller, &alias, door, adapter)? {
                    active = Some(task);
                    break;
                }
            }
            active
        };
        if let Some(active) = active {
            if active.request.mode == ShellMode::Program || active.request.command != command {
                return Err(Error::tool(format!(
                    "Shell process '{}' is already running and it is running a different command ({}) — nothing was started. Cancel it first with sh.cancel(), or start this command under a different id.",
                    active.alias,
                    command_label(&active.request.command, 60)
                )));
            }
            if active.request.cwd.path != grant.path {
                return Err(Error::tool(format!(
                    "Shell process '{}' is already running and it is running in a different directory ({}) — nothing was started. Cancel it first with sh.cancel(), or start this command under a different id.",
                    active.alias, active.request.cwd.path
                )));
            }
            (active, true)
        } else {
            if tools.cancelled() {
                return Err(cancel_error());
            }
            let token = tools
                .random
                .uuid()
                .ok_or_else(|| Error::tool("The host could not make a bash generation."))?;
            let timeout_ms = opts
                .get("timeout")
                .and_then(Value::as_f64)
                .map(|s| (s * 1000.0).ceil() as u64);
            let alias = id.map(str::to_owned).unwrap_or_else(|| {
                let base = command_slug(command);
                let used = |id: &str| {
                    tools
                        .tasks
                        .0
                        .borrow()
                        .values()
                        .any(|t| t.owner == caller.session && t.alias == id)
                };
                if !used(&base) {
                    return base;
                }
                (2..100)
                    .map(|n| format!("{base}-{n}"))
                    .find(|candidate| !used(candidate))
                    .unwrap_or_else(|| format!("{base}-{token}"))
            });
            let jail_requests = ["allow_read_write", "unix_connect"]
                .into_iter()
                .filter_map(|key| opts.get(key).map(|v| (key.into(), v.clone())))
                .collect();
            let request = ShellRequest {
                door,
                mode,
                id: alias,
                jail_requests,
                command: command.into(),
                cwd: grant,
                session: if start_new_session {
                    ShellSession::New
                } else {
                    ShellSession::Default
                },
                environment: if inherit_env {
                    ShellEnvironment::Inherit
                } else {
                    ShellEnvironment::Replace
                },
                env: opts
                    .get("env")
                    .and_then(Value::as_object)
                    .cloned()
                    .unwrap_or_default(),
                tty: opts.get("is_tty").and_then(Value::as_bool).unwrap_or(false),
                stdin: opts.get("stdin").and_then(stdin_bytes),
                stdin_open: opts
                    .get("is_stdin_open")
                    .and_then(Value::as_bool)
                    .unwrap_or(false),
                args: opts
                    .get("args")
                    .and_then(Value::as_array)
                    .map(|items| {
                        items
                            .iter()
                            .filter_map(Value::as_str)
                            .map(str::to_owned)
                            .collect()
                    })
                    .unwrap_or_default(),
                timeout_ms,
                launch_ops,
                pass_fds,
            };
            if detach {
                adapter.detach(caller, &request)?;
                return Ok(None);
            }
            let started = adapter.start(caller, &request)?;
            let Some(number) = tools.task_number.map_or_else(
                || tools.tasks.next_number(&caller.session),
                |reserve| reserve(&caller.session),
            ) else {
                adapter.retire(&started.process);
                return Err(Error::tool("No Shell task id is available."));
            };
            let task = Task {
                alias: request.id.clone(),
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
            tools.tasks.2.borrow_mut().insert(task.key.clone());
            tools
                .tasks
                .0
                .borrow_mut()
                .insert(task.key.clone(), task.clone());
            (task, false)
        }
    };
    let snapshot = if wait == 0 && attach.is_none() && !existing {
        // A start without an observation returns the initial live state.
        ProcessSnapshot {
            state: ProcessState::Running,
            log: Vec::new(),
            stdout: Vec::new(),
            stderr: Vec::new(),
            cpu_ms: None,
            cpu_percent: None,
            rss_bytes: None,
            waiting_for_input: false,
            last_output_at: None,
        }
    } else {
        observe(tools, std::slice::from_ref(&task), wait)?.remove(0)
    };
    let mut snapshot = stage(&task, &snapshot, clock, "run");
    snapshot["already_running"] = json!(existing);
    if state(&snapshot) == "running" {
        snapshot["duration_ms"] = json!(if wait > 0 {
            snapshot["uptime_ms"].as_u64().unwrap_or_default()
        } else {
            0
        });
        snapshot["note"] = json!(if existing {
            "This process is already running. Use the existing handle to read logs or wait for completion."
                .into()
        } else {
            format!(
                "Shell process '{}' is running. Use its handle to read logs, send input, wait or cancel.",
                task.alias
            )
        });
    }
    mark_read(tools, &task, &snapshot);
    report(tools, caller, &task, &snapshot);
    Ok(Some((task, snapshot)))
}

fn log_option(opts: &Map<String, Value>, name: &str) -> Result<Option<i64>, Error> {
    let Some(value) = opts.get(name).filter(|v| !v.is_null()) else {
        return Ok(None);
    };
    if !value.is_number() {
        return Err(Error::tool(format!(
            "{name} must be a number, got {value}."
        )));
    }
    let n = value.as_i64().or_else(|| {
        value
            .as_f64()
            .filter(|n| n.is_finite() && n.fract() == 0.0)
            .map(|n| n as i64)
    });
    n.map(Some).ok_or_else(|| Error::tool(if value.is_number() { format!("{name} must be a whole number, got {value} — a fraction rounds into a different value.") } else { format!("{name} must be a whole number, got {value}.") }))
}

fn log_page(
    task: &Task,
    snapshot: &ProcessSnapshot,
    clock: &dyn crate::Clock,
    opts: &Map<String, Value>,
    reader: &mut shell_log::Reader,
) -> Result<Value, Error> {
    let offset = log_option(opts, "offset")?;
    let lines = log_option(opts, "lines")?.unwrap_or_default();
    let limit = log_option(opts, "limit")?;
    if let Some(limit) = limit.filter(|n| *n < 0) {
        return Err(Error::tool(format!(
            "limit must not be negative, got {limit}."
        )));
    }
    let source = match opts.get("stream").and_then(Value::as_str) {
        None | Some("out") => &snapshot.log,
        Some("stdout") => &snapshot.stdout,
        Some("stderr") => &snapshot.stderr,
        Some(other) => {
            return Err(Error::tool(format!(
                "stream must be out, stdout or stderr, got {other:?}."
            )));
        }
    };
    let window = reader.chunk(
        source,
        offset,
        lines,
        limit.map(|n| usize::try_from(n).unwrap_or(usize::MAX)),
    );
    let mut result = stage(task, snapshot, clock, "logs");
    result["out"] = json!(window.text);
    result["offset"] = json!(window.offset);
    result["next_offset"] = json!(window.next);
    result["is_eof"] = json!(window.eof);
    Ok(result)
}

fn logs(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    task: &Task,
    mut opts: Map<String, Value>,
) -> Result<Window, Error> {
    let (clock, processes) = wall_and_processes(tools)?;
    let snap = processes.snapshot(&task.started.process)?;
    let count = page_count(opts.get("max_pages"))?;
    let window = opts.remove("max_pages").is_some();
    let move_to = |row: &Value, opts: &Map<String, Value>| {
        let start = opts.get("offset").and_then(Value::as_u64);
        if opts
            .get("lines")
            .and_then(Value::as_i64)
            .is_some_and(|n| n < 0)
        {
            row["offset"]
                .as_u64()
                .filter(|n| *n != 0 && Some(*n) != start)
        } else if row["is_eof"] != true {
            row["next_offset"]
                .as_u64()
                .filter(|n| Some(*n) != row["offset"].as_u64() && Some(*n) != start)
        } else {
            None
        }
    };
    let mut reader = shell_log::Reader::default();
    let mut result = log_page(task, &snap, clock, &opts, &mut reader)?;
    mark_read(tools, task, &result);
    let text = result["out"].as_str().unwrap_or_default().to_owned();
    let cursor = move_to(&result, &opts);
    if window {
        let mut cursor = cursor;
        let mut text = text;
        let mut pages = 1;
        while let Some(at) = cursor.filter(|_| count.is_none_or(|n| pages < n)) {
            opts.insert("offset".into(), json!(at));
            result = log_page(task, &snap, clock, &opts, &mut reader)?;
            mark_read(tools, task, &result);
            text.push_str(result["out"].as_str().unwrap_or_default());
            cursor = move_to(&result, &opts);
            pages += 1;
        }
        return Ok(Window::Value(json!(text)));
    }
    let handle = json!({"id":task.id,"token":task.token});
    let all = Replay::new("logs", vec![handle.clone()], opts.clone());
    let next = cursor.map(|next| {
        opts.insert("offset".into(), json!(next));
        Replay::new("logs", vec![handle], opts)
    });
    if !matches!(snap.state, ProcessState::Running) {
        report(tools, caller, task, &stage(task, &snap, clock, "run"));
    }
    Ok(Window::Page(Box::new(Page {
        text,
        cursor: json!(cursor),
        next,
        all,
        data: result,
    })))
}

fn wait_millis(value: &Value, shim: bool) -> Result<u64, Error> {
    if value.is_null() {
        return Err(Error::file(
            "TypeError",
            "wait needs a timeout for a shell handle: wait(sh, timeout=seconds)",
        ));
    }
    let message = if shim {
        "wait: timeout must be a finite nonnegative number of seconds or None"
    } else {
        "Give a time limit in seconds or nil."
    };
    seconds(value, message).map_err(|e| Error::file("ValueError", e.message))
}

fn wait_first(tools: &crate::Tools<'_>, caller: &Caller, request: &Replay) -> Result<Value, Error> {
    let shim = request.tool == "session.shell_wait";
    let typed = |kind, msg| Error::file(kind, msg);
    let list = request
        .arg(0)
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
    let millis = wait_millis(request.arg(1), shim)?;
    let (clock, _) = wall_and_processes(tools)?;
    let observed = observe(tools, &tasks, millis)?;
    let mut done = Vec::new();
    let mut pending = Vec::new();
    let mut finished = Vec::new();
    for (i, (task, snapshot)) in tasks.iter().zip(observed).enumerate() {
        if matches!(snapshot.state, ProcessState::Running) {
            pending.push(i);
            continue;
        }
        done.push(i);
        let result = stage(task, &snapshot, clock, "run");
        report(tools, caller, task, &result);
        if shim {
            mark_read(tools, task, &result);
            finished.push(json!({"snapshot":result}));
        }
    }
    let mut result = json!({"done":done,"pending":pending});
    if shim {
        result["finished"] = json!(finished);
    }
    Ok(result)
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

fn input_flag(value: Option<&Value>, key: &str, default: bool) -> Result<bool, Error> {
    value.filter(|v| !v.is_null()).map_or(Ok(default), |v| {
        v.as_bool()
            .ok_or_else(|| Error::tool(format!("bash `{key}` must be a bool.")))
    })
}

const STREAM_CHUNK: usize = 64 * 1024;
/// The launch error of a program that is not on the child `PATH`.
pub(crate) const PROGRAM_NOT_FOUND: &str = "Program not found.";

fn read_bytes(snap: &ProcessSnapshot, opts: &Map<String, Value>) -> Result<Value, Error> {
    use base64::Engine as _;
    let stream = match opts.get("stream").and_then(Value::as_str) {
        Some("stdout") => &snap.stdout,
        Some("stderr") => &snap.stderr,
        Some("out") => &snap.log,
        _ => return Err(Error::tool("Name a stream: stdout, stderr or out.")),
    };
    let offset = opts
        .get("offset")
        .and_then(Value::as_u64)
        .and_then(|n| usize::try_from(n).ok())
        .ok_or_else(|| Error::tool("Give a byte offset within the stream."))?;
    let next = offset.saturating_add(STREAM_CHUNK).min(stream.len());
    let eof = next == stream.len() && !matches!(snap.state, ProcessState::Running);
    let chunk = stream
        .get(offset..next)
        .ok_or_else(|| Error::tool("Give a byte offset within the stream."))?;
    let encoded = base64::engine::general_purpose::STANDARD.encode(chunk);
    Ok(json!({"base64":encoded,"next":next,"eof":eof}))
}

fn send_bytes(opts: &Map<String, Value>) -> Result<Vec<u8>, Error> {
    if opts.get("text").is_some_and(|v| !v.is_null()) {
        return Err(Error::tool("Give either text or data, not both."));
    }
    let max_encoded = base64::encoded_len(STREAM_CHUNK, true).unwrap_or_default();
    opts.get("data")
        .filter(|v| v["base64"].as_str().is_some_and(|s| s.len() <= max_encoded))
        .and_then(stdin_bytes)
        .filter(|data| data.len() <= STREAM_CHUNK)
        .ok_or_else(|| Error::tool("Give at most 64 KiB of base64-encoded stdin data."))
}

fn handle_operation(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    task: &Task,
    op: &str,
    opts: &Map<String, Value>,
) -> Result<Value, Error> {
    let (clock, adapter) = wall_and_processes(tools)?;
    match op {
        "cancel" => {
            let accepted = adapter.cancel(&task.started.process)?;
            if accepted && let Some(entry) = tools.tasks.0.borrow_mut().get_mut(&task.key) {
                entry.cancel.get_or_insert(Canceller::Model);
            }
            Ok(json!(accepted))
        }
        "await" | "result" | "wait" => {
            let millis = opts.get("timeout_ms").and_then(Value::as_u64).unwrap_or(0);
            let snapshot = stage(task, &observe_one(tools, task, millis)?, clock, "run");
            if op != "result" || state(&snapshot) == "done" {
                mark_read(tools, task, &snapshot);
            }
            report(tools, caller, task, &snapshot);
            match op {
                "result" if state(&snapshot) == "done" => Ok(snapshot),
                "result" => Err(Error::tool(format!("Task state: {}", state(&snapshot)))),
                _ => Ok(task_reply(snapshot)),
            }
        }
        "snapshot" => {
            let snapshot = stage(
                task,
                &adapter.snapshot(&task.started.process)?,
                clock,
                "run",
            );
            mark_read(tools, task, &snapshot);
            report(tools, caller, task, &snapshot);
            Ok(snapshot)
        }
        "send" | "send_bytes" => {
            let snap = adapter.snapshot(&task.started.process)?;
            if !matches!(snap.state, ProcessState::Running) {
                return Err(Error::tool(format!(
                    "Shell process '{}' has exited — nothing to send to. Read its logs from offset 0.",
                    task.alias
                )));
            }
            let binary = op == "send_bytes";
            let mut data = if binary {
                send_bytes(opts)?
            } else {
                match opts.get("text") {
                    None | Some(Value::Null) => Vec::new(),
                    Some(Value::String(text)) => text.as_bytes().to_vec(),
                    _ => return Err(Error::tool("bash `text` must be a string.")),
                }
            };
            let enter = input_flag(
                opts.get("is_enter")
                    .filter(|v| !v.is_null())
                    .or_else(|| opts.get("enter")),
                "is_enter",
                !binary,
            )?;
            let last = input_flag(opts.get("is_last"), "is_last", false)? && !task.request.tty;
            if binary && enter {
                return Err(Error::tool("Binary data cannot use is_enter."));
            }
            if enter && !(last && data.is_empty()) {
                data.push(b'\n');
            }
            if !task.request.tty && !task.request.stdin_open {
                return Err(Error::tool(format!(
                    "Shell process '{}' stdin is closed. Start the command with is_stdin_open=True for a pipe or is_tty=True for a terminal.",
                    task.alias
                )));
            }
            adapter.send(&task.started.process, &data, last)?;
            let mut result = stage(task, &snap, clock, "send");
            if !binary {
                result["keys"] = json!(keys_label(&data));
            }
            Ok(result)
        }
        "logs" => log_page(
            task,
            &adapter.snapshot(&task.started.process)?,
            clock,
            opts,
            &mut shell_log::Reader::default(),
        ),
        _ => Err(Error::tool("Unknown SDK Shell Task operation.")),
    }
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

fn display_snapshot(snapshot: Value, home: Option<&std::path::Path>) -> Value {
    use std::fmt::Write;
    let id = snapshot["id"].as_str().unwrap_or_default();
    let status = snapshot["status"].as_str().unwrap_or("unknown");
    let preview = |text| {
        home.map_or_else(
            || std::borrow::Cow::Borrowed(text),
            |home| std::borrow::Cow::Owned(crate::tilde(text, home)),
        )
    };
    let mut display = format!("shell {id}: {status}");
    if let Some(exit) = snapshot["exit"].as_i64() {
        let _ = write!(display, "; exit={exit}");
    }
    if let Some(duration) = snapshot["duration_ms"].as_u64() {
        if duration < 1000 {
            let _ = write!(display, "; {duration}ms");
        } else {
            let _ = write!(display, "; {}s", duration as f64 / 1000.0);
        }
    }
    if snapshot["timed_out"] == true {
        display.push_str(if snapshot["stage"] == "wait" {
            "; wait timed out"
        } else {
            "; timed_out"
        });
    }
    if let Some(out) = snapshot["out"].as_str().filter(|out| !out.is_empty()) {
        display.push('\n');
        write_bounded(&mut display, &preview(out), "out", 4000);
    }
    for key in ["error", "hint", "note", "warning"] {
        if let Some(text) = snapshot
            .get(key)
            .and_then(Value::as_str)
            .filter(|text| !text.is_empty())
        {
            let _ = write!(display, "\n{key}: ");
            write_bounded(&mut display, &preview(text), key, 600);
        }
    }
    if let Some(count) = snapshot["out_omitted_chars"]
        .as_u64()
        .filter(|count| *count > 0)
    {
        let _ = write!(
            display,
            "\n{count} log chars omitted by the host. Read logs from offset 0 using the saved shell handle."
        );
    }
    if snapshot["is_eof"] == false {
        let offset = snapshot["next_offset"].as_u64().unwrap_or_default();
        let _ = write!(
            display,
            "\nUse the saved shell handle to read logs from offset {offset}."
        );
    }
    json!({"snapshot":snapshot,"display":display})
}

#[test]
fn omitted_logs_point_only_to_the_handle() {
    let result = display_snapshot(json!({"out_omitted_chars":8}), None);
    let text = result["display"].as_str().unwrap();
    assert!(text.contains("handle") && !text.contains("log_path"));
}

/// The answer `session.shell` gives for a task, reused by `get`.
fn described(tools: &crate::Tools<'_>, task: &Task, snapshot: Value) -> Value {
    let mut answer = display_snapshot(snapshot, tools.display_home);
    let handle = descriptor(task, Value::Null);
    if let Some(answer) = answer.as_object_mut() {
        for key in ["id", "name", "token"] {
            answer.insert(key.into(), handle.get(key).cloned().unwrap_or_default());
        }
    }
    answer
}

/// One shell task by its exact ID: no alias, no list position, no other session.
fn named(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    options: &Map<String, Value>,
) -> Result<Task, Error> {
    if let Some(name) = options.keys().find(|key| key.as_str() != "id") {
        return Err(Error::tool(format!(
            "Unknown shell option {}.",
            json!(name)
        )));
    }
    let id = options
        .get("id")
        .and_then(Value::as_str)
        .filter(|id| !id.is_empty())
        .ok_or_else(|| Error::tool("Name one shell id, for example {\"id\":\"p307\"}."))?;
    tools
        .tasks
        .get(caller, id)
        .ok_or_else(|| Error::tool(format!("No shell '{id}' in this session.")))
}

/// A finished task whose process the host no longer holds, usually after a restart.
fn unavailable(task: &Task) -> Value {
    json!({
        "stage":"get","shell":powershell::INTERPRETER,"id":task.alias,"cwd":task.request.cwd.path,
        "command":task.request.command,"status":"unavailable","pid":0,"exit":null,
        "duration_ms":null,"uptime_ms":0,"started_at":task.started.started_at,"finished_at":null,
        "already_running":false,"is_eof":true,"offset":0,"next_offset":0,
        "note":"This host no longer holds the process. Its log stays. Nothing can be read, sent, waited for or cancelled."
    })
}

struct ListOptions<'a> {
    status: Option<&'a str>,
    summary: bool,
    offset: u64,
    limit: u64,
}

fn list_options(options: &Map<String, Value>) -> Result<ListOptions<'_>, Error> {
    let mut status = None;
    let mut summary = false;
    let mut offset = 0;
    let mut limit = u64::MAX;
    for (key, value) in options {
        match key.as_str() {
            "status" => match value.as_str() {
                Some(s @ ("running" | "finished")) => status = Some(s),
                _ => return Err(Error::tool("Shell status must be running or finished.")),
            },
            "summary" => {
                summary = value
                    .as_bool()
                    .ok_or_else(|| Error::tool("Shell summary must be boolean."))?
            }
            "offset" => {
                offset = value
                    .as_u64()
                    .ok_or_else(|| Error::tool("Shell offset must be a nonnegative integer."))?
            }
            "limit" => {
                limit = value
                    .as_u64()
                    .filter(|n| *n > 0)
                    .ok_or_else(|| Error::tool("Shell limit must be a positive integer."))?
            }
            _ => {
                return Err(Error::tool(format!(
                    "Unknown shell list option {}.",
                    json!(key)
                )));
            }
        }
    }
    Ok(ListOptions {
        status,
        summary,
        offset,
        limit,
    })
}

/// Task keys sort by session and numeric id. Page after filtering.
fn list_shells(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    options: &Map<String, Value>,
) -> Result<Value, Error> {
    let ListOptions {
        status,
        summary,
        mut offset,
        mut limit,
    } = list_options(options)?;
    let tasks = tools.tasks.0.borrow();
    let mut rows = Vec::new();
    for task in tasks
        .values()
        .filter(|task| task.owner == caller.session && task.namespace == caller.namespace)
    {
        let mut row = json!(task.id);
        if summary || status.is_some() {
            let (_, adapter) = wall_and_processes(tools)?;
            let (end, exit) = context::end_and_exit(&adapter.process_state(&task.started.process)?);
            let state = if end.is_some() { "finished" } else { "running" };
            if status.is_some_and(|wanted| wanted != state) {
                continue;
            }
            if summary {
                row = json!({"id":task.id,"status":state,"started_at":task.started.started_at,"exit":exit});
            }
        }
        if offset > 0 {
            offset = offset.saturating_sub(1);
            continue;
        }
        rows.push(row);
        limit = limit.saturating_sub(1);
        if limit == 0 {
            break;
        }
    }
    Ok(Value::Array(rows))
}

fn by_id_operation(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    operation: Option<&str>,
    options: &Map<String, Value>,
) -> Result<Value, Error> {
    match operation {
        Some("list") => list_shells(tools, caller, options),
        Some("get") => {
            let task = named(tools, caller, options)?;
            let (clock, adapter) = wall_and_processes(tools)?;
            let snapshot = adapter.snapshot(&task.started.process).map_or_else(
                |_| unavailable(&task),
                |snap| stage(&task, &snap, clock, "run"),
            );
            Ok(described(tools, &task, snapshot))
        }
        Some("remove") => {
            let task = named(tools, caller, options)?;
            let (_, adapter) = wall_and_processes(tools)?;
            let removal = adapter.remove(&task.started.process)?;
            if removal == Removal::Live {
                return Err(Error::tool(format!(
                    "Shell '{}' is still running. Cancel it, wait for it to finish, then remove it.",
                    task.id
                )));
            }
            if removal == Removal::Partial {
                return Err(Error::tool(format!(
                    "Shell '{}' was only partly removed. Retry the same id when the host can delete its files.",
                    task.id
                )));
            }
            tools.tasks.forget(&task);
            Ok(json!(removal == Removal::Gone))
        }
        _ => Err(Error::tool("Name a shell operation: list, get or remove.")),
    }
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
            let call = Replay::new(&request.tool, vec![], options.clone());
            match launch(tools, caller, &call)? {
                Some((task, snapshot)) => described(tools, &task, snapshot),
                None => json!({"detached": true}),
            }
        }
        "session.shell_operation" => {
            let options = get("options").as_object().cloned().unwrap_or_default();
            if get("handle").is_null() {
                return by_id_operation(tools, caller, get("operation").as_str(), &options)
                    .map(Window::Value);
            }
            let task = tools.tasks.admit(caller, get("handle"))?;
            match get("operation").as_str() {
                Some("logs") => return logs(tools, caller, &task, options),
                Some("snapshot") => display_snapshot(
                    handle_operation(tools, caller, &task, "snapshot", &options)?,
                    tools.display_home,
                ),
                Some("read_bytes") => {
                    let (_, adapter) = wall_and_processes(tools)?;
                    read_bytes(&adapter.snapshot(&task.started.process)?, &options)?
                }
                Some("send") if options.contains_key("data") => {
                    handle_operation(tools, caller, &task, "send_bytes", &options)?
                }
                Some(op @ ("cancel" | "send")) => {
                    handle_operation(tools, caller, &task, op, &options)?
                }
                _ => return Err(Error::tool("Unknown shell handle operation.")),
            }
        }
        "session.shell_wait" => {
            if !get("handles")
                .as_array()
                .is_some_and(|rows| (1..=64).contains(&rows.len()))
            {
                return Err(Error::tool("Give one to 64 shell handles."));
            }
            let mut settled = wait_first(
                tools,
                caller,
                &Replay::new(
                    "session.shell_wait",
                    vec![get("handles").clone(), get("timeout").clone()],
                    Map::new(),
                ),
            )?;
            for row in settled["finished"].as_array_mut().into_iter().flatten() {
                *row = display_snapshot(row["snapshot"].take(), tools.display_home);
            }
            settled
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

pub(crate) fn invoke(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    request: &Replay,
) -> Result<Window, Error> {
    // Both model verbs use the same shell implementation.
    let shell_verb;
    let request = if request.tool == powershell::VERB && request.tool != "bash" {
        shell_verb = Replay::new("bash", request.args.clone(), request.options.clone());
        &shell_verb
    } else {
        request
    };
    let name = request.tool.as_str();
    if session_service(name) {
        return session_service_call(tools, caller, request);
    }
    let value = match name {
        "bash" => {
            let (task, snapshot) = start(tools, caller, request)?;
            descriptor(&task, snapshot)
        }
        "wait_first" => wait_first(tools, caller, request)?,
        _ => {
            let task = tools.tasks.admit(caller, request.arg(0))?;
            let mut opts = request.options_after(1);
            if name == "logs" {
                return logs(tools, caller, &task, opts);
            }
            if matches!(name, "wait" | "result") && !request.arg(1).is_null() {
                let millis = seconds(request.arg(1), "Give a time limit in seconds or nil.")?;
                opts.insert("timeout_ms".into(), json!(millis));
            }
            handle_operation(tools, caller, &task, name, &opts)?
        }
    };
    Ok(Window::Value(value))
}

/// The trusted HTTP adapter selects the SDK namespace before entering here.
pub(crate) fn sdk(
    tools: &mut crate::Tools<'_>,
    caller: &Caller,
    request: vis_gateway_core::services::ShellCall,
) -> Result<Value, vis_gateway_core::ApiError> {
    use vis_gateway_core::{ApiError, services::ShellCall};
    let (clock, processes) = wall_and_processes(tools).map_err(sdk_error)?;
    tools.policy.tool(caller, "bash").map_err(sdk_error)?;
    let owns = |t: &&Task| {
        t.owner == caller.session
            && t.namespace == caller.namespace
            && t.request.door != ShellDoor::Sandbox
    };
    let answer = |task: &Task, mut result: Value| {
        result["id"] = json!(task.id);
        result["name"] = json!(task.alias);
        result["session_id"] = json!(caller.session);
        result
    };
    let snapshot = |task: &Task, wait_ms| {
        let snapshot = &observe_one(tools, task, wait_ms).map_err(sdk_error)?;
        let mut row = stage(task, snapshot, clock, "run");
        if matches!(snapshot.state, ProcessState::Running) {
            let log = shell_log::Reader::default().chunk(
                &snapshot.log,
                None,
                0,
                Some(vis_gateway_core::tool_output::MAX_INLINE_BYTES),
            );
            row["out"] = json!(vis_gateway_core::tool_output::inline(&log.text).0);
            row["offset"] = json!(log.offset);
            row["next_offset"] = json!(log.next);
            row["duration_ms"] = row["uptime_ms"].clone();
        }
        report(tools, caller, task, &row);
        Ok(answer(task, row))
    };
    let find = |id: &str, alias: bool| {
        tools
            .tasks
            .get(caller, id)
            .filter(|task| owns(&task))
            .or_else(|| {
                if alias {
                    tools
                        .tasks
                        .0
                        .borrow()
                        .values()
                        .filter(owns)
                        .filter(|t| t.alias == id)
                        .max_by_key(|t| t.started.started_at)
                        .cloned()
                } else {
                    None
                }
            })
            .ok_or_else(|| {
                let message = "No such Shell process for this caller.";
                ApiError::new(404, "shell-not-found", message).public(message)
            })
    };
    match request {
        ShellCall::Start(body) => {
            let jailed = body.is_jailed;
            let command = body.command.clone();
            let cwd = body.cwd.clone();
            let Ok(Value::Object(mut opts)) = serde_json::to_value(body) else {
                return Err(sdk_error(Error::tool(
                    "The Shell request must be an object.",
                )));
            };
            opts.remove("is_jailed");
            let name = if jailed {
                "__vis_host_jailed_shell__"
            } else {
                "__vis_host_shell__"
            };
            let (task, _) = start(
                tools,
                caller,
                &Replay::new(name, vec![json!(opts)], Map::new()),
            )
            .map_err(|error| {
                let (code, message) = match error.kind {
                    // A missing program is not a missing directory.
                    Some("FileNotFoundError") if error.message == PROGRAM_NOT_FOUND => {
                        let message = format!("Shell program was not found: {command}");
                        return ApiError::new(400, "shell-program-not-found", &message)
                            .public(&message);
                    }
                    Some("FileNotFoundError") => {
                        // Without a cwd the launch itself failed: keep its own message.
                        if cwd.is_none() {
                            let message =
                                format!("The Shell process could not start: {}", error.message);
                            return ApiError::new(400, "invalid-request", &message)
                                .public(&message);
                        }
                        ("shell-cwd-not-found", "Shell cwd does not exist.")
                    }
                    Some("NotADirectoryError") => {
                        ("shell-cwd-not-directory", "Shell cwd is not a directory.")
                    }
                    _ => return sdk_error(error),
                };
                ApiError::new(400, code, message).public(message)
            })?;
            snapshot(&task, 0)
        }
        ShellCall::List => {
            let tasks: Vec<_> = tools
                .tasks
                .0
                .borrow()
                .values()
                .filter(owns)
                .cloned()
                .collect();
            let rows = tasks
                .iter()
                .map(|task| snapshot(task, 0))
                .collect::<Result<Vec<_>, _>>()?;
            Ok(json!({"shell":rows}))
        }
        ShellCall::Read { id, wait_ms } => {
            let task = find(&id, true)?;
            snapshot(&task, wait_ms.min(10_000))
        }
        ShellCall::Logs { id, mut options } => {
            let task = find(&id, false)?;
            // HTTP reads one cursor window. A future adapter can collect the
            // page stream when max_pages requests more than one window.
            options.remove("max_pages");
            let snap = processes
                .snapshot(&task.started.process)
                .map_err(sdk_error)?;
            let mut result = log_page(
                &task,
                &snap,
                clock,
                &options,
                &mut shell_log::Reader::default(),
            )
            .map_err(sdk_error)?;
            result["id"] = json!(id);
            Ok(result)
        }
        ShellCall::Input {
            id,
            text,
            is_enter,
            is_last,
        } => {
            let task = find(&id, false)?;
            let mut result = handle_operation(
                tools,
                caller,
                &task,
                "send",
                &Map::from_iter([
                    ("text".into(), json!(text)),
                    ("is_enter".into(), json!(is_enter)),
                    ("is_last".into(), json!(is_last)),
                ]),
            )
            .map_err(sdk_error)?;
            result["id"] = json!(id);
            Ok(result)
        }
        ShellCall::Stop { id } => {
            let task = find(&id, false)?;
            handle_operation(tools, caller, &task, "cancel", &Map::new()).map_err(sdk_error)?;
            snapshot(&task, 0)
        }
    }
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

#[cfg(test)]
mod list_tests {
    use super::{Map, json, list_options};

    #[test]
    fn default_list_returns_all_ids() -> Result<(), super::Error> {
        let args = Map::new();
        let opts = list_options(&args)?;
        assert_eq!(opts.status, None);
        assert!(!opts.summary);
        assert_eq!((opts.offset, opts.limit), (0, u64::MAX));
        Ok(())
    }

    #[test]
    fn zero_is_valid_only_for_offset() {
        assert!(list_options(&Map::from_iter([("offset".into(), json!(0))])).is_ok());
        assert!(list_options(&Map::from_iter([("limit".into(), json!(0))])).is_err());
    }
}
