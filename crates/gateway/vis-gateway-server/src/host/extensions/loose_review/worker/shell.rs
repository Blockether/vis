//! Run loose extension commands in a separate process registry under the same grants.

use super::{Access, Launch};
use crate::{
    host::extensions::package::gateway_call::{GatewayCall, SdkResponse, sdk_response, shaped},
    server::{NativeClock, NativeRandom},
};
use serde::{Deserialize, Serialize};
use serde_json::{Map, Value};
use std::{
    fs, io,
    path::{Path, PathBuf},
    process::{Command, ExitStatus},
    sync::Arc,
    time::Instant,
};
use vis_contract::{
    env::Var,
    shell::{ShellResult, ShellStart, ShellStatus, Stdin},
    worker::HostService,
};
use vis_gateway_core::{
    ApiError,
    services::{ShellCall, ShellProcess, ShellReply},
};
use vis_policy::{Policy, Profile};
#[cfg(unix)]
use vis_tools::jail::Jail;
use vis_tools::jail::files::{Authority, Identity};
#[cfg(windows)]
use vis_tools::native::Jail;
use vis_tools::native::{Scope, ShellActor, ToolPorts};
use vis_tools::worker::host::{CallbackCancel, StopScope, WorkerProcess};
use vis_tools::{
    Caller, Error, ShellRequest,
    native::{Launcher, Output, OwnedShell, ShellChild},
};

pub(in crate::host::extensions) struct Shells {
    actor: ShellActor,
    runtime: tokio::runtime::Handle,
    session: String,
    /// The worker scratch and the read-write grants: the roots that the shell can write.
    writable: Vec<PathBuf>,
}

/// A shell service of a worker.
#[derive(Clone, Copy)]
pub(super) enum Door {
    Shell,
    Process,
    Attach,
    Wait,
    List,
    Output,
    Send,
    Cancel,
}

impl Door {
    /// `None` for a service that has nothing to do with a shell.
    pub(super) fn of(service: HostService) -> Option<Self> {
        Some(match service {
            HostService::Shell => Self::Shell,
            HostService::Process => Self::Process,
            HostService::ShellAttach => Self::Attach,
            HostService::ShellWait => Self::Wait,
            HostService::ShellList => Self::List,
            HostService::ShellOutput => Self::Output,
            HostService::ShellSend => Self::Send,
            HostService::ShellCancel => Self::Cancel,
            _ => return None,
        })
    }
}

struct ShellJail {
    jail: Jail,
    #[cfg(unix)]
    user: PathBuf,
    run: PathBuf,
    bash: PathBuf,
    profile: Profile,
    access: Arc<Access>,
    path: PathBuf,
    proxy: Option<Arc<super::Proxy>>,
}

impl ShellJail {
    #[cfg(unix)]
    fn command(&self, script: &str) -> Command {
        let mut command = Command::new(&self.bash);
        command
            .args(["--noprofile", "--norc", "-c", script])
            .current_dir(&self.run)
            .env_clear()
            .env(Var::Home, &self.run)
            .envs(crate::shell_profile::config_dirs(&self.run))
            .env(Var::VisHome, &self.run)
            .env(Var::TmpDir, &self.run);
        Launch::environment(
            &mut command,
            Some(&self.path),
            Some(&self.access),
            &std::collections::BTreeMap::new(),
            self.proxy.as_deref(),
        );
        command
    }

    /// `bash` holds the PowerShell 7 program on Windows.
    #[cfg(windows)]
    fn command(&self, script: &str) -> Command {
        let argv = vis_tools::powershell::argv(&self.bash.to_string_lossy(), script);
        let (program, rest) = argv.split_first().map_or_else(
            || (self.bash.to_string_lossy().into_owned(), &[][..]),
            |(program, rest)| (program.clone(), rest),
        );
        let mut command = Command::new(program);
        command
            .args(rest)
            .current_dir(&self.run)
            .env_clear()
            .env(Var::UserProfile, &self.run)
            .env(Var::Home, &self.run)
            .envs(crate::shell_profile::config_dirs(&self.run))
            .env(Var::VisHome, &self.run)
            .env(Var::Temp, &self.run)
            .env(Var::Tmp, &self.run);
        Launch::environment(
            &mut command,
            Some(&self.path),
            Some(&self.access),
            &std::collections::BTreeMap::new(),
            self.proxy.as_deref(),
        );
        command
    }
}

struct Child(Box<dyn WorkerProcess>);
impl OwnedShell for Child {
    fn reaped(&self) -> bool {
        self.0.reaped()
    }
    fn id(&self) -> u32 {
        self.0.id()
    }
    fn signal_tree(&mut self, force: bool) -> io::Result<()> {
        self.0.signal(StopScope::Tree, force)
    }
    fn wait(&mut self) -> io::Result<ExitStatus> {
        self.0.wait()
    }
    fn try_wait(&mut self) -> io::Result<Option<ExitStatus>> {
        self.0.try_wait()
    }
}

impl Launcher for ShellJail {
    fn launch(
        &self,
        _: &Caller,
        request: &ShellRequest,
        output: Output,
    ) -> Result<ShellChild, Error> {
        if Path::new(&request.cwd.path) != self.run
            || !request.env.is_empty()
            || !request.allow_read_write.is_empty()
            || !request.args.is_empty()
        {
            return Err(Error::tool(
                "A loose extension shell uses only the worker's declared grants.",
            ));
        }
        #[cfg(windows)]
        let (child, input) = vis_tools::native::spawn_terminal(
            &self.jail,
            self.command(&request.command),
            &self.profile,
            output,
            request.tty,
        )
        .map_err(|error| Error::tool(error.to_string()))?;
        #[cfg(unix)]
        let (child, input) = if request.tty {
            vis_tools::jail::spawn_terminal(
                &self.jail,
                self.command(&request.command),
                &self.profile,
                &self.user,
                &self.run,
                output.log,
                true,
            )
        } else {
            output.sinks().and_then(|(stdout, stderr)| {
                vis_tools::jail::spawn_piped(
                    &self.jail,
                    self.command(&request.command),
                    &self.profile,
                    &self.user,
                    &self.run,
                    stdout,
                    stderr,
                )
            })
        }
        .map_err(|error| Error::tool(error.to_string()))?;
        Ok(ShellChild {
            child: Box::new(Child(child)),
            stdin: input.map(|file| Box::new(file) as _),
        })
    }
}

/// The options of `shell_service` in `extension-host.json`.
#[derive(Default, Deserialize)]
#[serde(default, deny_unknown_fields)]
struct ShellOptions {
    cwd: Option<String>,
    env: Option<Map<String, Value>>,
    wait_ms: u64,
    shell_id: Option<String>,
    read_only: Option<Vec<String>>,
    read_write: Option<Vec<String>>,
    stdin: Option<Stdin>,
    is_tty: Option<bool>,
    is_stdin_open: Option<bool>,
    timeout_ms: Option<u64>,
}

impl ShellOptions {
    /// The start of a jailed shell. The worker has its grants, so it cannot ask for others.
    fn start(self, command: String) -> Result<ShellStart, String> {
        let is_empty = |paths: &Option<Vec<String>>| paths.as_ref().is_none_or(Vec::is_empty);
        if !is_empty(&self.read_only) || !is_empty(&self.read_write) {
            return Err(GRANTS.into());
        }
        own_place(
            self.cwd.as_deref(),
            self.env.is_none_or(|env| env.is_empty()),
        )?;
        Ok(ShellStart {
            id: self.shell_id,
            stdin: self.stdin,
            is_tty: self.is_tty.unwrap_or_default(),
            is_stdin_open: self.is_stdin_open.unwrap_or_default(),
            timeout: self.timeout_ms.map(seconds),
            ..ShellStart::new(command)
        })
    }
}

/// The options of `process_service` in `extension-host.json`.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ProcessOptions {
    dir: Option<String>,
    env: Option<Map<String, Value>>,
    timeout_ms: Option<u64>,
}

/// What a service answers to a loose worker. The id of a shell is the name that the worker gave
/// it.
#[derive(Serialize)]
#[serde(untagged)]
pub(super) enum Answer {
    Shell(Box<ShellResult>),
    Shells(Vec<ShellResult>),
    /// A shell that runs, or null.
    Attached(Option<Box<ShellResult>>),
    /// The text of a stream, or the shell that got input.
    Reply(ShellReply),
    Cancelled(bool),
}

impl Answer {
    fn shell(process: ShellProcess) -> Self {
        Self::Shell(Box::new(named(process)))
    }
}

fn named(process: ShellProcess) -> ShellResult {
    ShellResult {
        id: process.name,
        ..process.result
    }
}

fn is_running(process: &ShellProcess) -> bool {
    process.result.status == ShellStatus::Running
}

const COMMAND: &str = "Give a short, single shell command for the loose extension.";
const GRANTS: &str = "A loose extension shell uses only the worker's declared grants.";

/// The shell of a loose worker starts in its scratch with the environment of the worker.
fn own_place(dir: Option<&str>, is_env_empty: bool) -> Result<(), String> {
    if dir.is_none_or(str::is_empty) && is_env_empty {
        Ok(())
    } else {
        Err(GRANTS.into())
    }
}

fn seconds(ms: u64) -> f64 {
    std::time::Duration::from_millis(ms).as_secs_f64()
}

struct Limits;
impl Authority for Limits {
    fn policy(&self) -> Arc<Policy> {
        Arc::new(Policy {
            enabled: true,
            ..Policy::default()
        })
    }
    fn held(&self, _: &Path, _: Option<Identity>) -> bool {
        false
    }
    fn gate(&self, _: vis_policy::Access, _: &Path) -> Result<(), String> {
        Ok(())
    }
}

pub(in crate::host::extensions) struct ShellHost {
    pub jail: Jail,
    pub profile: Profile,
    pub user: PathBuf,
    pub run: PathBuf,
    pub logs: PathBuf,
    pub session: String,
    pub namespace: vis_contract::worker::Namespace,
    pub path: PathBuf,
    pub proxy: Option<Arc<super::Proxy>>,
}

impl Shells {
    pub fn start(host: ShellHost, access: Arc<Access>) -> io::Result<Self> {
        let ShellHost {
            jail,
            mut profile,
            user,
            run,
            logs,
            session,
            namespace,
            path,
            proxy,
        } = host;
        fs::create_dir(&logs)?;
        #[cfg(unix)]
        let bash = Path::new("/bin/bash").canonicalize()?;
        #[cfg(windows)]
        let bash = PathBuf::from(vis_tools::powershell::executable());
        profile.unix_connect.clear();
        profile.unix_socket_dirs.clear();
        let writable = profile
            .read_write
            .iter()
            .filter_map(|path| path.canonicalize().ok())
            .collect();
        profile.exec_files.push(bash.clone());
        // Both the launcher and the shell child use this private scope, not the turn scope.
        let actor = ShellActor::start(
            Scope {
                session: session.clone(),
                namespace,
                root: run.clone(),
                scratch: None,
                home: user.clone(),
            },
            ToolPorts {
                authority: Arc::new(Limits),
                random: Box::new(NativeRandom),
                clock: Box::new(NativeClock(Instant::now())),
                shell: Some((
                    Box::new(ShellJail {
                        jail,
                        #[cfg(unix)]
                        user,
                        run,
                        bash,
                        profile,
                        access,
                        proxy,
                        path,
                    }),
                    logs,
                )),
                bridge: None,
                shell_logs: None,
                task_number: None,
                shell_context: None,
                extension: None,
                attachments: None,
                skills: None,
            },
        )?;
        Ok(Self {
            actor,
            runtime: tokio::runtime::Handle::current(),
            session,
            writable,
        })
    }

    fn call(&self, call: ShellCall, cancel: &CallbackCancel) -> Result<ShellReply, ApiError> {
        self.runtime.block_on(async {
            tokio::select! {
                biased;
                () = cancel.cancelled() => Err(problem(499, "cancelled", "The extension call ended.")),
                result = self.actor.shell(call) => result,
            }
        })
    }

    /// A call that answers with one process.
    fn one(&self, call: ShellCall, cancel: &CallbackCancel) -> Result<ShellProcess, ApiError> {
        if let ShellReply::Process(process) = self.call(call, cancel)? {
            Ok(*process)
        } else {
            Err(problem(500, "internal-error", "No Shell task ID."))
        }
    }

    /// Start a jailed shell and wait for its end, up to `wait` milliseconds.
    fn run(
        &self,
        start: ShellStart,
        wait: u64,
        cancel: &CallbackCancel,
    ) -> Result<ShellProcess, String> {
        if self.session.is_empty() {
            return Err("This session has no shell jail policy.".into());
        }
        let start = ShellStart {
            is_jailed: true,
            ..start
        };
        if !start.is_valid() {
            return Err("Check the Shell options.".into());
        }
        let process = self
            .one(ShellCall::Start(start), cancel)
            .map_err(|error| message(&error))?;
        if wait == 0 || !is_running(&process) {
            return Ok(process);
        }
        self.read(process.result.id, wait, cancel)
    }

    fn read(
        &self,
        id: String,
        wait_ms: u64,
        cancel: &CallbackCancel,
    ) -> Result<ShellProcess, String> {
        self.one(ShellCall::Read { id, wait_ms }, cancel)
            .map_err(|error| message(&error))
    }

    pub(super) fn service(
        &self,
        access: &Access,
        door: Door,
        payload: Value,
        cancel: &CallbackCancel,
    ) -> Result<Answer, String> {
        const NO_ID: &str = "Use a Shell task ID.";
        let task = |payload| serde_json::from_value::<String>(payload).map_err(|_| NO_ID);
        let resolve = |id| self.read(id, 0, cancel).map(|process| process.result.id);
        match door {
            Door::Shell => self.shell(access, payload, cancel),
            Door::Process => self.process(access, payload, cancel),
            Door::List => {
                let reply = self
                    .call(ShellCall::List, cancel)
                    .map_err(|error| message(&error))?;
                let ShellReply::List { shell } = reply else {
                    return Err("No Shell list.".into());
                };
                Ok(Answer::Shells(shell.into_iter().map(named).collect()))
            }
            Door::Attach => {
                let id = task(payload)?;
                let shell = match self.one(ShellCall::Read { id, wait_ms: 0 }, cancel) {
                    Ok(process) => Some(process).filter(is_running),
                    Err(error) if error.status == 404 => None,
                    Err(error) => return Err(message(&error)),
                };
                Ok(Answer::Attached(shell.map(named).map(Box::new)))
            }
            Door::Wait => {
                let (id, wait): (String, f64) =
                    serde_json::from_value(payload).map_err(|_| NO_ID)?;
                let wait = (wait.clamp(0.0, 30.0) * 1000.0) as u64;
                self.read(id, wait, cancel).map(Answer::shell)
            }
            Door::Output => {
                let (id, range) = serde_json::from_value(payload)
                    .map_err(|_| "Use a Shell task ID and a stream: stdout or stderr.")?;
                let id = resolve(id)?;
                self.call(ShellCall::Output { id, range }, cancel)
                    .map(Answer::Reply)
                    .map_err(|error| message(&error))
            }
            Door::Send => {
                let (id, input) =
                    serde_json::from_value(payload).map_err(|_| "Give valid Shell input.")?;
                let id = resolve(id)?;
                self.call(ShellCall::Input { id, input }, cancel)
                    .map(Answer::Reply)
                    .map_err(|error| message(&error))
            }
            Door::Cancel => {
                let id = resolve(task(payload)?);
                let stop = |id| self.call(ShellCall::Stop { id }, cancel).is_ok();
                Ok(Answer::Cancelled(id.is_ok_and(stop)))
            }
        }
    }

    fn shell(
        &self,
        access: &Access,
        payload: Value,
        cancel: &CallbackCancel,
    ) -> Result<Answer, String> {
        let (command, options): (Value, Value) = serde_json::from_value(payload)
            .map_err(|_| "Give a shell command and absolute paths for shell grants.")?;
        let command = self.command(access, command.as_str().ok_or(COMMAND)?)?;
        let options: ShellOptions = shaped(options).ok_or("Check the Shell options.")?;
        let wait = options.wait_ms.min(30_000);
        self.run(options.start(command)?, wait, cancel)
            .map(Answer::shell)
    }

    fn process(
        &self,
        access: &Access,
        payload: Value,
        cancel: &CallbackCancel,
    ) -> Result<Answer, String> {
        const USE: &str = "Give a command argument vector and an options map.";
        let (vector, options): (Vec<String>, Value) =
            serde_json::from_value(payload).map_err(|_| USE)?;
        let options: ProcessOptions = shaped(options).ok_or(USE)?;
        let (program, args) = vector
            .split_first()
            .filter(|_| vector.len() <= 256)
            .ok_or(USE)?;
        let name = Path::new(program)
            .file_name()
            .and_then(|part| part.to_str())
            .ok_or("Give an executable name.")?;
        let path = access.program(name)?;
        if args.iter().any(|text| text.contains('\0')) {
            return Err("Give literal command arguments.".into());
        }
        own_place(
            options.dir.as_deref(),
            options.env.is_none_or(|env| env.is_empty()),
        )?;
        let wait = options.timeout_ms.filter(|ms| *ms > 0);
        let wait = wait.unwrap_or(30_000).min(600_000);
        let start = ShellStart {
            timeout: Some(seconds(wait)),
            ..ShellStart::new(invocation(path, args, cfg!(windows)))
        };
        self.run(start, wait, cancel).map(Answer::shell)
    }

    /// Run a Shell route of the SDK in the jail of the worker.
    pub(crate) fn route(
        &self,
        access: &Access,
        call: GatewayCall,
        cancel: &CallbackCancel,
    ) -> Result<SdkResponse, String> {
        let call = match call.shell(&self.session) {
            Ok(ShellCall::Start(start)) => {
                let command = self.command(access, &start.command)?;
                let env = start.env.as_ref();
                own_place(start.cwd.as_deref(), env.is_none_or(|env| env.is_empty()))?;
                if let Err(error) = writable_paths(&self.writable, &start) {
                    return Ok(sdk_response(Err::<(u16, ShellReply), _>(error)));
                }
                let start = ShellStart {
                    id: start.id,
                    stdin: start.stdin,
                    is_tty: start.is_tty,
                    is_stdin_open: start.is_stdin_open,
                    timeout: start.timeout,
                    ..ShellStart::new(command)
                };
                let process = self.run(start, 0, cancel)?;
                return Ok(sdk_response(Ok((200, process))));
            }
            call => call,
        };
        let reply = call.and_then(|call| self.call(call, cancel));
        Ok(sdk_response(reply.map(|reply| (200, reply))))
    }

    pub(super) fn command(&self, access: &Access, command: &str) -> Result<String, String> {
        if command.is_empty() || command.len() > 4096 || command.contains(['\n', '\r', '\0']) {
            return Err(COMMAND.into());
        }
        checked_shell(command, cfg!(windows), |name| {
            access.program(name).map(str::to_owned)
        })
    }
}

fn message(error: &ApiError) -> String {
    error.message().to_owned()
}

fn problem(status: u16, code: &'static str, message: &'static str) -> ApiError {
    ApiError::new(status, code, message).public(message)
}

/// Accept `allow_read_write` only for a jailed shell and only under a root that the worker
/// can already write: its scratch or a declared read-write grant.
fn writable_paths(roots: &[PathBuf], start: &ShellStart) -> Result<Vec<PathBuf>, ApiError> {
    let denied = || {
        problem(
            403,
            "permission-denied",
            "The SDK caller does not have permission for this operation.",
        )
    };
    if start.allow_read_write.is_empty() {
        return Ok(vec![]);
    }
    if !start.is_jailed {
        return Err(denied());
    }
    start
        .allow_read_write
        .iter()
        .map(|path| {
            let path = Path::new(path);
            let child = path
                .is_absolute()
                .then(|| path.canonicalize().ok())
                .flatten()
                .ok_or_else(denied)?;
            roots
                .iter()
                .any(|root| child.starts_with(root))
                .then_some(child)
                .ok_or_else(denied)
        })
        .collect()
}

pub(super) fn quote(text: &str) -> String {
    format!("'{}'", text.replace('\'', "'\"'\"'"))
}

/// Only the shell syntax changes. The path always comes from the review.
fn invocation(path: &str, args: &[String], powershell: bool) -> String {
    if powershell {
        let command = vis_tools::powershell::with_args("&", &[path.to_owned()]);
        vis_tools::powershell::with_args(&command, args)
    } else {
        let mut command = format!("exec {}", quote(path));
        for arg in args {
            command.push(' ');
            command.push_str(&quote(arg));
        }
        command
    }
}

/// The input grammar allows single quotes but no escapes or expansions.
fn shell_word(text: &str, powershell: bool) -> String {
    if powershell {
        vis_tools::powershell::with_args("", &[text.replace('\'', "")])
            .trim_start()
            .to_owned()
    } else {
        text.to_owned()
    }
}

fn word(text: &str) -> bool {
    let mut quoted = false;
    for byte in text.bytes() {
        if byte == b'\'' {
            quoted = !quoted;
        } else if !quoted && !byte.is_ascii_alphanumeric() && !b"_./,:=+@%~-".contains(&byte) {
            return false;
        }
    }
    !quoted && !text.is_empty()
}

fn checked_shell(
    text: &str,
    powershell: bool,
    program: impl FnOnce(&str) -> Result<String, String>,
) -> Result<String, String> {
    let invalid = || {
        "Use one literal program and optional output redirection in a loose extension shell."
            .to_owned()
    };
    let mut words = Vec::new();
    let mut start = 0;
    let mut quoted = false;
    for (index, byte) in text.bytes().enumerate() {
        if byte == b'\'' {
            quoted = !quoted;
        }
        if !quoted && matches!(byte, b' ' | b'\t') {
            if let Some(word) = text.get(start..index).filter(|word| !word.is_empty()) {
                words.push(word);
            }
            start = index + 1;
        }
    }
    if quoted {
        return Err(invalid());
    }
    if let Some(word) = text.get(start..).filter(|word| !word.is_empty()) {
        words.push(word);
    }
    let mut tokens = words.iter().copied().peekable();
    let mut result = String::new();
    while let Some((key, value)) = tokens.peek().and_then(|part| part.split_once('=')) {
        if !super::env_name(key)
            || value.is_empty()
            || !value
                .bytes()
                .all(|byte| byte.is_ascii_alphanumeric() || b"_.-".contains(&byte))
        {
            return Err(invalid());
        }
        if powershell {
            result.push_str(&format!("$env:{key}='{value}'; "));
        } else {
            result.push_str(&format!("{key}={value} "));
        }
        tokens.next();
    }
    let name = tokens
        .next()
        .filter(|name| super::program_name(name))
        .ok_or_else(invalid)?;
    let mut tail = Vec::new();
    while let Some(next) = tokens.next() {
        if next == ">" {
            let path = tokens
                .next()
                .filter(|path| word(path))
                .ok_or_else(invalid)?;
            tail.extend([next.to_owned(), shell_word(path, powershell)]);
            if let Some(merge) = tokens.next() {
                if merge != "2>&1" || tokens.next().is_some() {
                    return Err(invalid());
                }
                tail.push(merge.to_owned());
            }
            break;
        }
        if !word(next) || next.contains('~') && !next.starts_with('\'') {
            return Err(invalid());
        }
        tail.push(shell_word(next, powershell));
    }
    let path = program(name)?;
    result.push_str(&invocation(&path, &[], powershell));
    if !tail.is_empty() {
        result.push(' ');
        result.push_str(&tail.join(" "));
    }
    Ok(result)
}

#[cfg(test)]
mod write_tests {
    use super::*;
    use serde_json::json;
    use vis_gateway_core::ports::Random;

    #[test]
    fn powershell_runs_the_reviewed_path_with_literal_arguments() {
        let command = checked_shell("LANG=C tool 'a b' '$HOME' > 'out file' 2>&1", true, |_| {
            Ok(r"C:\User's bin\tool.exe".into())
        })
        .unwrap();
        assert_eq!(
            command,
            r"$env:LANG='C'; & 'C:\User''s bin\tool.exe' 'a b' '$HOME' > 'out file' 2>&1"
        );
    }

    #[test]
    fn argument_vectors_use_the_native_shell() {
        let args = ["a b".to_owned(), "$HOME".to_owned(), "it's".to_owned()];
        assert_eq!(
            invocation("tool", &args, true),
            "& 'tool' 'a b' '$HOME' 'it''s'"
        );
        assert_eq!(
            invocation("tool", &args, false),
            r#"exec 'tool' 'a b' '$HOME' 'it'"'"'s'"#
        );
    }

    #[test]
    fn an_extension_shell_can_ask_for_write_access_under_its_own_roots() {
        let base = std::env::temp_dir()
            .canonicalize()
            .unwrap()
            .join(format!("vis-shell-{}", NativeRandom.uuid().unwrap()));
        let (scratch, grant, other) = (base.join("run"), base.join("grant"), base.join("other"));
        for dir in [&scratch, &grant, &other] {
            fs::create_dir_all(dir.join("child")).unwrap();
        }
        let roots = [scratch.clone(), grant.clone()];
        let ask = |jailed: bool, paths: &[&Path]| {
            let paths = paths.iter().map(|path| path.to_string_lossy());
            let start = ShellStart {
                is_jailed: jailed,
                allow_read_write: paths.map(Into::into).collect(),
                ..ShellStart::new("true")
            };
            writable_paths(&roots, &start)
        };
        let scratch_child = scratch.join("child");
        let accepted = ask(true, &[&scratch_child, &grant]);
        let outside = ask(true, &[&scratch_child, &other]);
        let escape = ask(true, &[&scratch.join("child/../../other")]);
        let trusted = ask(false, &[&scratch_child]);
        let relative = ask(true, &[Path::new("run")]);
        let _ = fs::remove_dir_all(&base);
        assert_eq!(accepted.unwrap(), [scratch_child, grant.clone()]);
        for refused in [outside, escape, trusted, relative] {
            let error = refused.unwrap_err();
            assert_eq!(error.status, 403);
            assert_eq!(error.fields()["type"], "permission-denied");
        }
        assert!(writable_paths(&roots, &ShellStart::new("true")).is_ok());
    }

    #[test]
    fn a_loose_shell_takes_no_place_and_no_grants_from_the_options() {
        let start = |options: Value| {
            let options: ShellOptions = shaped(options).ok_or("shape")?;
            options.start("true".into())
        };
        let options = json!({"cwd":null,"env":{},"read_only":[],"read_write":null,
            "shell_id":"b1","wait_ms":5,"stdin":"hi","is_tty":true,"timeout_ms":1500});
        let shell = start(options).unwrap();
        assert_eq!(
            (shell.id.as_deref(), shell.timeout),
            (Some("b1"), Some(1.5))
        );
        assert!(shell.is_tty && !shell.is_stdin_open);
        for refused in [
            json!({"cwd":"/tmp"}),
            json!({"env":{"A":"1"}}),
            json!({"read_only":["/tmp"]}),
            json!({"read_write":["/tmp"]}),
        ] {
            assert_eq!(start(refused).unwrap_err(), GRANTS);
        }
        for wrong in [
            json!({"cwd":5}),
            json!({"read_write":"/tmp"}),
            json!({"is_jailed":false}),
            json!([null]),
        ] {
            assert_eq!(start(wrong).unwrap_err(), "shape");
        }
    }
}
