//! Run loose extension commands in a separate process registry under the same grants.

use super::{Access, Launch};
use crate::{
    host::extensions::package::sdk_response,
    server::{NativeClock, NativeRandom},
};
use serde_json::{Map, Value, json};
use std::{
    fs, io,
    path::{Path, PathBuf},
    process::{Command, ExitStatus},
    sync::Arc,
    time::Instant,
};
use vis_gateway_core::{
    ApiError,
    services::{ShellCall, ShellStart},
};
#[cfg(unix)]
use vis_guest::jail::Jail;
use vis_guest::jail::files::{Authority, Identity};
use vis_guest::native::{CallbackCancel, StopScope, WorkerProcess};
use vis_policy::{Policy, Profile};
#[cfg(windows)]
use vis_tools::native::Jail;
use vis_tools::native::{Scope, ShellActor, ToolPorts};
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
            .env("HOME", &self.run)
            .envs(crate::shell_profile::config_dirs(&self.run))
            .env("VIS_HOME", &self.run)
            .env("TMPDIR", &self.run);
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
            .env("USERPROFILE", &self.run)
            .env("HOME", &self.run)
            .envs(crate::shell_profile::config_dirs(&self.run))
            .env("VIS_HOME", &self.run)
            .env("TEMP", &self.run)
            .env("TMP", &self.run);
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
            vis_guest::jail::spawn_terminal(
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
                vis_guest::jail::spawn_piped(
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

struct Limits;
impl Authority for Limits {
    fn policy(&self) -> Policy {
        Policy {
            enabled: true,
            ..Policy::default()
        }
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
    pub namespace: vis_guest::Namespace,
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
        let bash = PathBuf::from(vis_tools::powershell::executable(
            std::env::var("ProgramFiles").ok().as_deref(),
        ));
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
                attachments: None,
                other_callbacks: None,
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

    fn call(&self, call: ShellCall, cancel: &CallbackCancel) -> Result<Value, ApiError> {
        self.runtime.block_on(async {
            tokio::select! {
                biased;
                () = crate::host::callbacks::cancelled(cancel) => Err(problem(499, "cancelled", "The extension call ended.")),
                result = self.actor.shell(call) => result,
            }
        })
    }

    fn run(
        &self,
        command: String,
        opts: &Value,
        id: &str,
        wait: u64,
        cancel: &CallbackCancel,
    ) -> Result<Value, String> {
        if self.session.is_empty() {
            return Err("This session has no shell jail policy.".into());
        }
        let mut start = Map::new();
        for (key, value) in [
            ("command", json!(command)),
            ("is_jailed", json!(true)),
            ("id", opts[id].clone()),
            ("stdin", opts.get("stdin").cloned().unwrap_or_default()),
            ("is_tty", opts.get("is_tty").cloned().unwrap_or_default()),
            (
                "is_stdin_open",
                opts.get("is_stdin_open").cloned().unwrap_or_default(),
            ),
            (
                "timeout",
                opts.get("timeout_ms")
                    .and_then(Value::as_u64)
                    .map_or(Value::Null, |ms| {
                        json!(std::time::Duration::from_millis(ms).as_secs_f64())
                    }),
            ),
        ] {
            if !value.is_null() {
                start.insert(key.to_owned(), value);
            }
        }
        let start: ShellStart = serde_json::from_value(Value::Object(start))
            .ok()
            .filter(ShellStart::is_valid)
            .ok_or("Check the Shell options.")?;
        let mut row = self
            .call(ShellCall::Start(start), cancel)
            .map_err(message)?;
        if wait > 0 && row["status"] == "running" {
            let id = row["id"]
                .as_str()
                .ok_or_else(|| "No Shell task ID.".to_owned())?;
            row = self
                .call(
                    ShellCall::Read {
                        id: id.into(),
                        wait_ms: wait,
                    },
                    cancel,
                )
                .map_err(message)?;
        }
        Ok(row)
    }

    pub fn service(
        &self,
        access: &Access,
        service: &str,
        payload: &Value,
        cancel: &CallbackCancel,
    ) -> Result<Value, String> {
        if service == "shell" {
            let Some([command, opts]) = payload.as_array().map(Vec::as_slice) else {
                return Err("Give a shell command and absolute paths for shell grants.".into());
            };
            let command = self.command(access, command)?;
            check_opts(opts, &["cwd", "read_write", "read_only", "env"])?;
            let row = self.run(
                command,
                opts,
                "shell_id",
                opts["wait_ms"].as_u64().unwrap_or_default().min(30_000),
                cancel,
            )?;
            return Ok(service_shape(row));
        }
        if service == "process" {
            let Some([vector, options]) = payload.as_array().map(Vec::as_slice) else {
                return Err("Give a command argument vector and an options map.".into());
            };
            let (raw, args) = vector
                .as_array()
                .filter(|args| args.len() <= 256)
                .and_then(|args| args.split_first())
                .ok_or("Give a command argument vector and an options map.")?;
            let raw = raw.as_str().ok_or("Give an executable name.")?;
            let name = Path::new(raw)
                .file_name()
                .and_then(|part| part.to_str())
                .ok_or("Give an executable name.")?;
            let path = access.program(name)?;
            let args = args
                .iter()
                .map(|arg| {
                    arg.as_str()
                        .filter(|text| !text.contains('\0'))
                        .map(str::to_owned)
                        .ok_or("Give literal command arguments.")
                })
                .collect::<Result<Vec<_>, _>>()?;
            let command = invocation(path, &args, cfg!(windows));
            check_opts(options, &["dir", "env"])?;
            let wait = options["timeout_ms"]
                .as_u64()
                .filter(|value| *value > 0)
                .unwrap_or(30_000)
                .min(600_000);
            let row = self.run(
                command,
                &json!({"timeout_ms":wait}),
                "shell_id",
                wait,
                cancel,
            )?;
            let mut row = service_shape(row);
            row["command"] = vector.clone();
            return Ok(row);
        }
        let id = if service == "shell-list" {
            ""
        } else if matches!(service, "shell-wait" | "shell-logs" | "shell-send") {
            payload[0].as_str().ok_or("Use a Shell task ID.")?
        } else {
            payload.as_str().ok_or("Use a Shell task ID.")?
        };
        let resolve = || {
            self.call(
                ShellCall::Read {
                    id: id.into(),
                    wait_ms: 0,
                },
                cancel,
            )
            .map_err(message)
            .and_then(|value| {
                value["id"]
                    .as_str()
                    .map(str::to_owned)
                    .ok_or("No Shell task ID.".into())
            })
        };
        let result = match service {
            "shell-list" => {
                return self
                    .call(ShellCall::List, cancel)
                    .map_err(message)
                    .map(|mut row| {
                        Value::Array(
                            row["shell"]
                                .as_array_mut()
                                .into_iter()
                                .flatten()
                                .map(|value| service_shape(value.take()))
                                .collect(),
                        )
                    });
            }
            "shell-attach" => self
                .call(
                    ShellCall::Read {
                        id: id.into(),
                        wait_ms: 0,
                    },
                    cancel,
                )
                .map(|value| {
                    if value["status"] == "running" {
                        value
                    } else {
                        Value::Null
                    }
                }),
            "shell-wait" => self.call(
                ShellCall::Read {
                    id: id.into(),
                    wait_ms: seconds(&payload[1]),
                },
                cancel,
            ),
            "shell-logs" => {
                return self
                    .call(
                        ShellCall::Logs {
                            id: resolve()?,
                            options: payload[1].as_object().cloned().unwrap_or_default(),
                        },
                        cancel,
                    )
                    .map_err(message);
            }
            "shell-send" => {
                return self
                    .call(
                        ShellCall::input(resolve()?, &payload[1])
                            .ok_or("Give valid Shell input.")?,
                        cancel,
                    )
                    .map_err(message);
            }
            "shell-cancel" => {
                return Ok(json!(resolve().is_ok_and(|id| {
                    self.call(ShellCall::Stop { id }, cancel).is_ok()
                })));
            }
            _ => return Err("This Shell operation is not available.".into()),
        };
        if service == "shell-attach" && result.as_ref().is_err_and(|error| error.status == 404) {
            return Ok(Value::Null);
        }
        result.map(service_shape).map_err(message)
    }

    pub fn route(
        &self,
        access: &Access,
        payload: &Value,
        cancel: &CallbackCancel,
    ) -> Result<Value, String> {
        let path = payload["route"].as_str().ok_or("Use a Shell route.")?;
        let (session, tail) = path
            .strip_prefix("/v1/sessions/")
            .and_then(|path| path.split_once('/'))
            .ok_or("Use a Shell route.")?;
        if session != self.session || session.is_empty() {
            return Ok(sdk_response(Err(problem(
                403,
                "forbidden-session",
                "Use the extension's bound session.",
            ))));
        }
        let method = payload["method"]
            .as_str()
            .unwrap_or_default()
            .to_ascii_uppercase();
        let body = || {
            payload
                .get("body")
                .cloned()
                .or_else(|| {
                    payload["body_json"]
                        .as_str()
                        .and_then(|text| serde_json::from_str(text).ok())
                })
                .unwrap_or_default()
        };
        if method == "POST" && matches!(tail, "shell" | "bash") {
            let body = body();
            let command = self.command(access, &body["command"])?;
            check_opts(&body, &["cwd", "env"])?;
            if let Err(error) = writable_paths(&self.writable, &body) {
                return Ok(sdk_response(Err(error)));
            }
            return self
                .run(command, &body, "id", 0, cancel)
                .map(|row| sdk_response(Ok((200, row))));
        }
        let query = |name: &str| {
            payload["query"]
                .as_str()
                .unwrap_or_default()
                .split('&')
                .filter_map(|pair| pair.split_once('='))
                .find_map(|(key, value)| (key == name).then(|| value.to_owned()))
        };
        let call = match ShellCall::route(&method, tail, query, || {
            let body = body();
            Ok(if body.is_null() { json!({}) } else { body })
        }) {
            Ok(call) => call,
            Err(error) => return Ok(sdk_response(Err(error))),
        };
        Ok(sdk_response(self.call(call, cancel).map(|row| (200, row))))
    }

    pub(super) fn command(&self, access: &Access, value: &Value) -> Result<String, String> {
        let command = value
            .as_str()
            .filter(|text| {
                !text.is_empty() && text.len() <= 4096 && !text.contains(['\n', '\r', '\0'])
            })
            .ok_or("Give a short, single shell command for the loose extension.")?;
        checked_shell(command, cfg!(windows), |name| {
            access.program(name).map(str::to_owned)
        })
    }
}

fn message(error: ApiError) -> String {
    error.envelope()["error"]["message"]
        .as_str()
        .unwrap_or("The Shell request failed.")
        .into()
}

fn problem(status: u16, code: &'static str, message: &'static str) -> ApiError {
    ApiError::new(status, code, message).public(message)
}

fn service_shape(mut value: Value) -> Value {
    if let Some(fields) = value.as_object_mut() {
        if let Some(name) = fields.remove("name") {
            fields.insert("id".into(), name);
        }
        fields.remove("session_id");
    }
    value
}

/// Accept `allow_read_write` only for a jailed shell and only under a root that the worker
/// can already write: its scratch or a declared read-write grant.
fn writable_paths(roots: &[PathBuf], body: &Value) -> Result<Vec<PathBuf>, ApiError> {
    let denied = || {
        problem(
            403,
            "permission-denied",
            "The SDK caller does not have permission for this operation.",
        )
    };
    let paths = match &body["allow_read_write"] {
        Value::Null => return Ok(vec![]),
        Value::Array(paths) if paths.is_empty() => return Ok(vec![]),
        Value::Array(paths) => paths,
        _ => return Err(denied()),
    };
    if body["is_jailed"] != true {
        return Err(denied());
    }
    paths
        .iter()
        .map(|path| {
            let path = Path::new(path.as_str().ok_or_else(denied)?);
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

fn check_opts(opts: &Value, denied: &[&str]) -> Result<(), String> {
    let present = |value: &Value| match value {
        Value::Null => false,
        Value::Array(items) => !items.is_empty(),
        Value::Object(fields) => !fields.is_empty(),
        Value::String(value) => !value.is_empty(),
        _ => true,
    };
    if !opts.is_object() || denied.iter().any(|key| present(&opts[*key])) {
        return Err("A loose extension shell uses only the worker's declared grants.".into());
    }
    Ok(())
}

fn seconds(seconds: &Value) -> u64 {
    (seconds.as_f64().unwrap_or_default().clamp(0.0, 30.0) * 1000.0) as u64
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
            writable_paths(
                &roots,
                &json!({"is_jailed": jailed, "allow_read_write": paths}),
            )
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
            assert_eq!(error.envelope()["error"]["type"], "permission-denied");
        }
        assert!(writable_paths(&roots, &json!({"allow_read_write": []})).is_ok());
    }
}
