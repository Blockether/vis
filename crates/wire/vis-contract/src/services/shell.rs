//! The shell services: start a process, act on one and look which of them ended. `vis-gen` writes
//! what a worker sends and gets. A model writes many of these options itself, so each reader here
//! says which one is wrong.

use super::{Error, arguments::into_text};
use crate::base64::base64_decode;
use crate::keyed::{self, Fault};
use crate::open::Object;
use crate::{
    foreign,
    shell::{
        ByteRange, LaunchOp, LaunchOptions, ListedShell, LostShell, MAX_LAUNCH_OPS, SettledShells,
        ShellListOptions, ShellName, ShellOperation, ShellOperationGet, ShellOperationRemove,
        ShellOperationWord, ShellResult, ShellSend, ShellStart, ShellStartRequest, ShellState,
        ShellText, ShellWaitRequest, Stdin, StreamBytes, TaskHandle,
    },
};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::{collections::BTreeMap, time::Duration};

/// The most descriptors that a launch passes to its process.
pub const MAX_PASS_FDS: usize = 64;
/// The most bytes of one binary read or write.
pub const STREAM_CHUNK: usize = 64 * 1024;
/// The most shells of one wait.
const MAX_HANDLES: usize = 64;
/// The longest wait of one call.
pub const WAIT_MAX: Duration = Duration::from_secs(super::SHELL_WAIT_SECONDS);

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

/// What to run.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct Launch {
    pub command: String,
    pub mode: ShellMode,
    pub args: Vec<String>,
    pub id: Option<String>,
    pub cwd: Option<String>,
    pub env: BTreeMap<String, EnvValue>,
    pub environment: ShellEnvironment,
    pub session: ShellSession,
    pub stdin: Option<Vec<u8>>,
    pub is_tty: bool,
    pub is_stdin_open: bool,
    pub timeout_ms: Option<u64>,
    pub launch_ops: Vec<LaunchOp>,
    pub pass_fds: Vec<i32>,
    /// Extra writable paths that a jailed extension asks for.
    pub allow_read_write: Vec<String>,
}

/// One variable of a launch.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum EnvValue {
    /// Take the variable away.
    Unset,
    Text(String),
    /// The host finds the value.
    From(EnvSource),
}

/// Where the host finds the value of a variable.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum EnvSource {
    Env(String),
    Dotenv(String),
    Keychain {
        name: String,
        account: Option<String>,
    },
    Command(Vec<String>),
}

impl EnvSource {
    /// The key that names the source in a call.
    pub const fn name(&self) -> &'static str {
        match self {
            Self::Env(_) => "env",
            Self::Dotenv(_) => "dotenv",
            Self::Keychain { .. } => "keychain",
            Self::Command(_) => "command",
        }
    }
}

/// The map that names a source. Exactly one key says where, and `account` goes with `keychain`.
#[derive(Default, Deserialize)]
#[serde(default, deny_unknown_fields)]
struct SourceArguments {
    #[serde(deserialize_with = "foreign::given")]
    env: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    dotenv: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    keychain: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    command: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    literal: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    account: Option<Value>,
}

fn scalar(value: Value) -> Option<String> {
    match value {
        Value::String(text) => Some(text),
        Value::Number(_) | Value::Bool(_) => Some(value.to_string()),
        Value::Null | Value::Array(_) | Value::Object(_) => None,
    }
}

impl EnvValue {
    fn read(value: Value) -> Result<Self, String> {
        match value {
            Value::Null => Ok(Self::Unset),
            Value::Array(_) => {
                Err("value must be a string, number, boolean, source map, or null.".into())
            }
            Value::Object(source) => Self::named(source),
            Value::String(_) | Value::Number(_) | Value::Bool(_) => {
                Ok(scalar(value).map_or(Self::Unset, Self::Text))
            }
        }
    }

    /// The value of a map that names its source, as a call and `environment:` write it.
    ///
    /// # Errors
    /// The map does not name exactly one source, or its value has another type.
    pub fn named(source: Object) -> Result<Self, String> {
        let one = "a map value must name its source: exactly one of env, dotenv, keychain, command, or literal.";
        let source = SourceArguments::deserialize(source).map_err(|_| one)?;
        let invalid = |name: &str| format!("invalid {name} source value.");
        let word = |name: &str, value: Value| {
            into_text(value)
                .filter(|text| !text.trim().is_empty())
                .ok_or_else(|| invalid(name))
        };
        let SourceArguments {
            env,
            dotenv,
            keychain,
            command,
            literal,
            account,
        } = source;
        let from = match (env, dotenv, keychain, command, literal, account) {
            (Some(name), None, None, None, None, None) => EnvSource::Env(word("env", name)?),
            (None, Some(name), None, None, None, None) => EnvSource::Dotenv(word("dotenv", name)?),
            (None, None, Some(name), None, None, account) => {
                let account = account.filter(|account| !account.is_null()).map(into_text);
                EnvSource::Keychain {
                    name: word("keychain", name)?,
                    account: account
                        .map(|account| account.ok_or_else(|| invalid("keychain")))
                        .transpose()?,
                }
            }
            (None, None, None, Some(argv), None, None) => EnvSource::Command(argv_of(argv)?),
            (None, None, None, None, Some(value), None) => {
                return scalar(value)
                    .map(Self::Text)
                    .ok_or_else(|| invalid("literal"));
            }
            _ => return Err(one.into()),
        };
        Ok(Self::From(from))
    }
}

/// The words of a `command` source.
fn argv_of(argv: Value) -> Result<Vec<String>, String> {
    let hint = if argv.is_string() {
        ", not a shell string"
    } else {
        ""
    };
    serde_json::from_value::<Vec<String>>(argv)
        .ok()
        .filter(|words| !words.is_empty() && words.iter().all(|word| !word.trim().is_empty()))
        .ok_or_else(|| {
            format!("command source must be a non-empty argv list of non-blank strings{hint}.")
        })
}

fn env(values: Object) -> Result<BTreeMap<String, EnvValue>, Error> {
    let read = |(key, value): (String, Value)| match EnvValue::read(value) {
        Ok(value) => Ok((key, value)),
        Err(reason) => Err(Error::tool(format!("env {}: {reason}", key.trim()))),
    };
    values.into_iter().map(read).collect()
}

/// A key that no option has, as JSON writes it.
fn unknown(what: &str, key: &str) -> Error {
    Error::tool(format!("Unknown {what} {}.", Value::from(key)))
}

/// An option of a start whose value has another shape.
fn invalid(key: &str) -> Error {
    Error::tool(format!("Invalid value for bash `{key}`."))
}

fn filled(text: Option<String>) -> Option<String> {
    text.filter(|text| !text.trim().is_empty())
}

fn name(id: Option<String>) -> Option<String> {
    filled(id).map(|id| id.trim().to_owned())
}

fn millis(seconds: f64) -> u64 {
    let limit = Duration::try_from_secs_f64(seconds).unwrap_or(Duration::MAX);
    u64::try_from(limit.as_nanos().div_ceil(1_000_000)).unwrap_or(u64::MAX)
}

/// The first bytes of stdin.
fn stdin(data: Stdin) -> Result<Vec<u8>, Error> {
    match data {
        Stdin::Text(text) => Some(text.into_bytes()),
        Stdin::Object(data) => base64_decode(&data.base64),
    }
    .ok_or_else(bad_stdin)
}

fn bad_stdin() -> Error {
    Error::tool(
        "bash: stdin must be a string or {\"base64\": string}. Use is_tty=True for a terminal.",
    )
}

fn launch_ops(value: Value) -> Result<Vec<LaunchOp>, Error> {
    let steps = match value {
        Value::Null => Vec::new(),
        Value::Array(steps) if steps.len() <= MAX_LAUNCH_OPS => steps,
        Value::Bool(_)
        | Value::Number(_)
        | Value::String(_)
        | Value::Array(_)
        | Value::Object(_) => {
            return Err(Error::tool(format!(
                "bash: launch_ops must be a list of at most {MAX_LAUNCH_OPS} steps."
            )));
        }
    };
    let step = |step: Value| {
        LaunchOp::deserialize(&step)
            .ok()
            .filter(LaunchOp::is_valid)
            .ok_or_else(|| Error::tool(format!("bash: invalid launch step {step}.")))
    };
    steps.into_iter().map(step).collect()
}

/// Child descriptor numbers: ascending, unique, 3 or more, at most 64.
fn pass_fds(fds: Vec<u64>) -> Result<Vec<i32>, Error> {
    let fds: Option<Vec<i32>> = fds.into_iter().map(|fd| i32::try_from(fd).ok()).collect();
    let is_valid = |fds: &Vec<i32>| {
        fds.len() <= MAX_PASS_FDS
            && fds.first().is_none_or(|fd| *fd >= 3)
            && fds.is_sorted_by(|a, b| a < b)
    };
    fds.filter(is_valid).ok_or_else(bad_descriptors)
}

fn bad_descriptors() -> Error {
    Error::tool(format!(
        "bash: pass_fds must be at most {MAX_PASS_FDS} ascending, unique descriptor numbers of 3 or more."
    ))
}

/// The program and its words, without a shell.
fn program(argv: Vec<String>) -> Result<(String, Vec<String>), Error> {
    let has_nul = argv.iter().any(|word| word.contains('\0'));
    let mut words = argv.into_iter();
    let program = words.next().filter(|_| !has_nul).ok_or_else(|| {
        Error::tool("argv must contain strings without NUL bytes and a program name.")
    })?;
    Ok((program, words.collect()))
}

/// What to change in a start that does not read.
fn wrong_start(fault: Fault) -> Error {
    let key = match fault {
        Fault::Unknown(key) => return unknown("bash option", &key),
        Fault::Wrong(key) => key,
        Fault::Missing(_) | Fault::Other(_) => return no_options(),
    };
    match key.as_str() {
        "options" => no_options(),
        "argv" => Error::tool("argv must be a nonempty array of strings."),
        "stdin" => bad_stdin(),
        "pass_fds" => bad_descriptors(),
        "inherit_env" | "start_new_session" => {
            Error::tool(format!("bash: {key} must be a boolean."))
        }
        key => invalid(key),
    }
}

fn no_options() -> Error {
    Error::tool("Supply shell options. Use the wait service to wait for exit.")
}

impl Launch {
    const fn inherit(&mut self, inherit: bool) {
        self.environment = if inherit {
            ShellEnvironment::Inherit
        } else {
            ShellEnvironment::Replace
        };
    }

    const fn separate(&mut self, separate: bool) {
        self.session = if separate {
            ShellSession::New
        } else {
            ShellSession::Default
        };
    }

    /// The start that a worker asks for.
    pub(super) fn read(arguments: &Object) -> Result<Self, Error> {
        let ShellStartRequest { options } = keyed::read(arguments).map_err(wrong_start)?;
        let LaunchOptions {
            command,
            argv,
            args,
            id,
            cwd,
            env: variables,
            inherit_env,
            start_new_session,
            launch_ops: steps,
            pass_fds: descriptors,
            stdin: data,
            is_stdin_open,
            is_tty,
            timeout,
        } = options;
        let (mode, command, args) = if let Some(argv) = argv {
            if command.is_some() || !args.is_absent() || !id.is_absent() {
                return Err(Error::tool(
                    "argv starts a new process and takes no command, args or id.",
                ));
            }
            let (program, words) = program(argv)?;
            (ShellMode::Program, program, words)
        } else {
            let args = args.into_value().unwrap_or_default();
            (ShellMode::Script, command.unwrap_or_default(), args)
        };
        let timeout = timeout.into_value();
        if timeout.is_some_and(|n| !n.is_finite() || n <= 0.0) {
            return Err(invalid("timeout"));
        }
        let mut launch = Self {
            command,
            mode,
            args,
            id: name(id.into_value()),
            cwd: filled(cwd.into_value()),
            env: env(variables.into_value().unwrap_or_default())?,
            stdin: data.into_value().map(stdin).transpose()?,
            is_tty: is_tty.into_value().unwrap_or_default(),
            is_stdin_open: is_stdin_open.into_value().unwrap_or_default(),
            timeout_ms: timeout.map(millis),
            launch_ops: launch_ops(steps.into_value().unwrap_or_default())?,
            pass_fds: pass_fds(descriptors.into_value().unwrap_or_default())?,
            ..Self::default()
        };
        launch.inherit(inherit_env.unwrap_or(true));
        launch.separate(start_new_session.unwrap_or_default());
        launch.checked()
    }

    /// The rules between the options.
    fn checked(self) -> Result<Self, Error> {
        if self.is_tty && self.launch_ops.contains(&LaunchOp::Setpgid {}) {
            return Err(Error::tool(
                "bash: setpgid cannot run with is_tty; a terminal gets its own session.",
            ));
        }
        if self.command.trim().is_empty() {
            return Err(Error::tool("A shell command is required."));
        }
        Ok(self)
    }

    /// The request of an SDK route. The reader of the route checked its bounds.
    ///
    /// # Errors
    /// An option does not fit the others.
    pub fn sdk(start: ShellStart) -> Result<Self, Error> {
        let ShellStart {
            command,
            id,
            cwd,
            env,
            stdin: data,
            is_tty,
            is_stdin_open,
            is_jailed,
            args,
            allow_read_write,
            timeout,
            inherit_env,
            start_new_session,
            launch_ops,
        } = start;
        if !is_jailed && !allow_read_write.is_empty() {
            return Err(unknown("bash option", "allow_read_write"));
        }
        let env = env.unwrap_or_default().into_iter();
        let mut launch = Self {
            command,
            args,
            id: name(id),
            cwd: filled(cwd),
            env: env
                .map(|(key, value)| (key, value.map_or(EnvValue::Unset, EnvValue::Text)))
                .collect(),
            stdin: data.map(stdin).transpose()?,
            is_tty,
            is_stdin_open,
            timeout_ms: timeout.map(millis),
            launch_ops,
            allow_read_write,
            ..Self::default()
        };
        launch.inherit(inherit_env);
        launch.separate(start_new_session);
        launch.checked()
    }
}

/// What is wrong with an operation that does not read. Its word says which options it takes.
fn wrong_operation(arguments: &Object) -> Error {
    use ShellOperationWord as Word;
    #[derive(Default, Deserialize)]
    #[serde(default)]
    struct Parts {
        #[serde(deserialize_with = "foreign::filled")]
        operation: Option<String>,
        handle: Option<Value>,
        #[serde(deserialize_with = "foreign::object")]
        options: Object,
    }
    let Parts {
        operation,
        handle,
        options,
    } = foreign::view(arguments);
    let word = operation.as_deref().and_then(Word::from_wire);
    let Some(handle) = handle else {
        return match word {
            Some(Word::List) => {
                wrong_list(keyed::read::<ShellListOptions>(&options).err().as_ref())
            }
            Some(Word::Get | Word::Remove) => wrong_name(keyed::read::<ShellName>(&options).err()),
            _ => Error::tool("Name a shell operation: list, get or remove."),
        };
    };
    if TaskHandle::deserialize(&handle).is_err() {
        return Error::tool("The bash handle does not belong to this session.");
    }
    match word {
        Some(Word::ReadText) => Error::tool("Name a stream, stdout or stderr, and a byte offset."),
        Some(Word::ReadBytes) => match keyed::read::<ByteRange>(&options) {
            Err(Fault::Wrong(key)) if key == "stream" => bad_stream(),
            Err(Fault::Missing("stream")) => bad_stream(),
            _ => bad_offset(),
        },
        Some(Word::Send) => wrong_input(keyed::read::<ShellSend>(&options).err()),
        _ => Error::tool("Unknown shell handle operation."),
    }
}

fn wrong_list(fault: Option<&Fault>) -> Error {
    let rule = match fault {
        Some(Fault::Unknown(key)) => return unknown("shell list option", key),
        Some(Fault::Wrong(key)) => match key.as_str() {
            "status" => "status must be running or finished",
            "summary" => "summary must be boolean",
            "offset" => "offset must be a nonnegative integer",
            _ => "limit must be a positive integer",
        },
        _ => "list takes an object of options",
    };
    Error::tool(format!("Shell {rule}."))
}

fn wrong_name(fault: Option<Fault>) -> Error {
    if let Some(Fault::Unknown(key)) = fault {
        return unknown("shell option", &key);
    }
    Error::tool("Name one shell id, for example {\"id\":\"p307\"}.")
}

fn wrong_input(fault: Option<Fault>) -> Error {
    match fault {
        Some(Fault::Unknown(key)) => unknown("shell input option", &key),
        Some(Fault::Wrong(key)) if key == "text" => Error::tool("bash `text` must be a string."),
        Some(Fault::Wrong(key)) if key == "is_enter" || key == "is_last" => {
            Error::tool(format!("bash `{key}` must be a bool."))
        }
        _ => bad_data(),
    }
}

fn bad_stream() -> Error {
    Error::tool("Name a stream: stdout, stderr or out.")
}

pub fn bad_offset() -> Error {
    Error::tool("Give a byte offset within the stream.")
}

fn bad_data() -> Error {
    Error::tool("Give at most 64 KiB of base64-encoded stdin data.")
}

impl ShellOperation {
    pub(super) fn read(arguments: &Object) -> Result<Self, Error> {
        let operation = keyed::read(arguments).map_err(|_| wrong_operation(arguments))?;
        // The rules that a type cannot say.
        match &operation {
            Self::List(list)
                if list
                    .options
                    .as_ref()
                    .is_some_and(|given| given.limit == Some(0)) =>
            {
                Err(wrong_list(Some(&Fault::Wrong("limit".to_owned()))))
            }
            Self::Get(ShellOperationGet { options })
            | Self::Remove(ShellOperationRemove { options })
                if options.id.is_empty() =>
            {
                Err(wrong_name(None))
            }
            Self::List(_)
            | Self::Get(_)
            | Self::Remove(_)
            | Self::Snapshot(_)
            | Self::Cancel(_)
            | Self::ReadText(_)
            | Self::ReadBytes(_)
            | Self::Send(_) => Ok(operation),
        }
    }
}

/// Input for a running process.
#[derive(Clone, Debug, Eq, PartialEq)]
#[expect(
    clippy::struct_excessive_bools,
    reason = "each flag is an option of the call"
)]
pub struct Input {
    pub data: Vec<u8>,
    /// The data is text: a person can read its keys.
    pub is_text: bool,
    /// Press Enter after a text.
    pub is_enter: bool,
    /// Close stdin after the data.
    pub is_last: bool,
}

impl Input {
    pub fn text(text: String, is_enter: bool, is_last: bool) -> Self {
        Self {
            data: text.into_bytes(),
            is_text: true,
            is_enter,
            is_last,
        }
    }
}

impl TryFrom<ShellSend> for Input {
    type Error = Error;

    fn try_from(sent: ShellSend) -> Result<Self, Error> {
        let ShellSend {
            text,
            data,
            is_enter,
            is_last,
        } = sent;
        let is_enter = is_enter.unwrap_or(data.is_none());
        let is_last = is_last.unwrap_or_default();
        let Some(data) = data else {
            return Ok(Self::text(text.unwrap_or_default(), is_enter, is_last));
        };
        if text.is_some() {
            return Err(Error::tool("Give either text or data, not both."));
        }
        if is_enter {
            return Err(Error::tool("Binary data cannot use is_enter."));
        }
        let most = STREAM_CHUNK.div_ceil(3).saturating_mul(4);
        let data = Some(data.base64)
            .filter(|data| data.len() <= most)
            .and_then(|data| base64_decode(&data))
            .filter(|data| data.len() <= STREAM_CHUNK)
            .ok_or_else(bad_data)?;
        Ok(Self {
            data,
            is_text: false,
            is_enter,
            is_last,
        })
    }
}

/// Wait until the first of some shells ends.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct ShellWait {
    pub handles: Vec<TaskHandle>,
    /// Zero looks at the shells once.
    pub timeout: Duration,
    /// A new message of the user ends the wait.
    pub is_steerable: bool,
}

impl ShellWait {
    /// # Errors
    /// An argument is not in its bounds, or a handle is not one of a shell.
    pub fn read(arguments: &Object) -> Result<Self, Error> {
        let ShellWaitRequest {
            handles,
            timeout,
            steerable,
        } = keyed::read(arguments).map_err(wrong_wait)?;
        let timeout = timeout.into_value().unwrap_or_default();
        if !(0.0..=WAIT_MAX.as_secs_f64()).contains(&timeout) {
            return Err(bad_timeout());
        }
        if !(1..=MAX_HANDLES).contains(&handles.len()) {
            return Err(one_to_64());
        }
        Ok(Self {
            handles,
            timeout: Duration::from_secs_f64(timeout),
            is_steerable: steerable.unwrap_or_default(),
        })
    }
}

fn wrong_wait(fault: Fault) -> Error {
    match fault {
        Fault::Unknown(key) => unknown("shell wait option", &key),
        Fault::Wrong(key) if key == "timeout" => bad_timeout(),
        Fault::Wrong(key) if key == "steerable" => {
            Error::tool("bash wait: steerable takes true or false.")
        }
        Fault::Wrong(_) | Fault::Missing(_) | Fault::Other(_) => one_to_64(),
    }
}

fn bad_timeout() -> Error {
    Error::tool(
        "bash wait: timeout takes a number of seconds from 0 to 1800. Leave it out to look at the shells once.",
    )
}

fn one_to_64() -> Error {
    Error::tool(format!("Give one to {MAX_HANDLES} shell handles."))
}

/// What a shell service answers.
#[derive(Clone, Debug, Serialize)]
#[serde(untagged)]
pub enum ShellAnswer {
    Task(ShellTask),
    Ids(Vec<String>),
    List(Vec<ListedShell>),
    Is(bool),
    State(ShellState),
    Text(ShellText),
    Bytes(StreamBytes),
    Sent(Box<ShellResult>),
    Settled(SettledShells),
}

/// A shell with the handle for more calls. It stands here by hand: the two snapshots share the
/// field that tells them apart, and the host has a type for each.
#[derive(Clone, Debug, Serialize)]
pub struct ShellTask {
    pub snapshot: Snapshot,
    pub id: String,
    /// The call that started it, for display.
    pub name: String,
    pub token: String,
}

#[derive(Clone, Debug, Serialize)]
#[serde(untagged)]
pub enum Snapshot {
    Process(Box<ShellResult>),
    Lost(LostShell),
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::shell::{ByteStream, ListedStatus, ShellOperationReadBytes, ShellOperationSnapshot};
    use core::fmt;
    use serde_json::json;

    fn object(value: Value) -> Object {
        let Value::Object(fields) = value else {
            panic!("arguments have names");
        };
        fields
    }

    fn launch(options: Value) -> Result<Launch, Error> {
        Launch::read(&object(json!({"options":options})))
    }

    #[test]
    fn a_script_and_a_program_are_two_ways_to_start() {
        let script =
            launch(json!({"command":"ls","args":["a"],"id":" x ","cwd":" ","timeout":0.5}));
        let script = script.unwrap();
        assert_eq!(
            (script.mode, script.id.as_deref()),
            (ShellMode::Script, Some("x"))
        );
        assert_eq!((script.cwd, script.timeout_ms), (None, Some(500)));
        let program = launch(json!({"argv":["ls","-l"],"inherit_env":false})).unwrap();
        assert_eq!(
            (program.command.as_str(), program.args),
            ("ls", vec!["-l".into()])
        );
        assert_eq!(program.mode, ShellMode::Program);
        assert_eq!(program.environment, ShellEnvironment::Replace);
    }

    #[test]
    fn a_wrong_start_says_what_to_change() {
        for (options, message) in [
            (json!(null), "Supply shell options."),
            (
                json!({"command":"ls","wait":1}),
                "Unknown bash option \"wait\".",
            ),
            (json!({"command":" "}), "A shell command is required."),
            (
                json!({"command":"ls","nope":1}),
                "Unknown bash option \"nope\".",
            ),
            (json!({"command":1}), "Invalid value for bash `command`."),
            (
                json!({"command":"ls","timeout":0}),
                "Invalid value for bash `timeout`.",
            ),
            (
                json!({"command":"ls","inherit_env":null}),
                "bash: inherit_env must be a boolean.",
            ),
            (json!({"argv":[]}), "argv must contain strings"),
            (json!({"argv":["a\0"]}), "argv must contain strings"),
            (json!({"argv":"ls"}), "argv must be a nonempty array"),
            (json!({"argv":["ls",1]}), "argv must be a nonempty array"),
            (
                json!({"argv":["ls"],"command":"ls"}),
                "argv starts a new process",
            ),
            (
                json!({"command":"ls","env":[]}),
                "Invalid value for bash `env`.",
            ),
            (json!({"command":"ls","stdin":1}), "bash: stdin must be"),
            (
                json!({"command":"ls","pass_fds":[2]}),
                "bash: pass_fds must be",
            ),
            (
                json!({"command":"ls","pass_fds":["3"]}),
                "bash: pass_fds must be",
            ),
            (
                json!({"command":"ls","launch_ops":{}}),
                "bash: launch_ops must be a list",
            ),
            (
                json!({"command":"ls","launch_ops":[{"op":"fork"}]}),
                "bash: invalid launch step",
            ),
            (
                json!({"command":"ls","is_tty":true,"launch_ops":[{"op":"setpgid"}]}),
                "bash: setpgid",
            ),
        ] {
            let error = launch(options.clone()).unwrap_err();
            assert!(error.message.starts_with(message), "{options}: {error}");
        }
    }

    #[test]
    fn a_variable_is_a_text_or_names_its_source() {
        let env = |env| launch(json!({"command":"ls","env":env})).map(|launch| launch.env);
        let read = env(json!({"A":"a","B":2,"C":true,"D":null,"E":{"literal":3},
            "F":{"keychain":"k","account":null},"G":{"command":["gh","auth"]}}))
        .unwrap();
        let text = |text: &str| EnvValue::Text(text.into());
        let keychain = EnvSource::Keychain {
            name: "k".into(),
            account: None,
        };
        let command = EnvSource::Command(vec!["gh".into(), "auth".into()]);
        assert_eq!(
            read.into_values().collect::<Vec<_>>(),
            [
                text("a"),
                text("2"),
                text("true"),
                EnvValue::Unset,
                text("3"),
                EnvValue::From(keychain),
                EnvValue::From(command),
            ]
        );
        for (value, message) in [
            (json!([]), "env X: value must be"),
            (json!({}), "env X: a map value must name its source"),
            (
                json!({"env":"A","dotenv":"B"}),
                "env X: a map value must name its source",
            ),
            (
                json!({"env":"A","account":"B"}),
                "env X: a map value must name its source",
            ),
            (json!({"env":" "}), "env X: invalid env source value."),
            (
                json!({"literal":null}),
                "env X: invalid literal source value.",
            ),
            (
                json!({"command":"gh auth"}),
                "env X: command source must be a non-empty argv list of non-blank strings, not a shell string.",
            ),
            (
                json!({"command":[]}),
                "env X: command source must be a non-empty argv list of non-blank strings.",
            ),
        ] {
            let error = env(json!({"X":value})).unwrap_err();
            assert!(error.message.starts_with(message), "{value}: {error}");
        }
    }

    /// Each of these texts begins the error of `read`.
    fn refuses<T: fmt::Debug>(read: impl Fn(Object) -> Result<T, Error>, rows: &[(Value, &str)]) {
        for (given, message) in rows {
            let error = read(object(given.clone())).unwrap_err();
            assert!(error.message.starts_with(message), "{given}: {error}");
        }
    }

    #[test]
    fn a_start_takes_null_for_an_option_that_it_can_leave_out() {
        let given = json!({"command":"ls","args":null,"id":null,"cwd":null,"env":null,"stdin":null,
            "is_tty":null,"is_stdin_open":null,"timeout":null,"launch_ops":null,"pass_fds":null});
        assert_eq!(launch(given), launch(json!({"command":"ls"})));
    }

    #[test]
    fn an_operation_names_a_shell_by_its_handle_or_its_id() {
        let read = |arguments| ShellOperation::read(&object(arguments));
        let handle = || TaskHandle {
            id: "p1".into(),
            token: "t".into(),
        };
        let sent = json!({"id":"p1","token":"t"});
        assert_eq!(
            read(json!({"operation":"get","options":{"id":"p1"}})),
            Ok(ShellOperation::Get(ShellOperationGet {
                options: ShellName { id: "p1".into() }
            }))
        );
        assert_eq!(
            read(json!({"handle":sent,"operation":"snapshot","options":{}})),
            Ok(ShellOperation::Snapshot(ShellOperationSnapshot {
                options: Some(Object::new()),
                ..ShellOperationSnapshot::new(handle())
            }))
        );
        assert_eq!(
            read(json!({"handle":sent,"operation":"read_bytes",
                "options":{"stream":"out","offset":3}})),
            Ok(ShellOperation::ReadBytes(ShellOperationReadBytes {
                handle: handle(),
                options: ByteRange {
                    stream: ByteStream::Out,
                    offset: 3
                }
            }))
        );
        let on = |operation: &str, options: Value| json!({"handle":sent,"operation":operation,"options":options});
        refuses(
            |arguments| ShellOperation::read(&arguments),
            &[
                (
                    json!({"operation":"snapshot"}),
                    "Name a shell operation: list, get or remove.",
                ),
                (
                    json!({"operation":"get","options":{"name":"x"}}),
                    "Unknown shell option \"name\".",
                ),
                (json!({"operation":"remove"}), "Name one shell id"),
                (
                    json!({"operation":"remove","options":{"id":""}}),
                    "Name one shell id",
                ),
                (
                    json!({"handle":"p1","operation":"cancel"}),
                    "The bash handle does not belong",
                ),
                (on("list", json!({})), "Unknown shell handle operation."),
                (
                    on("read_text", json!({})),
                    "Name a stream, stdout or stderr",
                ),
                (
                    on("read_bytes", json!({"stream":"out"})),
                    "Give a byte offset",
                ),
                (
                    on("read_bytes", json!({"stream":"in","offset":0})),
                    "Name a stream: stdout",
                ),
                (
                    on("read_bytes", json!({"offset":0})),
                    "Name a stream: stdout",
                ),
                (
                    on("send", json!({"text":1})),
                    "bash `text` must be a string.",
                ),
                (
                    on("send", json!({"text":"y","is_enter":1})),
                    "bash `is_enter` must be a bool.",
                ),
                (on("send", json!({"data":null})), "Give at most 64 KiB"),
                (
                    on("send", json!({"enter":true})),
                    "Unknown shell input option \"enter\".",
                ),
            ],
        );
    }

    #[test]
    fn a_list_can_start_at_zero_but_not_have_zero_rows() {
        let list = |options| json!({"operation":"list","options":options});
        let read = |options| match ShellOperation::read(&object(list(options))) {
            Ok(ShellOperation::List(list)) => list.options,
            other => panic!("{other:?}"),
        };
        assert_eq!(
            read(json!({"offset":0,"limit":2,"status":"finished","summary":true})),
            Some(ShellListOptions {
                status: Some(ListedStatus::Finished),
                summary: Some(true),
                offset: Some(0),
                limit: Some(2),
            })
        );
        refuses(
            |arguments| ShellOperation::read(&arguments),
            &[
                (
                    list(json!({"limit":0})),
                    "Shell limit must be a positive integer.",
                ),
                (
                    list(json!({"offset":-1})),
                    "Shell offset must be a nonnegative integer.",
                ),
                (
                    list(json!({"summary":null})),
                    "Shell summary must be boolean.",
                ),
                (
                    list(json!({"status":"gone"})),
                    "Shell status must be running or finished.",
                ),
                (
                    list(json!({"state":"gone"})),
                    "Unknown shell list option \"state\".",
                ),
            ],
        );
    }

    #[test]
    fn input_is_a_text_with_enter_or_plain_bytes() {
        let read = |options: Object| {
            let sent: ShellSend = serde_json::from_value(Value::Object(options)).unwrap();
            Input::try_from(sent)
        };
        assert_eq!(
            read(object(json!({"text":"y"}))),
            Ok(Input::text("y".into(), true, false))
        );
        let closed = read(object(json!({"is_last":true,"is_enter":false})));
        assert_eq!(closed, Ok(Input::text(String::new(), false, true)));
        let bytes = read(object(json!({"data":{"base64":"AAE="}}))).unwrap();
        assert_eq!(
            (bytes.data, bytes.is_text, bytes.is_enter),
            (vec![0, 1], false, false)
        );
        refuses(
            read,
            &[
                (
                    json!({"text":"y","data":{"base64":""}}),
                    "Give either text or data, not both.",
                ),
                (
                    json!({"data":{"base64":""},"is_enter":true}),
                    "Binary data cannot use is_enter.",
                ),
                (json!({"data":{"base64":"?"}}), "Give at most 64 KiB"),
                (
                    json!({"data":{"base64":"A".repeat(87_388)}}),
                    "Give at most 64 KiB",
                ),
            ],
        );
    }

    #[test]
    fn a_wait_has_bounds_and_looks_once_without_a_timeout() {
        let read = |arguments| ShellWait::read(&object(arguments));
        let handle = json!({"id":"p1","token":"t"});
        let wait = read(json!({"handles":[handle],"timeout":null})).unwrap();
        assert_eq!((wait.timeout, wait.is_steerable), (Duration::ZERO, false));
        let long = read(json!({"handles":[handle],"timeout":1.5,"steerable":true})).unwrap();
        assert_eq!(
            (long.timeout, long.is_steerable),
            (Duration::from_millis(1500), true)
        );
        refuses(
            |arguments| ShellWait::read(&arguments),
            &[
                (
                    json!({"handles":[handle],"timeout":1801}),
                    "bash wait: timeout",
                ),
                (
                    json!({"handles":[handle],"timeout":"1"}),
                    "bash wait: timeout",
                ),
                (
                    json!({"handles":[handle],"steerable":null}),
                    "bash wait: steerable",
                ),
                (
                    json!({"handles":[handle],"steerabel":true}),
                    "Unknown shell wait option",
                ),
                (json!({}), "Give one to 64 shell handles."),
                (json!({"handles":[]}), "Give one to 64 shell handles."),
                (
                    json!({"handles":[{"id":"p1"}]}),
                    "Give one to 64 shell handles.",
                ),
            ],
        );
    }
}
