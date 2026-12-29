//! The shell services: start a process, act on one and look which of them ended.

use super::{Error, arguments::into_text};
use crate::runtime::Object;
use serde::{Deserialize, Serialize, de::DeserializeOwned};
use serde_json::Value;
use std::{collections::BTreeMap, time::Duration};
use vis_codec::base64::base64_decode;
use vis_contract::{
    foreign,
    runtime::FileErrorKind,
    shell::{
        Base64, Interpreter, LaunchOp, MAX_LAUNCH_OPS, ShellRange, ShellResult, ShellStart,
        ShellStream, ShellText, Stdin,
    },
};

/// The most descriptors that a launch passes to its process.
pub const MAX_PASS_FDS: usize = 64;
/// The most bytes of one binary read or write.
pub const STREAM_CHUNK: usize = 64 * 1024;
/// The most shells of one wait.
const MAX_HANDLES: usize = 64;
/// The longest wait of one call.
const WAIT_MAX: Duration = Duration::from_secs(1_800);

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

/// Join a running process by its name, or start one.
#[derive(Clone, Debug, PartialEq)]
pub enum Ask {
    Attach(String),
    Start(Box<Launch>),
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
        let from = match source {
            SourceArguments {
                literal: Some(value),
                env: None,
                dotenv: None,
                keychain: None,
                command: None,
                account: None,
            } => {
                return scalar(value)
                    .map(Self::Text)
                    .ok_or_else(|| invalid("literal"));
            }
            SourceArguments {
                env: Some(name),
                dotenv: None,
                keychain: None,
                command: None,
                literal: None,
                account: None,
            } => EnvSource::Env(word("env", name)?),
            SourceArguments {
                dotenv: Some(name),
                env: None,
                keychain: None,
                command: None,
                literal: None,
                account: None,
            } => EnvSource::Dotenv(word("dotenv", name)?),
            SourceArguments {
                keychain: Some(name),
                account,
                env: None,
                dotenv: None,
                command: None,
                literal: None,
            } => {
                let account = account.filter(|account| !account.is_null()).map(into_text);
                EnvSource::Keychain {
                    name: word("keychain", name)?,
                    account: account
                        .map(|account| account.ok_or_else(|| invalid("keychain")))
                        .transpose()?,
                }
            }
            SourceArguments {
                command: Some(argv),
                env: None,
                dotenv: None,
                keychain: None,
                literal: None,
                account: None,
            } => EnvSource::Command(argv_of(argv)?),
            SourceArguments { .. } => return Err(one.into()),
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

/// The value of an option. Null gives `None`.
fn read<T: DeserializeOwned>(key: &str, value: Value) -> Result<Option<T>, Error> {
    serde_json::from_value(value)
        .map_err(|_| Error::tool(format!("Invalid value for bash `{key}`.")))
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

/// The first bytes of stdin. The old modes are refused, so an old caller does not send them
/// as data.
fn stdin(data: Stdin) -> Result<Vec<u8>, Error> {
    match data {
        Stdin::Text(text) if !matches!(text.as_str(), "tty" | "null") => Some(text.into_bytes()),
        Stdin::Text(_) => None,
        Stdin::Base64(data) => base64_decode(&data.base64),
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
fn pass_fds(value: Value) -> Result<Vec<i32>, Error> {
    let is_valid = |fds: &Vec<i32>| {
        fds.len() <= MAX_PASS_FDS
            && fds.first().is_none_or(|fd| *fd >= 3)
            && fds.is_sorted_by(|a, b| a < b)
    };
    serde_json::from_value::<Option<Vec<i32>>>(value)
        .ok()
        .map(Option::unwrap_or_default)
        .filter(is_valid)
        .ok_or_else(|| {
            Error::tool(format!(
                "bash: pass_fds must be at most {MAX_PASS_FDS} ascending, unique descriptor numbers of 3 or more."
            ))
        })
}

/// A flag of a launch. Null is no answer.
fn flag(key: &str, value: &Value) -> Result<bool, Error> {
    value
        .as_bool()
        .ok_or_else(|| Error::tool(format!("bash: {key} must be a boolean.")))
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

    fn set(&mut self, key: &str, value: Value) -> Result<(), Error> {
        match key {
            "command" => self.command = read(key, value)?.unwrap_or_default(),
            "cwd" => self.cwd = filled(read(key, value)?),
            "id" => self.id = name(read(key, value)?),
            "env" => self.env = env(read(key, value)?.unwrap_or_default())?,
            "stdin" => {
                let data: Option<Stdin> = serde_json::from_value(value).map_err(|_| bad_stdin())?;
                self.stdin = data.map(stdin).transpose()?;
            }
            "is_tty" => self.is_tty = read(key, value)?.unwrap_or_default(),
            "is_stdin_open" => self.is_stdin_open = read(key, value)?.unwrap_or_default(),
            "args" => self.args = read(key, value)?.unwrap_or_default(),
            "timeout" => {
                let limit: Option<f64> = read(key, value)?;
                if limit.is_some_and(|n| !n.is_finite() || n <= 0.0) {
                    return Err(Error::tool("Invalid value for bash `timeout`."));
                }
                self.timeout_ms = limit.map(millis);
            }
            "launch_ops" => self.launch_ops = launch_ops(value)?,
            "pass_fds" => self.pass_fds = pass_fds(value)?,
            "inherit_env" => self.inherit(flag(key, &value)?),
            "start_new_session" => self.separate(flag(key, &value)?),
            _ => return Err(unknown("bash option", key)),
        }
        Ok(())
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

/// The options that take part before the launch reads the others.
#[derive(Default, Deserialize)]
#[serde(default)]
struct AskArguments {
    #[serde(deserialize_with = "foreign::given")]
    argv: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    op: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    wait: Option<Value>,
    #[serde(flatten)]
    options: Object,
}

/// The program and its words, without a shell.
fn program(argv: Value) -> Result<(String, Vec<String>), Error> {
    let Value::Array(argv) = argv else {
        return Err(Error::tool("argv must be a nonempty array of strings."));
    };
    let is_word = |word: &String| !word.contains('\0');
    let words: Option<Vec<String>> = argv
        .into_iter()
        .map(|word| into_text(word).filter(is_word))
        .collect();
    let mut words = words.unwrap_or_default().into_iter();
    let program = words.next().ok_or_else(|| {
        Error::tool("argv must contain strings without NUL bytes and a program name.")
    })?;
    Ok((program, words.collect()))
}

impl Ask {
    pub(super) fn read(arguments: Object) -> Result<Self, Error> {
        #[derive(Default, Deserialize)]
        #[serde(default)]
        struct Arguments {
            #[serde(deserialize_with = "foreign::maybe")]
            options: Option<AskArguments>,
        }
        let Arguments { options } = foreign::view(arguments);
        let AskArguments {
            argv, op, options, ..
        } = options
            .filter(|options| options.wait.is_none())
            .ok_or_else(|| {
                Error::tool("Supply shell options. Use the wait service to wait for exit.")
            })?;
        let mut launch = Launch::default();
        if let Some(argv) = argv {
            let is_other = |key: &str| matches!(key, "command" | "args" | "id");
            if op.is_some() || options.keys().any(|key| is_other(key)) {
                return Err(Error::tool(
                    "argv starts a new process and takes no command, args, id or op.",
                ));
            }
            (launch.command, launch.args) = program(argv)?;
            launch.mode = ShellMode::Program;
        } else if let Some(op) = op {
            if op != "attach" {
                return Err(Error::tool(format!(
                    "Unknown bash op {op}; use 'attach' or omit op."
                )));
            }
            return Self::attach(options);
        }
        for (key, value) in options {
            launch.set(&key, value)?;
        }
        Ok(Self::Start(Box::new(launch.checked()?)))
    }

    fn attach(options: Object) -> Result<Self, Error> {
        let mut id = None;
        for (key, value) in options {
            match key.as_str() {
                "id" => id = read(&key, value)?,
                "inherit_env" | "start_new_session" => {
                    return Err(Error::tool(format!("{key} only applies at launch.")));
                }
                _ => return Err(unknown("bash option", &key)),
            }
        }
        name(id)
            .map(Self::Attach)
            .ok_or_else(|| Error::tool("bash op 'attach' requires a non-blank id."))
    }
}

/// The capability of one shell. Other keys of the handle are for display.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq)]
pub struct ShellHandle {
    pub id: String,
    pub token: String,
}

/// Act on the shells of the session.
#[derive(Clone, Debug, PartialEq)]
pub enum ShellOperation {
    List(ListRange),
    Get(String),
    /// Drop a finished shell and its log.
    Remove(String),
    On(ShellHandle, HandleOperation),
}

/// Act on the shell that a handle names.
#[derive(Clone, Debug, PartialEq)]
pub enum HandleOperation {
    Snapshot,
    ReadText(ShellRange),
    ReadBytes(ByteRange),
    Cancel,
    Send(Input),
}

/// Which shells a list gives.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct ListRange {
    pub is_running: Option<bool>,
    pub is_summary: bool,
    pub offset: usize,
    pub limit: usize,
}

impl ListRange {
    fn read(options: Object) -> Result<Self, Error> {
        let mut range = Self {
            is_running: None,
            is_summary: false,
            offset: 0,
            limit: usize::MAX,
        };
        let count = |least: usize, value: &Value| {
            let count = value.as_u64();
            let count = count.map(|n| usize::try_from(n).unwrap_or(usize::MAX));
            count.filter(|n| *n >= least)
        };
        let is_running = |value: &Value| match value.as_str() {
            Some("running") => Some(true),
            Some("finished") => Some(false),
            Some(_) | None => None,
        };
        let wrong = |rule: &str| Error::tool(format!("Shell {rule}."));
        for (key, value) in options {
            match key.as_str() {
                "status" => {
                    let state = is_running(&value);
                    range.is_running =
                        Some(state.ok_or_else(|| wrong("status must be running or finished"))?);
                }
                "summary" => {
                    let flag = value.as_bool();
                    range.is_summary = flag.ok_or_else(|| wrong("summary must be boolean"))?;
                }
                "offset" => {
                    let offset = count(0, &value);
                    range.offset =
                        offset.ok_or_else(|| wrong("offset must be a nonnegative integer"))?;
                }
                "limit" => {
                    let limit = count(1, &value);
                    range.limit = limit.ok_or_else(|| wrong("limit must be a positive integer"))?;
                }
                _ => return Err(unknown("shell list option", &key)),
            }
        }
        Ok(range)
    }
}

/// A stream of the output of a process.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Stream {
    /// Both streams, in the order they came. A command whose stderr goes to stdout has only it.
    Out,
    Stdout,
    Stderr,
}

impl From<ShellStream> for Stream {
    fn from(stream: ShellStream) -> Self {
        match stream {
            ShellStream::Stdout => Self::Stdout,
            ShellStream::Stderr => Self::Stderr,
        }
    }
}

/// One binary window of a stream.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct ByteRange {
    pub stream: Stream,
    pub offset: usize,
}

pub fn bad_offset() -> Error {
    Error::tool("Give a byte offset within the stream.")
}

impl ByteRange {
    fn read(options: Object) -> Result<Self, Error> {
        #[derive(Default, Deserialize)]
        #[serde(default)]
        struct Options {
            #[serde(deserialize_with = "foreign::filled")]
            stream: Option<String>,
            #[serde(deserialize_with = "foreign::count")]
            offset: Option<u64>,
        }
        let Options { stream, offset } = foreign::view(options);
        let stream = match stream.as_deref() {
            Some("out") => Some(Stream::Out),
            Some(name) => ShellStream::from_wire(name).map(Stream::from),
            None => None,
        };
        Ok(Self {
            stream: stream.ok_or_else(|| Error::tool("Name a stream: stdout, stderr or out."))?,
            offset: offset
                .and_then(|offset| usize::try_from(offset).ok())
                .ok_or_else(bad_offset)?,
        })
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

    fn read(options: Object) -> Result<Self, Error> {
        #[derive(Default, Deserialize)]
        #[serde(default)]
        struct Options {
            text: Option<Value>,
            /// Binary data. A null is refused as such data.
            #[serde(deserialize_with = "foreign::given")]
            data: Option<Value>,
            is_enter: Option<Value>,
            /// Another spelling of `is_enter`.
            enter: Option<Value>,
            is_last: Option<Value>,
        }
        let options: Options = foreign::view(options);
        let flag = |key: &str, value: Option<Value>, default| {
            value.map_or(Ok(default), |value| {
                value
                    .as_bool()
                    .ok_or_else(|| Error::tool(format!("bash `{key}` must be a bool.")))
            })
        };
        let enter = options.is_enter.or(options.enter);
        let is_enter = flag("is_enter", enter, options.data.is_none())?;
        let is_last = flag("is_last", options.is_last, false)?;
        let Some(data) = options.data else {
            let text = options.text.map_or_else(|| Some(String::new()), into_text);
            let text = text.ok_or_else(|| Error::tool("bash `text` must be a string."))?;
            return Ok(Self::text(text, is_enter, is_last));
        };
        if options.text.is_some() {
            return Err(Error::tool("Give either text or data, not both."));
        }
        if is_enter {
            return Err(Error::tool("Binary data cannot use is_enter."));
        }
        let most = STREAM_CHUNK.div_ceil(3).saturating_mul(4);
        let data = Base64::deserialize(data)
            .ok()
            .filter(|data| data.base64.len() <= most)
            .and_then(|data| base64_decode(&data.base64))
            .filter(|data| data.len() <= STREAM_CHUNK)
            .ok_or_else(|| Error::tool("Give at most 64 KiB of base64-encoded stdin data."))?;
        Ok(Self {
            data,
            is_text: false,
            is_enter,
            is_last,
        })
    }
}

/// The exact id that `get` and `remove` name.
fn only_id(options: Object) -> Result<String, Error> {
    let mut id = None;
    for (key, value) in options {
        if key != "id" {
            return Err(unknown("shell option", &key));
        }
        id = into_text(value).filter(|id| !id.is_empty());
    }
    id.ok_or_else(|| Error::tool("Name one shell id, for example {\"id\":\"p307\"}."))
}

impl ShellOperation {
    pub(super) fn read(arguments: Object) -> Result<Self, Error> {
        #[derive(Default, Deserialize)]
        #[serde(default)]
        struct Arguments {
            handle: Option<Value>,
            #[serde(deserialize_with = "foreign::filled")]
            operation: Option<String>,
            #[serde(deserialize_with = "foreign::object")]
            options: Object,
        }
        let Arguments {
            handle,
            operation,
            options,
        } = foreign::view(arguments);
        let operation = operation.as_deref().unwrap_or_default();
        let Some(handle) = handle else {
            return match operation {
                "list" => ListRange::read(options).map(Self::List),
                "get" => only_id(options).map(Self::Get),
                "remove" => only_id(options).map(Self::Remove),
                _ => Err(Error::tool("Name a shell operation: list, get or remove.")),
            };
        };
        let handle = ShellHandle::deserialize(handle)
            .map_err(|_| Error::tool("The bash handle does not belong to this session."))?;
        let operation = match operation {
            "snapshot" => HandleOperation::Snapshot,
            "read_text" => {
                let range = ShellRange::deserialize(options).map_err(|_| {
                    Error::tool("Name a stream, stdout or stderr, and a byte offset.")
                })?;
                HandleOperation::ReadText(range)
            }
            "read_bytes" => HandleOperation::ReadBytes(ByteRange::read(options)?),
            "cancel" => HandleOperation::Cancel,
            "send" => HandleOperation::Send(Input::read(options)?),
            _ => return Err(Error::tool("Unknown shell handle operation.")),
        };
        Ok(Self::On(handle, operation))
    }
}

/// Wait until the first of some shells ends.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct ShellWait {
    pub handles: Vec<ShellHandle>,
    /// Zero looks at the shells once.
    pub timeout: Duration,
    /// A new message of the user ends the wait.
    pub is_steerable: bool,
}

impl ShellWait {
    /// # Errors
    /// An argument is not in its bounds, or a handle is not one of a shell.
    pub fn read(arguments: Object) -> Result<Self, Error> {
        #[derive(Default, Deserialize)]
        #[serde(default)]
        struct Arguments {
            handles: Value,
            timeout: Option<Value>,
            #[serde(deserialize_with = "foreign::given")]
            steerable: Option<Value>,
        }
        let Arguments {
            handles,
            timeout,
            steerable,
        } = foreign::view(arguments);
        let bounds = 0.0..=WAIT_MAX.as_secs_f64();
        let timeout = timeout.map_or(Some(0.0), |timeout| timeout.as_f64());
        let timeout = timeout.filter(|n| bounds.contains(n)).ok_or_else(|| {
            Error::tool(
                "bash wait: timeout takes a number of seconds from 0 to 1800. Leave it out to look at the shells once.",
            )
        })?;
        let is_steerable = steerable.map_or(Some(false), |steerable| steerable.as_bool());
        let is_steerable =
            is_steerable.ok_or_else(|| Error::tool("bash wait: steerable takes true or false."))?;
        let Value::Array(handles) = handles else {
            return Err(one_to_64());
        };
        if !(1..=MAX_HANDLES).contains(&handles.len()) {
            return Err(one_to_64());
        }
        let handle = |handle: Value| {
            ShellHandle::deserialize(handle).map_err(|_| {
                Error::file(
                    FileErrorKind::ValueError,
                    "The Task does not belong to this session.",
                )
            })
        };
        Ok(Self {
            handles: handles.into_iter().map(handle).collect::<Result<_, _>>()?,
            timeout: Duration::from_secs_f64(timeout),
            is_steerable,
        })
    }
}

fn one_to_64() -> Error {
    Error::tool(format!("Give one to {MAX_HANDLES} shell handles."))
}

/// What a shell service answers.
#[derive(Clone, Debug, Serialize)]
#[serde(untagged)]
pub enum ShellAnswer {
    Task(ShellTask),
    List(Vec<ListedShell>),
    Is(bool),
    State(ShellState),
    Text(ShellText),
    Bytes(StreamBytes),
    Sent(Box<ShellResult>),
    Settled(Settled),
}

/// A shell with the handle for more calls.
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

/// The snapshot of a finished shell whose process the host no longer holds, usually after a
/// restart. A `ShellResult` has facts that only a process gives.
#[derive(Clone, Debug, Serialize)]
pub struct LostShell {
    pub stage: LostStage,
    pub shell: Interpreter,
    pub id: String,
    pub cwd: String,
    pub command: String,
    pub status: LostStatus,
    pub pid: u32,
    pub exit: Option<i64>,
    pub duration_ms: Option<u64>,
    pub uptime_ms: u64,
    pub started_at: u64,
    pub finished_at: Option<u64>,
    pub already_running: bool,
    pub note: &'static str,
}

#[derive(Clone, Copy, Debug, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum LostStage {
    Get,
}

#[derive(Clone, Copy, Debug, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum LostStatus {
    Unavailable,
}

/// One row of the list of shells.
#[derive(Clone, Debug, Eq, PartialEq, Serialize)]
#[serde(untagged)]
pub enum ListedShell {
    Id(String),
    Summary {
        id: String,
        status: ListedStatus,
        started_at: u64,
        exit: Option<i32>,
    },
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ListedStatus {
    Running,
    Finished,
}

/// The state of a shell now.
#[derive(Clone, Debug, Serialize)]
pub struct ShellState {
    pub snapshot: ShellResult,
}

/// One part of the raw bytes of a stream.
#[derive(Clone, Debug, Serialize)]
pub struct StreamBytes {
    pub base64: String,
    /// The offset after this part.
    pub next: usize,
    /// The process ended, and this part has its last byte.
    pub eof: bool,
}

/// Which shells of a wait ended.
#[derive(Clone, Debug, Default, Serialize)]
pub struct Settled {
    /// Positions in the list of handles.
    pub done: Vec<usize>,
    pub pending: Vec<usize>,
    /// The state of each one that ended.
    pub finished: Vec<ShellState>,
    /// A message of the user ended the wait.
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    pub steered: bool,
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn object(value: Value) -> Object {
        let Value::Object(fields) = value else {
            panic!("arguments have names");
        };
        fields
    }

    fn launch(options: Value) -> Result<Launch, Error> {
        match Ask::read(object(json!({"options":options})))? {
            Ask::Start(launch) => Ok(*launch),
            Ask::Attach(_) => panic!("a start"),
        }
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
        let attach = Ask::read(object(json!({"options":{"op":"attach","id":"x"}})));
        assert_eq!(attach, Ok(Ask::Attach("x".into())));
    }

    #[test]
    fn a_wrong_start_says_what_to_change() {
        for (options, message) in [
            (json!(null), "Supply shell options."),
            (json!({"command":"ls","wait":1}), "Supply shell options."),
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
            (
                json!({"argv":["ls"],"command":"ls"}),
                "argv starts a new process",
            ),
            (json!({"op":"stop"}), "Unknown bash op \"stop\""),
            (json!({"op":"attach"}), "bash op 'attach' requires"),
            (
                json!({"op":"attach","id":"x","inherit_env":true}),
                "inherit_env only applies",
            ),
            (json!({"command":"ls","stdin":"tty"}), "bash: stdin must be"),
            (
                json!({"command":"ls","pass_fds":[2]}),
                "bash: pass_fds must be",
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

    #[test]
    fn an_operation_names_a_shell_by_its_handle_or_its_id() {
        let read = |arguments| ShellOperation::read(object(arguments));
        let handle = json!({"id":"p1","token":"t","name":"shown"});
        let on = |operation| {
            let handle = ShellHandle {
                id: "p1".into(),
                token: "t".into(),
            };
            Ok(ShellOperation::On(handle, operation))
        };
        let get = read(json!({"handle":null,"operation":"get","options":{"id":"p1"}}));
        assert_eq!(get, Ok(ShellOperation::Get("p1".into())));
        let snapshot = read(json!({"handle":handle,"operation":"snapshot"}));
        assert_eq!(snapshot, on(HandleOperation::Snapshot));
        let bytes = read(json!({"handle":handle,"operation":"read_bytes",
            "options":{"stream":"out","offset":3}}));
        let range = ByteRange {
            stream: Stream::Out,
            offset: 3,
        };
        assert_eq!(bytes, on(HandleOperation::ReadBytes(range)));
        for (arguments, message) in [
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
                json!({"handle":"p1","operation":"cancel"}),
                "The bash handle does not belong",
            ),
            (
                json!({"handle":handle,"operation":"list"}),
                "Unknown shell handle operation.",
            ),
            (
                json!({"handle":handle,"operation":"read_text"}),
                "Name a stream, stdout or stderr",
            ),
            (
                json!({"handle":handle,"operation":"read_bytes","options":{"stream":"out"}}),
                "Give a byte offset",
            ),
        ] {
            let error = read(arguments).unwrap_err();
            assert!(error.message.starts_with(message), "{error}");
        }
    }

    #[test]
    fn a_list_takes_a_zero_offset_but_no_zero_limit() {
        let list = |options| ListRange::read(object(options));
        let range = list(json!({"offset":0,"status":"finished","summary":true})).unwrap();
        assert_eq!((range.offset, range.is_running), (0, Some(false)));
        assert!(range.is_summary);
        for wrong in [
            json!({"limit":0}),
            json!({"status":"lost"}),
            json!({"nope":1}),
        ] {
            assert!(list(wrong).is_err());
        }
    }

    #[test]
    fn input_is_a_text_with_enter_or_plain_bytes() {
        let read = |options| Input::read(object(options));
        assert_eq!(
            read(json!({"text":"y"})),
            Ok(Input::text("y".into(), true, false))
        );
        let closed = read(json!({"is_last":true,"enter":false}));
        assert_eq!(closed, Ok(Input::text(String::new(), false, true)));
        let bytes = read(json!({"data":{"base64":"AAE="}})).unwrap();
        assert_eq!(
            (bytes.data, bytes.is_text, bytes.is_enter),
            (vec![0, 1], false, false)
        );
        for (options, message) in [
            (json!({"text":1}), "bash `text` must be a string."),
            (
                json!({"text":"y","data":{"base64":""}}),
                "Give either text or data, not both.",
            ),
            (
                json!({"data":{"base64":""},"is_enter":true}),
                "Binary data cannot use is_enter.",
            ),
            (json!({"data":null}), "Give at most 64 KiB"),
            (
                json!({"text":"y","is_enter":1}),
                "bash `is_enter` must be a bool.",
            ),
        ] {
            let error = read(options).unwrap_err();
            assert!(error.message.starts_with(message), "{error}");
        }
    }

    #[test]
    fn a_list_can_start_at_zero_but_not_have_zero_rows() {
        let read = |options| ListRange::read(object(options));
        let range = read(json!({"offset":0,"limit":2,"status":"finished"})).unwrap();
        assert_eq!((range.offset, range.limit), (0, 2));
        assert_eq!(range.is_running, Some(false));
        for (options, message) in [
            (
                json!({"limit":0}),
                "Shell limit must be a positive integer.",
            ),
            (
                json!({"status":"gone"}),
                "Shell status must be running or finished.",
            ),
            (json!({"state":"gone"}), "Unknown shell list option"),
        ] {
            let error = read(options).unwrap_err();
            assert!(error.message.starts_with(message), "{error}");
        }
    }

    #[test]
    fn a_wait_has_bounds_and_looks_once_without_a_timeout() {
        let read = |arguments| ShellWait::read(object(arguments));
        let handle = json!({"id":"p1","token":"t"});
        let wait = read(json!({"handles":[handle],"timeout":null})).unwrap();
        assert_eq!((wait.timeout, wait.is_steerable), (Duration::ZERO, false));
        let long = read(json!({"handles":[handle],"timeout":1.5,"steerable":true})).unwrap();
        assert_eq!(
            (long.timeout, long.is_steerable),
            (Duration::from_millis(1500), true)
        );
        for (arguments, message) in [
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
            (json!({"handles":[]}), "Give one to 64 shell handles."),
            (json!({"handles":[{"id":"p1"}]}), "The Task does not belong"),
        ] {
            let error = read(arguments).unwrap_err();
            assert!(error.message.starts_with(message), "{error}");
        }
    }
}
