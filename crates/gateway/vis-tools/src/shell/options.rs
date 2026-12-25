//! What a call asks of a shell. The arguments come as open JSON, and each is read once, here.

use super::{
    ProcessSnapshot, ShellEnvironment, ShellMode, ShellSession, StreamLog, Task, keys_label,
};
use crate::{Error, Replay};
use base64::{Engine as _, engine::general_purpose::STANDARD};
use serde::{Deserialize, de::DeserializeOwned};
use serde_json::{Map, Value, json};
use vis_contract::shell::{Base64, LaunchOp, MAX_LAUNCH_OPS, ShellResult, ShellStart, Stdin};

pub(crate) const MAX_PASS_FDS: usize = 64;
/// The most bytes of one binary read or write.
pub(super) const STREAM_CHUNK: usize = 64 * 1024;

type Options = Map<String, Value>;

/// Join a running process by its name, or start one.
pub(super) enum Ask {
    Attach(String),
    Start(Box<Launch>),
}

/// What to run.
#[derive(Default)]
pub(super) struct Launch {
    pub command: String,
    pub mode: ShellMode,
    pub args: Vec<String>,
    pub id: Option<String>,
    pub cwd: Option<String>,
    pub env: Options,
    pub environment: ShellEnvironment,
    pub session: ShellSession,
    pub stdin: Option<Vec<u8>>,
    pub is_tty: bool,
    pub is_stdin_open: bool,
    pub timeout_ms: Option<u64>,
    pub launch_ops: Vec<LaunchOp>,
    pub pass_fds: Vec<i32>,
    pub allow_read_write: Vec<String>,
}

fn unknown(key: &str) -> Error {
    Error::tool(format!("Unknown bash option {}.", json!(key)))
}

/// The value of an option. Null gives `None`.
fn read<T: DeserializeOwned>(key: &str, value: Value) -> Result<Option<T>, Error> {
    serde_json::from_value(value)
        .map_err(|_| Error::tool(format!("Invalid value for bash `{key}`.")))
}

fn filled(text: Option<String>) -> Option<String> {
    text.filter(|text| !text.trim().is_empty())
}

fn millis(seconds: f64) -> u64 {
    (seconds * 1000.0).ceil() as u64
}

/// Seconds as milliseconds. Null is zero.
pub(super) fn seconds(value: &Value, message: &'static str) -> Result<u64, Error> {
    if value.is_null() {
        return Ok(0);
    }
    value
        .as_f64()
        .filter(|n| n.is_finite() && *n >= 0.0)
        .map(millis)
        .ok_or_else(|| Error::tool(message))
}

fn decode(data: &Base64) -> Option<Vec<u8>> {
    STANDARD.decode(&data.base64).ok()
}

/// The first bytes of stdin. The old modes are refused, so an old caller does not send them
/// as data.
fn stdin(data: Stdin) -> Result<Vec<u8>, Error> {
    match data {
        Stdin::Text(text) if !matches!(text.as_str(), "tty" | "null") => Some(text.into_bytes()),
        Stdin::Text(_) => None,
        Stdin::Base64(data) => decode(&data),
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
    fn inherit(&mut self, inherit: bool) {
        self.environment = if inherit {
            ShellEnvironment::Inherit
        } else {
            ShellEnvironment::Replace
        };
    }

    fn separate(&mut self, separate: bool) {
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
            "env" => self.env = read(key, value)?.unwrap_or_default(),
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
            _ => return Err(unknown(key)),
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
    pub(crate) fn sdk(start: ShellStart) -> Result<Self, Error> {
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
            return Err(unknown("allow_read_write"));
        }
        let env = env.unwrap_or_default().into_iter();
        let mut launch = Self {
            command,
            args,
            id: name(id),
            cwd: filled(cwd),
            env: env.map(|(key, value)| (key, json!(value))).collect(),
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

fn name(id: Option<String>) -> Option<String> {
    filled(id).map(|id| id.trim().to_owned())
}

impl Ask {
    /// The `bash` verb: one command and keyword options. Gives the time to wait too.
    pub(crate) fn verb(request: &Replay) -> Result<(Self, u64), Error> {
        let options = request.arg(1);
        if request.args.len() > 2 || !(options.is_null() || options.is_object()) {
            return Err(Error::tool("bash takes one command and keyword options."));
        }
        let mut options = request.options_after(1);
        let command = request.arg(0);
        if !command.is_null() && options.insert("command".into(), command.clone()).is_some() {
            return Err(Error::tool("bash command is named twice."));
        }
        let wait = seconds(
            &options.remove("wait").unwrap_or_default(),
            "bash `wait` is a finite, nonnegative number of seconds.",
        )?;
        Ok((Self::read(options, ShellMode::Script)?, wait))
    }

    /// The options of `session.shell`. `argv` runs a program without Bash.
    pub(crate) fn service(mut options: Options) -> Result<Self, Error> {
        let Some(argv) = options.remove("argv") else {
            return Self::read(options, ShellMode::Script);
        };
        if ["command", "args", "id", "op"]
            .iter()
            .any(|key| options.contains_key(*key))
        {
            return Err(Error::tool(
                "argv starts a new process and takes no command, args, id or op.",
            ));
        }
        let Value::Array(mut argv) = argv else {
            return Err(Error::tool("argv must be a nonempty array of strings."));
        };
        let is_word = |word: &Value| word.as_str().is_some_and(|word| !word.contains('\0'));
        if argv.is_empty() || !argv.iter().all(is_word) {
            return Err(Error::tool(
                "argv must contain strings without NUL bytes and a program name.",
            ));
        }
        options.insert("command".into(), argv.remove(0));
        options.insert("args".into(), Value::Array(argv));
        Self::read(options, ShellMode::Program)
    }

    fn read(mut options: Options, mode: ShellMode) -> Result<Self, Error> {
        if let Some(op) = options.remove("op") {
            if op != "attach" {
                return Err(Error::tool(format!(
                    "Unknown bash op {op}; use 'attach' or omit op."
                )));
            }
            return Self::attach(options);
        }
        let mut launch = Launch {
            mode,
            ..Launch::default()
        };
        for (key, value) in options {
            launch.set(&key, value)?;
        }
        Ok(Self::Start(Box::new(launch.checked()?)))
    }

    fn attach(options: Options) -> Result<Self, Error> {
        let mut at_launch = ["inherit_env", "start_new_session"].into_iter();
        if let Some(key) = at_launch.find(|key| options.contains_key(*key)) {
            return Err(Error::tool(format!("{key} only applies at launch.")));
        }
        let mut id = None;
        for (key, value) in options {
            if key != "id" {
                return Err(unknown(&key));
            }
            id = read(&key, value)?;
        }
        name(id)
            .map(Self::Attach)
            .ok_or_else(|| Error::tool("bash op 'attach' requires a non-blank id."))
    }
}

/// The capability of one shell. Other keys of the handle are for display.
#[derive(Deserialize)]
pub(super) struct Handle<'a> {
    #[serde(borrow)]
    pub id: &'a str,
    #[serde(borrow)]
    pub token: &'a str,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(super) enum Stream {
    Out,
    Stdout,
    Stderr,
}

impl Stream {
    fn named(name: &str) -> Option<Self> {
        match name {
            "out" => Some(Self::Out),
            "stdout" => Some(Self::Stdout),
            "stderr" => Some(Self::Stderr),
            _ => None,
        }
    }

    pub(crate) fn of(self, snapshot: &ProcessSnapshot) -> &StreamLog {
        match self {
            Self::Out => &snapshot.log,
            Self::Stdout => &snapshot.stdout,
            Self::Stderr => &snapshot.stderr,
        }
    }
}

/// One window of a shell log.
#[derive(Clone, Copy, Debug)]
pub(super) struct LogRange {
    pub offset: Option<i64>,
    pub lines: i64,
    pub limit: Option<usize>,
    pub stream: Stream,
}

fn whole(options: &Options, name: &str) -> Result<Option<i64>, Error> {
    let Some(value) = options.get(name).filter(|value| !value.is_null()) else {
        return Ok(None);
    };
    if !value.is_number() {
        return Err(Error::tool(format!(
            "{name} must be a number, got {value}."
        )));
    }
    let whole = |n: &f64| n.is_finite() && n.fract() == 0.0;
    value
        .as_i64()
        .or_else(|| value.as_f64().filter(whole).map(|n| n as i64))
        .map(Some)
        .ok_or_else(|| {
            Error::tool(format!(
                "{name} must be a whole number, got {value} — a fraction rounds into a different value."
            ))
        })
}

impl LogRange {
    pub(crate) fn read(options: &Options) -> Result<Self, Error> {
        let offset = whole(options, "offset")?;
        let lines = whole(options, "lines")?.unwrap_or_default();
        let limit = whole(options, "limit")?;
        if let Some(limit) = limit.filter(|limit| *limit < 0) {
            return Err(Error::tool(format!(
                "limit must not be negative, got {limit}."
            )));
        }
        let stream = match options.get("stream").and_then(Value::as_str) {
            None => Stream::Out,
            Some(name) => Stream::named(name).ok_or_else(|| {
                Error::tool(format!(
                    "stream must be out, stdout or stderr, got {name:?}."
                ))
            })?,
        };
        Ok(Self {
            offset,
            lines,
            limit: limit.map(|limit| usize::try_from(limit).unwrap_or(usize::MAX)),
            stream,
        })
    }

    /// The offset of the window after `page`, or before it for a negative count of lines.
    pub(crate) fn after(&self, page: &ShellResult) -> Option<u64> {
        let next = if self.lines < 0 {
            (page.offset != 0).then_some(page.offset)
        } else {
            (!page.is_eof && page.next_offset != page.offset).then_some(page.next_offset)
        };
        let start = self.offset.and_then(|offset| u64::try_from(offset).ok());
        next.filter(|next| Some(*next) != start)
    }
}

/// One binary window of a stream.
pub(super) struct ByteRange {
    pub stream: Stream,
    pub offset: usize,
}

pub(super) fn bad_offset() -> Error {
    Error::tool("Give a byte offset within the stream.")
}

impl ByteRange {
    pub(crate) fn read(options: &Options) -> Result<Self, Error> {
        let name = options.get("stream").and_then(Value::as_str);
        let stream = name
            .and_then(Stream::named)
            .ok_or_else(|| Error::tool("Name a stream: stdout, stderr or out."))?;
        let offset = options.get("offset").and_then(Value::as_u64);
        let offset = offset
            .and_then(|offset| usize::try_from(offset).ok())
            .ok_or_else(bad_offset)?;
        Ok(Self { stream, offset })
    }
}

/// Bytes for stdin of a running process.
pub(super) struct Input {
    pub data: Vec<u8>,
    /// The keys that a text presses, for display.
    pub keys: Option<String>,
    pub is_last: bool,
}

impl Input {
    /// `is_enter` adds a newline, but not to a call that only closes stdin.
    pub(crate) fn text(text: &str, is_enter: bool, is_last: bool, task: &Task) -> Self {
        let is_last = is_last && !task.request.tty;
        let mut data = text.as_bytes().to_vec();
        if is_enter && !(is_last && data.is_empty()) {
            data.push(b'\n');
        }
        Self {
            keys: keys_label(&data),
            data,
            is_last,
        }
    }

    pub(crate) fn read(options: &Options, task: &Task) -> Result<Self, Error> {
        let given = |key: &str| options.get(key).filter(|value| !value.is_null());
        let flag = |key: &str, value: Option<&Value>, default| {
            value.map_or(Ok(default), |value| {
                value
                    .as_bool()
                    .ok_or_else(|| Error::tool(format!("bash `{key}` must be a bool.")))
            })
        };
        let data = options.get("data");
        let enter = given("is_enter").or_else(|| options.get("enter"));
        let is_enter = flag("is_enter", enter.filter(|v| !v.is_null()), data.is_none())?;
        let is_last = flag("is_last", given("is_last"), false)?;
        let Some(data) = data else {
            let text = given("text").map_or(Some(""), Value::as_str);
            let text = text.ok_or_else(|| Error::tool("bash `text` must be a string."))?;
            return Ok(Self::text(text, is_enter, is_last, task));
        };
        if given("text").is_some() {
            return Err(Error::tool("Give either text or data, not both."));
        }
        if is_enter {
            return Err(Error::tool("Binary data cannot use is_enter."));
        }
        let most = base64::encoded_len(STREAM_CHUNK, true).unwrap_or_default();
        let data = Base64::deserialize(data).ok();
        let data = data
            .filter(|data| data.base64.len() <= most)
            .and_then(|data| decode(&data))
            .filter(|data| data.len() <= STREAM_CHUNK)
            .ok_or_else(|| Error::tool("Give at most 64 KiB of base64-encoded stdin data."))?;
        Ok(Self {
            data,
            keys: None,
            is_last: is_last && !task.request.tty,
        })
    }
}

/// Which shells `list` gives.
pub(super) struct ListRange {
    pub is_running: Option<bool>,
    pub is_summary: bool,
    pub offset: usize,
    pub limit: usize,
}

impl ListRange {
    pub(crate) fn read(options: &Options) -> Result<Self, Error> {
        let mut range = Self {
            is_running: None,
            is_summary: false,
            offset: 0,
            limit: usize::MAX,
        };
        let count = |value: &Value| {
            value
                .as_u64()
                .map(|n| usize::try_from(n).unwrap_or(usize::MAX))
        };
        for (key, value) in options {
            match key.as_str() {
                "status" => {
                    range.is_running = match value.as_str() {
                        Some("running") => Some(true),
                        Some("finished") => Some(false),
                        _ => {
                            return Err(Error::tool("Shell status must be running or finished."));
                        }
                    }
                }
                "summary" => {
                    range.is_summary = value
                        .as_bool()
                        .ok_or_else(|| Error::tool("Shell summary must be boolean."))?;
                }
                "offset" => {
                    range.offset = count(value).ok_or_else(|| {
                        Error::tool("Shell offset must be a nonnegative integer.")
                    })?;
                }
                "limit" => {
                    range.limit = count(value)
                        .filter(|n| *n > 0)
                        .ok_or_else(|| Error::tool("Shell limit must be a positive integer."))?;
                }
                _ => {
                    return Err(Error::tool(format!(
                        "Unknown shell list option {}.",
                        json!(key)
                    )));
                }
            }
        }
        Ok(range)
    }
}

/// The exact id that `get` and `remove` name.
pub(super) fn named(options: &Options) -> Result<&str, Error> {
    let mut id = None;
    for (key, value) in options {
        if key != "id" {
            return Err(Error::tool(format!("Unknown shell option {}.", json!(key))));
        }
        id = value.as_str().filter(|id| !id.is_empty());
    }
    id.ok_or_else(|| Error::tool("Name one shell id, for example {\"id\":\"p307\"}."))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn zero_is_valid_only_for_offset() {
        assert!(ListRange::read(&Map::from_iter([("offset".into(), json!(0))])).is_ok());
        assert!(ListRange::read(&Map::from_iter([("limit".into(), json!(0))])).is_err());
    }
}
