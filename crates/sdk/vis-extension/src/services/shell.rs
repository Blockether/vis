//! Shell commands for an extension, run in the calling session's jail.
//!
//! The gateway starts and supervises each command. Await a command to start it:
//! it waits up to ten seconds, then gives a task that keeps running.

use crate::{CallContext, Error, Result};
use serde::Deserialize;
use serde_json::{Map, Value, json};
use std::{
    future::{Future, IntoFuture},
    pin::Pin,
    time::{Duration, Instant},
};
use vis_contract::shell::{ShellStart, Stdin};

/// How long an awaited command waits before it gives a running task.
pub const DEFAULT_WAIT: Duration = Duration::from_secs(10);
/// The gateway waits at most this long in one read.
const READ_STEP: Duration = Duration::from_secs(10);
/// A wait on several tasks reads them at this interval.
const POLL: Duration = Duration::from_millis(200);
const MAX_WAIT_TASKS: usize = 64;
const MAX_LOG_PAGES: usize = 10_000;

impl CallContext {
    /// A Bash command. The words from [`Shell::arg`] are `"$@"`.
    #[cfg(not(windows))]
    pub fn bash(&self, command: impl Into<String>) -> Shell<'_> {
        Shell::new(self, command.into())
    }

    /// A PowerShell command. The words from [`Shell::arg`] are `$args`.
    #[cfg(windows)]
    pub fn powershell(&self, command: impl Into<String>) -> Shell<'_> {
        Shell::new(self, command.into())
    }
}

/// A command to start. Await it to run it.
#[must_use = "await the command to run it"]
pub struct Shell<'a> {
    cx: &'a CallContext,
    start: ShellStart,
    wait: Option<Duration>,
}

impl std::fmt::Debug for Shell<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Shell")
            .field("start", &self.start)
            .field("wait", &self.wait)
            .finish_non_exhaustive()
    }
}

impl<'a> Shell<'a> {
    fn new(cx: &'a CallContext, command: String) -> Self {
        Self {
            cx,
            start: ShellStart::new(command),
            wait: Some(DEFAULT_WAIT),
        }
    }

    /// Add one word after the command. It is not split or expanded.
    pub fn arg(mut self, word: impl Into<String>) -> Self {
        self.start.args.push(word.into());
        self
    }

    /// Add words after the command. They are not split or expanded.
    pub fn args<I, S>(mut self, words: I) -> Self
    where
        I: IntoIterator<Item = S>,
        S: Into<String>,
    {
        self.start.args.extend(words.into_iter().map(Into::into));
        self
    }

    /// Run in this directory.
    pub fn cwd(mut self, dir: impl Into<String>) -> Self {
        self.start.cwd = Some(dir.into());
        self
    }

    /// Set an environment variable.
    pub fn env(mut self, name: impl Into<String>, value: impl Into<String>) -> Self {
        self.start
            .env
            .get_or_insert_with(Default::default)
            .insert(name.into(), Some(value.into()));
        self
    }

    /// Remove an environment variable.
    pub fn env_remove(mut self, name: impl Into<String>) -> Self {
        self.start
            .env
            .get_or_insert_with(Default::default)
            .insert(name.into(), None);
        self
    }

    /// Write this text to stdin, then close it unless [`Shell::stdin_open`] is set.
    pub fn stdin(mut self, text: impl Into<String>) -> Self {
        self.start.stdin = Some(Stdin::Text(text.into()));
        self
    }

    /// Keep stdin open for [`ShellTask::send`].
    pub fn stdin_open(mut self, open: bool) -> Self {
        self.start.is_stdin_open = open;
        self
    }

    /// Run on a terminal of 40 rows by 120 columns.
    pub fn tty(mut self, tty: bool) -> Self {
        self.start.is_tty = tty;
        self
    }

    /// Stop the command after this time.
    pub fn timeout(mut self, limit: Duration) -> Self {
        self.start.timeout = Some(limit.as_secs_f64());
        self
    }

    /// How long the await waits for the exit: `Some(Duration::ZERO)` returns at
    /// once, `None` waits to the end. The default is [`DEFAULT_WAIT`].
    pub fn wait(mut self, wait: Option<Duration>) -> Self {
        self.wait = wait;
        self
    }

    async fn run(self) -> Result<ShellTask<'a>> {
        if !self.start.is_valid() {
            return Err(Error::BadArguments);
        }
        let caller: Caller = self.cx.host_call("caller", ()).await?;
        let route = format!("/v1/sessions/{}/shell", segment(&caller.session_id)?);
        let body = serde_json::to_value(&self.start).map_err(|_| Error::BadArguments)?;
        let started = request(self.cx, "POST", route.clone(), None, Some(body)).await?;
        let id = started
            .get("id")
            .and_then(Value::as_str)
            .ok_or(Error::InvalidResult)?;
        let route = format!("{route}/{}", segment(id)?);
        let mut task = ShellTask {
            cx: self.cx,
            route,
            row: snapshot(started),
        };
        if self.wait != Some(Duration::ZERO) {
            task.wait(self.wait).await?;
        }
        Ok(task)
    }
}

impl<'a> IntoFuture for Shell<'a> {
    type Output = Result<ShellTask<'a>>;
    type IntoFuture = Pin<Box<dyn Future<Output = Self::Output> + 'a>>;

    fn into_future(self) -> Self::IntoFuture {
        Box::pin(self.run())
    }
}

/// A started command. It keeps running when a wait ends.
#[derive(Debug)]
pub struct ShellTask<'a> {
    cx: &'a CallContext,
    route: String,
    row: Value,
}

/// An opaque task kept between tool calls in this worker. The host checks
/// the calling session and extension on every operation.
pub struct ShellHandle {
    route: String,
    row: Value,
}

impl std::fmt::Debug for ShellHandle {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("ShellHandle").finish_non_exhaustive()
    }
}

impl ShellHandle {
    /// Bind to the current call. Wait to refresh the last observed status.
    pub fn attach(self, cx: &CallContext) -> ShellTask<'_> {
        ShellTask {
            cx,
            route: self.route,
            row: self.row,
        }
    }
}

impl ShellTask<'_> {
    /// Keep a task without keeping its call context alive.
    pub fn detach(self) -> ShellHandle {
        ShellHandle {
            route: self.route,
            row: self.row,
        }
    }

    /// Whether the command still runs.
    #[must_use]
    pub fn is_running(&self) -> bool {
        !matches!(self.text("status"), Some("exited" | "stopped" | "failed"))
    }

    /// The exit code, or `None` while the command runs.
    #[must_use]
    pub fn returncode(&self) -> Option<i32> {
        if self.is_running() {
            return None;
        }
        self.row
            .get("exit")
            .and_then(Value::as_i64)
            .and_then(|code| i32::try_from(code).ok())
    }

    /// Standard output seen at the last read.
    #[must_use]
    pub fn stdout(&self) -> &str {
        self.text("stdout").unwrap_or_default()
    }

    /// Standard error seen at the last read.
    #[must_use]
    pub fn stderr(&self) -> &str {
        self.text("stderr").unwrap_or_default()
    }

    /// Whether the command timeout stopped the command.
    #[must_use]
    pub fn timed_out(&self) -> bool {
        self.row
            .get("timed_out")
            .and_then(Value::as_bool)
            .unwrap_or(false)
    }

    /// Wait for the exit; `None` waits to the end. A wait that ends leaves the
    /// command running. Returns whether the command ended.
    pub async fn wait(&mut self, timeout: Option<Duration>) -> Result<bool> {
        let deadline = timeout.and_then(|limit| Instant::now().checked_add(limit));
        while self.is_running() {
            let Some(step) = wait_step(deadline) else {
                break;
            };
            self.refresh(step).await?;
        }
        Ok(!self.is_running())
    }

    /// All output so far, stdout and stderr in the order they came.
    pub async fn logs(&self) -> Result<String> {
        let mut text = String::new();
        let mut start: u64 = 0;
        for _ in 0..MAX_LOG_PAGES {
            let query = Some(format!("start={start}"));
            let page = request(self.cx, "GET", format!("{}/log", self.route), query, None).await?;
            if let Some(out) = page.get("out").and_then(Value::as_str) {
                text.push_str(out);
            }
            let eof = page.get("is_eof").and_then(Value::as_bool).unwrap_or(true);
            match page.get("next_offset").and_then(Value::as_u64) {
                Some(next) if !eof && next > start => start = next,
                _ => break,
            }
        }
        Ok(text)
    }

    /// Stop the command.
    pub async fn cancel(&mut self) -> Result<()> {
        request(self.cx, "POST", format!("{}/stop", self.route), None, None).await?;
        self.refresh(Duration::ZERO).await
    }

    /// Write text to stdin exactly as given, with no newline. `eof` closes stdin.
    pub async fn send(&self, text: impl Into<String>, eof: bool) -> Result<()> {
        let body = json!({"text": text.into(), "is_enter": false, "is_last": eof});
        request(
            self.cx,
            "POST",
            format!("{}/input", self.route),
            None,
            Some(body),
        )
        .await
        .map(drop)
    }

    async fn refresh(&mut self, wait: Duration) -> Result<()> {
        let millis = u64::try_from(wait.as_millis()).unwrap_or(u64::MAX);
        let query = Some(format!("wait_ms={millis}"));
        self.row = snapshot(request(self.cx, "GET", self.route.clone(), query, None).await?);
        Ok(())
    }

    fn text(&self, key: &str) -> Option<&str> {
        self.row.get(key).and_then(Value::as_str)
    }
}

/// Which tasks a wait on several tasks needs.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Until {
    /// The first exit.
    First,
    /// Every exit.
    All,
}

/// Wait for 1 to 64 tasks. Returns the ended tasks and the running tasks; the
/// running tasks keep running.
pub async fn wait_tasks<'a>(
    tasks: Vec<ShellTask<'a>>,
    timeout: Option<Duration>,
    until: Until,
) -> Result<(Vec<ShellTask<'a>>, Vec<ShellTask<'a>>)> {
    if tasks.is_empty() || tasks.len() > MAX_WAIT_TASKS {
        return Err(Error::BadArguments);
    }
    let deadline = timeout.and_then(|limit| Instant::now().checked_add(limit));
    let (mut done, mut pending): (Vec<_>, Vec<_>) =
        tasks.into_iter().partition(|task| !task.is_running());
    loop {
        let enough = match until {
            Until::First => !done.is_empty(),
            Until::All => pending.is_empty(),
        };
        let left = deadline.map(|deadline| deadline.saturating_duration_since(Instant::now()));
        if enough || left.is_some_and(|left| left.is_zero()) {
            break;
        }
        let step = left.map_or(READ_STEP, |left| left.min(READ_STEP));
        if let [only] = pending.as_mut_slice() {
            only.refresh(step).await?;
        } else {
            for task in &mut pending {
                task.refresh(Duration::ZERO).await?;
            }
            tokio::time::sleep(step.min(POLL)).await;
        }
        let (ended, running): (Vec<_>, Vec<_>) =
            pending.into_iter().partition(|task| !task.is_running());
        done.extend(ended);
        pending = running;
    }
    Ok((done, pending))
}

#[derive(Deserialize)]
struct Caller {
    session_id: String,
}

/// The descriptor of a start holds the snapshot; a read answers with it.
/// The next server-side wait, or `None` when the deadline has passed.
fn wait_step(deadline: Option<Instant>) -> Option<Duration> {
    let Some(deadline) = deadline else {
        return Some(READ_STEP);
    };
    let left = deadline.saturating_duration_since(Instant::now());
    (!left.is_zero()).then(|| left.min(READ_STEP))
}

fn snapshot(value: Value) -> Value {
    match value {
        Value::Object(mut row) => row.remove("snapshot").unwrap_or(Value::Object(row)),
        other @ (Value::Null
        | Value::Bool(_)
        | Value::Number(_)
        | Value::String(_)
        | Value::Array(_)) => other,
    }
}

async fn request(
    cx: &CallContext,
    method: &str,
    route: String,
    query: Option<String>,
    body: Option<Value>,
) -> Result<Value> {
    let mut request = Map::new();
    request.insert("method".into(), json!(method));
    request.insert("route".into(), json!(route));
    if let Some(query) = query {
        request.insert("query".into(), Value::String(query));
    }
    if let Some(body) = body {
        request.insert("body".into(), body);
    }
    let reply: GatewayReply = cx
        .host_call("gateway-request", Value::Object(request))
        .await?;
    reply.json()
}

#[derive(Deserialize)]
struct GatewayReply {
    status: u16,
    #[serde(default)]
    content: String,
}

impl GatewayReply {
    fn json(self) -> Result<Value> {
        let bytes = base64(&self.content).ok_or(Error::InvalidResult)?;
        let body: Value = if bytes.is_empty() {
            Value::Null
        } else {
            serde_json::from_slice(&bytes).map_err(|_| Error::InvalidResult)?
        };
        if (200..300).contains(&self.status) {
            return Ok(body);
        }
        let error = body.get("error").unwrap_or(&body);
        let text = |key: &str| error.get(key).and_then(Value::as_str).map(str::to_owned);
        Err(Error::fault(
            text("code").unwrap_or_else(|| format!("http-{}", self.status)),
            text("message").unwrap_or_else(|| format!("The gateway answered {}.", self.status)),
            Some(body),
        ))
    }
}

fn segment(value: &str) -> Result<&str> {
    let safe = !value.is_empty()
        && value
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'-' | b'_' | b'.'))
        && value != "."
        && value != "..";
    if safe {
        Ok(value)
    } else {
        Err(Error::BadArguments)
    }
}

const ALPHABET: &[u8; 64] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";

/// Decodes standard base64 with optional padding.
fn base64(text: &str) -> Option<Vec<u8>> {
    let mut sextets = Vec::new();
    for byte in text.bytes().filter(|b| !b.is_ascii_whitespace()) {
        if byte == b'=' {
            break;
        }
        let value = ALPHABET.iter().position(|&c| c == byte)?;
        sextets.push(u32::try_from(value).ok()?);
    }
    let mut out = Vec::new();
    for quad in sextets.chunks(4) {
        let keep = match quad.len() {
            4 => 3,
            3 => 2,
            2 => 1,
            _ => return None,
        };
        let word = quad
            .iter()
            .chain(std::iter::repeat(&0))
            .take(4)
            .fold(0u32, |acc, &sextet| acc.wrapping_shl(6) | sextet);
        let [_, first, second, third] = word.to_be_bytes();
        out.extend([first, second, third].into_iter().take(keep));
    }
    Some(out)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn decodes_padded_and_bare_base64() {
        assert_eq!(base64("eyJpZCI6MX0=").unwrap(), br#"{"id":1}"#);
        assert_eq!(base64("aGk").unwrap(), b"hi");
        assert_eq!(base64("").unwrap(), b"");
        assert!(base64("a$b").is_none());
    }

    #[test]
    fn refuses_route_injection() {
        assert!(segment("sh-1").is_ok());
        for bad in ["", "..", "a/b", "a?b", "a b"] {
            assert!(segment(bad).is_err(), "{bad}");
        }
    }
}
