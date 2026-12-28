//! Shell commands for an extension, run in the calling session's jail.
//!
//! The gateway starts and supervises each command. Await a command to start it:
//! it waits up to ten seconds, then gives a task that keeps running.

use super::gateway::request;
use crate::{CallContext, Error, Result, encode_result};
use serde::Deserialize;
use std::{
    future::{Future, IntoFuture, poll_fn},
    pin::Pin,
    task::Poll,
    time::{Duration, Instant},
};
use vis_contract::shell::{ShellInput, ShellStart, ShellStatus, ShellStream, ShellText, Stdin};

/// How long an awaited command waits before it gives a running task.
pub const DEFAULT_WAIT: Duration = Duration::from_secs(10);
/// The gateway waits at most this long in one read.
const READ_STEP: Duration = Duration::from_secs(10);
const MAX_WAIT_TASKS: usize = 64;
/// The most bytes in one part of a text.
const TEXT_PART: u64 = 256 * 1024;
/// A stream of more than 16 MB loses its middle, as in a session.
const TEXT_HEAD: u64 = 4_000_000;
const TEXT_TAIL: u64 = 12_000_000;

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
        let started: Started = serde_json::from_value(started).map_err(|_| Error::InvalidResult)?;
        let route = format!("{route}/{}", segment(&started.id)?);
        let mut task = ShellTask {
            cx: self.cx,
            route,
            state: started.state,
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

/// A command at the last read. An ended command has its text here, except the middle
/// of a long one.
#[derive(Debug, Deserialize)]
struct State {
    status: ShellStatus,
    exit: Option<i32>,
    timed_out: Option<bool>,
    stdout: Option<String>,
    stdout_omitted_chars: Option<u64>,
    stderr: Option<String>,
    stderr_omitted_chars: Option<u64>,
}

#[derive(Deserialize)]
struct Started {
    id: String,
    #[serde(flatten)]
    state: State,
}

/// A started command. It keeps running when a wait ends.
#[derive(Debug)]
pub struct ShellTask<'a> {
    cx: &'a CallContext,
    route: String,
    state: State,
}

/// An opaque task kept between tool calls in this worker. The host checks
/// the calling session and extension on every operation.
pub struct ShellHandle {
    route: String,
    state: State,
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
            state: self.state,
        }
    }
}

impl ShellTask<'_> {
    /// Keep a task without keeping its call context alive.
    pub fn detach(self) -> ShellHandle {
        ShellHandle {
            route: self.route,
            state: self.state,
        }
    }

    /// Whether the command still runs.
    #[must_use]
    pub fn is_running(&self) -> bool {
        self.state.status == ShellStatus::Running
    }

    /// The exit code, or `None` while the command runs.
    #[must_use]
    pub fn returncode(&self) -> Option<i32> {
        self.state.exit.filter(|_| !self.is_running())
    }

    /// Whether the command timeout stopped the command.
    #[must_use]
    pub fn timed_out(&self) -> bool {
        self.state.timed_out == Some(true)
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

    /// The whole text of standard output so far, also while the command runs. A terminal
    /// has one stream, so all its text is here.
    pub async fn stdout(&self) -> Result<String> {
        self.text(ShellStream::Stdout).await
    }

    /// The whole text of standard error so far, also while the command runs.
    pub async fn stderr(&self) -> Result<String> {
        self.text(ShellStream::Stderr).await
    }

    async fn text(&self, stream: ShellStream) -> Result<String> {
        let state = &self.state;
        let (text, omitted) = match stream {
            ShellStream::Stdout => (&state.stdout, state.stdout_omitted_chars),
            ShellStream::Stderr => (&state.stderr, state.stderr_omitted_chars),
        };
        match (text, omitted) {
            (Some(text), None | Some(0)) => Ok(text.clone()),
            (Some(_) | None, _) => self.read(stream).await,
        }
    }

    /// Read a stream in parts: one answer cannot hold a long text.
    async fn read(&self, stream: ShellStream) -> Result<String> {
        let route = format!("{}/output", self.route);
        let mut text = String::new();
        let mut offset = 0;
        let mut size = None;
        while size.is_none_or(|size| offset < size) {
            let stream = stream.wire();
            let query = format!("stream={stream}&offset={offset}&limit={TEXT_PART}");
            let part = request(self.cx, "GET", route.clone(), Some(query), None).await?;
            let part: ShellText = serde_json::from_value(part).map_err(|_| Error::InvalidResult)?;
            text.push_str(&part.text);
            if part.next <= offset {
                break;
            }
            offset = part.next;
            // A running command can write faster than this reads.
            let tail = size.get_or_insert(part.size).saturating_sub(TEXT_TAIL);
            if (TEXT_HEAD..tail).contains(&offset) {
                let megabytes = tail.saturating_sub(offset).div_ceil(1_000_000);
                text.push_str(&format!("\n… {megabytes} MB left out of the middle …\n"));
                offset = tail;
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
        let body = encode_result(ShellInput {
            text: text.into(),
            is_enter: false,
            is_last: eof,
        })?;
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
        let state = request(self.cx, "GET", self.route.clone(), query, None).await?;
        self.state = serde_json::from_value(state).map_err(|_| Error::InvalidResult)?;
        Ok(())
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
        // Each read ends with its task. The first one ends this round.
        let mut reads: Vec<_> = pending
            .iter_mut()
            .map(|task| Box::pin(task.refresh(step)))
            .collect();
        poll_fn(|cx| {
            let ready = reads.iter_mut().map(|read| read.as_mut().poll(cx));
            let mut ready = ready.filter_map(|read| match read {
                Poll::Ready(result) => Some(result),
                Poll::Pending => None,
            });
            ready.next().map_or(Poll::Pending, Poll::Ready)
        })
        .await?;
        drop(reads);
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

/// The next server-side wait, or `None` when the deadline has passed.
fn wait_step(deadline: Option<Instant>) -> Option<Duration> {
    let Some(deadline) = deadline else {
        return Some(READ_STEP);
    };
    let left = deadline.saturating_duration_since(Instant::now());
    (!left.is_zero()).then(|| left.min(READ_STEP))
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn refuses_route_injection() {
        assert!(segment("sh-1").is_ok());
        for bad in ["", "..", "a/b", "a?b", "a b"] {
            assert!(segment(bad).is_err(), "{bad}");
        }
    }
}
