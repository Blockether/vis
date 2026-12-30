//! The managed Python REPL this extension owns.
//!
//! The project's interpreter runs as a persistent child with the eval server in
//! `repl_driver.py`: one JSON request per line in, one atomic reply file. Globals live between evaluations, which makes it a REPL and not a
//! series of scripts.
//!
//! There is one runtime per project directory, held in this worker between tool
//! calls. `stop`, the end of the session and `VIS_LANG_IDLE_S` seconds with no
//! request end it. A runtime outlives the tool call that started it, so it is
//! kept as a `ShellHandle` and bound to the next call when it is used.

use std::{
    cell::RefCell,
    collections::{BTreeMap, BTreeSet},
    path::{Path, PathBuf},
    time::{Duration, Instant},
};
use vis_lang::{Var, env, fs::PathExt as _};

use serde::{Deserialize, Serialize};
use vis_extension::{
    CallContext, Error,
    services::{ShellHandle, ShellTask},
};
use vis_lang::{Prepared, ReplResult, ReplSession, ReplState, abbreviate_home, tail_lines};

use crate::{bytecode, environment, errors, interpreter::Chosen};
use vis_lang::json::or_default;

/// The eval server the child runs.
fn driver_source() -> &'static str {
    vis_lang::language_text!("src/repl_driver.py")
}
/// Runs the driver from the runtime's rendezvous, so the command line stays the
/// same for every start in one directory.
const LOADER: &str = "import os, sys; p = os.path.join(os.environ['VIS_LANG_RENDEZVOUS'], 'driver.py'); sys.argv = [p]; exec(compile(open(p, encoding='utf-8').read(), p, 'exec'), {'__name__': '__main__', '__file__': p})";
/// What an eval that meets a running one is told.
pub const BUSY: &str = "The REPL is busy: code from an earlier eval still runs in it.";
/// Seconds without a request after which the REPL ends itself; 0 never ends it.
pub const DEFAULT_IDLE_S: u64 = 900;
/// Longest a start waits for the first ping.
const STARTUP_LIMIT: Duration = Duration::from_secs(120);
/// How long the interpreter may stay quiet before the start fails.
const QUIET_LIMIT: Duration = Duration::from_secs(5);
/// How long an idle driver may take to answer one step.
const POLL: Duration = Duration::from_millis(100);
/// How long interrupted code may take to stop before the REPL counts as busy.
const INTERRUPT_GRACE: Duration = Duration::from_secs(2);
/// How long a ping may take when only the status is asked for.
const STATUS_LIMIT: Duration = Duration::from_secs(1);
/// How many of the child's last log lines a failed start hands back.
const STDERR_TAIL_LINES: usize = 40;

/// One interpreter and the dialogue with it.
struct Session {
    answer: PathBuf,
    handle: Option<ShellHandle>,
    cwd: PathBuf,
    cmd: Vec<String>,
    /// How a text names the interpreter.
    python: String,
    /// Every answer id carries a prefix of this session, so an answer that an
    /// earlier worker's call left behind is never taken for ours.
    prefix: String,
    ids: u64,
    /// True while code that ignored an interrupt can still hold the driver.
    stuck: bool,
}

thread_local! {
    static SESSIONS: RefCell<BTreeMap<String, Session>> = const { RefCell::new(BTreeMap::new()) };
    static ACTIVE: RefCell<BTreeMap<String, ReplState>> = const { RefCell::new(BTreeMap::new()) };
    // Once started, only an explicit start may replace a stopped interpreter.
    static STARTED: RefCell<BTreeSet<String>> = const { RefCell::new(BTreeSet::new()) };
}

/// Keep a directory reserved while a call has its interpreter checked out.
struct Lease {
    id: String,
    session: Option<Session>,
}

impl Lease {
    fn take(dir: &Path, state: ReplState) -> Result<Self, ReplState> {
        let id = id_of(dir);
        ACTIVE.with(|active| {
            use std::collections::btree_map::Entry;
            match active.borrow_mut().entry(id.clone()) {
                Entry::Occupied(entry) => Err(*entry.get()),
                Entry::Vacant(entry) => {
                    entry.insert(state);
                    Ok(())
                }
            }
        })?;
        let session = SESSIONS.with(|sessions| sessions.borrow_mut().remove(&id));
        Ok(Self { id, session })
    }
}

impl Drop for Lease {
    fn drop(&mut self) {
        if let Some(session) = self.session.take() {
            SESSIONS.with(|sessions| sessions.borrow_mut().insert(self.id.clone(), session));
        }
        ACTIVE.with(|active| active.borrow_mut().remove(&self.id));
    }
}

/// Restore the detached handle even if Vis cancels the caller while it awaits.
struct Attached<'s, 'c> {
    slot: &'s mut Option<ShellHandle>,
    task: Option<ShellTask<'c>>,
}

impl<'c> Attached<'_, 'c> {
    fn task(&mut self) -> Result<&mut ShellTask<'c>, Error> {
        self.task.as_mut().ok_or_else(gone)
    }
}

impl Drop for Attached<'_, '_> {
    fn drop(&mut self) {
        *self.slot = self.task.take().map(ShellTask::detach);
    }
}

fn attach<'s, 'c>(
    slot: &'s mut Option<ShellHandle>,
    cx: &'c CallContext,
) -> Result<Attached<'s, 'c>, Error> {
    let task = slot.take().ok_or_else(gone)?.attach(cx);
    Ok(Attached {
        slot,
        task: Some(task),
    })
}

/// Resolve relative directories against the session, not the worker scratch.
async fn directory(cx: &CallContext, cwd: &str) -> Result<PathBuf, Error> {
    let root = cx
        .session_root()
        .await?
        .ok_or_else(|| errors::failed("the session has no working directory"))?;
    let root = vis_lang::real_path(&root)?;
    if cwd.trim().is_empty() {
        return Ok(crate::project::recognized(&root).unwrap_or(root));
    }
    Ok(vis_lang::real_path(&crate::project::absolute(
        cwd.trim(),
        &root,
    ))?)
}

/// The id of the REPL of `dir`, stable for the directory.
#[must_use]
pub fn id_of(dir: &Path) -> String {
    // FNV-1a over the path: short, stable, and no dependency for it.
    let mut hash: u64 = 0xcbf2_9ce4_8422_2325;
    for byte in dir.to_string_lossy().as_bytes() {
        hash ^= u64::from(*byte);
        hash = hash.wrapping_mul(0x100_0000_01b3);
    }
    let digest: String = format!("{hash:016x}").chars().take(12).collect();
    format!("vis-lang-python-{digest}")
}

/// The directory that holds the driver and its replies.
///
/// # Errors
/// The directory cannot be created or written.
async fn rendezvous(cx: &CallContext, dir: &Path) -> Result<PathBuf, Error> {
    let scratch = crate::shell::session_scratch(cx).await?;
    let nonce = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .unwrap_or_default()
        .as_nanos();
    let place = scratch.join(format!("{}-{}-{nonce}", id_of(dir), std::process::id()));
    vis_lang::fs::create_dir(&place)?;
    let driver = place.join("driver.py");
    if !vis_lang::fs::read_to_string(&driver).is_ok_and(|text| text == driver_source()) {
        vis_lang::fs::write(&driver, driver_source())
            .map_err(|error| errors::failed(format!("the driver cannot be written: {error}")))?;
    }
    Ok(place)
}

/// One line that the driver reads.
#[derive(Clone, Default, Serialize)]
struct Request<'a> {
    id: String,
    op: Op,
    /// The source of an eval.
    #[serde(skip_serializing_if = "Option::is_none")]
    code: Option<&'a str>,
    /// The project of a refresh.
    #[serde(skip_serializing_if = "Option::is_none")]
    root: Option<&'a Path>,
    /// The modules of a refresh.
    #[serde(skip_serializing_if = "Option::is_none")]
    modules: Option<&'a [String]>,
}

#[derive(Clone, Copy, Default, PartialEq, Serialize)]
#[serde(rename_all = "lowercase")]
enum Op {
    #[default]
    Ping,
    Eval,
    Refresh,
}

/// The answer file of the driver.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Reply {
    #[serde(deserialize_with = "or_default")]
    id: String,
    #[serde(deserialize_with = "or_default")]
    out: String,
    #[serde(deserialize_with = "or_default")]
    err: String,
    #[serde(deserialize_with = "or_default")]
    value: String,
    #[serde(deserialize_with = "or_default")]
    exc: String,
    /// Only the compile step sets it.
    #[serde(deserialize_with = "or_default")]
    syntax: Option<SyntaxProblem>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct SyntaxProblem {
    #[serde(deserialize_with = "or_default")]
    line: u64,
    #[serde(deserialize_with = "or_default")]
    column: u64,
    #[serde(deserialize_with = "or_default")]
    message: String,
}

/// Only accept the atomic reply for this request, not the last eval's.
fn answer(path: &Path, wanted: &str) -> Option<Reply> {
    let reply: Reply = serde_json::from_slice(&vis_lang::fs::read(path).ok()?).ok()?;
    (reply.id == wanted).then_some(reply)
}

impl Session {
    fn next_id(&mut self) -> String {
        self.ids += 1;
        format!("{}-{}", self.prefix, self.ids)
    }

    /// Whether the child still runs, by the last status the host gave.
    fn is_alive(&mut self, cx: &CallContext) -> bool {
        let Some(handle) = self.handle.take() else {
            return false;
        };
        let task = handle.attach(cx);
        let is_running = task.is_running();
        self.handle = Some(task.detach());
        is_running
    }

    /// Whether the driver answers within `limit`.
    async fn ping(&mut self, cx: &CallContext, limit: Duration) -> Result<bool, Error> {
        let reply = self.talk(cx, Request::default(), limit).await?;
        Ok(reply.is_some())
    }

    /// Send one request with a new id and wait for the answer that carries it.
    ///
    /// Returns `None` when `limit` passes, and an error when the child is gone.
    async fn talk(
        &mut self,
        cx: &CallContext,
        mut request: Request<'_>,
        limit: Duration,
    ) -> Result<Option<Reply>, Error> {
        request.id = self.next_id();
        let line = serde_json::to_string(&request)
            .map_err(|error| errors::failed(format!("the request is not JSON: {error}")))?;
        let mut attached = attach(&mut self.handle, cx)?;
        let task = attached.task()?;
        if let Err(error) = task.send(format!("{line}\n"), false).await {
            // Refresh the cached state when stdin has closed since the last call.
            let _ = task.wait(Some(Duration::from_millis(5))).await;
            return Err(error);
        }
        let started = Instant::now();
        loop {
            if let Some(reply) = answer(&self.answer, &request.id) {
                return Ok(Some(reply));
            }
            let elapsed = started.elapsed();
            if elapsed >= limit {
                return Ok(None);
            }
            let delay = if elapsed < Duration::from_millis(25) {
                Duration::from_millis(2)
            } else {
                POLL
            };
            let step = limit.saturating_sub(elapsed).min(delay);
            task.wait(Some(step)).await?;
            if !task.is_running() {
                return Err(closed(&vis_lang::said(task).await));
            }
        }
    }

    /// Ask the driver to raise `KeyboardInterrupt` in its running eval.
    async fn interrupt(&mut self, cx: &CallContext) -> bool {
        let Ok(attached) = attach(&mut self.handle, cx) else {
            return false;
        };
        match &attached.task {
            Some(task) => task.send("!\n", false).await.is_ok(),
            None => false,
        }
    }
}

/// The error for a child that ended while a request was in flight.
fn closed(text: &str) -> Error {
    let said = tail_lines(text, STDERR_TAIL_LINES);
    errors::failed(format!(
        "Python REPL closed the connection; start it again with py.repl_start().{}",
        if said.is_empty() {
            String::new()
        } else {
            format!("\n{}", said.join("\n"))
        }
    ))
}

fn gone() -> Error {
    errors::failed("The Python REPL is not running; start it with py.repl_start().")
}

fn session_of(
    dir: &Path,
    session: Option<&Session>,
    state: ReplState,
    detail: &str,
) -> ReplSession {
    let is_running = state != ReplState::Stopped;
    ReplSession {
        language: "python".into(),
        id: id_of(dir),
        directory: abbreviate_home(dir),
        command: session.map_or_else(Vec::new, |session| session.cmd.clone()),
        is_running,
        state,
        detail: detail.into(),
    }
}

fn live_upgrade() -> Error {
    Error::fault(
        "repl-live",
        "this directory has a live REPL. Its globals are the work, so it is never replaced. Call py.repl_stop(), then py.repl_start(upgrade=True).",
        None,
    )
}

/// What a REPL call gives beside its result.
#[derive(Debug)]
pub struct Answered<T> {
    /// The answer of the REPL.
    pub result: T,
    /// What happened to the environment of the project.
    pub prepared: Prepared,
    /// The name of the interpreter, when the call has to tell it.
    pub python: Option<String>,
}

/// Start a persistent interpreter for `dir`, or keep the live one. The environment of the
/// project is ready before that.
///
/// # Errors
/// The interpreter is missing, or it failed to come up.
pub async fn start(
    cx: &CallContext,
    cwd: &str,
    upgrade: bool,
) -> Result<Answered<ReplSession>, Error> {
    let dir = directory(cx, cwd).await?;
    let mut lease = match Lease::take(&dir, ReplState::Warming) {
        Ok(lease) => lease,
        Err(_) if upgrade => return Err(live_upgrade()),
        Err(state) => {
            return Ok(Answered {
                result: session_of(&dir, None, state, state.wire()),
                prepared: Prepared::Ready,
                python: None,
            });
        }
    };
    let mut live = None;
    if let Some(session) = lease.session.as_mut() {
        let current = probe(cx, session).await?;
        if !current.is_running {
            lease.session = None;
        } else if upgrade {
            return Err(live_upgrade());
        } else {
            live = Some(current);
        }
    }
    let ready = if upgrade {
        environment::upgrade(cx, &dir).await?
    } else {
        environment::prepare(cx, &dir).await?
    };
    let session = match (lease.session.as_mut(), live) {
        (Some(session), Some(current)) if session.answer.file_exists() => {
            return Ok(Answered {
                result: current,
                prepared: ready.prepared,
                python: Some(session.python.clone()),
            });
        }
        (Some(session), _) => session,
        (None, _) => {
            let python = ready.interpreter(cx, &dir).await?;
            let session = lease.session.insert(launch(cx, &dir, python).await?);
            STARTED.with(|seen| seen.borrow_mut().insert(lease.id.clone()));
            session
        }
    };
    await_startup(cx, session).await?;
    Ok(Answered {
        result: session_of(&dir, Some(session), ReplState::Ready, "running"),
        prepared: ready.prepared,
        python: Some(session.python.clone()),
    })
}

async fn launch(cx: &CallContext, dir: &Path, python: Chosen) -> Result<Session, Error> {
    let cmd = python.argv();
    let place = rendezvous(cx, dir).await?;
    let mut words = cmd.clone();
    words.extend(["-c".to_owned(), LOADER.to_owned()]);
    let limit = idle_limit();
    #[cfg(windows)]
    let shell = cx.powershell("&");
    #[cfg(not(windows))]
    let shell = cx.bash("exec");
    let started = shell
        .args(words)
        .cwd(dir.to_string_lossy())
        // Avoid importing stale timestamp-based bytecode on the first eval.
        .env(bytecode::FOLDER, place.join("bytecode").to_string_lossy())
        .env(bytecode::REFUSED, "1")
        .env(Var::LangRendezvous, place.to_string_lossy())
        .env(Var::LangIdleS, limit.to_string())
        .stdin_open(true)
        .wait(Some(Duration::ZERO))
        .await?;
    Ok(Session {
        answer: place.join("answer.json"),
        handle: Some(started.detach()),
        cwd: dir.to_owned(),
        cmd: displayed(&cmd),
        python: python.label,
        prefix: format!("{:x}", std::process::id()),
        ids: 0,
        stuck: false,
    })
}

/// The command as the transcript shows it: the loader is elided.
fn displayed(cmd: &[String]) -> Vec<String> {
    let mut shown: Vec<String> = cmd.to_vec();
    shown.push("<vis python driver>".into());
    shown
}

/// How long the REPL may stay idle.
fn idle_limit() -> u64 {
    env::text(Var::LangIdleS)
        .and_then(|value| value.trim().parse::<f64>().ok())
        .map_or(DEFAULT_IDLE_S, |value| value.max(0.0) as u64)
}

/// Wait for the child's answer to its startup ping.
async fn await_startup(cx: &CallContext, session: &mut Session) -> Result<(), Error> {
    let deadline = Instant::now() + STARTUP_LIMIT;
    loop {
        if session.ping(cx, QUIET_LIMIT).await? {
            return Ok(());
        }
        if Instant::now() >= deadline {
            return Err(errors::failed(format!(
                "Python REPL gave no answer for {} s. {}",
                STARTUP_LIMIT.as_secs(),
                if session.is_alive(cx) {
                    "It still runs."
                } else {
                    "It has ended."
                }
            )));
        }
        if !session.is_alive(cx) {
            return Err(errors::failed(
                "Python REPL exited before it answered its startup ping",
            ));
        }
    }
}

/// Whether `cwd` has a live interpreter, and what launched it.
///
/// # Errors
/// The host refused a step.
pub async fn status(cx: &CallContext, cwd: &str) -> Result<ReplSession, Error> {
    let dir = directory(cx, cwd).await?;
    let mut lease = match Lease::take(&dir, ReplState::Busy) {
        Ok(lease) => lease,
        Err(state) => return Ok(session_of(&dir, None, state, state.wire())),
    };
    let Some(session) = lease.session.as_mut() else {
        return Ok(session_of(&dir, None, ReplState::Stopped, "not running"));
    };
    probe(cx, session).await
}

async fn probe(cx: &CallContext, session: &mut Session) -> Result<ReplSession, Error> {
    let (state, detail) = if !session.answer.file_exists() {
        let mut attached = attach(&mut session.handle, cx)?;
        if attached
            .task()?
            .wait(Some(Duration::from_millis(5)))
            .await?
        {
            (ReplState::Stopped, "not running")
        } else {
            (ReplState::Warming, "warming")
        }
    } else {
        match session.ping(cx, STATUS_LIMIT).await {
            Ok(true) => {
                session.stuck = false;
                (ReplState::Ready, "running")
            }
            Ok(false) => {
                session.stuck = true;
                (ReplState::Busy, BUSY)
            }
            Err(error) if session.is_alive(cx) => return Err(error),
            Err(_) => (ReplState::Stopped, "not running"),
        }
    };
    Ok(session_of(&session.cwd, Some(session), state, detail))
}

/// Stop this directory's interpreter. Safe when none is running.
///
/// # Errors
/// A call already holds the interpreter, or the host refused the stop.
pub async fn stop(cx: &CallContext, cwd: &str) -> Result<ReplSession, Error> {
    let dir = directory(cx, cwd).await?;
    let mut lease = Lease::take(&dir, ReplState::Busy).map_err(|state| {
        errors::failed(format!(
            "The Python REPL is {}; wait for the active call before stopping it.",
            state.wire()
        ))
    })?;
    let answer = session_of(&dir, lease.session.as_ref(), ReplState::Stopped, "stopped");
    if let Some(session) = lease.session.as_mut() {
        let mut attached = attach(&mut session.handle, cx)?;
        let task = attached.task()?;
        if task.is_running() {
            task.cancel().await?;
        }
    }
    lease.session = None;
    Ok(answer)
}

/// Evaluate `code` in the project REPL. The first use starts it in a ready environment.
///
/// # Errors
/// No interpreter runs in that directory, the eval passed `timeout`, or the
/// host refused a step.
pub async fn eval(
    cx: &CallContext,
    cwd: &str,
    code: &str,
    timeout: Duration,
) -> Result<Answered<ReplResult>, Error> {
    let dir = directory(cx, cwd).await?;
    let mut lease = Lease::take(&dir, ReplState::Busy).map_err(|_| errors::failed(BUSY))?;
    let (mut prepared, mut python) = (Prepared::Ready, None);
    if lease.session.is_none()
        && !STARTED.with(|seen| seen.borrow().contains(&lease.id))
        && crate::project::recognized(&dir).as_ref() == Some(&dir)
    {
        let ready = environment::prepare(cx, &dir).await?;
        let chosen = ready.interpreter(cx, &dir).await?;
        prepared = ready.prepared;
        python = Some(chosen.label.clone());
        lease.session = Some(launch(cx, &dir, chosen).await?);
        STARTED.with(|seen| seen.borrow_mut().insert(lease.id.clone()));
    }
    let request = Request {
        op: Op::Eval,
        code: Some(code),
        ..Request::default()
    };
    let result = run_request(cx, lease, code, request, timeout).await?;
    Ok(Answered {
        result,
        prepared,
        python,
    })
}

/// Reload loaded Python source modules without replacing the interpreter.
///
/// # Errors
/// No interpreter runs or the host refused a step.
pub async fn refresh(
    cx: &CallContext,
    cwd: &str,
    modules: &[String],
    timeout: Duration,
) -> Result<ReplResult, Error> {
    let dir = directory(cx, cwd).await?;
    let root = cx
        .session_root()
        .await?
        .ok_or_else(|| errors::failed("the session has no working directory"))?;
    let request = Request {
        op: Op::Refresh,
        root: Some(&root),
        modules: Some(modules),
        ..Request::default()
    };
    let lease = Lease::take(&dir, ReplState::Busy).map_err(|_| errors::failed(BUSY))?;
    run_request(cx, lease, "", request, timeout).await
}

async fn run_request(
    cx: &CallContext,
    mut lease: Lease,
    code: &str,
    request: Request<'_>,
    timeout: Duration,
) -> Result<ReplResult, Error> {
    let session = lease.session.as_mut().ok_or_else(gone)?;
    if !session.is_alive(cx) {
        return Err(gone());
    }
    if session.stuck {
        match probe(cx, session).await?.state {
            ReplState::Busy => return Err(errors::failed(BUSY)),
            ReplState::Stopped => return Err(gone()),
            ReplState::Warming | ReplState::Ready => {}
        }
    }
    if !session.answer.file_exists() {
        ACTIVE.with(|active| {
            active
                .borrow_mut()
                .insert(lease.id.clone(), ReplState::Warming)
        });
        await_startup(cx, session).await?;
        ACTIVE.with(|active| {
            active
                .borrow_mut()
                .insert(lease.id.clone(), ReplState::Busy)
        });
    }
    // If the caller is cancelled, the interpreter can still be evaluating.
    session.stuck = true;
    let label = if request.op == Op::Refresh {
        "refresh"
    } else {
        "eval"
    };
    let began = Instant::now();
    let limit = timeout.max(Duration::from_millis(1));
    let mut answer = session.talk(cx, request.clone(), limit).await;
    // Only the compile step sets syntax. A runtime SyntaxError must never replay code.
    let mut accepted = None;
    if let Ok(Some(original)) = &answer
        && original.syntax.is_some()
    {
        let proposal = crate::repair::repair(code);
        if proposal.changed && proposal.clean && !proposal.fixes.is_empty() {
            let retry = Request {
                code: Some(&proposal.source),
                ..request
            };
            if let Some(left) = limit.checked_sub(began.elapsed()) {
                match session.talk(cx, retry, left).await {
                    Ok(Some(reply)) if reply.syntax.is_some() => (),
                    result => {
                        accepted = Some(proposal);
                        answer = result;
                    }
                }
            }
        }
    }
    let answer = match answer {
        Ok(Some(answer)) => answer,
        Ok(None) => {
            let said = format!("Python {label} timed out after {}s", limit.as_secs_f64());
            let is_idle = session.interrupt(cx).await
                && session.ping(cx, INTERRUPT_GRACE).await.unwrap_or_default();
            if is_idle {
                session.stuck = false;
                let answer = result_of(
                    session,
                    Reply {
                        exc: format!(
                            "{said}. The code was interrupted with KeyboardInterrupt. The REPL answers again, and the changes the code made before it stopped stay."
                        ),
                        ..Reply::default()
                    },
                    code,
                    began,
                );
                return Ok(answer);
            }
            session.stuck = true;
            let answer = result_of(
                session,
                Reply {
                    exc: format!(
                        "{said}, and the code did not stop on KeyboardInterrupt. It can wait in a C call or catch the interrupt. The REPL is busy until the code ends. Call py.repl_stop() to end it, and lose its globals."
                    ),
                    ..Reply::default()
                },
                code,
                began,
            );
            return Ok(answer);
        }
        Err(error) => return Err(error),
    };
    let mut answer = result_of(session, answer, code, began);
    if let Some(proposal) = accepted {
        answer.repairs = proposal.notes();
        answer.code = proposal.source;
    }
    session.stuck = false;
    Ok(answer)
}

/// One driver answer as a `ReplResult`. Keep the code that actually ran.
fn result_of(session: &Session, answer: Reply, code: &str, began: Instant) -> ReplResult {
    let error = match answer.syntax {
        None => answer.exc,
        Some(syntax) => format!(
            "Line {}, column {}: {}. The code was not evaluated.\nNo safe repair exists. Fix the syntax, then evaluate again.\n{}",
            syntax.line, syntax.column, syntax.message, answer.exc
        ),
    };
    ReplResult {
        language: "python".into(),
        id: id_of(&session.cwd),
        value: answer.value,
        output: answer.out + &answer.err,
        error,
        duration_ms: u64::try_from(began.elapsed().as_millis()).unwrap_or(u64::MAX),
        is_running: true,
        code: code.to_owned(),
        repairs: Vec::new(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::{Value, json};
    use std::io::Write;
    use std::process::{Command, Stdio};

    #[test]
    fn repl_states_match_liveness() {
        for (state, alive) in [
            (ReplState::Warming, true),
            (ReplState::Ready, true),
            (ReplState::Busy, true),
            (ReplState::Stopped, false),
        ] {
            let row = session_of(Path::new("/project"), None, state, state.wire());
            assert_eq!(row.state, state);
            assert_eq!(row.is_running, alive);
        }
    }

    #[test]
    fn an_active_lease_reserves_its_project() {
        let root = Path::new("/project");
        let lease = Lease::take(root, ReplState::Warming).unwrap();
        assert_eq!(
            Lease::take(root, ReplState::Busy).err(),
            Some(ReplState::Warming)
        );
        drop(lease);
        assert!(Lease::take(root, ReplState::Busy).is_ok());
    }

    fn python() -> Option<String> {
        let name = if cfg!(windows) { "python" } else { "python3" };
        Command::new(name)
            .arg("--version")
            .output()
            .ok()?
            .status
            .success()
            .then(|| name.to_owned())
    }

    #[test]
    fn the_driver_keeps_globals_and_answers_one_json_line_per_request() {
        let python = python().expect("Python is required for the driver test");
        let place = std::env::temp_dir().join(format!("vis-repl-driver-{}", std::process::id()));
        std::fs::create_dir_all(&place).unwrap();
        let log = place.join("stderr.log");
        let driver = place.join("driver.py");
        std::fs::write(&driver, driver_source()).unwrap();
        let mut child = Command::new(python)
            .current_dir(&place)
            .args(["-c", LOADER])
            .env(Var::LangRendezvous, &place)
            .env(Var::LangIdleS, "60")
            .stdin(Stdio::piped())
            .stdout(Stdio::null())
            .stderr(std::fs::File::create(&log).unwrap())
            .spawn()
            .unwrap();
        let mut input = child.stdin.take().unwrap();
        let path = place.join("answer.json");
        let mut ask = |request: Value| {
            writeln!(input, "{request}").unwrap();
            input.flush().unwrap();
            let began = Instant::now();
            loop {
                if let Some(reply) = answer(&path, request["id"].as_str().unwrap()) {
                    break reply;
                }
                if child.try_wait().unwrap().is_some() || began.elapsed() >= Duration::from_secs(5)
                {
                    let _ = child.kill();
                    let status = child.wait().unwrap();
                    panic!(
                        "driver did not answer {request} ({status}): {}",
                        std::fs::read_to_string(&log).unwrap()
                    );
                }
                std::thread::sleep(Duration::from_millis(2));
            }
        };
        let ping = Request {
            id: "a".into(),
            ..Request::default()
        };
        assert_eq!(ask(json!(ping)).exc, "");
        let set = ask(json!({"code": "x = 41\nprint('hi')", "id": "b"}));
        assert_eq!(set.exc, "");
        assert_eq!(set.out, "hi\n");
        let kept = ask(json!({"code": "x + 1", "id": "c"}));
        assert_eq!(kept.value, "42");
        let multi = ask(json!({"code":"a = 40\na + 2", "id":"multi"}));
        assert_eq!(multi.value, "42");
        let raised = ask(json!({"code":"a += 1\nraise SyntaxError('runtime')", "id":"runtime"}));
        assert!(raised.syntax.is_none() && raised.exc.contains("SyntaxError"));
        let invalid = ask(json!({"code":"a += 1\nreturn 1", "id":"bad"}));
        assert_eq!(invalid.syntax.unwrap().line, 2);
        assert_eq!(ask(json!({"code":"a", "id":"once"})).value, "41");
        let large = ask(json!({"code": "print('a' * 200000)", "id": "big"}));
        assert_eq!(large.out.len(), 200001);
        assert!(answer(&path, "c").is_none());
        let broken = ask(json!({"code": "def f(:\n  pass", "id": "d"}));
        let syntax = broken.syntax.unwrap();
        assert!(syntax.line == 1 && syntax.column > 0 && !syntax.message.is_empty());
        let raised = ask(json!({"code": "1/0", "id": "e"}));
        assert!(raised.exc.contains("ZeroDivisionError"));
        let retry = ask(json!({"id": "retry", "code": concat!(
            "import os\n",
            "real_replace = os.replace\n",
            "def blocked_once(source, target):\n",
            "    os.replace = real_replace\n",
            "    raise PermissionError('reply file temporarily busy')\n",
            "os.replace = blocked_once\n",
            "42",
        )}));
        assert_eq!(retry.value, "42");
        let source = place.join("sample.py");
        std::fs::write(&source, "def value(): return 1\n").unwrap();
        assert_eq!(
            ask(
                json!({"id": "load", "code": "import sample\nfrom sample import value\nsample.value()"})
            ).value,
            "1"
        );
        let refresh = |id, modules: &[&str]| json!({"id": id, "op": "refresh", "root": place, "modules": modules});
        std::fs::write(&source, "def value(): return 2\n").unwrap();
        let before = ask(json!({"id":"before", "code":"sample.value()"}));
        assert_eq!(before.value, "1");
        assert_eq!(before.out, "");
        assert_ne!(ask(refresh("empty", &[])).exc, "");
        let refreshed = ask(refresh("fresh", &["sample"]));
        assert_eq!(refreshed.exc, "");
        assert_eq!(
            ask(json!({"id": "bindings", "code": "(x, sample.value(), value())"})).value,
            "(41, 2, 1)"
        );
        std::fs::write(
            &source,
            "def value(): return 3\nraise RuntimeError('reload')\n",
        )
        .unwrap();
        let failure = ask(refresh("failed", &["sample"]));
        assert!(failure.exc.contains("RuntimeError: reload"));
        assert_eq!(
            ask(json!({"id": "rollback", "code": "sample.value()"})).value,
            "2"
        );
        let first = place.join("first.py");
        std::fs::write(&first, "old = 1\n").unwrap();
        ask(json!({"id": "first", "code": "import first"}));
        std::fs::write(&first, "new = 2\n").unwrap();
        let failed = ask(refresh("batch", &["first", "sample"]));
        assert_ne!(failed.exc, "");
        assert_eq!(
            ask(json!({"id":"restored", "code":"(first.old, hasattr(first, 'new'))"})).value,
            "(1, False)"
        );
        let retry = ask(refresh("retry", &["first"]));
        assert_eq!(retry.exc, "");
        assert_eq!(
            ask(json!({"id":"clean", "code":"(hasattr(first, 'old'), first.new)"})).value,
            "(False, 2)"
        );
        std::fs::remove_file(source).unwrap();
        let removed = ask(refresh("removed", &["sample"]));
        assert!(removed.exc.contains("Source for sample is missing"));
        assert_eq!(ask(json!({"id": "retained", "code": "x"})).value, "41");
        drop(input);
        assert!(child.wait().unwrap().success());
        std::fs::remove_dir_all(&place).ok();
    }
}
