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
use vis_lang::fs::PathExt as _;

use serde_json::{Value, json};
use vis_extension::{
    CallContext, Error,
    services::{ShellHandle, ShellTask},
};
use vis_lang::{ReplResult, ReplSession};

use crate::{errors, interpreter};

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
/// How long a launcher may stay quiet: it installs the project first.
const LAUNCHER_QUIET: Duration = Duration::from_secs(60);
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
/// Launchers that install the project's packages before the interpreter starts.
const LAUNCHERS: [&str; 2] = ["uv", "poetry"];

/// One interpreter and the dialogue with it.
struct Session {
    answer: PathBuf,
    handle: Option<ShellHandle>,
    cwd: PathBuf,
    cmd: Vec<String>,
    /// Every answer id carries a prefix of this session, so an answer that an
    /// earlier worker's call left behind is never taken for ours.
    prefix: String,
    ids: u64,
    /// What the dependency installation did before this REPL started.
    sync: Option<crate::environment::Sync>,
    /// True while code that ignored an interrupt can still hold the driver.
    stuck: bool,
    changes: Changes,
    quiet: Duration,
}

/// A missing baseline cannot safely be recovered by taking a later snapshot.
enum Changes {
    New,
    Unavailable,
    Since {
        revision: String,
        pending: Vec<String>,
    },
}

thread_local! {
    static SESSIONS: RefCell<BTreeMap<String, Session>> = const { RefCell::new(BTreeMap::new()) };
    static ACTIVE: RefCell<BTreeMap<String, &'static str>> = const { RefCell::new(BTreeMap::new()) };
    static WARMED: RefCell<BTreeSet<String>> = const { RefCell::new(BTreeSet::new()) };
}

/// Keep a directory reserved while a call has its interpreter checked out.
struct Lease {
    id: String,
    session: Option<Session>,
}

impl Lease {
    fn take(dir: &Path, state: &'static str) -> Result<Self, &'static str> {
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

/// `path` with the home directory written as `~`.
#[must_use]
pub fn abbreviate_home(path: &Path) -> String {
    let text = path.to_string_lossy().into_owned();
    match vis_lang::fs::var_os("HOME") {
        Some(home) => {
            let home = home.to_string_lossy().into_owned();
            text.strip_prefix(&home)
                .map_or(text.clone(), |rest| format!("~{rest}"))
        }
        None => text,
    }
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

/// The `ping` request body.
fn ping(id: &str) -> Value {
    json!({"op": "ping", "id": id})
}

/// Only accept the atomic reply for this request, not the last eval's.
fn answer(path: &Path, wanted: &str) -> Option<Value> {
    let value: Value = serde_json::from_slice(&vis_lang::fs::read(path).ok()?).ok()?;
    (value["id"] == wanted).then_some(value)
}

/// The last `count` non-empty lines of `text`.
#[must_use]
pub fn tail_lines(text: &str, count: usize) -> Vec<String> {
    let mut lines: Vec<String> = text
        .lines()
        .filter(|line| !line.trim().is_empty())
        .map(str::to_owned)
        .collect();
    let start = lines.len().saturating_sub(count);
    lines.split_off(start)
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

    /// Send one request and wait for the answer that carries its id.
    ///
    /// Returns `None` when `limit` passes, and an error when the child is gone.
    async fn talk(
        &mut self,
        cx: &CallContext,
        request: &Value,
        limit: Duration,
    ) -> Result<Option<Value>, Error> {
        let wanted = request
            .get("id")
            .and_then(Value::as_str)
            .unwrap_or_default()
            .to_owned();
        let mut attached = attach(&mut self.handle, cx)?;
        let task = attached.task.as_mut().unwrap();
        let line = serde_json::to_string(request).unwrap_or_default();
        if let Err(error) = task.send(format!("{line}\n"), false).await {
            // Refresh the cached state when stdin has closed since the last call.
            let _ = task.wait(Some(Duration::from_millis(5))).await;
            return Err(error);
        }
        let started = Instant::now();
        loop {
            if let Some(reply) = answer(&self.answer, &wanted) {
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
                let text = task.logs().await.unwrap_or_default();
                return Err(closed(&text));
            }
        }
    }

    /// Ask the driver to raise `KeyboardInterrupt` in its running eval.
    async fn interrupt(&mut self, cx: &CallContext) -> bool {
        let Ok(attached) = attach(&mut self.handle, cx) else {
            return false;
        };
        attached
            .task
            .as_ref()
            .unwrap()
            .send("!\n", false)
            .await
            .is_ok()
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

fn session_of(dir: &Path, session: Option<&Session>, state: &str, detail: &str) -> ReplSession {
    let is_running = state != "stopped";
    let mut detail = detail.to_owned();
    if let Some(sync) = session.and_then(|session| session.sync.as_ref()) {
        detail.push_str(" · ");
        detail.push_str(&crate::environment::describe(sync, is_running));
    }
    ReplSession {
        language: "python".into(),
        id: id_of(dir),
        directory: abbreviate_home(dir),
        command: session.map_or_else(Vec::new, |session| session.cmd.clone()),
        is_running,
        state: state.into(),
        detail,
    }
}

/// Start once on the first relevant block. This path never runs an installer.
pub(crate) async fn warm(cx: &CallContext, dir: &Path) -> Result<(), Error> {
    let dir = vis_lang::real_path(dir)?;
    if !WARMED.with(|seen| seen.borrow_mut().insert(id_of(&dir))) {
        return Ok(());
    }
    let Ok(mut lease) = Lease::take(&dir, "warming") else {
        return Ok(());
    };
    if lease.session.is_none() {
        lease.session = Some(launch(cx, &dir, false, None).await?);
    }
    Ok(())
}

fn live_upgrade() -> Error {
    Error::fault(
        "repl-live",
        "this directory has a live REPL. Its globals are the work, so it is never replaced. Call py.repl_stop, then py.repl_start with upgrade.",
        None,
    )
}

/// Start a persistent interpreter for `dir`, or keep the live one.
///
/// # Errors
/// The interpreter is missing, or it failed to come up.
pub async fn start(cx: &CallContext, cwd: &str, upgrade: bool) -> Result<ReplSession, Error> {
    let dir = directory(cx, cwd).await?;
    let mut lease = match Lease::take(&dir, "warming") {
        Ok(lease) => lease,
        Err(_) if upgrade => return Err(live_upgrade()),
        Err(state) => return Ok(session_of(&dir, None, state, state)),
    };
    if let Some(session) = lease.session.as_mut() {
        let current = probe(cx, session).await?;
        if current.is_running {
            if upgrade {
                return Err(live_upgrade());
            }
            if !session.answer.file_exists() {
                await_startup(cx, session).await?;
                return Ok(session_of(&dir, Some(session), "ready", "running"));
            }
            return Ok(current);
        }
        lease.session = None;
    }
    let can_sync = crate::policy::can_sync(cx).await?;
    if upgrade && !can_sync {
        return Err(Error::fault(
            "dependency-sync-off",
            "upgrade needs dependency sync. It is off for this session, so no installer runs. Turn dependency sync on, then call py.repl_start with upgrade.",
            None,
        ));
    }
    let sync = crate::environment::sync(cx, &dir, can_sync, upgrade).await?;
    lease.session = Some(launch(cx, &dir, can_sync, Some(sync)).await?);
    WARMED.with(|seen| seen.borrow_mut().insert(lease.id.clone()));
    let session = lease.session.as_mut().unwrap();
    await_startup(cx, session).await?;
    Ok(session_of(&dir, Some(session), "ready", "running"))
}

async fn launch(
    cx: &CallContext,
    dir: &Path,
    can_sync: bool,
    sync: Option<crate::environment::Sync>,
) -> Result<Session, Error> {
    let place = rendezvous(cx, dir).await?;
    let cmd = interpreter::command_with(cx, dir, can_sync).await?;
    let quiet = if LAUNCHERS.contains(
        &Path::new(&cmd[0])
            .file_name()
            .unwrap_or_default()
            .to_string_lossy()
            .as_ref(),
    ) {
        LAUNCHER_QUIET
    } else {
        QUIET_LIMIT
    };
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
        .env(
            "PYTHONPYCACHEPREFIX",
            place.join("bytecode").to_string_lossy(),
        )
        .env("PYTHONDONTWRITEBYTECODE", "1")
        .env("VIS_LANG_RENDEZVOUS", place.to_string_lossy())
        .env("VIS_LANG_IDLE_S", limit.to_string())
        .stdin_open(true)
        .wait(Some(Duration::ZERO))
        .await?;
    Ok(Session {
        answer: place.join("answer.json"),
        handle: Some(started.detach()),
        cwd: dir.to_owned(),
        cmd: displayed(&cmd),
        prefix: format!("{:x}", std::process::id()),
        ids: 0,
        sync,
        stuck: false,
        changes: Changes::New,
        quiet,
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
    vis_lang::fs::var("VIS_LANG_IDLE_S")
        .ok()
        .and_then(|value| value.trim().parse::<f64>().ok())
        .map_or(DEFAULT_IDLE_S, |value| value.max(0.0) as u64)
}

/// Wait for the child's answer to its startup ping.
async fn await_startup(cx: &CallContext, session: &mut Session) -> Result<(), Error> {
    let quiet = session.quiet;
    let deadline = Instant::now() + STARTUP_LIMIT;
    loop {
        let wanted = session.next_id();
        match session.talk(cx, &ping(&wanted), quiet).await {
            Ok(Some(_)) => return Ok(()),
            Ok(None) => {}
            Err(error) => return Err(error),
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
    let mut lease = match Lease::take(&dir, "busy") {
        Ok(lease) => lease,
        Err(state) => return Ok(session_of(&dir, None, state, state)),
    };
    let Some(session) = lease.session.as_mut() else {
        return Ok(session_of(&dir, None, "stopped", "not running"));
    };
    probe(cx, session).await
}

async fn probe(cx: &CallContext, session: &mut Session) -> Result<ReplSession, Error> {
    let (state, detail) = if !session.answer.file_exists() {
        let mut attached = attach(&mut session.handle, cx)?;
        if attached
            .task
            .as_mut()
            .unwrap()
            .wait(Some(Duration::from_millis(5)))
            .await?
        {
            ("stopped", "not running")
        } else {
            ("warming", "warming")
        }
    } else {
        let wanted = session.next_id();
        match session.talk(cx, &ping(&wanted), STATUS_LIMIT).await {
            Ok(Some(_)) => {
                session.stuck = false;
                ("ready", "running")
            }
            Ok(None) => {
                session.stuck = true;
                ("busy", BUSY)
            }
            Err(error) if session.is_alive(cx) => return Err(error),
            Err(_) => ("stopped", "not running"),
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
    let mut lease = Lease::take(&dir, "busy").map_err(|state| {
        errors::failed(format!(
            "The Python REPL is {state}; wait for the active call before stopping it."
        ))
    })?;
    let answer = session_of(&dir, lease.session.as_ref(), "stopped", "stopped");
    if let Some(session) = lease.session.as_mut() {
        let mut attached = attach(&mut session.handle, cx)?;
        let task = attached.task.as_mut().unwrap();
        if task.is_running() {
            task.cancel().await?;
        }
    }
    lease.session = None;
    Ok(answer)
}

/// Evaluate `code` in the live interpreter, keeping globals between calls.
///
/// # Errors
/// No interpreter runs in that directory, the eval passed `timeout`, or the
/// host refused a step.
pub async fn eval(
    cx: &CallContext,
    cwd: &str,
    code: &str,
    timeout: Duration,
) -> Result<ReplResult, Error> {
    let dir = directory(cx, cwd).await?;
    run_request(cx, &dir, code, json!({"code": code}), timeout).await
}

/// Reload loaded Python source modules without replacing the interpreter.
///
/// # Errors
/// No interpreter runs, the gateway snapshot is incomplete or unavailable
/// for automatic discovery, or the host refused a step.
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
    let request = json!({"op": "refresh", "root": root, "modules": modules});
    run_request(cx, &dir, "", request, timeout).await
}

async fn run_request(
    cx: &CallContext,
    dir: &Path,
    code: &str,
    mut request: Value,
    timeout: Duration,
) -> Result<ReplResult, Error> {
    let mut lease = Lease::take(dir, "busy").map_err(|_| errors::failed(BUSY))?;
    let session = lease.session.as_mut().ok_or_else(gone)?;
    if !session.is_alive(cx) {
        return Err(gone());
    }
    if session.stuck {
        match probe(cx, session).await?.state.as_str() {
            "busy" => return Err(errors::failed(BUSY)),
            "stopped" => return Err(gone()),
            _ => {}
        }
    }
    if !session.answer.file_exists() {
        ACTIVE.with(|active| active.borrow_mut().insert(lease.id.clone(), "warming"));
        await_startup(cx, session).await?;
        ACTIVE.with(|active| active.borrow_mut().insert(lease.id.clone(), "busy"));
    }
    // Take the baseline under the lease, before the first user import. An
    // ordinary eval must never acknowledge changes to already loaded code.
    let first = matches!(session.changes, Changes::New);
    if first {
        session.changes = match vis_lang::affected(cx).await {
            Ok(snapshot) if snapshot.complete => Changes::Since {
                revision: snapshot.revision,
                pending: Vec::new(),
            },
            _ => Changes::Unavailable,
        };
    }
    let mut next = None;
    let refresh = request["op"] == "refresh";
    if refresh || !first {
        let mut paths = Vec::new();
        if let Changes::Since { revision, pending } = &session.changes
            && let Ok(snapshot) = vis_lang::affected_since(cx, revision).await
            && snapshot.complete
        {
            paths = snapshot.paths;
            paths.extend_from_slice(pending);
            next = Some(snapshot.revision);
        }
        if refresh && next.is_none() && request["modules"] == json!([]) {
            return Err(errors::failed(
                "Change history is incomplete. No modules were reloaded.",
            ));
        }
        if refresh {
            request["paths"] = json!(paths);
        } else {
            request["paths"] = json!(next.take().map(|_| paths));
            request["root"] = json!(cx.session_root().await?);
        }
    }
    // If the caller is cancelled, the interpreter can still be evaluating.
    session.stuck = true;
    let label = if request["op"] == "refresh" {
        "refresh"
    } else {
        "eval"
    };
    request["id"] = json!(session.next_id());
    let began = Instant::now();
    let limit = timeout.max(Duration::from_millis(1));
    let mut answer = session.talk(cx, &request, limit).await;
    // Only the compile step sets syntax. A runtime SyntaxError must never replay code.
    let mut accepted = None;
    if let Ok(Some(original)) = &answer
        && original.get("syntax").is_some_and(Value::is_object)
    {
        let proposal = crate::repair::repair(code);
        if proposal.changed && proposal.clean && !proposal.fixes.is_empty() {
            let mut retry = request;
            retry["code"] = json!(proposal.source);
            retry["id"] = json!(session.next_id());
            if let Some(left) = limit.checked_sub(began.elapsed()) {
                match session.talk(cx, &retry, left).await {
                    Ok(Some(reply)) if reply.get("syntax").is_some_and(Value::is_object) => (),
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
            let stopped = session.interrupt(cx).await;
            let pong = if stopped {
                let id = session.next_id();
                session
                    .talk(cx, &ping(&id), INTERRUPT_GRACE)
                    .await
                    .ok()
                    .flatten()
            } else {
                None
            };
            if pong.is_some() {
                session.stuck = false;
                let answer = result_of(
                    session,
                    &json!({"exc": format!("{said}. The code was interrupted with KeyboardInterrupt. The REPL answers again, and the changes the code made before it stopped stay.")}),
                    code,
                    began,
                );
                return Ok(answer);
            }
            session.stuck = true;
            let answer = result_of(
                session,
                &json!({"exc": format!("{said}, and the code did not stop on KeyboardInterrupt. It can wait in a C call or catch the interrupt. The REPL is busy until the code ends. Call py.repl_stop() to end it, and lose its globals.")}),
                code,
                began,
            );
            return Ok(answer);
        }
        Err(error) => return Err(error),
    };
    if let Some(revision) = next
        && answer["ok"] == true
    {
        // Explicit refresh may have left other loaded modules untouched.
        let pending = serde_json::from_value(answer["pending"].clone())
            .map_err(|_| errors::failed("missing pending paths in refresh reply"))?;
        session.changes = Changes::Since { revision, pending };
    }
    let mut answer = result_of(session, &answer, code, began);
    if let Some(proposal) = accepted {
        answer.repairs = proposal.notes();
        answer.code = proposal.source;
    }
    session.stuck = false;
    Ok(answer)
}

/// One driver answer as a `ReplResult`. Keep the code that actually ran.
fn result_of(session: &Session, answer: &Value, code: &str, began: Instant) -> ReplResult {
    let text = |key: &str| {
        answer
            .get(key)
            .and_then(Value::as_str)
            .unwrap_or_default()
            .to_owned()
    };
    let out = text("out");
    let err = text("err");
    let exc = text("exc");
    let syntax = answer.get("syntax").cloned().unwrap_or(Value::Null);
    let message = if syntax.is_null() {
        exc.clone()
    } else {
        format!(
            "Line {}, column {}: {}. The code was not evaluated.\nNo safe repair exists. Fix the syntax, then evaluate again.\n{}",
            syntax.get("line").and_then(Value::as_u64).unwrap_or(0),
            syntax.get("column").and_then(Value::as_u64).unwrap_or(0),
            syntax
                .get("message")
                .and_then(Value::as_str)
                .unwrap_or_default(),
            exc
        )
    };
    ReplResult {
        language: "python".into(),
        id: id_of(&session.cwd),
        value: text("value"),
        output: format!("{out}{err}"),
        error: message,
        duration_ms: u64::try_from(began.elapsed().as_millis()).unwrap_or(u64::MAX),
        is_running: true,
        code: code.to_owned(),
        repairs: Vec::new(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::io::Write;
    use std::process::{Command, Stdio};

    #[test]
    fn the_id_of_a_directory_is_stable_and_differs_between_directories() {
        let one = Path::new("/p/app");
        assert_eq!(id_of(one), id_of(Path::new("/p/app")));
        assert_ne!(id_of(one), id_of(Path::new("/p/other")));
        assert!(id_of(one).starts_with("vis-lang-python-"));
    }

    #[test]
    fn repl_states_match_liveness() {
        for (state, alive) in [
            ("warming", true),
            ("ready", true),
            ("busy", true),
            ("stopped", false),
        ] {
            let row = session_of(Path::new("/project"), None, state, state);
            assert_eq!(row.state, state);
            assert_eq!(row.is_running, alive);
        }
    }

    #[test]
    fn an_active_lease_reserves_its_project() {
        let root = Path::new("/project");
        let lease = Lease::take(root, "warming").unwrap();
        assert_eq!(Lease::take(root, "busy").err(), Some("warming"));
        drop(lease);
        assert!(Lease::take(root, "busy").is_ok());
    }

    #[test]
    fn empty_lines_come_off_a_tail() {
        assert_eq!(tail_lines("a\n\n b \n", 1), [" b "]);
    }

    #[test]
    fn the_loader_runs_the_driver_from_the_rendezvous() {
        assert!(LOADER.contains("VIS_LANG_RENDEZVOUS"));
        assert!(LOADER.contains("driver.py"));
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
            .env("VIS_LANG_RENDEZVOUS", &place)
            .env("VIS_LANG_IDLE_S", "60")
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
        assert_eq!(
            ask(json!({"op": "ping", "id": "a"})),
            json!({"ok": true, "pong": true, "id": "a"})
        );
        let set = ask(json!({"code": "x = 41\nprint('hi')", "id": "b"}));
        assert_eq!(set["ok"], true);
        assert_eq!(set["out"], "hi\n");
        let kept = ask(json!({"code": "x + 1", "id": "c"}));
        assert_eq!(kept["value"], "42");
        let multi = ask(json!({"code":"a = 40\na + 2", "id":"multi"}));
        assert_eq!(multi["value"], "42");
        let raised = ask(json!({"code":"a += 1\nraise SyntaxError('runtime')", "id":"runtime"}));
        assert!(raised["syntax"].is_null());
        let invalid = ask(json!({"code":"a += 1\nreturn 1", "id":"bad"}));
        assert_eq!(invalid["syntax"]["line"], 2);
        assert_eq!(ask(json!({"code":"a", "id":"once"}))["value"], "41");
        let large = ask(json!({"code": "print('a' * 200000)", "id": "big"}));
        assert_eq!(large["out"].as_str().unwrap().len(), 200001);
        assert!(answer(&path, "c").is_none());
        let broken = ask(json!({"code": "def f(:\n  pass", "id": "d"}));
        assert_eq!(broken["ok"], false);
        assert_eq!(broken["syntax"]["line"], 1);
        let raised = ask(json!({"code": "1/0", "id": "e"}));
        assert!(
            raised["exc"]
                .as_str()
                .unwrap()
                .contains("ZeroDivisionError")
        );
        let retry = ask(json!({"id": "retry", "code": concat!(
            "import os\n",
            "real_replace = os.replace\n",
            "def blocked_once(source, target):\n",
            "    os.replace = real_replace\n",
            "    raise PermissionError('reply file temporarily busy')\n",
            "os.replace = blocked_once\n",
            "42",
        )}));
        assert_eq!(retry["value"], "42");
        let source = place.join("sample.py");
        std::fs::write(&source, "def value(): return 1\n").unwrap();
        assert_eq!(
            ask(
                json!({"id": "load", "code": "import sample\nfrom sample import value\nsample.value()"})
            )["value"],
            "1"
        );
        let refresh = |id, modules: &[&str]| json!({"id": id, "op": "refresh", "root": place, "paths": ["sample.py"], "modules": modules});
        std::fs::write(&source, "def value(): return 2\n").unwrap();
        let stale = ask(
            json!({"id":"stale", "code":"sample.value()", "root":place, "paths":["sample.py"]}),
        );
        assert_eq!(stale["value"], "1");
        assert!(stale["out"].as_str().unwrap().contains("sample.py"));
        let refreshed = ask(refresh("fresh", &[]));
        assert_eq!(refreshed["ok"], true, "{refreshed}");
        assert_eq!(
            ask(json!({"id": "bindings", "code": "(x, sample.value(), value())"}))["value"],
            "(41, 2, 1)"
        );
        std::fs::write(
            &source,
            "def value(): return 3\nraise RuntimeError('reload')\n",
        )
        .unwrap();
        let failure = ask(refresh("failed", &["sample"]));
        assert!(
            failure["exc"]
                .as_str()
                .unwrap()
                .contains("RuntimeError: reload")
        );
        assert_eq!(
            ask(json!({"id": "rollback", "code": "sample.value()"}))["value"],
            "2"
        );
        let first = place.join("first.py");
        std::fs::write(&first, "old = 1\n").unwrap();
        ask(json!({"id": "first", "code": "import first"}));
        std::fs::write(&first, "new = 2\n").unwrap();
        let failed = ask(refresh("batch", &["first", "sample"]));
        assert_eq!(failed["ok"], false);
        assert_eq!(
            ask(json!({"id":"restored", "code":"(first.old, hasattr(first, 'new'))"}))["value"],
            "(1, False)"
        );
        let retry = ask(refresh("retry", &["first"]));
        assert_eq!(retry["ok"], true);
        assert_eq!(retry["pending"], json!(["sample.py"]));
        assert_eq!(
            ask(json!({"id":"clean", "code":"(hasattr(first, 'old'), first.new)"}))["value"],
            "(False, 2)"
        );
        std::fs::remove_file(source).unwrap();
        let removed = ask(refresh("removed", &[]));
        assert!(
            removed["exc"]
                .as_str()
                .unwrap()
                .contains("Source for sample is missing")
        );
        assert_eq!(ask(json!({"id": "retained", "code": "x"}))["value"], "41");
        drop(input);
        assert!(child.wait().unwrap().success());
        std::fs::remove_dir_all(&place).ok();
    }
}
