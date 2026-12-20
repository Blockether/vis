//! A persistent, project-scoped compiler per calling Vis session.
use crate::{
    ipc,
    wire::{Reply, Request},
};
use std::{
    cell::RefCell,
    collections::BTreeMap,
    path::{Path, PathBuf},
    time::{Duration, Instant},
};

use serde::Serialize;
use serde_json::Value;
use vis_extension::{CallContext, Error, services::ShellHandle};
use vis_lang::{ReplResult, ReplSession};

use crate::errors;

/// The subcommand that makes this binary the driver.
const DRIVER_ARG: &str = "--rust-driver";
/// What an eval that meets a running one is told.
pub const BUSY: &str = "The REPL is busy: code from an earlier eval still runs in it.";
/// Seconds without a request after which the REPL ends itself; 0 never ends it.
pub const DEFAULT_IDLE_S: u64 = 900;
/// Longest a start waits for the driver's first ping: the first eval compiles
/// the project's dependencies.
const STARTUP_LIMIT: Duration = Duration::from_secs(600);
/// How long interrupted code may take to stop before the REPL counts as busy.
const INTERRUPT_GRACE: Duration = Duration::from_secs(2);
/// How long a ping may take when only the status is asked for.
const STATUS_LIMIT: Duration = Duration::from_secs(1);
/// How many of the child's last log lines a failed start hands back.
const STDERR_TAIL_LINES: usize = 40;
/// Files that name a Rust project. The nearest one above the start wins.
const PROJECT_MARKERS: [&str; 3] = ["Cargo.toml", "rust-toolchain.toml", ".git"];

/// One driver, its directory and the dialogue with it.
struct Session {
    channel: ipc::Channel,
    imports: crate::workspace::Imports,
    handle: Option<ShellHandle>,
    /// Project directory the driver runs in.
    cwd: PathBuf,
    /// The Vis session that owns this REPL: another agent gets another one.
    owner: String,
    cmd: Vec<String>,
    /// True while code that ignored an interrupt can still hold the driver.
    stuck: bool,
    warmup: Option<String>,
    revision: Option<String>,
}

// Short display IDs are never lookup keys. Keep the original OS path.
type Key = (String, PathBuf);

fn key(owner: &str, dir: &Path) -> Key {
    (owner.to_owned(), dir.to_owned())
}

thread_local! {
    static SESSIONS: RefCell<BTreeMap<Key, Session>> = const { RefCell::new(BTreeMap::new()) };
    static IN_USE: RefCell<std::collections::BTreeSet<Key>> = const { RefCell::new(std::collections::BTreeSet::new()) };
}

/// The session is out of the map across awaits. Never launch another driver for its key.
struct Lease(Key);
impl Lease {
    fn acquire(id: &Key) -> Result<Self, Error> {
        if !IN_USE.with(|keys| keys.borrow_mut().insert(id.clone())) {
            return Err(errors::failed(BUSY));
        }
        Ok(Self(id.clone()))
    }
}
impl Drop for Lease {
    fn drop(&mut self) {
        IN_USE.with(|keys| keys.borrow_mut().remove(&self.0));
    }
}

fn take_live(id: &Key, cx: &CallContext) -> Option<Session> {
    let mut existing = SESSIONS.with(|sessions| sessions.borrow_mut().remove(id));
    if existing
        .as_mut()
        .is_some_and(|s| s.channel.closed() || !s.is_alive(cx))
    {
        return None;
    }
    existing
}

/// The Vis session that calls, which scopes every REPL.
///
/// # Errors
/// The host names no calling session.
async fn owner_of(cx: &CallContext) -> Result<String, Error> {
    let caller: Value = cx.host_call("caller", ()).await?;
    caller
        .get("session_id")
        .and_then(Value::as_str)
        .filter(|id| !id.is_empty())
        .map(str::to_owned)
        .ok_or_else(|| errors::failed("the host gave no calling session"))
}

/// The nearest project above `dir`.
fn project_dir(dir: &Path) -> PathBuf {
    let mut at = Some(dir);
    while let Some(path) = at {
        if PROJECT_MARKERS.iter().any(|name| path.join(name).exists()) {
            return path.to_path_buf();
        }
        at = path.parent();
    }
    dir.to_path_buf()
}

/// The calling session and the project directory of `cwd`.
async fn directories(cx: &CallContext, cwd: &str) -> Result<(String, PathBuf), Error> {
    let root = cx
        .session_root()
        .await?
        .ok_or_else(|| errors::failed("the session has no working directory"))?;
    let named = Path::new(cwd.trim());
    let dir = if named.is_absolute() {
        named.to_path_buf()
    } else {
        root.join(named)
    };
    let dir = dir.canonicalize()?;
    let owner = owner_of(cx).await?;
    Ok((owner, project_dir(&dir)))
}

/// The id of the REPL of `dir` in the session `owner`.
#[must_use]
pub fn id_of(owner: &str, dir: &Path) -> String {
    // FNV-1a over the session and the path: short, stable, and no dependency.
    let mut hash: u64 = 0xcbf2_9ce4_8422_2325;
    let path = dir.to_string_lossy();
    for byte in owner.as_bytes().iter().chain(path.as_bytes()) {
        hash ^= u64::from(*byte);
        hash = hash.wrapping_mul(0x100_0000_01b3);
    }
    let digest: String = format!("{hash:016x}").chars().take(12).collect();
    format!("vis-lang-rust-{digest}")
}

/// `path` with the home directory written as `~`.
#[must_use]
pub fn abbreviate_home(path: &Path) -> String {
    let text = path.to_string_lossy().into_owned();
    match std::env::var_os("HOME") {
        Some(home) => {
            let home = home.to_string_lossy().into_owned();
            text.strip_prefix(&home)
                .map_or(text.clone(), |rest| format!("~{rest}"))
        }
        None => text,
    }
}

/// The private scratch directory for this driver.
///
/// # Errors
/// The directory cannot be created, or the session has no scratch.
async fn rendezvous(cx: &CallContext, id: &str) -> Result<PathBuf, Error> {
    let env: BTreeMap<String, String> = cx.host_call("hook-env", ()).await?;
    let scratch = env
        .get("VIS_SESSION_TMPDIR")
        .ok_or_else(|| errors::failed("Missing session scratch"))?;
    let nonce = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .unwrap_or_default()
        .as_nanos();
    let place = Path::new(scratch).join(format!("{id}-{}-{nonce}", std::process::id()));
    std::fs::create_dir_all(place.join("scratch"))?;
    Ok(place)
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

    async fn talk(
        &mut self,
        cx: &CallContext,
        request: Request,
        limit: Duration,
    ) -> Result<Option<Reply>, Error> {
        match self.channel.call(request, limit).await {
            Ok(reply) => Ok(reply),
            Err(error) => {
                let mut detail = error.to_string();
                if let Some(handle) = self.handle.take() {
                    let mut task = handle.attach(cx);
                    if let Ok(logs) = task.logs().await {
                        detail.push_str(&logs);
                    }
                    let _ = task.cancel().await;
                }
                Err(closed(&detail))
            }
        }
    }
}

/// The error for a child that ended while a request was in flight.
fn closed(text: &str) -> Error {
    let said = tail_lines(text, STDERR_TAIL_LINES);
    errors::failed(format!(
        "Rust REPL closed the connection.{}",
        if said.is_empty() {
            String::new()
        } else {
            format!("\n{}", said.join("\n"))
        }
    ))
}

fn gone() -> Error {
    errors::failed("The Rust REPL is not running.")
}

/// A `repl` answer as a session, its detail in plain words.
fn session_of(session: &Session, is_running: bool, happened: &str) -> ReplSession {
    let mut detail = vec![happened.to_owned()];
    if session.stuck {
        detail.push("busy".into());
    }
    ReplSession {
        language: "rust".into(),
        id: id_of(&session.owner, &session.cwd),
        directory: abbreviate_home(&session.cwd),
        command: session.cmd.clone(),
        state: if !is_running {
            "stopped"
        } else if session.warmup.is_some() {
            "warming"
        } else if session.stuck {
            "busy"
        } else {
            "ready"
        }
        .into(),
        is_running,
        detail: detail.join(" · "),
    }
}

/// Avoid booting a compiler for unrelated blocks or for status and stop calls.
pub fn relevant(code: &str) -> bool {
    code.match_indices("rs.").any(|(i, _)| {
        !code[..i].ends_with(|c: char| c.is_alphanumeric() || c == '_' || c == '.')
            && [
                "workspace",
                "check",
                "format",
                "run_tests",
                "build",
                "repl_eval",
            ]
            .iter()
            .any(|name| {
                code[i + 3..]
                    .strip_prefix(name)
                    .is_some_and(|s| s.trim_start().starts_with('('))
            })
    })
}

pub async fn warm(cx: &CallContext) -> Result<(), Error> {
    let (owner, dir) = directories(cx, "").await?;
    if !dir.join("Cargo.toml").is_file() {
        return Ok(());
    }
    let id = key(&owner, &dir);
    thread_local! {static ATTEMPTED:RefCell<std::collections::BTreeSet<Key>>=const{RefCell::new(std::collections::BTreeSet::new())};}
    if ATTEMPTED.with(|ids| ids.borrow_mut().insert(id.clone()))
        && !SESSIONS.with(|s| s.borrow().contains_key(&id))
    {
        start(cx, "", true).await?;
    }
    Ok(())
}

// A detached preheat may finish between calls. Poll only drivers that have
// not yet accepted code; a cancelled poll must never discard user bindings.
async fn poll_preheat(cx: &CallContext, id: &Key) -> Result<(), Error> {
    let warming = SESSIONS.with(|sessions| {
        sessions
            .borrow()
            .get(id)
            .is_some_and(|s| s.warmup.is_some())
    });
    if warming && let Some(mut session) = take_live(id, cx) {
        if session
            .talk(cx, Request::Ping, Duration::from_millis(50))
            .await?
            .is_some()
        {
            session.warmup = None;
        }
        SESSIONS.with(|sessions| sessions.borrow_mut().insert(id.to_owned(), session));
    }
    Ok(())
}

/// Start the project's driver, or keep the live one.
///
/// # Errors
/// This binary cannot be found, or the driver failed to come up.
pub async fn start(cx: &CallContext, cwd: &str, background: bool) -> Result<ReplSession, Error> {
    let (owner, dir) = directories(cx, cwd).await?;
    let id = key(&owner, &dir);
    let _lease = Lease::acquire(&id)?;
    if background {
        poll_preheat(cx, &id).await?;
    }
    let session = match take_live(&id, cx) {
        Some(mut session) => {
            if !background && session.warmup.is_some() {
                await_startup(cx, &mut session).await?;
            }
            session
        }
        None if background => {
            let deadline = std::time::SystemTime::now() + Duration::from_secs(85);
            let Some(marker) = vis_lang::try_warmup(cx).await? else {
                return Ok(idle_session(
                    &owner,
                    &dir,
                    "build slot busy; no preheat started",
                ));
            };
            match launch(cx, owner, dir, Some((&marker, deadline))).await {
                Ok(session) => session,
                Err(error) => {
                    vis_lang::finish_warmup(cx, &marker).await?;
                    return Err(error);
                }
            }
        }
        None => {
            vis_lang::acquire_build(cx, true).await?;
            let session = launch(cx, owner, dir, None).await?;
            vis_lang::release_build(cx).await?;
            session
        }
    };
    let detail = if session.warmup.is_some() {
        "warming"
    } else {
        "running"
    };
    let result = session_of(&session, true, detail);
    SESSIONS.with(|sessions| sessions.borrow_mut().insert(id, session));
    Ok(result)
}

async fn launch(
    cx: &CallContext,
    owner: String,
    dir: PathBuf,
    warmup: Option<(&str, std::time::SystemTime)>,
) -> Result<Session, Error> {
    let id = id_of(&owner, &dir);
    let snapshot = vis_lang::affected(cx).await?;
    let covered = snapshot.complete && crate::affected::covers_project(cx, &dir).await?;
    let place = rendezvous(cx, &id).await?;
    let exe = std::env::current_exe().map_err(|error| {
        errors::failed(format!(
            "this extension cannot find its own binary: {error}"
        ))
    })?;
    let exe = exe.to_string_lossy().into_owned();
    let scratch = place.join("scratch").to_string_lossy().into_owned();
    let idle: Option<String> = cx.host_call("host-env", "VIS_LANG_IDLE_S").await?;
    let limit = idle_limit(idle.as_deref());
    #[cfg(windows)]
    let shell = cx.powershell("&");
    #[cfg(not(windows))]
    let shell = cx.bash("exec");
    let (listener, secret) = ipc::listen()?;
    let (marker, deadline) = warmup.unwrap_or(("", std::time::UNIX_EPOCH));
    let mut started = shell
        .arg(exe.clone())
        .arg(DRIVER_ARG)
        .cwd(dir.to_string_lossy())
        .env("VIS_RS_PORT", listener.local_addr()?.port().to_string())
        .env("EVCXR_TMPDIR", scratch)
        .env("VIS_RS_WARMED", marker)
        .env(
            "VIS_RS_DEADLINE",
            deadline
                .duration_since(std::time::UNIX_EPOCH)
                .unwrap_or_default()
                .as_secs()
                .to_string(),
        )
        .env("VIS_LANG_IDLE_S", limit.to_string())
        .stdin_open(true)
        .wait(Some(Duration::ZERO))
        .await?;
    if let Err(e) = started.send(format!("{secret}\n"), false).await {
        let _ = started.cancel().await;
        return Err(e);
    }
    let channel = match ipc::Channel::accept(listener, secret).await {
        Ok(channel) => channel,
        Err(e) => {
            let logs = started.logs().await.unwrap_or_default();
            let _ = started.cancel().await;
            return Err(closed(&format!("{e}\n{logs}")));
        }
    };
    let mut session = Session {
        channel,
        imports: Default::default(),
        handle: Some(started.detach()),
        cwd: dir.clone(),
        owner,
        cmd: vec![exe, DRIVER_ARG.to_owned()],
        stuck: false,
        warmup: warmup.map(|(marker, _)| marker.to_owned()),
        revision: covered.then_some(snapshot.revision),
    };
    if warmup.is_none() {
        await_startup(cx, &mut session).await?;
    }
    Ok(session)
}

/// How long the REPL may stay idle.
fn idle_limit(value: Option<&str>) -> u64 {
    value
        .and_then(|v| v.trim().parse::<f64>().ok())
        .filter(|seconds| seconds.is_finite() && *seconds >= 0.0)
        .map_or(DEFAULT_IDLE_S, |seconds| seconds.ceil() as u64)
}

/// Wait for the driver's answer to its startup ping.
async fn await_startup(cx: &CallContext, session: &mut Session) -> Result<(), Error> {
    if session
        .talk(cx, Request::Ping, STARTUP_LIMIT)
        .await?
        .is_none()
    {
        if let Some(handle) = session.handle.take() {
            handle.attach(cx).cancel().await?;
        }
        return Err(errors::failed("Rust REPL startup timed out"));
    }
    session.warmup = None;
    Ok(())
}

/// A directory without a live REPL.
fn idle_session(owner: &str, dir: &Path, detail: &str) -> ReplSession {
    ReplSession {
        language: "rust".into(),
        id: id_of(owner, dir),
        directory: abbreviate_home(dir),
        command: Vec::new(),
        state: "stopped".into(),
        is_running: false,
        detail: detail.into(),
    }
}

/// Whether this project has a live driver, and what launched it.
///
/// # Errors
/// The host refused a step.
pub async fn status(cx: &CallContext, cwd: &str) -> Result<ReplSession, Error> {
    let (owner, dir) = directories(cx, cwd).await?;
    let id = key(&owner, &dir);
    let Ok(_lease) = Lease::acquire(&id) else {
        return Ok(ReplSession {
            state: "busy".into(),
            is_running: true,
            ..idle_session(&owner, &dir, BUSY)
        });
    };
    let found = SESSIONS.with(|sessions| sessions.borrow_mut().remove(&id));
    let Some(mut session) = found else {
        return Ok(idle_session(&owner, &dir, "not running"));
    };
    let pong = session.talk(cx, Request::Ping, STATUS_LIMIT).await;
    let detail = match pong {
        Ok(Some(_)) => {
            session.warmup = None;
            session.stuck = false;
            "running"
        }
        Ok(None) if session.warmup.is_some() => "warming",
        Ok(None) => {
            session.stuck = true;
            BUSY
        }
        Err(error) if session.is_alive(cx) => {
            SESSIONS.with(|sessions| sessions.borrow_mut().insert(id, session));
            return Err(error);
        }
        Err(_) => return Ok(session_of(&session, false, "not running")),
    };
    let answer = session_of(&session, true, detail);
    SESSIONS.with(|sessions| sessions.borrow_mut().insert(id, session));
    Ok(answer)
}

/// Stop this project's driver. Safe when none is running.
///
/// # Errors
/// The host refused the stop.
pub async fn stop(cx: &CallContext, cwd: &str) -> Result<ReplSession, Error> {
    let (owner, dir) = directories(cx, cwd).await?;
    let id = key(&owner, &dir);
    let _lease = Lease::acquire(&id)?;
    let found = SESSIONS.with(|sessions| sessions.borrow_mut().remove(&id));
    let Some(session) = found else {
        return Ok(idle_session(&owner, &dir, "not running"));
    };
    let answer = session_of(&session, false, "stopped");
    if let Some(handle) = session.handle {
        let mut task = handle.attach(cx);
        task.cancel().await?;
        if let Some(marker) = session.warmup {
            vis_lang::finish_warmup(cx, &marker).await?;
        }
    }
    Ok(answer)
}

#[derive(Serialize, schemars::JsonSchema)]
pub struct RefreshResult {
    session: ReplSession,
    revision: String,
    complete: bool,
    freshness: Freshness,
    restarted: bool,
}

#[derive(Debug, PartialEq, Serialize, schemars::JsonSchema)]
#[serde(rename_all = "lowercase")]
enum Freshness {
    Current,
    Changed,
    Unknown,
}

fn freshness(revision: Option<&str>, snapshot: &vis_lang::Affected) -> Freshness {
    match revision {
        Some(r) if snapshot.complete => {
            if r == snapshot.revision && snapshot.paths.is_empty() {
                Freshness::Current
            } else {
                Freshness::Changed
            }
        }
        _ => Freshness::Unknown,
    }
}

async fn checkout(cx: &CallContext, previous: Option<&str>) -> Result<vis_lang::Affected, Error> {
    match previous {
        Some(revision) => vis_lang::affected_since(cx, revision).await,
        None => vis_lang::affected(cx).await,
    }
}

pub async fn refresh(cx: &CallContext, cwd: &str, restart: bool) -> Result<RefreshResult, Error> {
    let (owner, dir) = directories(cx, cwd).await?;
    let id = key(&owner, &dir);
    let _lease = Lease::acquire(&id)?;
    poll_preheat(cx, &id).await?;
    // Leave bindings in the map while waiting for admission.
    let live = SESSIONS.with(|sessions| {
        let mut sessions = sessions.borrow_mut();
        let session = sessions.get_mut(&id)?;
        if session.channel.closed() || !session.is_alive(cx) {
            sessions.remove(&id);
            return None;
        }
        Some((
            session_of(session, true, "bindings kept"),
            session.revision.clone(),
        ))
    });
    let restarted = restart && live.is_some();
    let (session, previous) = if restarted {
        vis_lang::acquire_build(cx, true).await?;
        if let Some(old) = take_live(&id, cx)
            && let Some(handle) = old.handle
        {
            handle.attach(cx).cancel().await?;
        }
        let session = launch(cx, owner, dir, None).await?;
        let state = (
            session_of(&session, true, "restarted; previous bindings discarded"),
            session.revision.clone(),
        );
        SESSIONS.with(|sessions| sessions.borrow_mut().insert(id, session));
        vis_lang::release_build(cx).await?;
        state
    } else {
        live.unwrap_or_else(|| (idle_session(&owner, &dir, "not running"), None))
    };
    let snapshot = checkout(cx, previous.as_deref()).await?;
    Ok(RefreshResult {
        session,
        freshness: freshness(previous.as_deref(), &snapshot),
        revision: snapshot.revision,
        complete: snapshot.complete && previous.is_some(),
        restarted,
    })
}

/// Evaluate `code` in the live driver, keeping its state between calls.
///
/// # Errors
/// The driver failed, the eval passed `limit`, or the host
/// refused a step.
pub async fn eval(
    cx: &CallContext,
    cwd: &str,
    code: &str,
    limit: Duration,
) -> Result<ReplResult, Error> {
    let (owner, dir) = directories(cx, cwd).await?;
    let id = key(&owner, &dir);
    let _lease = Lease::acquire(&id)?;
    // Keep an existing session in the map until the queue admits this call.
    vis_lang::acquire_build(cx, true).await?;
    let mut session = match take_live(&id, cx) {
        Some(session) => session,
        None => launch(cx, owner, dir, None).await?,
    };
    if !session.is_alive(cx) {
        return Err(gone());
    }
    if session.warmup.is_some() {
        await_startup(cx, &mut session).await?;
    }
    let answer = evaluate(cx, &mut session, code, limit).await;
    if session.handle.is_some() {
        SESSIONS.with(|sessions| sessions.borrow_mut().insert(id, session));
    }
    answer
}

async fn evaluate(
    cx: &CallContext,
    session: &mut Session,
    code: &str,
    limit: Duration,
) -> Result<ReplResult, Error> {
    let previous = session.revision.as_deref();
    let snapshot = checkout(cx, previous).await?;
    let note = match freshness(previous, &snapshot) {
        Freshness::Current => "",
        Freshness::Changed => "Checkout changed since REPL startup; existing bindings kept.\n",
        Freshness::Unknown => "Checkout freshness unknown; existing bindings kept.\n",
    };
    let mut result = run_code(cx, session, code, limit).await?;
    result.output.insert_str(0, note);
    Ok(result)
}

async fn run_code(
    cx: &CallContext,
    session: &mut Session,
    code: &str,
    limit: Duration,
) -> Result<ReplResult, Error> {
    if session.stuck {
        return Err(errors::failed(BUSY));
    }
    let (source, added) = session.imports.prepare(cx, &session.cwd, code).await?;
    let (deps, body) = dependency_prefix(&source);
    let began = Instant::now();
    if !deps.is_empty() {
        // Force evcxr to compile the new dependencies in a separate request.
        // Never run the user's expression under the checkout-wide build lease.
        let answer = execute(cx, session, format!("{deps}\n()"), limit).await?;
        if !answer.error.is_empty() {
            return Ok(result_of(session, &answer, code, began));
        }
        session.imports.committed(deps, added);
        if body.trim().is_empty() {
            return Ok(result_of(session, &answer, code, began));
        }
    }
    vis_lang::release_build(cx).await?;
    let remaining = limit
        .checked_sub(began.elapsed())
        .ok_or_else(|| errors::failed("Rust eval timed out loading dependencies"))?;
    let answer = execute(cx, session, body.into(), remaining).await?;
    if answer.error.is_empty() {
        session.imports.committed(body, Vec::new());
    }
    Ok(result_of(session, &answer, code, began))
}

fn dependency_prefix(source: &str) -> (&str, &str) {
    let mut offset = 0;
    for line in source.split_inclusive('\n') {
        let trimmed = line.trim_start();
        if !trimmed.is_empty() && !trimmed.starts_with(":dep ") {
            break;
        }
        offset += line.len();
    }
    let (deps, body) = source.split_at(offset);
    if deps.trim().is_empty() {
        ("", source)
    } else {
        (deps, body)
    }
}

async fn execute(
    cx: &CallContext,
    session: &mut Session,
    source: String,
    limit: Duration,
) -> Result<Reply, Error> {
    if let Some(answer) = session.talk(cx, Request::Eval(source), limit).await? {
        return Ok(answer);
    }
    let said = format!("Rust eval timed out after {}ms", limit.as_millis());
    if session.channel.interrupt()
        && session
            .talk(cx, Request::Ping, INTERRUPT_GRACE)
            .await?
            .is_some()
    {
        return Ok(Reply::failed(format!(
            "{said}. The REPL answers again. Interrupting Rust may discard earlier bindings."
        )));
    }
    session.stuck = true;
    Ok(Reply::failed(format!(
        "{said}, and the code did not stop. It can wait in a blocking call. The REPL is busy until the code ends. Call rs.repl_stop() to end it, and lose its state."
    )))
}

/// One driver answer as a `ReplResult`. Keep the code that ran.
fn result_of(session: &Session, answer: &Reply, code: &str, began: Instant) -> ReplResult {
    ReplResult {
        language: "rust".into(),
        id: id_of(&session.owner, &session.cwd),
        value: answer.value.clone(),
        output: format!("{}{}", answer.out, answer.err),
        error: answer.error.clone(),
        duration_ms: u64::try_from(began.elapsed().as_millis()).unwrap_or(u64::MAX),
        is_running: true,
        code: code.to_owned(),
        repairs: Vec::new(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn only_explicit_zero_disables_idle_shutdown() {
        for value in [None, Some("NaN"), Some("-1"), Some("inf"), Some("")] {
            assert_eq!(idle_limit(value), DEFAULT_IDLE_S);
        }
        assert_eq!(idle_limit(Some("0")), 0);
        assert_eq!(idle_limit(Some("0.1")), 1);
        assert_eq!(idle_limit(Some(" 2 ")), 2);
    }

    #[test]
    fn lease_separates_owner_and_directory_even_when_their_concatenation_matches() {
        let a = key("agent", Path::new("/sub/project"));
        let b = key("agent/sub", Path::new("/project"));
        let first = Lease::acquire(&a).unwrap();
        assert!(Lease::acquire(&a).is_err());
        let other = Lease::acquire(&b).unwrap();
        drop(first);
        assert!(Lease::acquire(&a).is_ok());
        assert!(Lease::acquire(&b).is_err());
        drop(other);
    }

    #[test]
    fn lease_only_covers_dependency_commands() {
        let deps = "\n:dep a = \"1\"\n:dep b = \"2\"\n";
        let body = "loop {}\n:dep c";
        assert_eq!(dependency_prefix(&format!("{deps}{body}")), (deps, body));
        assert_eq!(dependency_prefix(body), ("", body));
    }

    #[test]
    fn only_a_known_unchanged_revision_can_keep_fresh_bindings() {
        let mut snapshot = vis_lang::Affected {
            sequence: 1,
            revision: "a".into(),
            paths: vec![],
            complete: true,
        };
        assert_eq!(freshness(Some("a"), &snapshot), Freshness::Current);
        assert_eq!(freshness(Some("b"), &snapshot), Freshness::Changed);
        assert_eq!(freshness(None, &snapshot), Freshness::Unknown);
        snapshot.paths.push("src/lib.rs".into());
        assert_eq!(freshness(Some("a"), &snapshot), Freshness::Changed);
        snapshot.complete = false;
        assert_eq!(freshness(Some("a"), &snapshot), Freshness::Unknown);
    }

    #[test]
    fn a_repl_belongs_to_one_session_and_one_project() {
        let one = Path::new("/p/app");
        assert_eq!(id_of("s1", one), id_of("s1", Path::new("/p/app")));
        assert_ne!(id_of("s1", one), id_of("s1", Path::new("/p/other")));
        assert_ne!(id_of("s1", one), id_of("s2", one));
        assert!(id_of("s1", one).starts_with("vis-lang-rust-"));
    }

    #[test]
    fn concurrent_calls_do_not_replace_the_driver() {
        let a = Lease::acquire(&key("a", Path::new("/project"))).unwrap();
        assert!(Lease::acquire(&key("a", Path::new("/project"))).is_err());
        assert!(Lease::acquire(&key("b", Path::new("/project"))).is_ok());
        drop(a);
        assert!(Lease::acquire(&key("a", Path::new("/project"))).is_ok());
    }

    #[test]
    fn automatic_start_is_only_for_rust_work() {
        assert!(relevant("print(await rs.check())"));
        assert!(!relevant("await rs.repl_status()"));
        assert!(!relevant("await others.check()"));
    }
    #[test]
    fn empty_lines_come_off_a_tail() {
        assert_eq!(tail_lines("a\n\n b \n", 1), [" b "]);
    }

    #[test]
    fn the_nearest_project_above_a_directory_owns_the_repl() {
        let place = std::env::temp_dir().join(format!("vis-lang-rust-{}", std::process::id()));
        let deeper = place.join("crates/inner/src");
        std::fs::create_dir_all(&deeper).unwrap();
        std::fs::write(place.join("Cargo.toml"), "[workspace]").unwrap();
        assert_eq!(project_dir(&deeper), place);
        let mine = place.join("crates/inner");
        std::fs::write(mine.join("Cargo.toml"), "[package]").unwrap();
        assert_eq!(project_dir(&deeper), mine);
        std::fs::remove_dir_all(&place).ok();
    }

    #[test]
    fn an_answer_of_another_request_is_not_ours() {
        let mut bytes = Vec::new();
        Reply::default().send(&mut bytes, 1).unwrap();
        assert_ne!(Reply::read(&bytes[..]).unwrap().0, 2);
    }

    #[test]
    fn a_ping_carries_the_id_that_its_answer_must_echo() {
        let mut bytes = Vec::new();
        Request::Ping.send(&mut bytes, 7).unwrap();
        assert_eq!(Request::read(&bytes[..]).unwrap(), (7, Request::Ping));
    }
}
