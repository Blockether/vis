//! One Clojure CLI JVM per project and lane, and its JSON-lines protocol.
//!
//! The SDK shell service starts a command in the calling session's jail and the
//! gateway supervises it. A started process outlives the call that started it,
//! but its task borrows that call, so this module keeps the SDK handle and
//! attaches it to each later call. No process starts here on its own: the
//! gateway owns the jail, the log and the exit, and this module only talks to
//! one of its tasks.

use std::{
    collections::{BTreeMap, BTreeSet},
    path::{Path, PathBuf},
    sync::{
        LazyLock, Mutex as SyncMutex,
        atomic::{AtomicU64, Ordering},
    },
    time::{Duration, Instant, SystemTime},
};

use serde_json::{Map, Value, json};
use tokio::sync::Mutex;
use vis_extension::{CallContext, Error, Result, services::ShellHandle};

use crate::{jvm, wire};

/// How long a request may take when the caller names no limit.
pub const DEFAULT_TIMEOUT: Duration = Duration::from_secs(900);
/// How long a started JVM has to answer its first `ping`.
const BOOT_TIMEOUT: Duration = Duration::from_secs(300);
/// How long one read waits for the process to say more.
const POLL: Duration = Duration::from_millis(100);
/// The lane of a verb, named as `cli.clj` names its lanes.
///
/// The library runs one lane at a time and different lanes at the same time.
/// The SDK lends one process to one caller at a time, so each lane keeps its
/// own JVM: a lint answers while a test run is still working.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Lane {
    /// What keeps state: evaluation, the REPLs, the tests, formatting.
    Main,
    /// The read-only compile verbs. The library throws their namespace away.
    Check,
}

impl Lane {
    /// The lane of a request verb.
    fn of(verb: &str) -> Self {
        match verb {
            "lint" | "repl-check" => Self::Check,
            _ => Self::Main,
        }
    }
}

/// A kept JVM of one project in one lane. The gateway holds the process and its log.
struct Process {
    /// Taken out to attach the handle to one call, then kept again.
    handle: Option<ShellHandle>,
    /// The name the library gives this session's REPLs.
    session: String,
    /// Only automatic refreshes advance this managed REPL cursor.
    revision: Option<String>,
    /// The launcher the boot assets wrote. The project's own commands run it,
    /// so a kept JVM that lost it can start neither a REPL nor its tests.
    launcher: PathBuf,
}

static MAIN: LazyLock<Mutex<BTreeMap<String, Process>>> =
    LazyLock::new(|| Mutex::new(BTreeMap::new()));
static CHECK: LazyLock<Mutex<BTreeMap<String, Process>>> =
    LazyLock::new(|| Mutex::new(BTreeMap::new()));
static COUNTER: AtomicU64 = AtomicU64::new(0);
static WARMED: LazyLock<SyncMutex<BTreeSet<String>>> =
    LazyLock::new(|| SyncMutex::new(BTreeSet::new()));
static REPLS: LazyLock<SyncMutex<BTreeMap<String, Value>>> =
    LazyLock::new(|| SyncMutex::new(BTreeMap::new()));

/// Start only the bridge, with a classpath resolved by an earlier explicit call.
/// The gateway starts the shell now; the JVM boots while the block runs.
pub async fn warm(cx: &CallContext, root: &Path) -> Result<()> {
    let key = root.to_string_lossy().into_owned();
    if !WARMED.lock().unwrap().insert(key.clone()) {
        return Ok(());
    }
    let Ok(mut processes) = MAIN.try_lock() else {
        return Ok(());
    };
    if processes.contains_key(&key) {
        return Ok(());
    }
    let boot = jvm::boot(cx).await?;
    if let Some(launch) = jvm::warm_launch(cx, &boot, root).await? {
        processes.insert(key, spawn(cx, &boot, &launch).await?);
    }
    Ok(())
}

/// Status must not start a JVM, or queue behind work in the REPL lane.
pub async fn repl_status(cx: &CallContext, root: &Path) -> Result<Value> {
    let key = root.to_string_lossy().into_owned();
    let Ok(mut processes) = MAIN.try_lock() else {
        return Ok(REPLS.lock().unwrap().get(&key).cloned().unwrap_or_default());
    };
    if !REPLS.lock().unwrap().contains_key(&key) {
        return Ok(Value::Null);
    }
    let Some(process) = processes.get_mut(&key) else {
        return Ok(Value::Null);
    };
    if !alive(cx, process).await {
        processes.remove(&key);
        REPLS.lock().unwrap().remove(&key);
        return Ok(Value::Null);
    }
    let answer = request(
        cx,
        process,
        root,
        "repl",
        json!({}),
        "status",
        DEFAULT_TIMEOUT,
    )
    .await?;
    REPLS.lock().unwrap().insert(key, answer.clone());
    Ok(answer)
}

/// What status callers can observe while a command holds the main lane.
fn in_flight(previous: &Value, verb: &str, op: &str, root: &str) -> Option<Value> {
    let status = previous.get("status").and_then(Value::as_str);
    if verb == "repl" && op == "start" && !matches!(status, Some("up" | "starting")) {
        return Some(json!({"result": "status", "status": "starting", "cwd": root}));
    }
    if (verb == "repl-eval" || (verb == "repl" && op == "refresh")) && status == Some("up") {
        let mut busy = previous.clone();
        busy["result"] = json!("status");
        busy["status"] = json!("busy");
        return Some(busy);
    }
    None
}

/// Restore the previous snapshot when a request finishes or is cancelled.
struct Activity<'a> {
    key: &'a str,
    previous: Option<Value>,
}

impl Drop for Activity<'_> {
    fn drop(&mut self) {
        let mut repls = REPLS.lock().unwrap();
        if let Some(previous) = self.previous.take() {
            repls.insert(self.key.to_owned(), previous);
        } else {
            repls.remove(self.key);
        }
    }
}

/// Call one verb of the Clojure library for `root`, starting its JVM when needed.
pub async fn call(
    cx: &CallContext,
    root: &Path,
    verb: &str,
    arg: Value,
    op: &str,
    timeout: Duration,
) -> Result<Value> {
    call_inner(cx, root, (verb, op), arg, timeout, false)
        .await?
        .ok_or(Error::InvalidResult)
}

/// The edit hook may read source but must not resolve a library on its own.
pub async fn read_cached(
    cx: &CallContext,
    root: &Path,
    arg: Value,
    timeout: Duration,
) -> Result<Option<Value>> {
    call_inner(cx, root, ("repl-check", ""), arg, timeout, true).await
}

async fn call_inner(
    cx: &CallContext,
    root: &Path,
    (verb, op): (&str, &str),
    arg: Value,
    timeout: Duration,
    cache_only: bool,
) -> Result<Option<Value>> {
    let key = root.to_string_lossy().into_owned();
    // One JVM per lane, so the lanes never wait for each other.
    let mut processes = match Lane::of(verb) {
        Lane::Main => MAIN.lock().await,
        Lane::Check => CHECK.lock().await,
    };
    let mut activity = if matches!(verb, "repl" | "repl-eval") {
        let mut repls = REPLS.lock().unwrap();
        let previous = repls.get(&key).cloned();
        if let Some(state) = in_flight(previous.as_ref().unwrap_or(&Value::Null), verb, op, &key) {
            repls.insert(key.clone(), state);
        }
        Some(Activity {
            key: &key,
            previous,
        })
    } else {
        None
    };
    // A kept JVM serves again only while it runs and still owns the launcher.
    let mut held = processes.remove(&key);
    if let Some(process) = held.as_mut()
        && !alive(cx, process).await
    {
        held = None;
    }
    let mut process = match held {
        Some(process) => process,
        None if cache_only => {
            let boot = jvm::boot(cx).await?;
            let Some(launch) = jvm::warm_launch(cx, &boot, root).await? else {
                return Ok(None);
            };
            spawn(cx, &boot, &launch).await?
        }
        None => start(cx, root).await?,
    };
    // One attempt: a failure carries its cause and is never repeated.
    let answer = if verb == "repl" && op == "refresh" && arg["namespaces"] == json!([]) {
        refresh(cx, &mut process, root, arg, timeout).await
    } else if verb == "repl-eval" {
        // Observe under the same lane lock as refresh. Evaluation never acknowledges changes.
        let note = match process.revision.as_deref() {
            Some(revision) => eval_note(cx, root, revision)
                .await
                .unwrap_or_else(|_| crate::tools::change_note(false, &[])),
            None => crate::tools::change_note(false, &[]),
        };
        request(cx, &mut process, root, verb, arg, op, timeout)
            .await
            .map(|mut answer| {
                if !note.is_empty() && answer.is_object() {
                    answer["out"] = json!(format!(
                        "{note}{}",
                        answer["out"].as_str().unwrap_or_default()
                    ));
                }
                answer
            })
    } else {
        let baseline = if verb == "repl" && op == "start" {
            vis_lang::affected(cx).await.ok().filter(|s| s.complete)
        } else {
            None
        };
        let result = request(cx, &mut process, root, verb, arg, op, timeout).await;
        if op == "start"
            && let Ok(answer) = &result
            && matches!(answer["result"].as_str(), Some("started" | "starting"))
        {
            process.revision = baseline.map(|s| s.revision);
        }
        result
    };
    if let Some(activity) = activity.as_mut()
        && verb == "repl"
        && op != "refresh"
        && let Ok(answer) = &answer
    {
        activity.previous = Some(answer.clone());
    }
    let running = alive(cx, &mut process).await;
    if !running && let Some(activity) = activity.as_mut() {
        activity.previous = None;
    }
    drop(activity);
    if running {
        processes.insert(key, process);
    }
    answer.map(Some)
}

/// The projects of this session that keep a JVM. Cheap to ask, no I/O.
pub async fn served() -> Vec<String> {
    let mut roots: Vec<String> = MAIN.lock().await.keys().cloned().collect();
    for root in CHECK.lock().await.keys() {
        if !roots.contains(root) {
            roots.push(root.clone());
        }
    }
    roots
}

/// Forget every kept process. The gateway ends the JVMs with the session.
pub async fn forget() {
    MAIN.lock().await.clear();
    CHECK.lock().await.clear();
    WARMED.lock().unwrap().clear();
    REPLS.lock().unwrap().clear();
}

/// Start one JVM for `root` in the session jail and ping it.
async fn start(cx: &CallContext, root: &Path) -> Result<Process> {
    let boot = jvm::boot(cx).await?;
    let launch = jvm::launch(cx, &boot, root).await?;
    let mut process = spawn(cx, &boot, &launch).await?;
    request(cx, &mut process, root, "ping", json!({}), "", BOOT_TIMEOUT).await?;
    Ok(process)
}

/// Start the shell without waiting for the JVM's first response.
async fn spawn(cx: &CallContext, boot: &Path, launch: &jvm::Launch) -> Result<Process> {
    let session = session(cx).await?;
    let task = jvm::shell(cx, launch).wait(Some(Duration::ZERO)).await?;
    Ok(Process {
        handle: Some(task.detach()),
        session,
        launcher: jvm::launcher(boot),
        revision: None,
    })
}

async fn eval_note(cx: &CallContext, root: &Path, revision: &str) -> Result<String> {
    let mut changes = vis_lang::affected_since(cx, revision).await?;
    crate::tools::project_changes(cx, root, &mut changes).await?;
    Ok(crate::tools::change_note(changes.complete, &changes.paths))
}

/// Hold the main lane from cursor lookup through acknowledgement. A failed or
/// explicit reload cannot acknowledge other files from the same revision.
async fn refresh(
    cx: &CallContext,
    process: &mut Process,
    root: &Path,
    mut arg: Value,
    timeout: Duration,
) -> Result<Value> {
    let revision = process
        .revision
        .as_deref()
        .ok_or_else(|| Error::fault("clojure-repl", "No complete start revision.", None))?;
    let mut changes = vis_lang::affected_since(cx, revision).await?;
    let base = crate::tools::project_changes(cx, root, &mut changes).await?;
    arg["changes"] = json!({
        "revision": changes.revision,
        "complete": changes.complete,
        "paths": changes.paths.iter().map(|path| base.join(path)).collect::<Vec<_>>(),
    });
    let answer = request(cx, process, root, "repl", arg, "refresh", timeout).await?;
    let after = vis_lang::affected_since(cx, &changes.revision).await?;
    if !crate::tools::verified(
        changes.complete,
        &changes.revision,
        after.complete,
        &after.revision,
    ) || !after.paths.is_empty()
    {
        return Err(Error::fault(
            "clojure-repl",
            "Inputs changed during refresh or could not be verified.",
            None,
        ));
    }
    process.revision = Some(changes.revision);
    Ok(answer)
}

/// Send one request and wait for its answer.
async fn request(
    cx: &CallContext,
    process: &mut Process,
    root: &Path,
    verb: &str,
    arg: Value,
    op: &str,
    timeout: Duration,
) -> Result<Value> {
    let id = wire::request_id(
        COUNTER.fetch_add(1, Ordering::Relaxed),
        SystemTime::now()
            .duration_since(SystemTime::UNIX_EPOCH)
            .map_or(0, |elapsed| elapsed.as_nanos()),
    );
    let mut line = Map::from_iter([
        ("id".to_owned(), json!(id)),
        ("verb".to_owned(), json!(verb)),
        ("root".to_owned(), json!(root.to_string_lossy())),
        ("session".to_owned(), json!(process.session)),
        ("arg".to_owned(), arg),
    ]);
    if !op.is_empty() {
        line.insert("op".to_owned(), json!(op));
    }
    let text = format!(
        "{}\n",
        serde_json::to_string(&Value::Object(line)).map_err(|_| Error::BadArguments)?
    );
    let deadline = Instant::now() + timeout;
    let task = take(process)?.attach(cx);
    let sent = task.send(text, false).await;
    process.handle = Some(task.detach());
    sent?;
    loop {
        let mut task = take(process)?.attach(cx);
        let left = deadline.saturating_duration_since(Instant::now());
        let read = task.wait(Some(left.min(POLL))).await;
        let running = task.is_running();
        let exit = task.returncode();
        let logs = task.logs().await;
        process.handle = Some(task.detach());
        read?;
        if let Some(answer) = wire::find_answer(&logs?, &id) {
            return reply(answer);
        }
        if !running {
            return Err(Error::fault(
                "clojure-process-ended",
                format!(
                    "The Clojure process ended before it answered {verb} ({}).",
                    match exit {
                        Some(code) => format!("exit {code}"),
                        None => "no exit code".to_owned(),
                    }
                ),
                None,
            ));
        }
        if Instant::now() >= deadline {
            return Err(Error::fault(
                "tool-timeout",
                format!("{verb} did not answer within {} s.", timeout.as_secs()),
                None,
            ));
        }
    }
}

/// The result of an answer, or the error the library attached to it.
fn reply(answer: Value) -> Result<Value> {
    if answer.get("ok").and_then(Value::as_bool) == Some(true) {
        return Ok(answer.get("result").cloned().unwrap_or(Value::Null));
    }
    let error = answer.get("error").cloned().unwrap_or(Value::Null);
    let message = error
        .get("message")
        .and_then(Value::as_str)
        .unwrap_or("The Clojure library failed.");
    let mut said = message.to_owned();
    if let Some(hint) = error
        .get("hint")
        .and_then(Value::as_str)
        .filter(|hint| !hint.trim().is_empty())
    {
        said.push_str(" — ");
        said.push_str(hint);
    }
    Err(Error::fault("clojure-error", said, None))
}

/// Whether the gateway still runs this task and its launcher still exists. It
/// reads the task once, so a process that ended between two calls, or a boot
/// directory that a turn scratch took with it, is not reused.
async fn alive(cx: &CallContext, process: &mut Process) -> bool {
    let Some(handle) = process.handle.take() else {
        return false;
    };
    let mut task = handle.attach(cx);
    let read = task.wait(Some(Duration::from_millis(1))).await;
    let running = task.is_running();
    process.handle = Some(task.detach());
    read.is_ok() && running && process.launcher.is_file()
}

/// The handle kept for this project, ready to attach to the current call.
fn take(process: &mut Process) -> Result<ShellHandle> {
    process
        .handle
        .take()
        .ok_or_else(|| Error::fault("clojure-process", "The Clojure process was lost.", None))
}

/// The session this worker is bound to, as the library names its REPLs.
async fn session(cx: &CallContext) -> Result<String> {
    let caller: Value = cx.host_call("caller", ()).await?;
    caller
        .get("session_id")
        .and_then(Value::as_str)
        .map(|id| format!("vis-lang-clojure-{id}"))
        .ok_or_else(|| Error::fault("clojure-session", "The worker has no session.", None))
}

#[cfg(test)]
mod tests {
    use super::{CHECK, Lane, MAIN, in_flight};
    use serde_json::{Value, json};

    #[test]
    fn a_lint_and_a_test_run_use_different_jvms() {
        // Both tools must overlap in one project: a lane each, so no lock is
        // shared and no call waits for the other.
        assert_eq!(Lane::of("lint"), Lane::Check);
        assert_eq!(Lane::of("repl-check"), Lane::Check);
        assert_eq!(Lane::of("test"), Lane::Main);
        assert_eq!(Lane::of("repl-eval"), Lane::Main);
    }

    #[test]
    fn status_reports_start_and_eval_without_waiting_for_the_lane() {
        let warming = in_flight(&Value::Null, "repl", "start", "/project").expect("warming");
        assert_eq!(warming["status"], "starting");
        assert!(in_flight(&Value::Null, "repl-eval", "", "/project").is_none());

        let live = json!({"id": "project", "result": "started", "status": "up", "port": 7888});
        assert!(in_flight(&live, "repl", "start", "/project").is_none());
        let busy = in_flight(&live, "repl-eval", "", "/project").expect("busy");
        assert_eq!(busy["status"], "busy");
        assert_eq!(busy["port"], 7888);
        assert_eq!(live["status"], "up");
    }

    #[tokio::test]
    async fn a_lint_answers_while_a_test_run_holds_its_lane() {
        let lint = CHECK.lock().await;
        // A test run starts while the lint is in flight: other lane, other JVM.
        assert!(MAIN.try_lock().is_ok(), "the lanes must not share a lock");
        // A second lint waits its turn, as the library orders one lane.
        assert!(CHECK.try_lock().is_err(), "one lane serves one request");
        drop(lint);
        assert!(CHECK.try_lock().is_ok(), "the lane is free again");
    }
}
