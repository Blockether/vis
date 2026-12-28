//! One Clojure CLI JVM per project and lane, and its JSON-lines protocol.
//!
//! The SDK shell service starts a command in the calling session's jail and the
//! gateway supervises it. A started process outlives the call that started it,
//! but its task borrows that call, so this module keeps the SDK handle and
//! attaches it to each later call. No process starts here on its own: the
//! gateway owns the jail, the log and the exit, and this module only talks to
//! one of its tasks.

use std::{
    cell::RefCell,
    collections::BTreeMap,
    path::{Path, PathBuf},
    sync::{
        Arc,
        atomic::{AtomicU64, Ordering},
    },
    time::{Duration, Instant, SystemTime},
};

use serde::{Deserialize, Serialize};
use serde_json::Value;
use tokio::sync::Mutex;
use vis_extension::{CallContext, Error, Result, services::ShellHandle};

use crate::{
    answer::{Repl, ReplStatus, read},
    dependencies, jvm, map,
    request::{Arg, ReplOp, Verb},
    wire,
};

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
    fn of(verb: Verb) -> Self {
        match verb {
            Verb::Lint | Verb::ReplCheck => Self::Check,
            Verb::Ping | Verb::Repl(_) | Verb::ReplEval | Verb::Test | Verb::Format => Self::Main,
        }
    }
}

/// A kept JVM of one project in one lane. The gateway holds the process and its log.
struct Process {
    /// Taken out to attach the handle to one call, then kept again.
    handle: Option<ShellHandle>,
    /// The name the library gives this session's REPLs.
    session: String,
    /// The launcher the boot assets wrote. The project's own commands run it,
    /// so a kept JVM that lost it can start neither a REPL nor its tests.
    launcher: PathBuf,
}

type Processes = Arc<Mutex<BTreeMap<String, Process>>>;

static COUNTER: AtomicU64 = AtomicU64::new(0);

// Each session has its own thread, so one session never sees the JVM of another.
thread_local! {
    static MAIN: Processes = Processes::default();
    static CHECK: Processes = Processes::default();
    static REPLS: RefCell<BTreeMap<String, Repl>> = const { RefCell::new(BTreeMap::new()) };
}

/// Status must not start a JVM, or queue behind work in the REPL lane.
pub async fn repl_status(cx: &CallContext, root: &Path) -> Result<Repl> {
    let key = root.to_string_lossy().into_owned();
    let Ok(mut processes) = MAIN.with(Arc::clone).try_lock_owned() else {
        return Ok(REPLS.with_borrow(|repls| repls.get(&key).cloned().unwrap_or_default()));
    };
    if !REPLS.with_borrow(|repls| repls.contains_key(&key)) {
        return Ok(Repl::default());
    }
    let Some(process) = processes.get_mut(&key) else {
        return Ok(Repl::default());
    };
    if !alive(cx, process).await {
        processes.remove(&key);
        REPLS.with_borrow_mut(|repls| repls.remove(&key));
        return Ok(Repl::default());
    }
    let answer = request(
        cx,
        process,
        root,
        Verb::Repl(ReplOp::Status),
        &Arg::default(),
        DEFAULT_TIMEOUT,
    )
    .await?;
    let answer: Repl = read(answer);
    REPLS.with_borrow_mut(|repls| repls.insert(key, answer.clone()));
    Ok(answer)
}

/// What status callers can observe while a command holds the main lane.
fn in_flight(previous: Option<&Repl>, verb: Verb, root: &str) -> Option<Repl> {
    let status = previous.map_or(ReplStatus::Down, |repl| repl.status);
    if verb == Verb::Repl(ReplOp::Start) && !matches!(status, ReplStatus::Up | ReplStatus::Starting)
    {
        return Some(Repl {
            result: "status".into(),
            status: ReplStatus::Starting,
            cwd: root.into(),
            ..Repl::default()
        });
    }
    if matches!(verb, Verb::ReplEval | Verb::Repl(ReplOp::Refresh)) && status == ReplStatus::Up {
        return Some(Repl {
            result: "status".into(),
            status: ReplStatus::Busy,
            ..previous?.clone()
        });
    }
    None
}

/// Restore the previous snapshot when a request finishes or is cancelled.
struct Activity<'a> {
    key: &'a str,
    previous: Option<Repl>,
}

impl Drop for Activity<'_> {
    fn drop(&mut self) {
        let previous = self.previous.take();
        // The map is gone when the thread ends first.
        let _ = REPLS.try_with(|repls| match previous {
            Some(previous) => repls.borrow_mut().insert(self.key.to_owned(), previous),
            None => repls.borrow_mut().remove(self.key),
        });
    }
}

/// Call one verb of the Clojure library for `root`, starting its JVM when needed.
pub async fn call(
    cx: &CallContext,
    root: &Path,
    verb: Verb,
    arg: &Arg,
    timeout: Duration,
) -> Result<Value> {
    let key = root.to_string_lossy().into_owned();
    // One JVM per lane, so the lanes never wait for each other.
    let mut processes = match Lane::of(verb) {
        Lane::Main => MAIN.with(Arc::clone).lock_owned().await,
        Lane::Check => CHECK.with(Arc::clone).lock_owned().await,
    };
    let mut activity = if matches!(verb, Verb::Repl(_) | Verb::ReplEval) {
        let previous = REPLS.with_borrow(|repls| repls.get(&key).cloned());
        if let Some(state) = in_flight(previous.as_ref(), verb, &key) {
            REPLS.with_borrow_mut(|repls| repls.insert(key.clone(), state));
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
        None => start(cx, root).await?,
    };
    // One attempt: a failure carries its cause and is never repeated.
    let answer = request(cx, &mut process, root, verb, arg, timeout).await;
    if let Some(activity) = activity.as_mut()
        && matches!(verb, Verb::Repl(op) if op != ReplOp::Refresh)
        && let Ok(answer) = &answer
    {
        activity.previous = Some(read(answer.clone()));
    }
    let running = alive(cx, &mut process).await;
    if !running && let Some(activity) = activity.as_mut() {
        activity.previous = None;
    }
    drop(activity);
    if running {
        processes.insert(key, process);
    }
    answer
}

/// The projects of this session that keep a JVM. Cheap to ask, no I/O.
pub async fn served() -> Vec<String> {
    let mut roots: Vec<String> = MAIN
        .with(Arc::clone)
        .lock_owned()
        .await
        .keys()
        .cloned()
        .collect();
    for root in CHECK.with(Arc::clone).lock_owned().await.keys() {
        if !roots.contains(root) {
            roots.push(root.clone());
        }
    }
    roots
}

/// Forget every kept process. The gateway ends the JVMs with the session.
pub async fn forget() {
    MAIN.with(Arc::clone).lock_owned().await.clear();
    CHECK.with(Arc::clone).lock_owned().await.clear();
    REPLS.with_borrow_mut(BTreeMap::clear);
    dependencies::forget();
}

/// Start one JVM for `root` in the session jail and ping it.
async fn start(cx: &CallContext, root: &Path) -> Result<Process> {
    let boot = jvm::boot(cx).await?;
    let launch = jvm::launch(cx, &boot, root).await?;
    let session = session(cx).await?;
    let task = jvm::shell(cx, &launch).wait(Some(Duration::ZERO)).await?;
    let mut process = Process {
        handle: Some(task.detach()),
        session,
        launcher: jvm::launcher(&boot),
    };
    request(
        cx,
        &mut process,
        root,
        Verb::Ping,
        &Arg::default(),
        BOOT_TIMEOUT,
    )
    .await?;
    Ok(process)
}

/// What the library reads from one line of its input.
#[derive(Serialize)]
struct Request<'a> {
    id: &'a str,
    verb: &'static str,
    root: &'a str,
    session: &'a str,
    arg: &'a Arg,
    #[serde(skip_serializing_if = "Option::is_none")]
    op: Option<&'static str>,
}

/// One request as a line of JSON.
fn line(id: &str, session: &str, root: &Path, verb: Verb, arg: &Arg) -> Result<String> {
    let request = Request {
        id,
        verb: verb.as_str(),
        root: &root.to_string_lossy(),
        session,
        arg,
        op: match verb {
            Verb::Repl(op) => Some(op.as_str()),
            _ => None,
        },
    };
    let text = serde_json::to_string(&request).map_err(|_| Error::BadArguments)?;
    Ok(format!("{text}\n"))
}

/// Send one request and wait for its answer.
async fn request(
    cx: &CallContext,
    process: &mut Process,
    root: &Path,
    verb: Verb,
    arg: &Arg,
    timeout: Duration,
) -> Result<Value> {
    let id = wire::request_id(
        COUNTER.fetch_add(1, Ordering::Relaxed),
        SystemTime::now()
            .duration_since(SystemTime::UNIX_EPOCH)
            .map_or(0, |elapsed| elapsed.as_nanos()),
    );
    let text = line(&id, &process.session, root, verb, arg)?;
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
        let output = task.stdout().await;
        let said = if running {
            String::new()
        } else {
            task.stderr().await.unwrap_or_default()
        };
        process.handle = Some(task.detach());
        read?;
        if let Some(answer) = wire::find_answer(&output?, &id) {
            return reply(answer);
        }
        if !running {
            return Err(Error::fault(
                "clojure-process-ended",
                ended(verb, exit, &said),
                None,
            ));
        }
        if Instant::now() >= deadline {
            return Err(Error::fault(
                "tool-timeout",
                format!(
                    "{} did not answer within {} s.",
                    verb.as_str(),
                    timeout.as_secs()
                ),
                None,
            ));
        }
    }
}

/// Why there is no answer. The log names the cause, such as a missing `java`.
fn ended(verb: Verb, exit: Option<i32>, log: &str) -> String {
    let exit = exit.map_or_else(|| "no exit code".to_owned(), |code| format!("exit {code}"));
    let verb = verb.as_str();
    let said = format!("The Clojure process ended before it answered {verb} ({exit}).");
    let log = map::brief_log(log.trim().to_owned(), 1000);
    if log.is_empty() {
        said
    } else {
        format!("{said}\n{log}")
    }
}

/// The result of an answer, or the error the library attached to it.
fn reply(answer: wire::Answer) -> Result<Value> {
    if answer.is_ok {
        return Ok(answer.result);
    }
    let error = answer.error;
    let mut said = error
        .message
        .unwrap_or_else(|| "The Clojure library failed.".into());
    if !error.hint.trim().is_empty() {
        said.push_str(" — ");
        said.push_str(&error.hint);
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
    read.is_ok() && running && vis_lang::fs::is_file(&process.launcher)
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
    #[derive(Deserialize)]
    struct Caller {
        session_id: Option<String>,
    }
    let caller: Caller = cx.host_call("caller", ()).await?;
    caller
        .session_id
        .map(|id| format!("vis-lang-clojure-{id}"))
        .ok_or_else(|| Error::fault("clojure-session", "The worker has no session.", None))
}

#[cfg(test)]
mod tests {
    use super::{Lane, Repl, ReplOp, ReplStatus, Verb, ended, in_flight};

    #[test]
    fn a_jvm_that_cannot_start_says_why() {
        let log = "vis-lang-clojure: could not find the Java executable\n";
        let said = ended(Verb::Ping, Some(127), log);
        assert_eq!(
            said,
            "The Clojure process ended before it answered ping (exit 127).\n\
             vis-lang-clojure: could not find the Java executable"
        );
        assert!(ended(Verb::Ping, None, "").ends_with("(no exit code)."));
    }

    #[test]
    fn a_lint_and_a_test_run_use_different_jvms() {
        // Both tools must overlap in one project: a lane each, so no lock is
        // shared and no call waits for the other.
        assert_eq!(Lane::of(Verb::Lint), Lane::Check);
        assert_eq!(Lane::of(Verb::ReplCheck), Lane::Check);
        assert_eq!(Lane::of(Verb::Test), Lane::Main);
        assert_eq!(Lane::of(Verb::ReplEval), Lane::Main);
    }

    #[test]
    fn status_reports_start_and_eval_without_waiting_for_the_lane() {
        let warming = in_flight(None, Verb::Repl(ReplOp::Start), "/project").expect("warming");
        assert_eq!(warming.status, ReplStatus::Starting);
        assert!(in_flight(None, Verb::ReplEval, "/project").is_none());

        let live = Repl {
            result: "started".into(),
            status: ReplStatus::Up,
            port: 7888,
            ..Repl::default()
        };
        assert!(in_flight(Some(&live), Verb::Repl(ReplOp::Start), "/project").is_none());
        let busy = in_flight(Some(&live), Verb::ReplEval, "/project").expect("busy");
        assert_eq!((busy.status, busy.port), (ReplStatus::Busy, 7888));
        assert_eq!(busy.result, "status");
    }
}
