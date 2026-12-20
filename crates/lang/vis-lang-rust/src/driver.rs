//! The compiler and runtime are private to each driver. Only dependency artifacts are cached.

use std::{
    process::Child,
    sync::{
        Arc, Mutex, MutexGuard,
        atomic::{AtomicBool, AtomicU64, Ordering},
        mpsc,
    },
    thread,
    time::{Duration, Instant},
};

use crate::wire::{Reply, Request};
use anyhow::anyhow;
use evcxr::{CommandContext, CompilationError, Error, EvalContext, EvalContextOutputs};

/// Seconds without a request after which the REPL ends itself; 0 never ends it.
const DEFAULT_IDLE_S: u64 = 900;
/// Limit the displayed value in characters.
const VALUE_LIMIT: usize = 8000;
/// stderr arrives on a separate reader thread.
const STDERR_GRACE: Duration = Duration::from_millis(2);

/// Read control frames separately so a busy evaluator can still be interrupted.
pub fn run() -> anyhow::Result<()> {
    let stream = crate::ipc::connect()?;
    let shared = Arc::new(Shared::new());
    let (inbox, requests) = mpsc::sync_channel(16);
    thread::spawn({
        let shared = Arc::clone(&shared);
        let reader = stream.try_clone()?;
        move || {
            while let Ok((id, request)) = Request::read(&reader) {
                shared.touch();
                if request == Request::Interrupt {
                    interrupt(&shared);
                } else if inbox.send((id, request)).is_err() {
                    return;
                }
            }
            interrupt(&shared);
        }
    });
    let limit = idle_limit();
    if limit > 0 {
        thread::spawn({
            let shared = Arc::clone(&shared);
            move || watch_idle(&shared, limit)
        });
    }
    let marker = std::env::var("VIS_RS_WARMED").unwrap_or_default();
    let mut repl = if marker.is_empty() {
        Repl::new(&shared, false)?
    } else {
        // Stop a stalled background compiler before the gateway's 90s lease expires.
        let deadline =
            std::time::UNIX_EPOCH + Duration::from_secs(std::env::var("VIS_RS_DEADLINE")?.parse()?);
        let (done, wait) = mpsc::channel();
        thread::spawn(move || {
            let remaining = deadline
                .duration_since(std::time::SystemTime::now())
                .unwrap_or_default();
            if matches!(
                wait.recv_timeout(remaining),
                Err(mpsc::RecvTimeoutError::Timeout)
            ) {
                std::process::exit(1);
            }
        });
        let started = Repl::new(&shared, true);
        let _ = done.send(());
        std::fs::File::create_new(marker)?;
        started?
    };
    while let Ok((id, request)) = requests.recv() {
        let reply = match request {
            Request::Ping => Reply::default(),
            Request::Eval(code) => repl.run(&shared, &code),
            Request::Interrupt => unreachable!(),
        };
        if reply.send(&stream, id).is_err() {
            break;
        }
        shared.touch();
    }
    halt(&shared);
    Ok(())
}

/// What the request reader, the idle watcher and the eval loop share.
struct Shared {
    /// The clock the idle limit counts from.
    start: Instant,
    /// Milliseconds since `start` of the last request.
    last: AtomicU64,
    /// True while code runs, so a signal that arrives between evals is dropped.
    busy: AtomicBool,
    /// An interrupt arrived for the eval that runs now.
    interrupted: AtomicBool,
    /// The runtime under the evaluator, so an interrupt can stop the code it runs.
    runtime: Mutex<Option<Arc<Mutex<Child>>>>,
}

impl Shared {
    fn new() -> Self {
        Self {
            start: Instant::now(),
            last: AtomicU64::new(0),
            busy: AtomicBool::new(false),
            interrupted: AtomicBool::new(false),
            runtime: Mutex::new(None),
        }
    }

    /// Milliseconds since the driver started.
    fn millis(&self) -> u64 {
        u64::try_from(self.start.elapsed().as_millis()).unwrap_or(u64::MAX)
    }

    /// Note that a request arrived.
    fn touch(&self) {
        self.last.store(self.millis(), Ordering::SeqCst);
    }

    /// Whole seconds since the last request.
    fn idle(&self) -> u64 {
        self.millis()
            .saturating_sub(self.last.load(Ordering::SeqCst))
            / 1000
    }
}

/// The compiler-backed evaluator and the output it leaves for the answer.
struct Repl {
    context: CommandContext,
    outputs: EvalContextOutputs,
}

impl Repl {
    /// An evaluator with its own build directory, kept alive by the driver.
    fn new(shared: &Shared, preheat: bool) -> anyhow::Result<Self> {
        let (mut evaluator, outputs) = EvalContext::new().map_err(|error| anyhow!("{error}"))?;
        // A panic costs the expression that raised it, not the bindings before it.
        evaluator.set_preserve_vars_on_panic(true);
        let mut state = evaluator.state();
        // evcxr excludes incremental crates from the shared cache. The dynamic
        // REPL crate changes on every call, even on hosts that disable incremental.
        state.set_build_env("CARGO_INCREMENTAL", "1");
        state.set_cache_bytes(1024 * 1024 * 1024);
        evaluator
            .eval_with_state("", state)
            .map_err(|e| anyhow!("{e}"))?;
        if preheat {
            // Pay rust-analyzer's first binding cost before the first user request.
            evaluator
                .eval("let __vis_warmup = 0i32;")
                .map_err(|e| anyhow!("{e}"))?;
            evaluator.clear().map_err(|e| anyhow!("{e}"))?;
        }
        *lock(&shared.runtime) = Some(evaluator.process_handle());
        Ok(Self {
            context: CommandContext::with_eval_context(evaluator),
            outputs,
        })
    }

    /// Drain output while evcxr runs to avoid blocking its stdout thread.
    fn run(&mut self, shared: &Shared, code: &str) -> Reply {
        shared.interrupted.store(false, Ordering::SeqCst);
        shared.busy.store(true, Ordering::SeqCst);
        // evcxr waits for its stdout queue to empty before execute returns.
        let mut out = String::new();
        let result = thread::scope(|scope| {
            let stdout = &self.outputs.stdout;
            let buffer = &mut out;
            // Dropping the sender also ends the reader if execute unwinds.
            let (done, running) = mpsc::channel::<()>();
            scope.spawn(move || {
                while matches!(running.try_recv(), Err(mpsc::TryRecvError::Empty))
                    || !stdout.is_empty()
                {
                    if let Ok(line) = stdout.recv_timeout(Duration::from_millis(2)) {
                        buffer.push_str(&line);
                        buffer.push('\n');
                    }
                }
            });
            let result = self.context.execute(code);
            shared.busy.store(false, Ordering::Release);
            drop(done);
            result
        });
        let interrupted = shared.interrupted.swap(false, Ordering::SeqCst);
        let err = self.stderr();
        let mut reply = Reply {
            out,
            err,
            ..Reply::default()
        };
        match result {
            Ok(outputs) => {
                if let Some(text) = outputs.get("text/plain") {
                    reply.value = clipped(text);
                }
            }
            Err(Error::CompilationErrors(errors)) => reply.error = described(&errors),
            Err(Error::TypeRedefinedVariablesLost(names)) => {
                reply.error = format!(
                    "A type redefinition dropped these bindings: {}. Define them again.",
                    names.join(", ")
                )
            }
            Err(Error::SubprocessTerminated(said)) => reply.error = ended(interrupted, &said),
            Err(Error::Message(said)) => reply.error = said,
        }
        reply
    }

    fn stderr(&self) -> String {
        let mut err = String::new();
        while let Ok(line) = self.outputs.stderr.recv_timeout(STDERR_GRACE) {
            err.push_str(&line);
            err.push('\n');
        }
        err
    }
}

/// Stop the code a running eval started. A signal between two evals is dropped.
fn interrupt(shared: &Shared) {
    if !shared.busy.load(Ordering::SeqCst) {
        return;
    }
    shared.interrupted.store(true, Ordering::SeqCst);
    let Some(runtime) = lock(&shared.runtime).clone() else {
        return;
    };
    if let Ok(mut runtime) = runtime.lock() {
        let _ = runtime.kill();
    }
}

/// Stop the runtime, so no compile or user loop outlives the driver.
fn halt(shared: &Shared) {
    let Some(runtime) = lock(&shared.runtime).take() else {
        return;
    };
    if let Ok(mut runtime) = runtime.lock() {
        let _ = runtime.kill();
        let _ = runtime.wait();
    }
}

/// A lock that a panicked thread cannot poison out of use.
fn lock<T>(gate: &Mutex<T>) -> MutexGuard<'_, T> {
    gate.lock().unwrap_or_else(|poisoned| poisoned.into_inner())
}

/// How long the REPL may stay idle, from `VIS_LANG_IDLE_S`.
fn idle_limit() -> u64 {
    std::env::var("VIS_LANG_IDLE_S")
        .ok()
        .and_then(|value| value.trim().parse::<f64>().ok())
        .map_or(DEFAULT_IDLE_S, |value| value.max(0.0) as u64)
}

/// End the driver after `limit` seconds without a request, never while code runs.
fn watch_idle(shared: &Shared, limit: u64) {
    let step = Duration::from_secs_f64((limit as f64 / 10.0).clamp(0.05, 60.0));
    loop {
        thread::sleep(step);
        if shared.busy.load(Ordering::SeqCst) || shared.idle() < limit {
            continue;
        }
        eprintln!("vis-lang-rust: no request for {limit} s, so the REPL ends");
        halt(shared);
        std::process::exit(0);
    }
}

/// The first place in the user's code a compiler error points at.
fn position(error: &CompilationError) -> Option<(usize, usize)> {
    error.spanned_messages().iter().find_map(|message| {
        message
            .span
            .map(|span| (span.start_line, span.start_column))
    })
}

/// Compiler errors as text, one per line, with where the user's code goes wrong.
fn described(errors: &[CompilationError]) -> String {
    errors
        .iter()
        .map(describe)
        .collect::<Vec<String>>()
        .join("\n")
}

/// One compiler error as a line: where, what, and its code.
fn describe(error: &CompilationError) -> String {
    let said = match position(error) {
        Some((line, column)) => format!("line {line}, column {column}: {}", error.message()),
        None => error.message(),
    };
    match error.code() {
        Some(code) => format!("{said} [{code}]"),
        None => said,
    }
}

/// How much of the last expression an answer carries.
fn clipped(text: &str) -> String {
    text.chars().take(VALUE_LIMIT).collect()
}

/// Why an eval that took the runtime down says so, keeping what the runtime left.
fn ended(interrupted: bool, said: &str) -> String {
    if interrupted {
        return "This eval was interrupted, so the Rust runtime restarted. Bindings from earlier \
                evals are gone. The next eval answers again."
            .to_owned();
    }
    let said = said.trim();
    format!(
        "The Rust runtime ended under this eval, so the driver restarted it. Bindings from \
         earlier evals are gone.{}",
        if said.is_empty() {
            String::new()
        } else {
            format!("\n{said}")
        }
    )
}
