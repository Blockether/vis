//! Run the installed package protocol over a private Unix socket.

mod evidence;
mod shared;

use shared::Sharing;
pub use shared::{SharedExtension, SharedPackage};

use crate::native::{
    CallbackCancel, Error, HostCalls, HostRequest, LaunchPurpose, LaunchStdio, Launcher, Package,
    net::{UnixListener, UnixStream},
    package::{CommandKind, CommandPaths},
    process::{PrivateDir, Process},
};
use crate::{
    CallId, FrameId, HostArguments, HostResult, Namespace,
    codec::{Decoder, Framing, encode},
    runtime::{
        BindOrigin, Bound, CALL_OWNED_BUS, Call, CallKind, Capabilities, DISCOVER, DISCOVER_BYTES,
        Descriptor, EVAL_PARK, FRAME_BYTES, Fault, GATEWAY_STREAM, MAX_PENDING_HOST_CALLS,
        Operation, PARK_BUDGET_MS, PROTOCOL_VERSION, ParkAck, ParkBudget, Reply, Request, Role,
        Runtime, RuntimeFuture, RuntimeWorker, STACK_DIAGNOSTICS, StackSample, ToolBinding,
        VIEW_EVENTS, discovery_entry,
    },
};
use serde::Serialize;
use serde_json::Value;
use std::{
    collections::{BTreeMap, BTreeSet},
    fmt, fs,
    future::poll_fn,
    io,
    io::{Read, Write},
    net::Shutdown,
    path::PathBuf,
    sync::{
        Arc, Mutex, PoisonError,
        atomic::{AtomicBool, AtomicU64, Ordering},
        mpsc,
    },
    task::{Poll, Waker},
    thread,
    time::{Duration, Instant},
};

const MAX_OUTPUT: usize = 8 * 1024 * 1024;
const MAX_OUTPUT_FRAMES: usize = 2048;
const MAX_FRAME_BURST: u32 = 4096;
const FRAME_WINDOW: Duration = Duration::from_secs(10);
const CALL_DEPTH: usize = 16;
const MAX_ID: u64 = 9_007_199_254_740_991;
const START: Duration = Duration::from_secs(10);
const REQUEST: Duration = Duration::from_secs(5);
const DEFAULT_EVAL_MS: u64 = 300_000;
const EXTENSION_START: Duration = Duration::from_secs(30);
const STATE: Duration = Duration::from_secs(15);
const PARK_ACK: Duration = Duration::from_secs(1);
const CANCEL: Duration = Duration::from_millis(250);
/// The cancel wait when the block still has host calls in flight.
const CANCEL_CALLS: Duration = Duration::from_secs(1);
/// The wait for a stack sample from a worker that did not unwind.
const STACK_SAMPLE: Duration = Duration::from_millis(250);
const POLL: Duration = Duration::from_millis(50);

/// The host selects the reviewed release, working directory, scratch and jail.
#[derive(Clone)]
pub struct PackageRuntime {
    package: Arc<Package>,
    root: PathBuf,
    scratch: PathBuf,
    launcher: Arc<dyn Launcher>,
    host: Arc<dyn HostCalls>,
    namespace: Namespace,
    logs: Option<PathBuf>,
    home: Option<PathBuf>,
}

impl fmt::Debug for PackageRuntime {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("PackageRuntime")
            .field("package", &self.package)
            .finish_non_exhaustive()
    }
}

impl PackageRuntime {
    pub fn new(
        package: Arc<Package>,
        root_dir: PathBuf,
        scratch: PathBuf,
        launcher: Arc<dyn Launcher>,
        host: Arc<dyn HostCalls>,
        namespace: Namespace,
    ) -> Self {
        Self {
            package,
            root: root_dir,
            scratch,
            launcher,
            host,
            namespace,
            logs: None,
            home: None,
        }
    }

    /// Give a session worker the user's home as `HOME`, as its shells have.
    /// `VIS_HOME` and `TMPDIR` stay in scratch.
    #[must_use]
    pub fn with_home(mut self, home: PathBuf) -> Self {
        self.home = Some(home);
        self
    }

    /// Keep worker output and hang evidence in `dir`, a new directory for this worker.
    #[must_use]
    pub fn with_logs(mut self, dir: PathBuf) -> Self {
        self.logs = Some(dir);
        self
    }

    fn spawn(self, role: Role, sharing: Sharing) -> Result<Worker, Fault> {
        check_worker_protocol(role, self.package.descriptor().protocol_for(role))?;
        let (command, wait) = match role {
            Role::Session => (CommandKind::Session, START),
            Role::Extension => (CommandKind::Extension, EXTENSION_START),
        };
        let deadline = Instant::now() + wait;
        let root = PrivateDir::control_root(None).map_err(|_| stopped())?;
        let control = PrivateDir::make(&root).map_err(|_| stopped())?;
        let path = SocketPath(control.path().join("ctl"));
        let listener = UnixListener::bind(&path.0).map_err(io_fault)?;
        let mut command = self
            .package
            .command(
                command,
                CommandPaths {
                    control_socket: Some(&path.0),
                    scratch_dir: Some(&self.scratch),
                    package_dir: Some(self.package.root()),
                },
            )
            .map_err(io_fault)?;
        command
            .current_dir(self.root)
            .env("VIS_HOME", &self.scratch)
            .env("TMPDIR", &self.scratch);
        match self.home.as_ref().filter(|_| role == Role::Session) {
            Some(home) => command.env("HOME", home),
            None => command.env("HOME", &self.scratch),
        };
        let purpose = LaunchPurpose::Worker {
            control_socket: control.path().canonicalize().map_err(io_fault)?.join("ctl"),
            run_dir: self.scratch,
        };
        let program = command.get_program().to_owned();
        let stdio = match &self.logs {
            Some(dir) => evidence::worker_logs(dir).map_err(io_fault)?,
            None => LaunchStdio::default(),
        };
        let mut process = Process::spawn_package(self.launcher, command, purpose, stdio, deadline)
            .map_err(|error| {
                crate::log::line(
                    None,
                    format_args!("Cannot launch the runtime package: {error}"),
                );
                start_process_fault(role, error, "Cannot launch the confined runtime package.")
            })?;
        // The session socket and hello share the startup time after spawn.
        let deadline = if role == Role::Session {
            Instant::now() + START
        } else {
            deadline
        };
        let stream = process.accept(&listener, deadline).map_err(|error| {
            start_process_fault(role, error, "The runtime package did not connect.")
        })?;
        let pid = process
            .pid()
            .map_or(0, |root| evidence::worker_pid(root, &program));
        let live = Arc::new(Live {
            shut: stream.try_clone().map_err(io_fault)?,
            writer: Arc::new(Mutex::new(stream.try_clone().map_err(io_fault)?)),
            seq: Arc::default(),
            sharing,
            state: Mutex::new(State::default()),
            callback_park: Mutex::default(),
            process: Mutex::new(Some(process)),
            aborting: AtomicBool::new(false),
            host: self.host,
            namespace: self.namespace,
            role,
            startup_deadline: deadline,
            evidence: self.logs.map(|logs| Evidence {
                logs,
                pid,
                runtime: self.package.descriptor().id.clone(),
            }),
        });
        let reader = Arc::clone(&live);
        thread::Builder::new()
            .name("vis-runtime-reader".into())
            .spawn(move || {
                let reason = reader.read(stream).err().unwrap_or_else(stopped);
                reader.close(reason);
            })
            .map_err(io_fault)?;
        Ok(Worker(live))
    }
}

impl Runtime for PackageRuntime {
    fn start(
        &self,
        descriptor: Descriptor,
        role: Role,
    ) -> RuntimeFuture<'_, Box<dyn RuntimeWorker>> {
        if !descriptor.roles.contains(&role) || self.package.descriptor() != &descriptor {
            return Box::pin(async { Err(protocol()) });
        }
        let runtime = self.clone();
        let start = off_thread(move || runtime.spawn(role, Sharing::None));
        Box::pin(async move { Ok(Box::new(start.await?) as Box<dyn RuntimeWorker>) })
    }
}

#[derive(Debug)]
struct Receipt<T> {
    result: Option<Result<T, Fault>>,
    waiter: Option<Waker>,
}

/// Run blocking package work off the engine thread, with no executor dependency.
fn off_thread<'a, T: Send + 'static>(
    job: impl FnOnce() -> Result<T, Fault> + Send + 'static,
) -> RuntimeFuture<'a, T> {
    let receipt = Arc::new(Mutex::new(Receipt {
        result: None,
        waiter: None,
    }));
    let send = Arc::clone(&receipt);
    let started = thread::Builder::new()
        .name("vis-runtime-request".into())
        .spawn(move || {
            let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(job))
                .unwrap_or_else(|_| Err(protocol()));
            let waiter = {
                let mut shared = send.lock().unwrap_or_else(PoisonError::into_inner);
                shared.result = Some(result);
                shared.waiter.take()
            };
            if let Some(waiter) = waiter {
                waiter.wake();
            }
        });
    if let Err(error) = started {
        return Box::pin(async move { Err(io_fault(error)) });
    }
    Box::pin(poll_fn(move |cx| {
        let mut pending = receipt.lock().unwrap_or_else(PoisonError::into_inner);
        if let Some(result) = pending.result.take() {
            Poll::Ready(result)
        } else {
            pending.waiter = Some(cx.waker().clone());
            Poll::Pending
        }
    }))
}

struct SocketPath(PathBuf);

impl Drop for SocketPath {
    fn drop(&mut self) {
        let _ = fs::remove_file(&self.0);
    }
}

struct Worker(Arc<Live>);

impl Worker {
    fn queue(&self, op: Operation, mode: CallMode) -> RuntimeFuture<'_, Value> {
        let live = Arc::clone(&self.0);
        off_thread(move || live.request_mode(op, mode))
    }
}

impl RuntimeWorker for Worker {
    fn abort(&self) {
        let live = Arc::clone(&self.0);
        if live.aborting.swap(true, Ordering::AcqRel) {
            return;
        }
        let call = {
            let state = live.state.lock().unwrap_or_else(PoisonError::into_inner);
            state.active.as_ref().map(|active| {
                active.cancel(
                    live.host.as_ref(),
                    live.role == Role::Extension && state.call_owned_signals(),
                );
                active.block.clone()
            })
        };
        if let Some(call) = call {
            let cleanup = Arc::clone(&live);
            let task = thread::Builder::new()
                .name("vis-runtime-abort".into())
                .spawn(move || {
                    let _ = cleanup.request(Operation::Cancel {
                        call,
                        package: None,
                    });
                    cleanup.close(stopped());
                });
            if task.is_ok() {
                return;
            }
        }
        let _ = live.shut.shutdown(Shutdown::Both);
        // The socket reader also reaps the process, without blocking the host.
    }

    fn is_active(&self) -> bool {
        !self.0.aborting.load(Ordering::Acquire)
            && self.0.state.lock().is_ok_and(|state| !state.closed)
    }

    fn is_busy(&self) -> bool {
        self.0
            .state
            .lock()
            .is_ok_and(|state| state.active.is_some())
    }

    fn request(&self, mut op: Operation) -> RuntimeFuture<'_, Value> {
        if let Operation::Hello(hello) = &mut op {
            hello
                .limits
                .insert("frame_bytes".into(), FRAME_BYTES.into());
        }
        self.queue(op, CallMode::Root)
    }

    fn timed_call(&self, call: Call, timeout_ms: u64) -> RuntimeFuture<'_, Value> {
        self.queue(
            Operation::Call(call),
            CallMode::Timed(Duration::from_millis(timeout_ms.min(10_800_000))),
        )
    }

    fn nested_call(&self, call: Call, parent: Option<CallId>) -> RuntimeFuture<'_, Value> {
        self.queue(Operation::Call(call), CallMode::Nested(parent))
    }
}

impl Drop for Worker {
    fn drop(&mut self) {
        self.abort();
    }
}

struct Live {
    shut: UnixStream,
    writer: Arc<Mutex<UnixStream>>,
    seq: Arc<AtomicU64>,
    sharing: Sharing,
    state: Mutex<State>,
    callback_park: Mutex<Option<CallbackPark>>,
    process: Mutex<Option<Process>>,
    aborting: AtomicBool,
    host: Arc<dyn HostCalls>,
    namespace: Namespace,
    role: Role,
    startup_deadline: Instant,
    evidence: Option<Evidence>,
}

/// Where a session worker keeps its logs, and what its hang report names.
struct Evidence {
    logs: PathBuf,
    pid: u32,
    runtime: String,
}

#[derive(Default)]
struct State {
    reverse: u64,
    retired: BTreeSet<FrameId>,
    pending: BTreeMap<FrameId, Pending>,
    capabilities: Option<Capabilities>,
    extension_bound: Option<BTreeSet<String>>,
    discovering: bool,
    binding: Option<CallbackCancel>,
    bound: BTreeSet<String>,
    active: Option<Active>,
    parents: Vec<Active>,
    closed: bool,
}

struct Active {
    block: CallId,
    until: Instant,
    park: Option<Park>,
    cancel: CallbackCancel,
    frames: u32,
    frame_window: Instant,
    callbacks: usize,
    stdout: String,
    output_bytes: usize,
    output_frames: usize,
}

impl State {
    fn ready_for(&self, op: &Operation, role: Role) -> bool {
        match op {
            Operation::Hello(v) => {
                self.capabilities.is_none()
                    && v.role == role
                    && v.protocol_version == PROTOCOL_VERSION
            }
            _ => self.capabilities.is_some(),
        }
    }

    fn accept_reverse(&mut self, id: FrameId) -> Result<(), Fault> {
        if id.get() <= self.reverse {
            return Err(protocol());
        }
        self.reverse = id.get();
        Ok(())
    }
}

impl Active {
    fn start_callback(
        &mut self,
        bound: bool,
        call: &CallId,
    ) -> Result<Option<CallbackCancel>, Fault> {
        if !bound || self.block != *call || self.cancel.is_cancelled() {
            return Ok(None);
        }
        if self.callbacks >= MAX_PENDING_HOST_CALLS {
            return Err(protocol());
        }
        self.callbacks = self.callbacks.saturating_add(1);
        Ok(Some(self.cancel.clone()))
    }

    fn cancel(&self, host: &dyn HostCalls, call_owned_signals: bool) {
        let was_active = !self.cancel.is_cancelled();
        self.cancel.cancel();
        if was_active {
            if call_owned_signals {
                host.close_extension_signals(Some(&self.block));
            }
            host.close_extension_inputs(Some(&self.block));
            host.close_extension_call(Some(&self.block));
        }
    }
}

struct Park {
    id: FrameId,
    lease: Instant,
    remaining: Duration,
}

/// Blocking host calls in the same eval share one bounded park.
struct CallbackPark {
    block: CallId,
    id: FrameId,
    depth: usize,
}

type Answer = Result<Value, Fault>;

struct Pending {
    send: mpsc::Sender<Answer>,
    effect: Effect,
}

enum Effect {
    Hello,
    Discover,
    ExtensionBind,
    ExtensionCall(CallId),
    Bind(Vec<ToolBinding>, Vec<String>),
    Eval,
    Park(FrameId),
    Resume(FrameId),
    None,
}

enum CallMode {
    Root,
    Timed(Duration),
    Nested(Option<CallId>),
}

impl CallMode {
    fn budget(&self, kind: CallKind) -> Duration {
        match self {
            Self::Timed(limit) => *limit,
            Self::Root | Self::Nested(_) => {
                if kind == CallKind::Tool {
                    Duration::from_millis(DEFAULT_EVAL_MS)
                } else {
                    REQUEST
                }
            }
        }
    }
}

impl Live {
    fn request(&self, op: Operation) -> Answer {
        self.request_mode(op, CallMode::Root)
    }

    fn request_mode(&self, op: Operation, mode: CallMode) -> Answer {
        let (body, id, wait, until) = {
            // Serialize admission and writes to keep request IDs in wire order.
            let mut writer = self.writer.lock().unwrap_or_else(PoisonError::into_inner);
            let (body, id, wait, until) = self.admit(op, mode)?;
            if let Err(error) = send(&mut writer, &body) {
                drop(writer);
                self.close(error.clone());
                return Err(error);
            }
            (body, id, wait, until)
        };
        let eval = matches!(body.op, Operation::Eval(_));
        let stopping = matches!(body.op, Operation::Stop {});
        drop(body);
        loop {
            let left = if eval {
                let state = self.state.lock().unwrap_or_else(PoisonError::into_inner);
                state.active.as_ref().map_or(POLL, |active| {
                    active
                        .park
                        .as_ref()
                        .map_or(active.until, |p| p.lease)
                        .saturating_duration_since(Instant::now())
                })
            } else {
                until.saturating_duration_since(Instant::now())
            };
            match wait.recv_timeout(left.min(POLL)) {
                Ok(result) => {
                    if stopping {
                        self.close(stopped());
                    }
                    return result;
                }
                Err(mpsc::RecvTimeoutError::Disconnected) => return Err(stopped()),
                Err(mpsc::RecvTimeoutError::Timeout) if left.is_zero() => {
                    if self
                        .state
                        .lock()
                        .unwrap_or_else(PoisonError::into_inner)
                        .pending
                        .contains_key(&id)
                    {
                        // A block that stops on the cancel keeps its worker,
                        // its names and its shells. The model reads the cause.
                        if eval && let Some(answer) = self.unwind_timed_out(id, &wait) {
                            return Ok(past_deadline(answer));
                        }
                        if self.sharing.is_lane() {
                            self.abort_package();
                        } else {
                            self.close(timeout());
                        }
                        return Err(timeout());
                    }
                }
                Err(mpsc::RecvTimeoutError::Timeout) => (),
            }
        }
    }

    /// Send a request and return its answer channel without waiting.
    fn post(&self, op: Operation) -> Result<mpsc::Receiver<Answer>, Fault> {
        let mut writer = self.writer.lock().unwrap_or_else(PoisonError::into_inner);
        let (body, _, wait, _) = self.admit(op, CallMode::Root)?;
        send(&mut writer, &body)?;
        Ok(wait)
    }

    /// Ask a timed-out block to unwind. Return its reply when the block and the
    /// cancel both answer in time; the worker then stays. A worker that does not
    /// unwind leaves hang evidence before the caller retires it.
    fn unwind_timed_out(&self, eval: FrameId, wait: &mpsc::Receiver<Answer>) -> Option<Value> {
        let (block, calls) = self
            .state
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .active
            .as_ref()
            .map(|active| (active.block.clone(), active.callbacks > 0))?;
        let grace = if calls { CANCEL_CALLS } else { CANCEL };
        let cancel = self
            .post(Operation::Cancel {
                call: block,
                package: None,
            })
            .ok();
        let reply = cancel.as_ref().and_then(|_| wait.recv_timeout(grace).ok());
        // The next block needs an idle worker: the cancel must answer too.
        let idle = |cancel: Option<&mpsc::Receiver<Answer>>| {
            cancel.is_some_and(|c| c.recv_timeout(grace).is_ok_and(|a| a.is_ok()))
        };
        match reply {
            Some(Ok(value)) if idle(cancel.as_ref()) => Some(value),
            Some(_) => None,
            None => {
                self.capture_hang(eval);
                None
            }
        }
    }

    fn capture_hang(&self, eval: FrameId) {
        let Some(evidence) = &self.evidence else {
            return;
        };
        if !self
            .state
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .supports(STACK_DIAGNOSTICS)
        {
            return;
        }
        let sample = self
            .post(Operation::DumpStacks {})
            .ok()
            .and_then(|answer| answer.recv_timeout(STACK_SAMPLE).ok()?.ok())
            .and_then(|value| serde_json::from_value::<StackSample>(value).ok());
        let written = evidence::write_hang(
            &evidence.logs,
            evidence.pid,
            &evidence.runtime,
            eval.get(),
            sample.as_ref().and_then(StackSample::sample),
        );
        if let Err(error) = written {
            crate::log::line(
                None,
                format_args!("Cannot write the runtime hang report: {error}"),
            );
        }
    }

    fn lane_stopping(&self, op: &Operation) -> bool {
        self.sharing.is_lane()
            && self.aborting.load(Ordering::Acquire)
            && !matches!(op, Operation::Cancel { .. })
    }

    fn admit(
        &self,
        op: Operation,
        mode: CallMode,
    ) -> Result<(Request, FrameId, mpsc::Receiver<Answer>, Instant), Fault> {
        let mut state = self.state.lock().unwrap_or_else(PoisonError::into_inner);
        if state.closed || self.lane_stopping(&op) {
            return Err(stopped());
        }
        if !state.ready_for(&op, self.role) || !op.from_host(self.role) {
            return Err(protocol());
        }
        let now = Instant::now();
        let seq = self.seq.load(Ordering::Relaxed) + 1;
        let id = FrameId::new(seq)
            .filter(|id| id.get() <= MAX_ID)
            .ok_or_else(protocol)?;
        let session_hello = self.role == Role::Session && matches!(&op, Operation::Hello(_));
        let mut budget = REQUEST;
        let effect = match &op {
            Operation::Hello(_) if state.pending.is_empty() => {
                if session_hello {
                    if self.startup_deadline <= now {
                        return Err(timeout());
                    }
                } else {
                    budget = EXTENSION_START;
                }
                Effect::Hello
            }
            Operation::Hello(_) => return Err(busy()),
            Operation::Discover(discover)
                if state.pending.is_empty()
                    && state.extension_bound.is_none()
                    && !state.discovering
                    && state.supports(DISCOVER) =>
            {
                if !discovery_entry(&discover.entry)
                    || !valid_text(&discover.package_dir, 4096)
                    || discover.source_dir.as_deref().is_some_and(|path| {
                        !valid_text(path, 4096) || !std::path::Path::new(path).is_absolute()
                    })
                {
                    return Err(protocol());
                }
                state.discovering = true;
                budget = EXTENSION_START;
                Effect::Discover
            }
            Operation::Bind(bind)
                if state.pending.is_empty()
                    && state.extension_bound.is_none()
                    && !state.discovering =>
            {
                if bind.environment.is_some() && bind.package.is_none()
                    || bind.access_requests == Some(false)
                    || (bind.source_dir.is_some() || bind.access_requests.is_some())
                        && bind.origin != Some(BindOrigin::Discovered)
                    || bind.origin == Some(BindOrigin::Discovered) && !state.supports(DISCOVER)
                {
                    return Err(protocol());
                }
                budget = EXTENSION_START;
                if bind.package.is_some() {
                    state.binding = Some(CallbackCancel::new());
                }
                Effect::ExtensionBind
            }
            Operation::Call(call) => {
                state.admit_call(call, &mode)?;
                budget = mode.budget(call.kind);
                if let Some(parent) = state.active.take() {
                    state.parents.push(parent);
                }
                state.active = Some(Active {
                    block: call.call.clone(),
                    until: now + budget,
                    park: None,
                    cancel: CallbackCancel::new(),
                    frames: 0,
                    frame_window: now,
                    callbacks: 0,
                    stdout: String::new(),
                    output_bytes: 0,
                    output_frames: 0,
                });
                Effect::ExtensionCall(call.call.clone())
            }
            Operation::Discover(_) | Operation::Bind(_) => {
                return Err(protocol());
            }
            Operation::BindTools { add, remove } if state.pending.is_empty() => {
                Effect::Bind(add.clone(), remove.clone())
            }
            Operation::Eval(eval) if state.pending.is_empty() => {
                let millis = eval
                    .limits
                    .get("timeout_ms")
                    .and_then(Value::as_u64)
                    .unwrap_or(DEFAULT_EVAL_MS);
                budget = Duration::from_millis(millis.clamp(1, 35 * 60 * 1000));
                state.active = Some(Active {
                    block: CallId(eval.block.clone()),
                    until: now + budget,
                    park: None,
                    cancel: CallbackCancel::new(),
                    frames: 0,
                    frame_window: now,
                    callbacks: 0,
                    stdout: String::new(),
                    output_bytes: 0,
                    output_frames: 0,
                });
                Effect::Eval
            }
            Operation::ParkEval { block, budget_ms } if state.pending.len() == 1 => {
                if !state
                    .capabilities
                    .as_ref()
                    .is_some_and(|c| c.supports(EVAL_PARK))
                {
                    return Err(fault("unsupported", "The runtime cannot park a block."));
                }
                let active = state
                    .active
                    .as_mut()
                    .filter(|a| a.block.0 == *block && a.park.is_none())
                    .ok_or_else(protocol)?;
                let remaining = active.until.saturating_duration_since(now);
                if remaining.is_zero() || active.cancel.is_cancelled() {
                    return Err(timeout());
                }
                let lease = Duration::from_millis(budget_ms.get().into());
                budget = PARK_ACK.min(lease).min(remaining);
                active.park = Some(Park {
                    id,
                    lease: now + lease,
                    remaining,
                });
                Effect::Park(id)
            }
            Operation::ResumeEval { block, park } if state.pending.len() == 1 => {
                let parked = state
                    .active
                    .as_ref()
                    .filter(|a| a.block.0 == *block)
                    .and_then(|a| a.park.as_ref())
                    .filter(|p| p.id == *park && now < p.lease)
                    .ok_or_else(protocol)?;
                budget = PARK_ACK.min(parked.lease.saturating_duration_since(now));
                Effect::Resume(*park)
            }
            Operation::Cancel { call, .. }
                if self.role == Role::Extension || state.pending.len() <= 2 =>
            {
                let call_owned_signals = self.role == Role::Extension && state.call_owned_signals();
                let active = state
                    .active
                    .as_mut()
                    .filter(|a| a.block == *call)
                    .ok_or_else(protocol)?;
                active.cancel(self.host.as_ref(), call_owned_signals);
                active.park = None;
                active.until = now + CANCEL;
                budget = CANCEL;
                Effect::None
            }
            Operation::Stop {} => Effect::None,
            Operation::DumpStacks {}
                if self.role == Role::Session
                    && state.active.is_some()
                    && state.supports(STACK_DIAGNOSTICS) =>
            {
                budget = STACK_SAMPLE;
                Effect::None
            }
            Operation::DumpStacks {} => {
                return Err(fault("unsupported", "The runtime cannot send stacks."));
            }
            Operation::BindTools { .. }
            | Operation::Eval(_)
            | Operation::ParkEval { .. }
            | Operation::ResumeEval { .. }
            | Operation::Cancel { .. } => return Err(busy()),
            _ if state.pending.is_empty() => {
                if matches!(
                    op,
                    Operation::CaptureState {}
                        | Operation::RestoreState { .. }
                        | Operation::StateChunk(_)
                        | Operation::MigrateState { .. }
                ) {
                    budget = STATE;
                }
                Effect::None
            }
            _ => return Err(busy()),
        };
        let (send, wait) = mpsc::channel();
        self.seq.store(seq, Ordering::Relaxed);
        state.pending.insert(id, Pending { send, effect });
        let deadline = if session_hello {
            self.startup_deadline
        } else {
            now + budget
        };
        Ok((Request { id, op }, id, wait, deadline))
    }

    fn close(&self, reason: Fault) {
        if let Sharing::Lane { process, .. } = &self.sharing {
            if let Some(process) = process.upgrade() {
                process.close(reason);
            }
            return;
        }
        let _ = self.shut.shutdown(Shutdown::Both);
        self.close_lane(&reason);
        if let Sharing::Process(packages) = &self.sharing {
            for lane in packages
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .values()
            {
                lane.close_lane(&reason);
            }
        }
        drop(
            self.process
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .take(),
        );
    }

    fn close_lane(&self, reason: &Fault) -> Vec<CallId> {
        let mut state = self.state.lock().unwrap_or_else(PoisonError::into_inner);
        if state.closed {
            return Vec::new();
        }
        state.closed = true;
        let mut calls = Vec::new();
        if let Some(active) = state.active.take() {
            calls.push(active.block.clone());
            active.cancel.cancel();
        }
        for parent in state.parents.drain(..) {
            calls.push(parent.block.clone());
            parent.cancel.cancel();
        }
        if let Some(cancel) = state.binding.take() {
            cancel.cancel();
        }
        if self.role == Role::Extension {
            match self.sharing {
                Sharing::Lane { .. } => self.host.close_extension_lane(),
                Sharing::None => {
                    self.host.close_extension_signals(None);
                    self.host.close_extension_call(None);
                    self.host.close_extension_inputs(None);
                }
                Sharing::Process(_) => {}
            }
        }
        for (id, pending) in std::mem::take(&mut state.pending) {
            if self.sharing.is_lane() {
                state.retired.insert(id);
            }
            let _ = pending.send.send(Err(reason.clone()));
        }
        calls
    }

    fn read(self: &Arc<Self>, mut stream: UnixStream) -> Result<(), Fault> {
        let mut decoder = Decoder::new(Framing::Lines, Some(FRAME_BYTES));
        let mut bytes = vec![0; 16384];
        loop {
            let size = stream.read(&mut bytes).map_err(io_fault)?;
            if size == 0 {
                return Err(stopped());
            }
            let mut result = Ok(());
            decoder
                .push(bytes.get(..size).unwrap_or_default(), |frame| {
                    if result.is_ok() {
                        result = self.frame(frame);
                    }
                })
                .map_err(|_| protocol())?;
            result?;
        }
    }

    fn frame(self: &Arc<Self>, frame: Value) -> Result<(), Fault> {
        if let Sharing::Process(packages) = &self.sharing {
            return self.route_package(packages, frame);
        }
        self.lane_frame(frame)
    }

    fn lane_frame(self: &Arc<Self>, frame: Value) -> Result<(), Fault> {
        let mut state = self.state.lock().unwrap_or_else(PoisonError::into_inner);
        if let Some(active) = state.active.as_mut() {
            // A session can poll Council tasks throughout a long evaluation.
            let now = Instant::now();
            if self.role == Role::Session && now.duration_since(active.frame_window) >= FRAME_WINDOW
            {
                active.frame_window = now;
                active.frames = 0;
            }
            active.frames += 1;
            if active.frames > MAX_FRAME_BURST {
                return Err(fault(
                    "runtime-frame-limit",
                    "The runtime worker exceeded its frame limit.",
                ));
            }
        }
        let mut row = match frame {
            Value::Object(row) => row,
            _ => return Err(protocol()),
        };
        let string = |v: Option<Value>| match v {
            Some(Value::String(s)) => Ok(s),
            _ => Err(protocol()),
        };
        if row.contains_key("event") {
            if self.role != Role::Session
                || row.len() != 4
                || string(row.remove("event"))? != "output"
            {
                return Err(protocol());
            }
            let block = string(row.remove("block"))?;
            let stream = string(row.remove("stream"))?;
            let data = string(row.remove("data"))?;
            let active = state
                .active
                .as_mut()
                .filter(|a| a.block.0 == block)
                .ok_or_else(protocol)?;
            if !matches!(stream.as_str(), "stdout" | "stderr") || data.chars().count() > 1_048_576 {
                return Err(protocol());
            }
            if data.len() > MAX_OUTPUT - active.output_bytes
                || active.output_frames == MAX_OUTPUT_FRAMES
            {
                return Err(protocol());
            }
            active.output_bytes += data.len();
            active.output_frames += 1;
            if stream == "stdout" {
                active.stdout.push_str(&data);
            }
            return Ok(());
        }
        let id = row
            .remove("id")
            .and_then(|v| v.as_u64())
            .filter(|id| *id <= MAX_ID)
            .and_then(FrameId::new)
            .ok_or_else(protocol)?;
        if row.len() == 1 {
            let reply = if let Some(value) = row.remove("value") {
                Reply::Value { id, value }
            } else {
                let error: Fault =
                    serde_json::from_value(row.remove("error").ok_or_else(protocol)?)
                        .map_err(|_| protocol())?;
                if !valid_text(&error.code, 256) || !valid_text(&error.message, 4096) {
                    return Err(protocol());
                }
                Reply::Error { id, error }
            };
            if state.retired.remove(&id) {
                return Ok(());
            }
            return state.complete(reply, self.host.as_ref());
        }
        if row.len() != 4
            || string(row.remove("op"))? != "host_call"
            || (!state.closed && state.active.is_none() && state.binding.is_none())
        {
            return Err(protocol());
        }
        let call = CallId(string(row.remove("call"))?);
        let service = string(row.remove("service"))?;
        let payload = row.remove("payload").ok_or_else(protocol)?;
        if !valid_text(&call.0, 256) || !valid_text(&service, 256) {
            return Err(protocol());
        }
        state.accept_reverse(id)?;
        let bound = match self.role {
            Role::Session => state.bound.contains(&service),
            Role::Extension => self.host.allows_extension_service(&service),
        };
        let cancel = if let Some(active) = state.active.as_mut() {
            active.start_callback(bound, &call)?
        } else {
            state
                .binding
                .clone()
                .filter(|cancel| !cancel.is_cancelled())
        };
        let Some(cancel) = cancel.filter(|_| bound) else {
            drop(state);
            return self.reply(
                id,
                Err(fault(
                    "tool_not_bound",
                    "The tool is not bound to this block.",
                )),
            );
        };
        drop(state);
        let live = Arc::clone(self);
        thread::Builder::new()
            .name("vis-runtime-callback".into())
            .spawn(move || {
                let answer = live.reverse(id, call.clone(), service, payload, &cancel);
                {
                    let mut state = live.state.lock().unwrap_or_else(PoisonError::into_inner);
                    let State {
                        active, parents, ..
                    } = &mut *state;
                    if let Some(owner) = active
                        .iter_mut()
                        .chain(parents.iter_mut())
                        .find(|active| active.block == call)
                        && !cancel.is_cancelled()
                    {
                        owner.callbacks -= 1;
                    }
                }
                if !cancel.is_cancelled()
                    && let Err(error) = live.reply(id, answer)
                {
                    live.close(error);
                }
            })
            .map_err(io_fault)?;
        Ok(())
    }

    fn reply(&self, id: FrameId, answer: Answer) -> Result<(), Fault> {
        let reply = match answer {
            Ok(value) => Reply::Value { id, value },
            Err(error) => Reply::Error { id, error },
        };
        send(
            &mut self.writer.lock().unwrap_or_else(PoisonError::into_inner),
            &reply,
        )
    }

    fn call_parked(
        &self,
        host_request: HostRequest,
        cancel: &CallbackCancel,
    ) -> Result<Result<HostResult, crate::native::HostFailure>, Fault> {
        let block = host_request.active_block.clone();
        let supported = self
            .state
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .capabilities
            .as_ref()
            .is_some_and(|cap| cap.supports(EVAL_PARK));
        if !supported {
            return Ok(self.host.call(host_request, cancel.clone()));
        }
        {
            // Never hold the frame state while the reader receives a park reply.
            let mut slot = self
                .callback_park
                .lock()
                .unwrap_or_else(PoisonError::into_inner);
            if cancel.is_cancelled() {
                return Err(stopped());
            }
            if let Some(park) = slot.as_mut().filter(|park| park.block == block) {
                park.depth += 1;
            } else {
                let request = Operation::ParkEval {
                    block: block.0.clone(),
                    budget_ms: ParkBudget::try_from(PARK_BUDGET_MS).map_err(|_| protocol())?,
                };
                let ack: ParkAck = serde_json::from_value(self.exchange_park(request, cancel)?)
                    .map_err(|_| protocol())?;
                *slot = Some(CallbackPark {
                    block: block.clone(),
                    id: ack.park,
                    depth: 1,
                });
            }
        }
        let result = self.host.call(host_request, cancel.clone());
        let mut slot = self
            .callback_park
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        if let Some(park) = slot.as_mut().filter(|park| park.block == block) {
            park.depth -= 1;
            if park.depth == 0
                && let Some(park) = slot.take().map(|park| park.id)
                && !cancel.is_cancelled()
            {
                self.exchange_park(
                    Operation::ResumeEval {
                        block: block.0,
                        park,
                    },
                    cancel,
                )?;
            }
        }
        Ok(result)
    }

    fn exchange_park(&self, request: Operation, cancel: &CallbackCancel) -> Answer {
        self.request(request).inspect_err(|fault| {
            if !cancel.is_cancelled() {
                self.close(fault.clone());
            }
        })
    }

    fn reverse(
        &self,
        id: FrameId,
        call: CallId,
        mut service: String,
        payload: Value,
        cancel: &CallbackCancel,
    ) -> Answer {
        let failure = || fault("tool_failed", "The host tool call failed.");
        let (name, args, kwargs) = if self.role == Role::Extension {
            (None, vec![payload], None)
        } else {
            let payload = payload.as_object().cloned().ok_or_else(failure)?;
            super::package_calls::arguments(&service, payload).ok_or_else(failure)?
        };
        if let Some(name) = name {
            service = name.into();
        }
        let nested_tool = self.role == Role::Extension && service == "tool-call";
        let gateway_stream = self.role == Role::Extension
            && matches!(
                service.as_str(),
                "gateway-stream-open" | "gateway-stream-read" | "gateway-stream-close"
            );
        let request = HostRequest {
            caller: self.namespace.clone(),
            id,
            active_block: call,
            tool: service,
            arguments: HostArguments {
                session: None,
                args,
                kwargs,
                tool_args: None,
                call_display: None,
            },
        };
        let result = if self.role == Role::Session && self.host.parks_session_eval(&request) {
            self.call_parked(request, cancel)?
        } else {
            self.host.call(request, cancel.clone())
        };
        match result.map_err(|_| failure())? {
            HostResult::Value { value } => {
                super::package_calls::result(name, value).ok_or_else(failure)
            }
            HostResult::Error {
                error, error_data, ..
            } => {
                let code = if nested_tool {
                    match error_data.as_ref().and_then(|row| row.get("type")) {
                        Some(value) if value == "unsupported" => "unsupported",
                        _ => "service-error",
                    }
                } else if gateway_stream {
                    error_data
                        .as_ref()
                        .and_then(|row| row.get("type"))
                        .and_then(Value::as_str)
                        .filter(|code| matches!(*code, "stream-unavailable" | "stream-limit"))
                        .unwrap_or("service-error")
                } else {
                    "tool_failed"
                };
                Err(Fault {
                    code: code.into(),
                    message: error.chars().take(4096).collect(),
                    data: (!(nested_tool || gateway_stream))
                        .then_some(error_data)
                        .flatten()
                        .map(Value::Object),
                })
            }
        }
    }
}

impl State {
    fn admit_call(&self, call: &Call, mode: &CallMode) -> Result<(), Fault> {
        if !valid_text(&call.call.0, 256)
            || !valid_text(&call.target, 256)
            || !self.extension_bound.as_ref().is_some_and(|targets| {
                targets.contains(&call.target)
                    || (call.kind == CallKind::Callback
                        && call.target == "view_event"
                        && self.supports(VIEW_EVENTS))
            })
        {
            return Err(protocol());
        }
        match (mode, &self.active) {
            (CallMode::Root | CallMode::Timed(_) | CallMode::Nested(None), None)
                if self.pending.is_empty() =>
            {
                Ok(())
            }
            (CallMode::Nested(Some(parent)), Some(active))
                if active.block == *parent
                    && active.callbacks > 0
                    && !active.cancel.is_cancelled() =>
            {
                if self.parents.len() + 1 >= CALL_DEPTH {
                    return Err(fault(
                        "runtime-depth",
                        "The runtime extension call depth limit was reached.",
                    ));
                }
                if active.block == call.call || self.parents.iter().any(|a| a.block == call.call) {
                    return Err(protocol());
                }
                Ok(())
            }
            (CallMode::Nested(_), _) => Err(fault(
                "runtime-busy",
                "The runtime extension is busy; the nested tool call cannot wait.",
            )),
            _ => Err(busy()),
        }
    }

    fn supports(&self, name: &str) -> bool {
        self.capabilities
            .as_ref()
            .is_some_and(|cap| cap.supports(name))
    }

    fn call_owned_signals(&self) -> bool {
        self.supports(CALL_OWNED_BUS) || self.supports(GATEWAY_STREAM)
    }

    fn complete(&mut self, reply: Reply, host: &dyn HostCalls) -> Result<(), Fault> {
        let (id, mut answer) = match reply {
            Reply::Value { id, value } => (id, Ok(value)),
            Reply::Error { id, error } => (id, Err(error)),
        };
        let pending = self.pending.get(&id).ok_or_else(protocol)?;
        match &pending.effect {
            Effect::Hello => {
                let value = answer.as_ref().map_err(|_| protocol())?;
                let cap: Capabilities =
                    serde_json::from_value(value.clone()).map_err(|_| protocol())?;
                if cap.protocol_version != PROTOCOL_VERSION || cap.capabilities.len() > 256 {
                    return Err(protocol());
                }
                self.capabilities = Some(cap);
            }
            Effect::Discover
                if answer.as_ref().is_ok_and(|value| {
                    serde_json::to_vec(value).map_or(true, |encoded| encoded.len() > DISCOVER_BYTES)
                }) =>
            {
                return Err(protocol());
            }
            Effect::ExtensionBind if answer.is_ok() => {
                let binding: Bound =
                    serde_json::from_value(answer.as_ref().map_err(|_| protocol())?.clone())
                        .map_err(|_| protocol())?;
                if binding.bound.len() > 4096
                    || binding.bound.iter().any(|target| !valid_text(target, 256))
                {
                    return Err(protocol());
                }
                let count = binding.bound.len();
                let targets: BTreeSet<_> = binding.bound.into_iter().collect();
                if targets.len() != count {
                    return Err(protocol());
                }
                self.extension_bound = Some(targets);
            }
            Effect::ExtensionCall(call) => {
                if self
                    .active
                    .as_ref()
                    .is_none_or(|active| active.block != *call)
                {
                    return Err(protocol());
                }
                let active = self.active.take().ok_or_else(protocol)?;
                let masked = match &answer {
                    Ok(value) => host.extension_reply_is_masked(&active.block, value),
                    Err(error) => {
                        host.extension_reply_is_masked(&active.block, &serde_json::json!(error))
                    }
                };
                if masked {
                    answer = Err(fault(
                        "masked_answer",
                        "A masked answer cannot leave the extension.",
                    ));
                }
                active.cancel(host, self.call_owned_signals());
                self.active = self.parents.pop();
            }
            Effect::Bind(add, remove) if answer.is_ok() => {
                for name in remove {
                    self.bound.remove(name);
                }
                self.bound.extend(add.iter().map(|row| row.tool.clone()));
            }
            Effect::Eval => {
                let active = self.active.take().ok_or_else(protocol)?;
                active.cancel.cancel();
                // An async block can end while a call it started is parked. The
                // cancel above ends that call, so its park ends with the block.
                if let Ok(value) = &mut answer
                    && !active.stdout.is_empty()
                    && value["stdout"].as_str() == Some("")
                {
                    value["stdout"] = active.stdout.into();
                }
            }
            Effect::Park(expected) | Effect::Resume(expected) => {
                let ack: ParkAck =
                    serde_json::from_value(answer.as_ref().map_err(|_| protocol())?.clone())
                        .map_err(|_| protocol())?;
                if ack.park != *expected {
                    return Err(protocol());
                }
                if matches!(pending.effect, Effect::Resume(_)) {
                    let active = self.active.as_mut().ok_or_else(protocol)?;
                    let park = active
                        .park
                        .take()
                        .filter(|v| v.id == *expected && Instant::now() < v.lease)
                        .ok_or_else(protocol)?;
                    active.until = Instant::now() + park.remaining;
                }
            }
            _ => (),
        }
        let pending = self.pending.remove(&id).ok_or_else(protocol)?;
        if matches!(pending.effect, Effect::ExtensionBind)
            && let Some(cancel) = self.binding.take()
        {
            cancel.cancel();
        }
        let _ = pending.send.send(answer);
        Ok(())
    }
}

fn valid_text(value: &str, max: usize) -> bool {
    !value.trim().is_empty() && value.chars().count() <= max
}

fn send(stream: &mut UnixStream, frame: &impl Serialize) -> Result<(), Fault> {
    let out = encode(frame, Framing::Lines).map_err(|_| protocol())?;
    if out.len() > FRAME_BYTES + 1 {
        return Err(protocol());
    }
    let deadline = Instant::now() + REQUEST;
    let mut bytes = out.as_slice();
    while !bytes.is_empty() {
        let left = deadline.saturating_duration_since(Instant::now());
        if left.is_zero() {
            return Err(timeout());
        }
        stream.set_write_timeout(Some(left)).map_err(io_fault)?;
        let count = stream.write(bytes).map_err(io_fault)?;
        if count == 0 {
            return Err(stopped());
        }
        bytes = bytes.get(count..).unwrap_or_default();
    }
    Ok(())
}

#[cold]
#[inline(never)]
fn fault(code: &str, message: &str) -> Fault {
    Fault {
        code: code.into(),
        message: message.into(),
        data: None,
    }
}
fn check_worker_protocol(role: Role, version: Option<u8>) -> Result<(), Fault> {
    if version == Some(PROTOCOL_VERSION) {
        return Ok(());
    }
    let name = match role {
        Role::Session => "session",
        Role::Extension => "extension",
    };
    let message = version.map_or_else(
        || format!("The runtime does not declare a native {name} worker protocol."),
        |revision| format!("The native {name} worker protocol revision {revision} is not supported by this pump."),
    );
    Err(fault("runtime-protocol", &message))
}

fn protocol() -> Fault {
    fault(
        "runtime-protocol",
        "The runtime worker sent an invalid frame.",
    )
}
fn stopped() -> Fault {
    fault("runtime-stopped", "The runtime worker stopped.")
}
#[cold]
#[inline(never)]
fn start_process_fault(role: Role, error: Error, message: &str) -> Fault {
    if let Error::Io(error) = &error
        && error
            .get_ref()
            .is_some_and(|cause| cause.is::<crate::native::package::PythonJailRefusal>())
    {
        return fault("runtime-start", &error.to_string());
    }
    if role == Role::Session && matches!(error, Error::Deadline(_)) {
        fault(
            "runtime-timeout",
            "The runtime package did not start before its deadline.",
        )
    } else {
        fault("runtime-start", message)
    }
}
/// The reply of a block that stopped on the cancel after its deadline.
/// A block that ended on its own in the same moment keeps its result.
fn past_deadline(mut value: Value) -> Value {
    let failed = value.get("error").is_some_and(|e| !e.is_null());
    let settled = value.get("settled").and_then(Value::as_bool) == Some(true);
    if (failed || !settled)
        && let Some(map) = value.as_object_mut()
    {
        map.insert("settled".into(), true.into());
        map.insert(
            "error".into(),
            serde_json::json!({"code": "deadline", "message": DEADLINE_NOTE}),
        );
    }
    value
}

/// What the model reads when its block passed the time limit.
const DEADLINE_NOTE: &str = "The block passed its time limit and was stopped. \
     The session keeps the names it set before the stop. Running shells keep running: \
     see session[\"shells\"]. Start long work in the background and wait for it \
     in a later block.";

fn timeout() -> Fault {
    fault(
        "runtime-timeout",
        "The runtime worker did not reply before its deadline.",
    )
}
fn busy() -> Fault {
    fault("runtime-busy", "The runtime worker is busy.")
}
fn io_fault(error: io::Error) -> Fault {
    match error.kind() {
        io::ErrorKind::TimedOut | io::ErrorKind::WouldBlock => timeout(),
        _ => stopped(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::runtime::{EVAL_PARK, Eval, Hello, ParkBudget};
    use serde_json::json;
    use std::io::{BufRead, BufReader};

    #[derive(Debug)]
    struct Host(mpsc::Sender<String>, bool);

    #[derive(Debug)]
    struct Streams(mpsc::Sender<Option<CallId>>);

    impl HostCalls for Streams {
        fn close_extension_signals(&self, call: Option<&CallId>) {
            self.0.send(call.cloned()).unwrap();
        }

        fn call(
            &self,
            _: HostRequest,
            _: CallbackCancel,
        ) -> Result<HostResult, crate::native::HostFailure> {
            Err(crate::native::HostFailure)
        }
    }

    impl HostCalls for Host {
        fn parks_session_eval(&self, request: &HostRequest) -> bool {
            self.1 && request.tool == "show"
        }

        fn allows_extension_service(&self, service: &str) -> bool {
            service == "state-keys"
        }

        fn call(
            &self,
            req: HostRequest,
            _: CallbackCancel,
        ) -> Result<HostResult, crate::native::HostFailure> {
            let args = req.arguments;
            assert_eq!(req.caller.0, "session-scope");
            let block = req.active_block.0;
            assert!(args.session.is_none());
            if req.tool == "state-keys" {
                assert_eq!(block, "fixture-call");
                assert_eq!(args.args, [Value::Null]);
            } else {
                assert_eq!(block, "block-1");
            }
            self.0.send(req.tool).unwrap();
            Ok(HostResult::Value { value: json!(42) })
        }
    }

    pub(super) fn wire_read(stream: &mut BufReader<UnixStream>) -> Value {
        let mut line = String::new();
        stream.read_line(&mut line).unwrap();
        serde_json::from_str(&line).unwrap()
    }

    pub(super) fn wire_send(stream: &mut BufReader<UnixStream>, value: Value) {
        send(stream.get_mut(), &value).unwrap();
    }

    fn socket_pair() -> (Arc<Live>, BufReader<UnixStream>, mpsc::Receiver<String>) {
        socket_pair_for(Role::Session)
    }

    fn socket_pair_for(role: Role) -> (Arc<Live>, BufReader<UnixStream>, mpsc::Receiver<String>) {
        socket_pair_with_park(role, false)
    }

    fn socket_pair_with_park(
        role: Role,
        park: bool,
    ) -> (Arc<Live>, BufReader<UnixStream>, mpsc::Receiver<String>) {
        let (host, callbacks) = mpsc::channel();
        let (live, guest) = socket_pair_with(role, Arc::new(Host(host, park)));
        (live, guest, callbacks)
    }

    fn socket_pair_with(
        role: Role,
        host: Arc<dyn HostCalls>,
    ) -> (Arc<Live>, BufReader<UnixStream>) {
        socket_pair_sharing(role, host, Sharing::None)
    }

    pub(super) fn socket_pair_sharing(
        role: Role,
        host: Arc<dyn HostCalls>,
        sharing: Sharing,
    ) -> (Arc<Live>, BufReader<UnixStream>) {
        let (stream, guest) = UnixStream::pair().unwrap();
        guest.set_read_timeout(Some(REQUEST)).unwrap();
        let live = Arc::new(Live {
            shut: stream.try_clone().unwrap(),
            writer: Arc::new(Mutex::new(stream.try_clone().unwrap())),
            seq: Arc::default(),
            sharing,
            state: Mutex::default(),
            callback_park: Mutex::default(),
            process: Mutex::new(None),
            aborting: AtomicBool::new(false),
            host,
            namespace: Namespace("session-scope".into()),
            role,
            startup_deadline: Instant::now() + START,
            evidence: None,
        });
        let reader = Arc::clone(&live);
        thread::spawn(move || {
            let reason = reader.read(stream).err().unwrap_or_else(stopped);
            reader.close(reason);
        });
        (live, BufReader::new(guest))
    }

    pub(super) fn request(live: &Arc<Live>, op: Operation) -> thread::JoinHandle<Answer> {
        let live = Arc::clone(live);
        thread::spawn(move || live.request(op))
    }

    fn eval() -> Operation {
        Operation::Eval(
            Eval {
                block: "block-1".into(),
                source: "fixture".into(),
                limits: Default::default(),
            }
            .into(),
        )
    }

    fn timed_eval(ms: u64) -> Operation {
        Operation::Eval(
            Eval {
                block: "block-1".into(),
                source: "fixture".into(),
                limits: serde_json::Map::from_iter([("timeout_ms".into(), ms.into())]),
            }
            .into(),
        )
    }

    fn socket_pair_evidence(logs: &std::path::Path) -> (Arc<Live>, BufReader<UnixStream>) {
        let (stream, guest) = UnixStream::pair().unwrap();
        guest.set_read_timeout(Some(REQUEST)).unwrap();
        let (host, _) = mpsc::channel();
        let live = Arc::new(Live {
            shut: stream.try_clone().unwrap(),
            writer: Arc::new(Mutex::new(stream.try_clone().unwrap())),
            seq: Arc::default(),
            sharing: Sharing::None,
            state: Mutex::default(),
            callback_park: Mutex::default(),
            process: Mutex::new(None),
            aborting: AtomicBool::new(false),
            host: Arc::new(Host(host, false)),
            namespace: Namespace("session-scope".into()),
            role: Role::Session,
            startup_deadline: Instant::now() + START,
            evidence: Some(Evidence {
                logs: logs.into(),
                pid: 4242,
                runtime: "fixture".into(),
            }),
        });
        let reader = Arc::clone(&live);
        thread::spawn(move || {
            let reason = reader.read(stream).err().unwrap_or_else(stopped);
            reader.close(reason);
        });
        (live, BufReader::new(guest))
    }

    fn session_hello(live: &Arc<Live>, guest: &mut BufReader<UnixStream>, capability: &str) {
        let hello = request(
            live,
            Operation::Hello(Hello {
                role: Role::Session,
                protocol_version: PROTOCOL_VERSION,
                limits: Default::default(),
            }),
        );
        assert_eq!(wire_read(guest)["op"], "hello");
        wire_send(
            guest,
            json!({"id":1,"value":{"protocol_version":1,"capabilities":[capability]}}),
        );
        hello.join().unwrap().unwrap();
    }

    #[test]
    fn a_hung_block_leaves_a_stack_sample_before_the_worker_retires() {
        let logs = std::env::temp_dir().join(format!("vis-hang-{}", std::process::id()));
        let (live, mut guest) = socket_pair_evidence(&logs);
        session_hello(&live, &mut guest, STACK_DIAGNOSTICS);
        let eval = request(&live, timed_eval(50));
        assert_eq!(wire_read(&mut guest)["op"], "eval");
        // The block holds the worker: it does not answer the cancel.
        let cancel = wire_read(&mut guest);
        assert_eq!(cancel["op"], "cancel");
        assert_eq!(cancel["call"], "block-1");
        let dump = wire_read(&mut guest);
        assert_eq!(dump, json!({"id":4,"op":"dump_stacks"}));
        wire_send(
            &mut guest,
            json!({"id":4,"value":{"status":"written","sample":"File \"x\", in package_hang_fixture"}}),
        );
        assert_eq!(eval.join().unwrap().unwrap_err().code, "runtime-timeout");
        let report: Value =
            serde_json::from_slice(&fs::read(logs.join("hang.json")).unwrap()).unwrap();
        assert_eq!(report["pid"], 4242);
        assert_eq!(report["reason"], "eval-timeout");
        assert_eq!(
            report["rpc"]["outbound"]["active"],
            json!([{"id":2,"op":"eval"}])
        );
        assert_eq!(report["runtime_stacks"]["status"], "written");
        assert!(
            fs::read_to_string(logs.join("runtime-stacks.txt"))
                .unwrap()
                .contains("package_hang_fixture")
        );
        assert!(
            !live
                .state
                .lock()
                .unwrap()
                .pending
                .contains_key(&FrameId::new(2).unwrap())
        );
        fs::remove_dir_all(&logs).unwrap();
    }

    #[test]
    fn a_block_that_unwinds_after_the_timeout_leaves_no_hang_report() {
        let logs = std::env::temp_dir().join(format!("vis-unwound-{}", std::process::id()));
        let (live, mut guest) = socket_pair_evidence(&logs);
        session_hello(&live, &mut guest, STACK_DIAGNOSTICS);
        let late = request(&live, timed_eval(50));
        assert_eq!(wire_read(&mut guest)["op"], "eval");
        let cancel = wire_read(&mut guest);
        assert_eq!(cancel["op"], "cancel");
        wire_send(&mut guest, json!({"id":cancel["id"],"value":{}}));
        wire_send(
            &mut guest,
            json!({"id":2,"value":{"stdout":"part","settled":true,
                "error":{"code":"cancelled","message":"The block was cancelled."}}}),
        );
        let reply = late.join().unwrap().unwrap();
        assert_eq!(reply["error"]["code"], "deadline");
        assert_eq!(reply["error"]["message"], DEADLINE_NOTE);
        assert_eq!(reply["stdout"], "part");
        assert_eq!(reply["settled"], true);
        assert!(!logs.exists());
        // The worker stays: the next block runs in it with its names.
        let next = request(&live, eval());
        let frame = wire_read(&mut guest);
        assert_eq!(frame["op"], "eval");
        let id = frame["id"].clone();
        wire_send(
            &mut guest,
            json!({"id":id,"value":{"stdout":"kept","settled":true}}),
        );
        assert_eq!(next.join().unwrap().unwrap()["stdout"], "kept");
    }

    #[test]
    fn a_block_that_ends_with_the_cancel_keeps_its_result() {
        assert_eq!(
            past_deadline(json!({"stdout":"done","settled":true})),
            json!({"stdout":"done","settled":true})
        );
        let stopped = past_deadline(json!({"stdout":"","settled":false}));
        assert_eq!(stopped["error"]["code"], "deadline");
        assert_eq!(stopped["settled"], true);
    }

    pub(super) fn handshake(live: &Arc<Live>, guest: &mut BufReader<UnixStream>) {
        assert_eq!(live.request(eval()).unwrap_err().code, "runtime-protocol");
        let hello = request(
            live,
            Operation::Hello(Hello {
                role: live.role,
                protocol_version: PROTOCOL_VERSION,
                limits: Default::default(),
            }),
        );
        assert_eq!(wire_read(guest)["op"], "hello");
        wire_send(
            guest,
            json!({"id":1,"value":{"protocol_version":1,"capabilities":[EVAL_PARK]}}),
        );
        hello.join().unwrap().unwrap();
    }

    #[test]
    fn session_hello_shares_the_socket_startup_deadline() {
        let (live, mut guest, _) = socket_pair();
        let (_, _, answer, deadline) = live
            .admit(
                Operation::Hello(Hello {
                    role: Role::Session,
                    protocol_version: PROTOCOL_VERSION,
                    limits: Default::default(),
                }),
                CallMode::Root,
            )
            .unwrap();
        assert_eq!(deadline, live.startup_deadline);
        wire_send(
            &mut guest,
            json!({"id":1,"value":{"protocol_version":1,"capabilities":[]}}),
        );
        answer.recv_timeout(REQUEST).unwrap().unwrap();

        let before = Instant::now();
        let (_, _, _, deadline) = live
            .admit(
                Operation::BindTools {
                    add: vec![],
                    remove: vec![],
                },
                CallMode::Root,
            )
            .unwrap();
        assert!(deadline >= before + REQUEST && deadline <= Instant::now() + REQUEST);
    }

    #[test]
    fn extension_hello_and_bind_have_a_startup_budget() {
        use crate::runtime::Bind;
        let (live, mut guest, _) = socket_pair_for(Role::Extension);
        let before = Instant::now();
        let (_, _, answer, deadline) = live
            .admit(
                Operation::Hello(Hello {
                    role: Role::Extension,
                    protocol_version: PROTOCOL_VERSION,
                    limits: Default::default(),
                }),
                CallMode::Root,
            )
            .unwrap();
        assert!(deadline >= before + Duration::from_secs(30));
        wire_send(
            &mut guest,
            json!({"id":1,"value":{"protocol_version":1,"capabilities":[]}}),
        );
        answer.recv_timeout(REQUEST).unwrap().unwrap();

        let before = Instant::now();
        let (_, _, _, deadline) = live
            .admit(
                Operation::Bind(Bind {
                    package: None,
                    environment: None,
                    package_dir: "/reviewed".into(),
                    declaration: Default::default(),
                    implementation: "entry#example".into(),
                    prepared: Default::default(),
                    origin: None,
                    source_dir: None,
                    access_requests: None,
                }),
                CallMode::Root,
            )
            .unwrap();
        assert!(deadline >= before + Duration::from_secs(30));
    }

    #[test]
    fn extension_binds_before_call_and_uses_only_admitted_services() {
        use crate::runtime::{Bind, Call, CallKind};
        let (live, mut guest, callbacks) = socket_pair_for(Role::Extension);
        handshake(&live, &mut guest);
        let bind = Operation::Bind(Bind {
            package: None,
            environment: None,
            package_dir: "/reviewed".into(),
            declaration: Default::default(),
            implementation: "entry#example".into(),
            prepared: Default::default(),
            origin: None,
            source_dir: None,
            access_requests: None,
        });
        let call = Operation::Call(Call {
            package: None,
            call: CallId("fixture-call".into()),
            target: "echo".into(),
            kind: CallKind::Tool,
            arguments: Default::default(),
            context: Default::default(),
        });
        assert_eq!(live.request(eval()).unwrap_err().code, "runtime-protocol");
        assert_eq!(
            live.request(call.clone()).unwrap_err().code,
            "runtime-protocol"
        );
        let binding = request(&live, bind.clone());
        assert_eq!(wire_read(&mut guest)["op"], "bind");
        wire_send(&mut guest, json!({"id":2, "value":{"bound":["echo"]}}));
        assert!(binding.join().unwrap().is_ok());
        let wrong_role = Operation::Hello(Hello {
            role: Role::Session,
            protocol_version: PROTOCOL_VERSION,
            limits: Default::default(),
        });
        assert_eq!(
            live.request(wrong_role).unwrap_err().code,
            "runtime-protocol"
        );
        assert_eq!(live.request(bind).unwrap_err().code, "runtime-protocol");
        let Operation::Call(mut unbound) = call.clone() else {
            unreachable!()
        };
        unbound.target = "not-reviewed".into();
        assert_eq!(
            live.request(Operation::Call(unbound)).unwrap_err().code,
            "runtime-protocol"
        );
        let started = Instant::now();
        let work = request(&live, call);
        assert_eq!(wire_read(&mut guest)["op"], "call");
        assert!(
            live.state.lock().unwrap().active.as_ref().unwrap().until
                >= started + Duration::from_secs(300)
        );
        wire_send(
            &mut guest,
            json!({"id":1,"op":"host_call","call":"fixture-call","service":"fs.read","payload":{}}),
        );
        assert_eq!(wire_read(&mut guest)["error"]["code"], "tool_not_bound");
        wire_send(
            &mut guest,
            json!({"id":2,"op":"host_call","call":"stale","service":"state-keys","payload":null}),
        );
        assert_eq!(wire_read(&mut guest)["error"]["code"], "tool_not_bound");
        assert!(callbacks.try_recv().is_err());
        wire_send(
            &mut guest,
            json!({"id":3,"op":"host_call","call":"fixture-call","service":"state-keys","payload":null}),
        );
        assert_eq!(wire_read(&mut guest), json!({"id":3,"value":42}));
        assert_eq!(callbacks.try_recv().unwrap(), "state-keys");
        wire_send(&mut guest, json!({"id":3,"value":"echoed"}));
        assert_eq!(work.join().unwrap().unwrap(), "echoed");
    }

    #[test]
    fn council_task_polls_can_outlive_the_first_frame_window() {
        let (live, mut guest, calls) = socket_pair();
        handshake(&live, &mut guest);
        let eval = request(&live, eval());
        let id = wire_read(&mut guest)["id"].clone();
        let service = "session.council_task_operation";
        {
            let mut state = live.state.lock().unwrap();
            state.bound.insert(service.into());
            let active = state.active.as_mut().unwrap();
            active.frames = MAX_FRAME_BURST;
            active.frame_window = Instant::now().checked_sub(FRAME_WINDOW).unwrap();
        }
        wire_send(
            &mut guest,
            json!({"id":1,"op":"host_call","call":"block-1",
            "service":service,"payload":{"operation":"await","requests":[]}}),
        );
        assert_eq!(wire_read(&mut guest), json!({"id":1,"value":42}));
        assert_eq!(calls.try_recv().unwrap(), service);
        wire_send(
            &mut guest,
            json!({"id":id,"value":{"stdout":"done","settled":true}}),
        );
        assert_eq!(eval.join().unwrap().unwrap()["stdout"], "done");
        live.close(stopped());
    }

    #[test]
    fn a_burst_of_frames_still_stops_the_session() {
        let (live, mut guest, _) = socket_pair();
        handshake(&live, &mut guest);
        let eval = request(&live, eval());
        let id = wire_read(&mut guest)["id"].clone();
        live.state.lock().unwrap().active.as_mut().unwrap().frames = MAX_FRAME_BURST;
        wire_send(
            &mut guest,
            json!({"id":id,"value":{"stdout":"","settled":true}}),
        );
        assert_eq!(
            eval.join().unwrap().unwrap_err().code,
            "runtime-frame-limit"
        );
    }

    #[test]
    fn socket_reader_admits_a_burst_of_pending_host_calls() {
        struct Held(mpsc::Sender<(FrameId, mpsc::Sender<()>)>);
        impl HostCalls for Held {
            fn call(
                &self,
                request: HostRequest,
                _: CallbackCancel,
            ) -> Result<HostResult, crate::native::HostFailure> {
                let (ready, release) = mpsc::channel();
                self.0.send((request.id, ready)).unwrap();
                release.recv_timeout(REQUEST).unwrap();
                Ok(HostResult::Value { value: json!(42) })
            }
        }
        const CALLS: u64 = 12;
        let (send, started) = mpsc::channel();
        let (live, mut guest) = socket_pair_with(Role::Session, Arc::new(Held(send)));
        handshake(&live, &mut guest);
        live.state
            .lock()
            .unwrap()
            .bound
            .insert("session.show".into());
        let eval = request(&live, eval());
        let frame = wire_read(&mut guest);
        assert_eq!(frame["op"], "eval");
        for id in 1..=CALLS {
            wire_send(
                &mut guest,
                json!({"id":id,"op":"host_call","call":"block-1",
                "service":"session.show","payload":{"path":"file"}}),
            );
        }
        let held: Vec<_> = (0..CALLS)
            .map_while(|_| started.recv_timeout(Duration::from_secs(2)).ok())
            .collect();
        let pending: BTreeSet<_> = held
            .into_iter()
            .map(|(id, ready)| {
                ready.send(()).unwrap();
                id
            })
            .collect();
        assert_eq!(pending.len() as u64, CALLS);
        let mut replies = BTreeSet::new();
        for _ in 0..CALLS {
            let reply = wire_read(&mut guest);
            assert_eq!(reply["value"], 42);
            replies.insert(FrameId::new(reply["id"].as_u64().unwrap()).unwrap());
        }
        assert_eq!(pending, replies);
        wire_send(
            &mut guest,
            json!({"id":frame["id"],"value":{"stdout":"","settled":true}}),
        );
        eval.join().unwrap().unwrap();
    }

    #[test]
    fn nested_call_admission_needs_the_suspended_parent() {
        let parent = CallId("parent".into());
        let call = Call {
            package: None,
            call: CallId("child".into()),
            target: "test".into(),
            kind: crate::runtime::CallKind::Tool,
            arguments: Default::default(),
            context: Default::default(),
        };
        let mut state = State {
            extension_bound: Some(BTreeSet::from(["test".into()])),
            active: Some(Active {
                block: parent.clone(),
                until: Instant::now() + REQUEST,
                park: None,
                cancel: CallbackCancel::new(),
                frames: 0,
                frame_window: Instant::now(),
                callbacks: 0,
                stdout: String::new(),
                output_bytes: 0,
                output_frames: 0,
            }),
            ..Default::default()
        };
        let nested = CallMode::Nested(Some(parent));
        assert_eq!(
            state.admit_call(&call, &nested).unwrap_err().code,
            "runtime-busy"
        );
        state.active.as_mut().unwrap().callbacks = 1;
        for mode in [
            CallMode::Root,
            CallMode::Nested(None),
            CallMode::Nested(Some(CallId("other".into()))),
        ] {
            assert_eq!(
                state.admit_call(&call, &mode).unwrap_err().code,
                "runtime-busy"
            );
        }
        assert!(state.admit_call(&call, &nested).is_ok());
    }

    #[test]
    fn extension_call_cleans_streams_on_result_cancel_and_disconnect() {
        use crate::runtime::{Bind, Call, CallKind};
        for capability in [Some(CALL_OWNED_BUS), Some(GATEWAY_STREAM), None] {
            let owns_calls = capability.is_some();
            let (send, close) = mpsc::channel();
            let (live, mut guest) = socket_pair_with(Role::Extension, Arc::new(Streams(send)));
            let hello = request(
                &live,
                Operation::Hello(Hello {
                    role: Role::Extension,
                    protocol_version: PROTOCOL_VERSION,
                    limits: Default::default(),
                }),
            );
            assert_eq!(wire_read(&mut guest)["op"], "hello");
            let capabilities: Vec<_> = capability.into_iter().collect();
            wire_send(
                &mut guest,
                json!({"id":1,"value":{"protocol_version":1,"capabilities":capabilities}}),
            );
            hello.join().unwrap().unwrap();
            let bound = request(
                &live,
                Operation::Bind(Bind {
                    package: None,
                    environment: None,
                    package_dir: "/reviewed".into(),
                    declaration: Default::default(),
                    implementation: "entry#example".into(),
                    prepared: Default::default(),
                    origin: None,
                    source_dir: None,
                    access_requests: None,
                }),
            );
            assert_eq!(wire_read(&mut guest)["op"], "bind");
            wire_send(&mut guest, json!({"id":2,"value":{"bound":["test"]}}));
            bound.join().unwrap().unwrap();
            let invoke = |id: &str| {
                request(
                    &live,
                    Operation::Call(Call {
                        package: None,
                        call: CallId(id.into()),
                        target: "test".into(),
                        kind: CallKind::Tool,
                        arguments: Default::default(),
                        context: Default::default(),
                    }),
                )
            };
            let work = invoke("complete");
            assert_eq!(wire_read(&mut guest)["op"], "call");
            wire_send(&mut guest, json!({"id":3,"value":null}));
            work.join().unwrap().unwrap();
            if owns_calls {
                assert_eq!(
                    close.recv_timeout(REQUEST).unwrap(),
                    Some(CallId("complete".into()))
                );
            } else {
                assert!(close.try_recv().is_err());
            }
            let work = invoke("cancelled");
            assert_eq!(wire_read(&mut guest)["op"], "call");
            let abort = request(
                &live,
                Operation::Cancel {
                    package: None,
                    call: CallId("cancelled".into()),
                },
            );
            assert_eq!(wire_read(&mut guest)["op"], "cancel");
            if owns_calls {
                assert_eq!(
                    close.recv_timeout(REQUEST).unwrap(),
                    Some(CallId("cancelled".into()))
                );
            } else {
                assert!(close.try_recv().is_err());
            }
            wire_send(&mut guest, json!({"id":5,"value":null}));
            wire_send(
                &mut guest,
                json!({"id":4,"error":{"code":"cancelled","message":"Call cancelled."}}),
            );
            abort.join().unwrap().unwrap();
            assert_eq!(work.join().unwrap().unwrap_err().code, "cancelled");
            assert!(close.try_recv().is_err());
            drop(guest);
            assert_eq!(close.recv_timeout(REQUEST).unwrap(), None);
        }
    }

    #[test]
    fn blocking_callback_is_parked_before_dispatch_and_resumed_before_reply() {
        let (live, mut guest, calls) = socket_pair_with_park(Role::Session, true);
        handshake(&live, &mut guest);
        let bind = request(
            &live,
            Operation::BindTools {
                add: super::super::file_bindings(),
                remove: vec![],
            },
        );
        assert_eq!(wire_read(&mut guest)["op"], "bind_tools");
        wire_send(&mut guest, json!({"id":2,"value":null}));
        bind.join().unwrap().unwrap();
        let eval = request(&live, eval());
        assert_eq!(wire_read(&mut guest)["op"], "eval");
        wire_send(
            &mut guest,
            json!({"id":1,"op":"host_call","call":"block-1",
            "service":"session.show","payload":{"path":"test"}}),
        );
        let park = wire_read(&mut guest);
        assert_eq!(park["op"], "park_eval");
        assert_eq!(park["block"], "block-1");
        assert!(calls.try_recv().is_err());
        wire_send(
            &mut guest,
            json!({"id":park["id"],"value":{"park":park["id"]}}),
        );
        let resume = wire_read(&mut guest);
        assert_eq!(resume["op"], "resume_eval");
        assert_eq!(resume["park"], park["id"]);
        assert_eq!(calls.try_recv().unwrap(), "show");
        wire_send(
            &mut guest,
            json!({"id":resume["id"],"value":{"park":park["id"]}}),
        );
        assert_eq!(wire_read(&mut guest), json!({"id":1,"value":42}));
        wire_send(
            &mut guest,
            json!({"id":3,"value":{"stdout":"ok","settled":true}}),
        );
        assert_eq!(eval.join().unwrap().unwrap()["stdout"], "ok");
        live.close(stopped());
    }

    #[test]
    fn eval_that_ends_during_a_parked_callback_cancels_it() {
        // An async guest can end its block while a started call still runs:
        // the eval answer cancels that call instead of failing the worker.
        struct Slow(mpsc::Sender<&'static str>);
        impl HostCalls for Slow {
            fn parks_session_eval(&self, _: &HostRequest) -> bool {
                true
            }

            fn call(
                &self,
                _: HostRequest,
                cancel: CallbackCancel,
            ) -> Result<HostResult, crate::native::HostFailure> {
                self.0.send("started").unwrap();
                let until = Instant::now() + REQUEST;
                while !cancel.is_cancelled() && Instant::now() < until {
                    thread::sleep(Duration::from_millis(5));
                }
                self.0
                    .send(if cancel.is_cancelled() {
                        "cancelled"
                    } else {
                        "late"
                    })
                    .unwrap();
                Err(crate::native::HostFailure)
            }
        }
        let (calls, seen) = mpsc::channel();
        let (live, mut guest) = socket_pair_with(Role::Session, Arc::new(Slow(calls)));
        handshake(&live, &mut guest);
        let bind = request(
            &live,
            Operation::BindTools {
                add: super::super::file_bindings(),
                remove: vec![],
            },
        );
        assert_eq!(wire_read(&mut guest)["op"], "bind_tools");
        wire_send(&mut guest, json!({"id":2,"value":null}));
        bind.join().unwrap().unwrap();
        let eval = request(&live, eval());
        assert_eq!(wire_read(&mut guest)["op"], "eval");
        wire_send(
            &mut guest,
            json!({"id":1,"op":"host_call","call":"block-1",
            "service":"session.show","payload":{"path":"test"}}),
        );
        let park = wire_read(&mut guest);
        assert_eq!(park["op"], "park_eval");
        wire_send(
            &mut guest,
            json!({"id":park["id"],"value":{"park":park["id"]}}),
        );
        assert_eq!(seen.recv_timeout(REQUEST).unwrap(), "started");
        wire_send(
            &mut guest,
            json!({"id":3,"value":{"stdout":"not awaited","settled":true}}),
        );
        assert_eq!(eval.join().unwrap().unwrap()["stdout"], "not awaited");
        assert_eq!(seen.recv_timeout(REQUEST).unwrap(), "cancelled");
        live.close(stopped());
    }

    #[test]
    fn package_input_shares_a_park_until_the_last_answer() {
        use crate::native::SESSION_ASK_FORM;

        struct Input {
            entered: mpsc::Sender<u64>,
            answers: [Mutex<mpsc::Receiver<()>>; 2],
        }
        impl HostCalls for Input {
            fn parks_session_eval(&self, request: &HostRequest) -> bool {
                request.tool == SESSION_ASK_FORM
            }

            fn call(
                &self,
                request: HostRequest,
                _: CallbackCancel,
            ) -> Result<HostResult, crate::native::HostFailure> {
                let id = request.id.get();
                self.entered.send(id).unwrap();
                self.answers[id as usize - 1]
                    .lock()
                    .unwrap()
                    .recv_timeout(REQUEST)
                    .unwrap();
                Ok(HostResult::Value { value: json!(42) })
            }
        }
        let (entered, calls) = mpsc::channel();
        let (answer_one, first) = mpsc::channel();
        let (answer_two, second) = mpsc::channel();
        let (live, mut guest) = socket_pair_with(
            Role::Session,
            Arc::new(Input {
                entered,
                answers: [Mutex::new(first), Mutex::new(second)],
            }),
        );
        handshake(&live, &mut guest);
        let bind = request(
            &live,
            Operation::BindTools {
                add: vec![ToolBinding {
                    tool: SESSION_ASK_FORM.into(),
                    summary: String::new(),
                    contract: Default::default(),
                    public_contract: None,
                }],
                remove: vec![],
            },
        );
        assert_eq!(wire_read(&mut guest)["op"], "bind_tools");
        wire_send(&mut guest, json!({"id":2,"value":null}));
        bind.join().unwrap().unwrap();
        let eval = request(&live, eval());
        assert_eq!(wire_read(&mut guest)["op"], "eval");
        let ask = |id| {
            json!({"id":id,"op":"host_call","call":"block-1",
            "service":SESSION_ASK_FORM,"payload":{"request":{}}})
        };
        wire_send(&mut guest, ask(1));
        assert_eq!(
            wire_read(&mut guest),
            json!({"id":4,"op":"park_eval","block":"block-1","budget_ms":PARK_BUDGET_MS})
        );
        assert!(calls.try_recv().is_err());
        wire_send(&mut guest, json!({"id":4,"value":{"park":4}}));
        assert_eq!(calls.recv_timeout(REQUEST).unwrap(), 1);
        wire_send(&mut guest, ask(2));
        assert_eq!(calls.recv_timeout(REQUEST).unwrap(), 2);
        answer_one.send(()).unwrap();
        assert_eq!(wire_read(&mut guest), json!({"id":1,"value":42}));
        answer_two.send(()).unwrap();
        assert_eq!(
            wire_read(&mut guest),
            json!({"id":5,"op":"resume_eval","block":"block-1","park":4})
        );
        wire_send(&mut guest, json!({"id":5,"value":{"park":4}}));
        assert_eq!(wire_read(&mut guest), json!({"id":2,"value":42}));
        wire_send(
            &mut guest,
            json!({"id":3,"value":{"stdout":"ok","settled":true}}),
        );
        assert_eq!(eval.join().unwrap().unwrap()["stdout"], "ok");
        live.close(stopped());
    }

    #[test]
    fn matching_callback_then_park_and_resume_on_the_same_peer() {
        let (live, mut guest, callbacks) = socket_pair();
        handshake(&live, &mut guest);
        let bind = request(
            &live,
            Operation::BindTools {
                add: super::super::file_bindings(),
                remove: vec![],
            },
        );
        assert_eq!(wire_read(&mut guest)["op"], "bind_tools");
        wire_send(&mut guest, json!({"id":2,"value":null}));
        bind.join().unwrap().unwrap();
        let eval = request(&live, eval());
        assert_eq!(wire_read(&mut guest)["op"], "eval");
        wire_send(
            &mut guest,
            json!({"id":2,"op":"host_call","call":"stale","service":"session.show","payload":{"path":"test"}}),
        );
        assert_eq!(wire_read(&mut guest)["error"]["code"], "tool_not_bound");
        // Request IDs belong to each direction. This ID also names host eval.
        wire_send(
            &mut guest,
            json!({"id":3,"op":"host_call","call":"block-1","service":"session.show","payload":{"path":"test"}}),
        );
        assert_eq!(wire_read(&mut guest), json!({"id":3,"value":42}));
        assert_eq!(callbacks.try_recv().unwrap(), "show");
        let park = request(
            &live,
            Operation::ParkEval {
                block: "block-1".into(),
                budget_ms: ParkBudget::try_from(1000).unwrap(),
            },
        );
        assert_eq!(wire_read(&mut guest)["op"], "park_eval");
        wire_send(&mut guest, json!({"id":4,"value":{"park":4}}));
        park.join().unwrap().unwrap();
        let resume = request(
            &live,
            Operation::ResumeEval {
                block: "block-1".into(),
                park: FrameId::new(4).unwrap(),
            },
        );
        assert_eq!(wire_read(&mut guest)["op"], "resume_eval");
        wire_send(&mut guest, json!({"id":5,"value":{"park":4}}));
        resume.join().unwrap().unwrap();
        wire_send(
            &mut guest,
            json!({"event":"output","block":"block-1","stream":"stdout","data":"ok"}),
        );
        wire_send(
            &mut guest,
            json!({"id":3,"value":{"stdout":"","settled":true}}),
        );
        assert_eq!(eval.join().unwrap().unwrap()["stdout"], "ok");
        live.close(stopped());
    }

    #[test]
    fn framed_eval_stdout_preserves_every_chunk() {
        let (live, mut guest, _) = socket_pair();
        handshake(&live, &mut guest);
        let eval = request(&live, eval());
        assert_eq!(wire_read(&mut guest)["id"], 2);
        let chunk = "é".repeat(8192);
        for _ in 0..64 {
            wire_send(
                &mut guest,
                json!({"event":"output","block":"block-1","stream":"stdout","data":chunk}),
            );
        }
        wire_send(
            &mut guest,
            json!({"event":"output","block":"block-1","stream":"stdout","data":"tail"}),
        );
        wire_send(
            &mut guest,
            json!({"id":2,"value":{"stdout":"","settled":true}}),
        );
        let result = eval.join().unwrap().unwrap();
        let stdout = result["stdout"].as_str().unwrap();
        assert_eq!(stdout.len(), (1024 * 1024) + 4);
        assert_eq!(stdout.strip_suffix("tail").unwrap(), chunk.repeat(64));
        live.close(stopped());
    }

    #[test]
    fn worker_rejects_a_reply_with_two_outcomes() {
        let (live, mut guest, _) = socket_pair();
        handshake(&live, &mut guest);
        let eval = request(&live, eval());
        assert_eq!(wire_read(&mut guest)["id"], 2);
        wire_send(
            &mut guest,
            json!({"id":2,"value":null,"error":{"code":"failed","message":"Failed."}}),
        );
        assert_eq!(eval.join().unwrap().unwrap_err().code, "runtime-protocol");
    }

    #[test]
    fn cancel_uses_block_id_and_socket_loss_wakes_the_eval() {
        let (live, mut guest, _) = socket_pair();
        handshake(&live, &mut guest);
        let eval = request(&live, eval());
        assert_eq!(wire_read(&mut guest)["id"], 2);
        let cancel = request(
            &live,
            Operation::Cancel {
                package: None,
                call: CallId("block-1".into()),
            },
        );
        assert_eq!(
            wire_read(&mut guest),
            json!({"id":3,"op":"cancel","call":"block-1"})
        );
        wire_send(&mut guest, json!({"id":3,"value":null}));
        cancel.join().unwrap().unwrap();
        drop(guest);
        assert_eq!(eval.join().unwrap().unwrap_err().code, "runtime-stopped");
    }
}
