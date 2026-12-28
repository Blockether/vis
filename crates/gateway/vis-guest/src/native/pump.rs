//! Run the extension package protocol over inherited pipes.

mod evidence;
pub use evidence::LaunchStderr;
mod shared;
mod spares;
mod writer;

use shared::Sharing;
pub use shared::{SharedExtension, SharedPackage};
use writer::Writer;

use crate::native::{
    CallbackCancel, ControlPipes, Error, HostCalls, HostRequest, LaunchPurpose, LaunchStdio,
    Launcher, Package, StopScope, package::CommandPaths, process::Process,
};
use crate::{
    CallId, FrameId, HostArguments, HostResult, Namespace,
    codec::{Decoder, Framing, encode},
    runtime::{
        BindOrigin, Bound, CALL_OWNED_BUS, Call, CallKind, Capabilities, DISCOVER, DISCOVER_BYTES,
        Descriptor, FRAME_BYTES, Fault, GATEWAY_STREAM, MAX_PENDING_HOST_CALLS, Operation,
        PROTOCOL_VERSION, Reply, Request, Role, Runtime, RuntimeFuture, RuntimeWorker, VIEW_EVENTS,
        discovery_entry, package::PackageOperation,
    },
};
use serde_json::Value;
use std::{
    collections::{BTreeMap, BTreeSet},
    fmt,
    future::poll_fn,
    io,
    io::Read,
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

const MAX_FRAME_BURST: u32 = 4096;
const CALL_DEPTH: usize = 16;
const MAX_ID: u64 = 9_007_199_254_740_991;
const REQUEST: Duration = Duration::from_secs(5);
/// The host ends a tool call by its own limit. This is only the longest life of a block.
const TOOL: Duration = Duration::from_secs(2110);
const EXTENSION_START: Duration = Duration::from_secs(30);
const CANCEL: Duration = Duration::from_millis(250);

/// Start a worker on a thread of this process and return its pipes.
pub type LocalStart = Arc<dyn Fn() -> io::Result<ControlPipes> + Send + Sync>;

#[derive(Clone)]
enum Source {
    Runtime(Arc<Package>),
    Native(PathBuf),
    Local(LocalStart),
}

impl fmt::Debug for Source {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Runtime(package) => out.debug_tuple("Runtime").field(package).finish(),
            Self::Native(entry) => out.debug_tuple("Native").field(entry).finish(),
            Self::Local(_) => out.write_str("Local"),
        }
    }
}

/// A local worker has no process to launch.
struct NoLaunch;

impl Launcher for NoLaunch {
    fn spawn(
        &self,
        _: std::process::Command,
        _: LaunchPurpose,
        _: LaunchStdio,
    ) -> io::Result<Box<dyn crate::native::WorkerProcess>> {
        Err(io::ErrorKind::Unsupported.into())
    }
}

/// The host selects the reviewed release, working directory, scratch and jail.
#[derive(Clone)]
pub struct PackageRuntime {
    source: Source,
    root: PathBuf,
    scratch: PathBuf,
    launcher: Arc<dyn Launcher>,
    host: Arc<dyn HostCalls>,
    namespace: Namespace,
    logs: Option<PathBuf>,
}

impl fmt::Debug for PackageRuntime {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("PackageRuntime")
            .field("source", &self.source)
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
            source: Source::Runtime(package),
            root: root_dir,
            scratch,
            launcher,
            host,
            namespace,
            logs: None,
        }
    }

    /// Keep worker output and hang evidence in `dir`, a new directory for this worker.
    #[must_use]
    pub fn with_logs(mut self, dir: PathBuf) -> Self {
        self.logs = Some(dir);
        self
    }

    /// The caller verifies the exact executable copy and sets the worker jail.
    pub fn native(
        entry: PathBuf,
        scratch: PathBuf,
        launcher: Arc<dyn Launcher>,
        host: Arc<dyn HostCalls>,
        namespace: Namespace,
    ) -> Self {
        Self {
            source: Source::Native(entry),
            root: scratch.clone(),
            scratch,
            launcher,
            host,
            namespace,
            logs: None,
        }
    }

    /// A worker on a thread of this process. `start` gives it its own view of
    /// the session's files before it serves; nothing here confines it.
    pub fn local(
        start: LocalStart,
        scratch: PathBuf,
        host: Arc<dyn HostCalls>,
        namespace: Namespace,
    ) -> Self {
        Self {
            source: Source::Local(start),
            root: scratch.clone(),
            scratch,
            launcher: Arc::new(NoLaunch),
            host,
            namespace,
            logs: None,
        }
    }

    pub fn start_native(self) -> RuntimeFuture<'static, Box<dyn RuntimeWorker>> {
        if !matches!(self.source, Source::Native(..) | Source::Local(..)) {
            return Box::pin(async { Err(protocol()) });
        }
        let start = off_thread(move || self.spawn(Role::Extension, Sharing::None));
        Box::pin(async move {
            let worker: Box<dyn RuntimeWorker> = Box::new(start.await?);
            Ok(worker)
        })
    }

    fn command(&self, role: Role) -> Result<std::process::Command, Fault> {
        Ok(match &self.source {
            Source::Runtime(package) => {
                check_worker_protocol(role, package.descriptor().protocol_for(role))?;
                package
                    .command(
                        PackageOperation::Extension,
                        CommandPaths {
                            scratch_dir: Some(&self.scratch),
                            package_dir: Some(package.root()),
                        },
                    )
                    .map_err(io_fault)?
            }
            Source::Native(entry) => {
                let mut command = std::process::Command::new(entry);
                command.env_clear();
                command
            }
            Source::Local(_) => return Err(protocol()),
        })
    }

    fn spawn(self, role: Role, sharing: Sharing) -> Result<Worker, Fault> {
        let (pipes, process) = match &self.source {
            Source::Local(start) => (start().map_err(io_fault)?, None),
            Source::Runtime(_) | Source::Native(_) => {
                let mut process = self.launch(role)?;
                (process.take_control().map_err(io_fault)?, Some(process))
            }
        };
        let live = Arc::new(Live {
            writer: Arc::new(Mutex::new(Writer::new(
                self.launcher.extension_input(pipes.write),
            ))),
            seq: Arc::default(),
            sharing,
            state: Mutex::new(State::default()),
            process: Mutex::new(process),
            aborting: AtomicBool::new(false),
            host: self.host,
            namespace: self.namespace,
            role,
            logs: self.logs,
        });
        let reader = Arc::clone(&live);
        let decode = self.launcher.extension_decoder();
        thread::Builder::new()
            .name("vis-runtime-reader".into())
            .spawn(move || {
                let reason = reader
                    .read(pipes.read, decode)
                    .err()
                    .unwrap_or_else(stopped);
                reader.close(reason);
            })
            .map_err(io_fault)?;
        Ok(Worker(live))
    }

    fn launch(&self, role: Role) -> Result<Process, Fault> {
        let deadline = Instant::now() + EXTENSION_START;
        let mut command = self.command(role)?;
        command
            .current_dir(&self.root)
            .env("VIS_HOME", &self.scratch)
            .env("TMPDIR", &self.scratch)
            .env("HOME", &self.scratch);
        let purpose = LaunchPurpose::Extension {
            run_dir: self.scratch.clone(),
        };
        let stdio = self
            .logs
            .as_deref()
            .map_or_else(LaunchStdio::default, LaunchStdio::worker_logs);
        Process::spawn_package(self.launcher.clone(), command, purpose, stdio, deadline).map_err(
            |error| {
                crate::log::line(
                    None,
                    format_args!("Cannot launch the runtime package: {error}"),
                );
                start_process_fault(error, "Cannot launch the confined runtime package.")
            },
        )
    }
}

impl Runtime for PackageRuntime {
    fn start(
        &self,
        descriptor: Descriptor,
        role: Role,
    ) -> RuntimeFuture<'_, Box<dyn RuntimeWorker>> {
        if !descriptor.roles.contains(&role)
            || !matches!(&self.source, Source::Runtime(package) if package.descriptor() == &descriptor)
        {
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

/// Run blocking package work on its own thread, with no executor dependency.
fn off_thread<'a, T: Send + 'static>(
    job: impl FnOnce() -> Result<T, Fault> + Send + 'static,
) -> RuntimeFuture<'a, T> {
    let receipt = Arc::new(Mutex::new(Receipt {
        result: None,
        waiter: None,
    }));
    let send = Arc::clone(&receipt);
    let started = spares::dispatch(move || {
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
        pending.result.take().map_or_else(
            || {
                pending.waiter = Some(cx.waker().clone());
                Poll::Pending
            },
            Poll::Ready,
        )
    }))
}

/// A call whose future can be dropped. The writer of the call and the dropped future both
/// come here. The second one sends the cancel, so it never goes before the call.
struct Abandoned {
    is_second: AtomicBool,
    cancel: Operation,
}

impl Abandoned {
    fn meet(&self, live: &Live) {
        if self.is_second.swap(true, Ordering::AcqRel) && !live.aborting.load(Ordering::Acquire) {
            drop(live.request(self.cancel.clone()));
        }
    }
}

/// Lives in the future of a call. An answer empties it.
struct Owner(Option<(Arc<Live>, Arc<Abandoned>)>);

impl Owner {
    fn answered(&mut self) {
        self.0 = None;
    }
}

impl Drop for Owner {
    fn drop(&mut self) {
        if let Some((live, call)) = self.0.take() {
            // The cancel waits for its answer, and this can be a thread of an executor.
            drop(spares::dispatch(move || call.meet(&live)));
        }
    }
}

struct Worker(Arc<Live>);

impl Worker {
    fn queue(&self, op: Operation, mode: CallMode) -> RuntimeFuture<'_, Value> {
        self.0.queue(op, mode)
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
            for active in &state.active {
                active.cancel(live.host.as_ref(), state.call_owned_signals());
            }
            state.active.last().map(|active| active.block.clone())
        };
        let cleanup = Arc::clone(&live);
        let task = thread::Builder::new()
            .name("vis-runtime-abort".into())
            .spawn(move || {
                if let Some(call) = call {
                    let _ = cleanup.request(Operation::Cancel {
                        call,
                        package: None,
                    });
                }
                cleanup.close(stopped());
            });
        if task.is_err() {
            live.close(stopped());
        }
    }

    fn is_active(&self) -> bool {
        !self.0.aborting.load(Ordering::Acquire)
            && self.0.state.lock().is_ok_and(|state| !state.closed)
    }

    fn is_busy(&self) -> bool {
        self.0
            .state
            .lock()
            .is_ok_and(|state| !state.active.is_empty())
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
    writer: Arc<Mutex<Writer>>,
    seq: Arc<AtomicU64>,
    sharing: Sharing,
    state: Mutex<State>,
    process: Mutex<Option<Process>>,
    aborting: AtomicBool,
    host: Arc<dyn HostCalls>,
    namespace: Namespace,
    role: Role,
    logs: Option<PathBuf>,
}

/// The extension of this lane. Discovery and binding exclude each other.
#[derive(Default)]
enum Extension {
    #[default]
    Unbound,
    Discovering,
    /// The targets that the extension bound.
    Bound(BTreeSet<String>),
}

#[derive(Default)]
struct State {
    /// The host asked the worker to stop, so its exit is not a failure.
    stopping: bool,
    reverse: u64,
    retired: BTreeSet<FrameId>,
    pending: BTreeMap<FrameId, Pending>,
    capabilities: Option<Capabilities>,
    extension: Extension,
    binding: Option<CallbackCancel>,
    active: Vec<Active>,
    closed: bool,
}

struct Active {
    parallel: bool,
    parent: Option<CallId>,
    depth: usize,
    block: CallId,
    cancel: CallbackCancel,
    frames: u32,
    callbacks: usize,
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
                    TOOL
                } else {
                    REQUEST
                }
            }
        }
    }
}

impl Live {
    fn request(&self, op: Operation) -> Answer {
        self.request_mode(op, CallMode::Root, None)
    }

    // The blocking reader outlives a dropped future. Cancel only its own wire call.
    fn queue(self: &Arc<Self>, op: Operation, mode: CallMode) -> RuntimeFuture<'_, Value> {
        let cancel = if let Operation::Call(call) = &op {
            Some(Arc::new(Abandoned {
                is_second: AtomicBool::new(false),
                cancel: Operation::Cancel {
                    call: call.call.clone(),
                    package: call.package.clone(),
                },
            }))
        } else {
            None
        };
        let mut owner = Owner(cancel.clone().map(|call| (Arc::clone(self), call)));
        let live = Arc::clone(self);
        let task = off_thread(move || live.request_mode(op, mode, cancel.as_deref()));
        Box::pin(async move {
            let answer = task.await;
            owner.answered();
            answer
        })
    }

    fn request_mode(&self, op: Operation, mode: CallMode, cancel: Option<&Abandoned>) -> Answer {
        let (body, id, wait, until) = {
            // Serialize admission and writes to keep request IDs in wire order.
            let mut writer = self.writer.lock().unwrap_or_else(PoisonError::into_inner);
            let (body, id, wait, until) = self.admit(op, mode)?;
            if let Err(error) = writer.send(&body) {
                drop(writer);
                self.close(error.clone());
                return Err(error);
            }
            (body, id, wait, until)
        };
        let stopping = matches!(body.op, Operation::Stop {});
        drop(body);
        if let Some(call) = cancel {
            call.meet(self);
        }
        loop {
            let left = until.saturating_duration_since(Instant::now());
            match wait.recv_timeout(left) {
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
        let mut budget = REQUEST;
        let effect = match &op {
            Operation::Hello(_) if state.pending.is_empty() => {
                budget = EXTENSION_START;
                Effect::Hello
            }
            Operation::Hello(_) => return Err(busy()),
            Operation::Discover(discover)
                if state.pending.is_empty()
                    && matches!(state.extension, Extension::Unbound)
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
                state.extension = Extension::Discovering;
                budget = EXTENSION_START;
                Effect::Discover
            }
            Operation::Bind(bind)
                if state.pending.is_empty() && matches!(state.extension, Extension::Unbound) =>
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
                let depth = state.admit_call(call, &mode)?;
                budget = mode.budget(call.kind);
                state.active.push(Active {
                    parallel: matches!(mode, CallMode::Root) && call.kind == CallKind::Tool,
                    parent: match mode {
                        CallMode::Nested(id) => id,
                        CallMode::Root | CallMode::Timed(_) => None,
                    },
                    depth,
                    block: call.call.clone(),
                    cancel: CallbackCancel::new(),
                    frames: 0,
                    callbacks: 0,
                });
                Effect::ExtensionCall(call.call.clone())
            }
            Operation::Discover(_) | Operation::Bind(_) => {
                return Err(protocol());
            }
            Operation::Cancel { call, .. } => {
                let call_owned_signals = state.call_owned_signals();
                let active = state
                    .active
                    .iter_mut()
                    .find(|a| a.block == *call)
                    .ok_or_else(protocol)?;
                active.cancel(self.host.as_ref(), call_owned_signals);
                budget = CANCEL;
                Effect::None
            }
            Operation::Stop {} => {
                state.stopping = true;
                Effect::None
            }
            Operation::HostCall { .. } => return Err(protocol()),
        };
        let (send, wait) = mpsc::channel();
        self.seq.store(seq, Ordering::Relaxed);
        state.pending.insert(id, Pending { send, effect });
        Ok((Request { id, op }, id, wait, now + budget))
    }

    fn close(&self, reason: Fault) {
        if let Sharing::Lane { process, .. } = &self.sharing {
            if let Some(process) = process.upgrade() {
                process.close(reason);
            }
            return;
        }
        let expected = self.aborting.load(Ordering::Acquire)
            || self
                .state
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .stopping;
        self.close_lane(&reason);
        if let Sharing::Process(packages) = &self.sharing {
            for lane in packages
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .active
                .values()
            {
                lane.close_lane(&reason);
            }
        }
        let process = self
            .process
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .take();
        if let Some(mut process) = process {
            let ended = process.stop(StopScope::Tree, || {});
            if !expected {
                crate::log::line(
                    None,
                    format_args!("{}", failure_line(&reason, &ended, self.logs.as_deref())),
                );
            }
        }
        // A local worker has no child process to stop. It waits for EOF
        // while the reply reader holds this Live, including its writer.
        self.writer
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .close();
    }

    fn close_lane(&self, reason: &Fault) -> Vec<CallId> {
        let mut state = self.state.lock().unwrap_or_else(PoisonError::into_inner);
        if state.closed {
            return Vec::new();
        }
        state.closed = true;
        let mut calls = Vec::new();
        for active in state.active.drain(..) {
            calls.push(active.block.clone());
            active.cancel.cancel();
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

    fn read(
        self: &Arc<Self>,
        mut stream: impl Read,
        decode: fn(&[u8]) -> Option<Value>,
    ) -> Result<(), Fault> {
        let mut decoder = Decoder::new(Framing::Lines, Some(FRAME_BYTES));
        let mut bytes = vec![0; 16384];
        loop {
            let size = stream.read(&mut bytes).map_err(io_fault)?;
            if size == 0 {
                return Err(stopped());
            }
            let mut result = Ok(());
            decoder
                .lines(
                    bytes.get(..size).unwrap_or_default(),
                    |raw| decode(raw).ok_or(crate::codec::Error::Truncated),
                    |frame| {
                        if result.is_ok() {
                            result = self.frame(frame);
                        }
                    },
                )
                .map_err(|_| protocol())?;
            result?;
        }
    }

    fn frame(self: &Arc<Self>, frame: Value) -> Result<(), Fault> {
        if let Sharing::Process(packages) = &self.sharing {
            return self.route_package(packages, frame);
        }
        self.lane_frame(
            self.state.lock().unwrap_or_else(PoisonError::into_inner),
            frame,
        )
    }

    fn lane_frame(
        self: &Arc<Self>,
        mut state: std::sync::MutexGuard<'_, State>,
        frame: Value,
    ) -> Result<(), Fault> {
        let mut row = match frame {
            Value::Object(row) => row,
            _ => return Err(protocol()),
        };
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
        if !state.closed && state.active.is_empty() && state.binding.is_none() {
            return Err(protocol());
        }
        let (call, service, payload) = callback_fields(row)?;
        state.accept_reverse(id)?;
        let bound = self.host.allows_extension_service(&service);
        let owner = state.active.iter().position(|a| a.block == call);
        // Charge invalid callbacks too, even if they name no live call.
        if let Some(active) = state.active.get_mut(owner.unwrap_or_default()) {
            active.frames += 1;
            if active.frames > MAX_FRAME_BURST {
                return Err(Fault::new(
                    "runtime-frame-limit",
                    "The runtime worker exceeded its frame limit.",
                ));
            }
        }
        let cancel = if let Some(active) = owner.and_then(|i| state.active.get_mut(i)) {
            active.start_callback(bound, &call)?
        } else if service != "host-exec" {
            state
                .binding
                .clone()
                .filter(|cancel| !cancel.is_cancelled())
        } else {
            None
        };
        let Some(cancel) = cancel.filter(|_| bound) else {
            drop(state);
            return self.reply(
                id,
                Err(Fault::new(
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
                    if let Some(owner) = state.active.iter_mut().find(|active| active.block == call)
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
        self.writer
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .send(&reply)
    }

    fn reverse(
        &self,
        id: FrameId,
        call: CallId,
        mut service: String,
        payload: Value,
        cancel: &CallbackCancel,
    ) -> Answer {
        let failure = || Fault::new("tool_failed", "The host tool call failed.");
        let (name, args, kwargs) = if self.role == Role::Extension {
            (None, vec![payload], None)
        } else {
            let Value::Object(payload) = payload else {
                return Err(failure());
            };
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
        let result = self.host.call(request, cancel.clone());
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
    fn admit_call(&self, call: &Call, mode: &CallMode) -> Result<usize, Fault> {
        if !valid_text(&call.call.0, 256)
            || !valid_text(&call.target, 256)
            || !matches!(&self.extension, Extension::Bound(targets) if {
                targets.contains(&call.target)
                    || (call.kind == CallKind::Callback
                        && call.target == "view_event"
                        && self.supports(VIEW_EVENTS))
            })
        {
            return Err(protocol());
        }
        if self.active.iter().any(|a| a.block == call.call) {
            return Err(protocol());
        }
        if self.active.len() >= 32 {
            return Err(busy());
        }
        if let CallMode::Nested(Some(parent)) = mode {
            let active = self
                .active
                .iter()
                .find(|a| a.block == *parent && a.callbacks > 0 && !a.cancel.is_cancelled())
                .ok_or_else(busy)?;
            if active.depth >= CALL_DEPTH {
                return Err(Fault::new(
                    "runtime-depth",
                    "The runtime extension call depth limit was reached.",
                ));
            }
            return Ok(active.depth.saturating_add(1));
        }
        if (self.pending.is_empty() && self.active.is_empty())
            || (matches!(mode, CallMode::Root)
                && call.kind == CallKind::Tool
                && !self.active.is_empty()
                && self.active.iter().all(|a| a.parallel || a.parent.is_some())
                && self
                    .pending
                    .values()
                    .all(|p| matches!(p.effect, Effect::ExtensionCall(_))))
        {
            return Ok(1);
        }
        Err(busy())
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
                self.extension = Extension::Bound(targets);
            }
            Effect::ExtensionCall(call) => {
                if self.active.iter().any(|a| a.parent.as_ref() == Some(call)) {
                    return Err(protocol());
                }
                let idx = self
                    .active
                    .iter()
                    .position(|a| a.block == *call)
                    .ok_or_else(protocol)?;
                let active = self.active.swap_remove(idx);
                let masked = match &answer {
                    Ok(value) => host.extension_reply_is_masked(&active.block, value),
                    Err(error) => {
                        host.extension_reply_is_masked(&active.block, &serde_json::json!(error))
                    }
                };
                if masked {
                    answer = Err(Fault::new(
                        "masked_answer",
                        "A masked answer cannot leave the extension.",
                    ));
                }
                active.cancel(host, self.call_owned_signals());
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

fn callback_fields(
    mut row: serde_json::Map<String, Value>,
) -> Result<(CallId, String, Value), Fault> {
    let string = |v: Option<Value>| match v {
        Some(Value::String(s)) => Ok(s),
        _ => Err(protocol()),
    };
    if row.len() != 4 || string(row.remove("op"))? != "host_call" {
        return Err(protocol());
    }
    let call = CallId(string(row.remove("call"))?);
    let service = string(row.remove("service"))?;
    let payload = row.remove("payload").ok_or_else(protocol)?;
    if !valid_text(&call.0, 256) || !valid_text(&service, 256) {
        return Err(protocol());
    }
    Ok((call, service, payload))
}

fn valid_text(value: &str, max: usize) -> bool {
    !value.trim().is_empty() && value.chars().count() <= max
}

fn check_worker_protocol(role: Role, version: Option<u8>) -> Result<(), Fault> {
    if role == Role::Extension && version == Some(PROTOCOL_VERSION) {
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
    Err(Fault::new("runtime-protocol", message))
}

fn protocol() -> Fault {
    Fault::new(
        "runtime-protocol",
        "The runtime worker sent an invalid frame.",
    )
}
/// Why a worker ended when the host did not ask it to. The status is the
/// worker's own if it ended first, or SIGTERM or SIGKILL from this host.
fn failure_line(
    reason: &Fault,
    ended: &super::Result<Option<std::process::ExitStatus>>,
    logs: Option<&std::path::Path>,
) -> String {
    let status = match ended {
        Ok(Some(status)) => status.to_string(),
        Ok(None) => "no exit status".into(),
        Err(error) => error.to_string(),
    };
    let mut line = format!("{} Worker ended with {status}.", reason.message);
    // The file exists only if the worker wrote to standard error.
    if let Some(log) = logs
        .map(|dir| dir.join("worker.log"))
        .filter(|log| log.is_file())
    {
        if let Some(cause) = last_line(&log) {
            line.push_str(&format!(" Last output: {cause:?}."));
        }
        line.push_str(&format!(" Output: {}", log.display()));
    }
    line
}

/// The end of a worker log often names the cause, such as a refusal of the jail.
fn last_line(log: &std::path::Path) -> Option<String> {
    const SHOWN: usize = 300;
    let bytes = std::fs::read(log).ok()?;
    let text = String::from_utf8_lossy(&bytes);
    let line = text.lines().rev().find(|line| !line.trim().is_empty())?;
    Some(line.trim().chars().take(SHOWN).collect())
}

fn stopped() -> Fault {
    Fault::new("runtime-stopped", "The runtime worker stopped.")
}
#[cold]
#[inline(never)]
fn start_process_fault(error: Error, message: &str) -> Fault {
    if let Error::Io(error) = &error
        && error
            .get_ref()
            .is_some_and(|cause| cause.is::<crate::native::package::PythonJailRefusal>())
    {
        return Fault::new("runtime-start", error.to_string());
    }
    Fault::new("runtime-start", message)
}

fn timeout() -> Fault {
    Fault::new(
        "runtime-timeout",
        "The runtime worker did not reply before its deadline.",
    )
}
fn busy() -> Fault {
    Fault::new("runtime-busy", "The runtime worker is busy.")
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
    use crate::runtime::Hello;
    use serde_json::json;
    use std::io::{BufRead, BufReader, PipeReader, PipeWriter, Write, pipe};

    pub(super) struct Peer(BufReader<PipeReader>, PipeWriter);

    #[derive(Debug)]
    struct Host(mpsc::Sender<String>);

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

    pub(super) fn wire_read(stream: &mut Peer) -> Value {
        let mut line = String::new();
        stream.0.read_line(&mut line).unwrap();
        serde_json::from_str(&line).unwrap()
    }

    pub(super) fn wire_send(stream: &mut Peer, value: Value) {
        stream
            .1
            .write_all(&encode(&value, Framing::Lines).unwrap())
            .unwrap();
    }

    fn pipe_pair_for(role: Role) -> (Arc<Live>, Peer, mpsc::Receiver<String>) {
        let (host, callbacks) = mpsc::channel();
        let (live, guest) = pipe_pair_with(role, Arc::new(Host(host)));
        (live, guest, callbacks)
    }

    fn pipe_pair_with(role: Role, host: Arc<dyn HostCalls>) -> (Arc<Live>, Peer) {
        pipe_pair_sharing(role, host, Sharing::None)
    }

    pub(super) fn pipe_pair_sharing(
        role: Role,
        host: Arc<dyn HostCalls>,
        sharing: Sharing,
    ) -> (Arc<Live>, Peer) {
        let (input, guest_write) = pipe().unwrap();
        let (guest_read, output) = pipe().unwrap();
        let live = Arc::new(Live {
            writer: Arc::new(Mutex::new(Writer::new(Box::new(output)))),
            seq: Arc::default(),
            sharing,
            state: Mutex::default(),
            process: Mutex::new(None),
            aborting: AtomicBool::new(false),
            host,
            namespace: Namespace("session-scope".into()),
            role,
            logs: None,
        });
        let reader = Arc::clone(&live);
        thread::spawn(move || {
            let reason = reader
                .read(input, |raw| serde_json::from_slice(raw).ok())
                .err()
                .unwrap_or_else(stopped);
            reader.close(reason);
        });
        (live, Peer(BufReader::new(guest_read), guest_write))
    }

    pub(super) fn request(live: &Arc<Live>, op: Operation) -> thread::JoinHandle<Answer> {
        let live = Arc::clone(live);
        thread::spawn(move || live.request(op))
    }

    pub(super) fn handshake(live: &Arc<Live>, guest: &mut Peer) {
        let hello = request(
            live,
            Operation::Hello(Hello {
                role: Role::Extension,
                protocol_version: PROTOCOL_VERSION,
                limits: Default::default(),
            }),
        );
        let message = wire_read(guest);
        assert_eq!(message["op"], "hello");
        wire_send(
            guest,
            json!({"id":message["id"],"value":{"protocol_version":PROTOCOL_VERSION,"capabilities":[]}}),
        );
        hello.join().unwrap().unwrap();
    }

    /// Run the command as it is, with the worker's real pipes and logs.
    #[cfg(unix)]
    struct Direct;

    #[cfg(unix)]
    #[derive(Debug)]
    struct DirectChild(std::process::Child);

    #[cfg(unix)]
    impl Launcher for Direct {
        fn spawn(
            &self,
            mut command: std::process::Command,
            purpose: LaunchPurpose,
            stdio: LaunchStdio,
        ) -> io::Result<Box<dyn crate::native::WorkerProcess>> {
            stdio.apply_for(&mut command, &purpose)?;
            Ok(Box::new(DirectChild(command.spawn()?)))
        }
    }

    #[cfg(unix)]
    impl crate::native::WorkerProcess for DirectChild {
        fn id(&self) -> u32 {
            self.0.id()
        }
        fn take_control(&mut self) -> Option<ControlPipes> {
            Some(ControlPipes::new(
                self.0.stdin.take()?,
                self.0.stdout.take()?,
            ))
        }
        fn try_wait(&mut self) -> io::Result<Option<std::process::ExitStatus>> {
            self.0.try_wait()
        }
        fn capture_descendants(&mut self, _: StopScope) -> io::Result<()> {
            Ok(())
        }
        fn signal(&mut self, _: StopScope, _: bool) -> io::Result<()> {
            self.0.kill()
        }
        fn wait(&mut self) -> io::Result<std::process::ExitStatus> {
            self.0.wait()
        }
    }

    #[cfg(unix)]
    #[test]
    fn a_worker_that_ends_by_itself_reports_its_status_and_output() {
        use std::os::unix::fs::PermissionsExt;
        let temp = tempfile::tempdir().unwrap();
        let logs = temp.path().join("logs");
        for (end, expected) in [("exit 7", "exit status: 7"), ("kill -9 $$", "signal: 9")] {
            let entry = temp.path().join("worker");
            std::fs::write(&entry, format!("#!/bin/sh\necho cause >&2\n{end}\n")).unwrap();
            std::fs::set_permissions(&entry, std::fs::Permissions::from_mode(0o700)).unwrap();
            let (host, _callbacks) = mpsc::channel();
            let runtime = PackageRuntime::native(
                entry,
                temp.path().to_owned(),
                Arc::new(Direct),
                Arc::new(Host(host)),
                Namespace("session-scope".into()),
            )
            .with_logs(logs.clone());
            let mut process = runtime.launch(Role::Extension).unwrap();
            let mut pipes = process.take_control().unwrap();
            assert_eq!(pipes.read.read(&mut [0]).unwrap(), 0);
            let log = logs.join("worker.log");
            let deadline = Instant::now() + REQUEST;
            while !log.is_file() && Instant::now() < deadline {
                thread::sleep(Duration::from_millis(5));
            }
            // Let the shell finish its exit after it closed the pipe.
            thread::sleep(Duration::from_millis(100));
            let line = failure_line(
                &stopped(),
                &process.stop(StopScope::Tree, || {}),
                Some(&logs),
            );
            assert!(line.contains(expected), "{line}");
            assert!(line.contains(" Last output: \"cause\". "), "{line}");
            assert!(line.contains(&log.display().to_string()), "{line}");
        }
    }

    #[test]
    fn dropping_a_local_worker_closes_its_input_and_releases_the_host() {
        let (live, mut guest, callbacks) = pipe_pair_for(Role::Extension);
        // Like serve_local, keep the reply pipe open until the host sends EOF.
        let peer = thread::spawn(move || {
            let mut line = String::new();
            let read = guest.0.read_line(&mut line).unwrap();
            drop(guest);
            read
        });
        drop(Worker(live));
        assert_eq!(
            callbacks.recv_timeout(Duration::from_secs(2)),
            Err(mpsc::RecvTimeoutError::Disconnected),
            "the reader retained the host after abort"
        );
        assert_eq!(peer.join().unwrap(), 0);
    }

    #[cfg(any(target_os = "macos", target_os = "linux", windows))]
    #[test]
    fn a_tool_call_can_live_as_long_as_its_block() {
        use crate::native::session_peer::clock::{FOREGROUND, MAX_CREDIT};
        let longest = FOREGROUND.saturating_add(MAX_CREDIT);
        for mode in [CallMode::Root, CallMode::Nested(None)] {
            assert_eq!(mode.budget(CallKind::Tool), longest);
            assert_eq!(mode.budget(CallKind::Callback), REQUEST);
        }
    }

    #[test]
    fn extension_hello_and_bind_have_a_startup_budget() {
        use crate::runtime::Bind;
        let (live, mut guest, _) = pipe_pair_for(Role::Extension);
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
        let (live, mut guest, callbacks) = pipe_pair_for(Role::Extension);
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
        let work = request(&live, call.clone());
        assert_eq!(wire_read(&mut guest)["op"], "call");
        let Operation::Call(mut sibling) = call else {
            unreachable!()
        };
        sibling.call = CallId("sibling".into());
        let second = request(&live, Operation::Call(sibling.clone()));
        assert_eq!(wire_read(&mut guest)["call"], "sibling");
        wire_send(&mut guest, json!({"id":4,"value":"second"}));
        assert_eq!(second.join().unwrap().unwrap(), "second");
        sibling.call = CallId("dropped".into());
        let pending = Worker(live.clone());
        let task = pending.request(Operation::Call(sibling));
        assert_eq!(wire_read(&mut guest)["call"], "dropped");
        drop(task);
        let cancel = wire_read(&mut guest);
        assert_eq!(cancel["op"], "cancel");
        assert_eq!(cancel["call"], "dropped");
        wire_send(&mut guest, json!({"id":6,"value":null}));
        wire_send(
            &mut guest,
            json!({"id":5,"error":{"code":"cancelled","message":"Call cancelled."}}),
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
    fn a_dropped_call_is_cancelled_after_it_was_written() {
        // Each case has its own worker. A worker closes when the answer to a cancel is late,
        // and a test on a busy machine can be late.
        for (name, is_written) in [("late", true), ("early", false)] {
            let (streams, _closed) = mpsc::channel();
            let (live, mut guest) = pipe_pair_with(Role::Extension, Arc::new(Streams(streams)));
            handshake(&live, &mut guest);
            live.state.lock().unwrap().extension = Extension::Bound(BTreeSet::from(["x".into()]));
            let call = Operation::Call(Call {
                package: None,
                call: CallId(name.into()),
                target: "x".into(),
                kind: CallKind::Tool,
                arguments: Default::default(),
                context: Default::default(),
            });
            // A held writer keeps the call back until its future is gone.
            let writer = Arc::clone(&live.writer);
            let held = (!is_written).then(|| writer.lock().unwrap());
            let future = live.queue(call, CallMode::Root);
            let written = is_written.then(|| wire_read(&mut guest));
            drop(future);
            drop(held);
            let written = written.unwrap_or_else(|| wire_read(&mut guest));
            assert_eq!(written["op"], "call");
            let cancel = wire_read(&mut guest);
            assert_eq!(
                (&cancel["op"], &cancel["call"]),
                (&json!("cancel"), &json!(name))
            );
            live.close(stopped());
        }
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
            extension: Extension::Bound(BTreeSet::from(["test".into()])),
            active: vec![Active {
                parallel: false,
                parent: None,
                depth: 1,
                block: parent.clone(),
                cancel: CallbackCancel::new(),
                frames: 0,
                callbacks: 0,
            }],
            ..Default::default()
        };
        let nested = CallMode::Nested(Some(parent));
        assert_eq!(
            state.admit_call(&call, &nested).unwrap_err().code,
            "runtime-busy"
        );
        state.active.first_mut().unwrap().callbacks = 1;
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
            let (live, mut guest) = pipe_pair_with(Role::Extension, Arc::new(Streams(send)));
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
}
