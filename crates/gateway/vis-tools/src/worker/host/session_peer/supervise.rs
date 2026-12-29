//! One confined process generation. A reader never waits for a service or writer.

use super::{
    bulk::{self, Chunk},
    clock::Clock,
    wire,
};
use crate::worker::host::{
    ControlPipes, LaunchPurpose, LaunchStdio, Launcher, StopScope, process::Process,
};
use serde_json::Value;
use std::{
    collections::{BTreeMap, VecDeque},
    fmt,
    io::{self, BufReader, Read, Write},
    ops::Range,
    path::Path,
    process::Command,
    sync::{
        Arc, Condvar, Mutex, MutexGuard, Weak,
        atomic::{AtomicBool, AtomicUsize, Ordering},
        mpsc,
    },
    thread,
    time::{Duration, Instant},
};
use vis_codec::etag::Sha256;
use vis_contract::{
    package::{Role, Sha256 as Digest},
    runtime::SessionTool,
    session_peer::{
        Answer, AnswerKind, CaptureAnswer, Codec, EvalAnswer, HelloAnswer, InterruptReason, Limits,
        Omission, Output, PROTOCOL, REUSE_TOOLS, Request, Seal, Sink, are_features,
        context::Context, is_id,
    },
    worker::Fault,
};

mod calls;
mod eval;
mod peer;
#[cfg(test)]
mod tests;
mod transfer;
pub use calls::{Call, CallHandler, CallReply, PreparedReply, ReplyEncoder};

const START_LIMIT: Duration = Duration::from_secs(10);
// A first jailed worker start on a fresh Windows ARM64 runner took over 10 s.
const LAUNCH_LIMIT: Duration = Duration::from_secs(60);
const GRACE: Duration = Duration::from_millis(250);
const CALL_GRACE: Duration = Duration::from_secs(1);
const MAX_GENERATIONS: usize = 64;
static GENERATIONS: AtomicUsize = AtomicUsize::new(0);

#[derive(Debug)]
pub enum SessionError {
    Io(io::Error),
    Peer(Fault),
    Lost(String),
    Busy,
}

impl From<io::Error> for SessionError {
    fn from(error: io::Error) -> Self {
        Self::Io(error)
    }
}
impl fmt::Display for SessionError {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Io(error) => error.fmt(out),
            Self::Peer(error) => write!(out, "{}: {}", error.code, error.message),
            Self::Lost(reason) => write!(out, "Runtime generation lost: {reason}"),
            Self::Busy => out.write_str("Runtime session has an active operation"),
        }
    }
}
impl std::error::Error for SessionError {}

type Result<T> = std::result::Result<T, SessionError>;
type Reply = std::result::Result<Answer, Fault>;
type Retired = dyn Fn(u64) + Send + Sync;

/// The host supplies the reviewed interpreter command, environment and jail.
/// The retirement hook signals phase 2 to restore the prior checkpoint, never
/// to replay eval. It is called only after confirmed teardown and must return
/// promptly. It may not call back into this generation.
pub struct Launch<'a> {
    pub generation: u64,
    pub launcher: Arc<dyn Launcher>,
    pub run_dir: &'a Path,
    pub offer: Offer,
    pub calls: Arc<dyn CallHandler>,
    pub retired: Arc<Retired>,
}

#[derive(Clone, Debug)]
pub struct Offer {
    pub codec: Codec,
    pub features: Vec<String>,
    pub required_features: Vec<String>,
    pub limits: Limits,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct EvalKey {
    pub generation: u64,
    pub eval: u64,
    pub revision: u64,
}

#[derive(Debug)]
#[expect(
    clippy::struct_excessive_bools,
    reason = "Reuse, truncation and incomplete evidence are independent"
)]
pub struct EvalReport {
    pub result: Result<EvalAnswer>,
    pub cancelled: Option<InterruptReason>,
    pub reusable: bool,
    pub output: Vec<Output>,
    pub truncated: bool,
    pub incomplete: bool,
}

#[derive(Debug)]
pub struct Capture {
    pub seal: Seal,
    pub omissions: Vec<Omission>,
}

struct Permit;
impl Permit {
    fn reserve() -> Result<Self> {
        GENERATIONS
            .try_update(Ordering::AcqRel, Ordering::Acquire, |n| {
                (n < MAX_GENERATIONS).then(|| n + 1)
            })
            .map_err(|_| SessionError::Busy)?;
        Ok(Self)
    }
}
impl Drop for Permit {
    fn drop(&mut self) {
        GENERATIONS.fetch_sub(1, Ordering::AcqRel);
    }
}

/// A single opportunity to queue a context inside the caller's authority fence.
/// The configuring thread waits for the peer after the handoff, outside that fence.
#[derive(Debug)]
pub struct Configuration {
    core: Weak<Core>,
    revision: u64,
    needs_tools: bool,
    deadline: Instant,
    open: Arc<Mutex<bool>>,
    queued: mpsc::Sender<Result<u64>>,
}

impl Configuration {
    pub fn enqueue(self, context: &Context, tools: Option<&[SessionTool]>) {
        let open = lock(&self.open);
        if !*open || Instant::now() >= self.deadline {
            return;
        }
        let Some(core) = self.core.upgrade() else {
            return;
        };
        let result = if tools.is_none() && self.needs_tools {
            Err(wire::invalid("missing tool declarations").into())
        } else {
            core.enqueue_with(
                &Request::Configure {
                    revision: self.revision,
                    context,
                    tools,
                },
                |_, _| {
                    if Instant::now() >= self.deadline {
                        return Err(io::Error::new(
                            io::ErrorKind::TimedOut,
                            "Session configuration expired.",
                        )
                        .into());
                    }
                    Ok(())
                },
            )
        };
        let _ = self.queued.send(result);
    }
}

pub struct Session {
    core: Arc<Core>,
    reuse_tools: bool,
    codec: Codec,
    operation: Mutex<()>,
}

struct Core {
    generation: u64,
    retired: Arc<Retired>,
    retirement: Mutex<Retirement>,
    offer: Offer,
    state: Mutex<State>,
    changed: Condvar,
    work: AtomicUsize,
    working_calls: AtomicUsize,
    permit: Arc<Permit>,
}

#[derive(Default)]
#[expect(
    clippy::struct_excessive_bools,
    reason = "Peer EOF, shutdown intent and restore policy are independent"
)]
struct State {
    limits: Limits,
    next_id: u64,
    peer_id: u64,
    revision: u64,
    used: bool,
    shutting_down: bool,
    closed: Option<String>,
    recover: bool,
    clean_eof: bool,
    normal: Option<Message>,
    /// A chunk of a restore, and the request that it belongs to.
    outbound: Option<(u64, Vec<u8>)>,
    capture: Option<CaptureStream>,
    urgent: VecDeque<Message>,
    blobs: VecDeque<ReplyBlob>,
    urgent_bytes: usize,
    pending: BTreeMap<u64, Pending>,
    eval: Option<Eval>,
    calls: BTreeMap<u64, Arc<calls::Lease>>,
    dispatch: Option<mpsc::SyncSender<calls::Work>>,
}

struct Retirement {
    process: Option<Process>,
    result: Option<std::result::Result<(), String>>,
}

struct CaptureStream {
    id: u64,
    total: u64,
    max: u64,
    deadline: Instant,
    ended: bool,
    chunks: VecDeque<Vec<u8>>,
}

struct Pending {
    kind: AnswerKind,
    sent: bool,
    result: Option<Reply>,
}

/// The value of a reply. It goes to the peer in chunks.
struct ReplyBlob {
    header: Vec<u8>,
    id: u64,
    /// The whole text of the frame.
    text: Vec<u8>,
    /// The bytes of the value in it that the peer does not have.
    left: Range<usize>,
    charge: usize,
}

struct Message {
    request: Option<u64>,
    bytes: Vec<u8>,
}

struct Eval {
    id: u64,
    revision: u64,
    clock: Option<Clock>,
    foreground: Duration,
    cancelled: Option<Cancelled>,
    last_seq: u64,
    bytes: usize,
    output: Vec<Output>,
    truncated: bool,
    source: Arc<str>,
    /// The bytes of the source that the peer does not have, while they go out in chunks.
    source_left: Option<Range<usize>>,
}

#[derive(Clone, Copy)]
struct Cancelled {
    reason: InterruptReason,
    expires: Instant,
    interrupt: Option<u64>,
}

fn lock<T>(mutex: &Mutex<T>) -> MutexGuard<'_, T> {
    mutex
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
}

impl Core {
    fn state(&self) -> MutexGuard<'_, State> {
        lock(&self.state)
    }
    fn deadline<'a>(
        &self,
        state: MutexGuard<'a, State>,
        deadline: Instant,
    ) -> MutexGuard<'a, State> {
        self.changed
            .wait_timeout(state, deadline.saturating_duration_since(Instant::now()))
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .0
    }

    fn fail(&self, reason: impl Into<String>) {
        let (cancelled, dispatch) = {
            let mut state = self.state();
            if state.closed.is_some() {
                return;
            }
            state.closed = Some(reason.into());
            state.recover = !state.shutting_down;
            state.normal = None;
            state.outbound = None;
            state.urgent.clear();
            state.blobs.clear();
            state.urgent_bytes = 0;
            (std::mem::take(&mut state.calls), state.dispatch.take())
        };
        self.changed.notify_all();
        for (_, lease) in cancelled {
            calls::cancel(dispatch.as_ref(), &lease);
        }
    }

    fn reap(&self) -> Result<()> {
        let mut retired = lock(&self.retirement);
        if let Some(result) = &retired.result {
            return result.clone().map_err(SessionError::Lost);
        }
        let result = retired.process.take().map_or(Ok(()), |mut process| {
            let stop = process.stop(StopScope::Tree, || {});
            if stop.is_ok() && self.state().recover {
                (self.retired)(self.generation);
            }
            stop.map(drop).map_err(|error| error.to_string())
        });
        retired.result = Some(result.clone());
        result.map_err(SessionError::Lost)
    }

    fn reap_when_closed(&self) {
        let mut state = self.state();
        while state.closed.is_none() {
            state = self
                .changed
                .wait(state)
                .unwrap_or_else(std::sync::PoisonError::into_inner);
        }
        drop(state);
        drop(self.reap());
    }

    fn alive(&self) -> bool {
        self.state().closed.is_none()
    }

    fn wait_eof(&self, deadline: Instant) -> Result<()> {
        let mut state = self.state();
        loop {
            if state.clean_eof {
                return Ok(());
            }
            state.check_open()?;
            if Instant::now() >= deadline {
                return Err(SessionError::Lost("shutdown EOF deadline".into()));
            }
            state = self.deadline(state, deadline);
        }
    }

    fn wait_reply(&self, id: u64, deadline: Instant) -> Result<Answer> {
        let mut state = self.state();
        loop {
            if let Some(result) = state
                .pending
                .get_mut(&id)
                .and_then(|pending| pending.result.take())
            {
                state.pending.remove(&id);
                return result.map_err(SessionError::Peer);
            }
            state.check_open()?;
            if Instant::now() >= deadline {
                drop(state);
                self.fail("request deadline");
                return Err(SessionError::Lost("request deadline".into()));
            }
            state = self.deadline(state, deadline);
        }
    }

    fn enqueue(&self, request: &Request<'_>) -> Result<u64> {
        self.enqueue_with(request, |_, _| Ok(()))
    }

    fn enqueue_with(
        &self,
        request: &Request<'_>,
        admit: impl FnOnce(&mut State, u64) -> Result<()>,
    ) -> Result<u64> {
        let mut state = self.state();
        state.check_open()?;
        let id = state.next()?;
        let limits = state.limits;
        drop(state);
        let bytes = wire::encode_request(id, request, limits)?;
        let mut state = self.state();
        state.check_open()?;
        admit(&mut state, id)?;
        state.register(id, request.answer(), bytes);
        self.changed.notify_all();
        Ok(id)
    }
}

impl State {
    fn check_open(&self) -> Result<()> {
        self.closed
            .as_ref()
            .map_or(Ok(()), |reason| Err(SessionError::Lost(reason.clone())))
    }

    fn next(&mut self) -> io::Result<u64> {
        self.next_id += 1;
        if is_id(self.next_id) {
            Ok(self.next_id)
        } else {
            Err(wire::violation())
        }
    }

    fn register(&mut self, id: u64, kind: AnswerKind, bytes: Vec<u8>) {
        self.pending.insert(
            id,
            Pending {
                kind,
                sent: false,
                result: None,
            },
        );
        self.normal = Some(Message {
            request: Some(id),
            bytes,
        });
    }

    fn urgent(&mut self, message: Message) -> io::Result<()> {
        self.charge_urgent(message.bytes.capacity(), message.request.is_some())?;
        if message.request.is_some() {
            self.urgent.push_front(message);
        } else {
            self.urgent.push_back(message);
        }
        Ok(())
    }

    fn charge_urgent(&mut self, charge: usize, interrupt: bool) -> io::Result<()> {
        // Separate from inbound decode/work. One reserved message and 4 KiB
        // are for the interrupt; replies may not fill that reserve.
        let cap = self
            .limits
            .inbound_work_bytes
            .saturating_add(if interrupt { 4096 } else { 0 });
        let count = self.limits.pending_invokes * 2 + 4 + usize::from(interrupt);
        if self.urgent.len() + self.blobs.len() >= count || self.urgent_bytes + charge > cap {
            return Err(wire::invalid("control writer overload"));
        }
        self.urgent_bytes += charge;
        Ok(())
    }
}

impl Session {
    pub fn launch(
        config: Launch<'_>,
        command: impl FnOnce() -> io::Result<Command>,
    ) -> Result<Self> {
        let permit = Permit::reserve()?;
        validate_offer(&config.offer)?;
        let command = command()?;
        if !Path::new(command.get_program()).is_absolute() || !config.run_dir.is_absolute() {
            return Err(
                wire::invalid("session worker command and run directory must be absolute").into(),
            );
        }
        let purpose = LaunchPurpose::Session {
            run_dir: config.run_dir.into(),
        };
        let deadline = Instant::now() + LAUNCH_LIMIT;
        let mut process = Process::spawn_package(
            config.launcher,
            command,
            purpose,
            LaunchStdio::default(),
            deadline,
        )
        .map_err(|e| SessionError::Lost(e.to_string()))?;
        let pipes = process.take_control()?;
        Self::connect(
            Connection {
                generation: config.generation,
                pipes,
                process: Some(process),
                offer: config.offer,
                handler: config.calls,
                retired: config.retired,
                permit,
            },
            deadline,
        )
    }

    fn connect(config: Connection, deadline: Instant) -> Result<Self> {
        validate_offer(&config.offer)?;
        let dispatch = calls::dispatch(config.handler)?;
        let core = Arc::new(Core {
            generation: config.generation,
            retired: config.retired,
            retirement: Mutex::new(Retirement {
                process: config.process,
                result: None,
            }),
            offer: config.offer.clone(),
            state: Mutex::new(State {
                limits: config.offer.limits,
                dispatch: Some(dispatch),
                ..State::default()
            }),
            changed: Condvar::new(),
            work: AtomicUsize::new(0),
            working_calls: AtomicUsize::new(0),
            permit: Arc::new(config.permit),
        });
        let mut session = Self {
            core,
            reuse_tools: false,
            codec: config.offer.codec.clone(),
            operation: Mutex::new(()),
        };
        peer::start(&session.core, config.pipes)?;
        session.hello(&config.offer, deadline)?;
        Ok(session)
    }

    fn hello(&mut self, offer: &Offer, deadline: Instant) -> Result<()> {
        let id = self.core.enqueue(&Request::Hello {
            protocol_version: PROTOCOL,
            role: Role::Session,
            limits: offer.limits,
            features: &offer.features,
        })?;
        let Answer::Hello(HelloAnswer { features, .. }) = self.core.wait_reply(id, deadline)?
        else {
            return Err(wire::violation().into());
        };
        self.reuse_tools = features.iter().any(|name| name == REUSE_TOOLS);
        Ok(())
    }

    pub fn reuses_tools(&self) -> bool {
        self.reuse_tools
    }

    pub fn is_active(&self) -> bool {
        self.core.alive()
    }

    /// Close admission immediately. The supervisor reaps on its own thread.
    pub fn abort(&self) {
        self.core.state().shutting_down = true;
        self.core.fail("session stopped");
    }

    pub fn limits(&self) -> Limits {
        self.core.state().limits
    }

    fn operation(&self) -> Result<MutexGuard<'_, ()>> {
        self.operation.try_lock().map_err(|_| SessionError::Busy)
    }

    pub fn configure(
        &self,
        revision: u64,
        context: &Context,
        tools: Option<&[SessionTool]>,
        deadline: Instant,
    ) -> Result<()> {
        self.configure_via(revision, deadline, |permit| permit.enqueue(context, tools))
    }

    pub fn configure_via(
        &self,
        revision: u64,
        deadline: Instant,
        dispatch: impl FnOnce(Configuration),
    ) -> Result<()> {
        let _op = self.operation()?;
        let previous = self.core.state().revision;
        if revision <= previous {
            return Err(wire::invalid("invalid configure revision").into());
        }
        let (queued, receiver) = mpsc::channel();
        let open = Arc::new(Mutex::new(true));
        dispatch(Configuration {
            core: Arc::downgrade(&self.core),
            revision,
            deadline,
            needs_tools: previous == 0 || !self.reuse_tools,
            open: open.clone(),
            queued,
        });
        let result = receiver.recv_timeout(deadline.saturating_duration_since(Instant::now()));
        *lock(&open) = false;
        // The sender may have queued the frame while the waiter timed out.
        // Never abandon that request or let a second configure reuse its revision.
        let id = result
            .or_else(|_| receiver.try_recv())
            .map_err(|_| io::Error::other("Session configuration was not confirmed."))??;
        self.core.wait_reply(id, deadline)?;
        let mut state = self.core.state();
        state.revision = revision;
        Ok(())
    }

    pub fn capture(
        &self,
        mut sink: impl Write + Send,
        max_bytes: u64,
        deadline: Instant,
    ) -> Result<Capture> {
        let _op = self.operation()?;
        self.check_bulk(max_bytes)?;
        let id = self.core.enqueue_with(
            &Request::Capture {
                sink: Sink { max_bytes },
            },
            |state, id| {
                state.capture = Some(CaptureStream {
                    id,
                    total: 0,
                    max: max_bytes,
                    deadline,
                    ended: false,
                    chunks: VecDeque::new(),
                });
                Ok(())
            },
        )?;
        let result = self.read_capture(id, &mut sink, deadline);
        self.core.state().capture = None;
        self.core.changed.notify_all();
        let (capture, io_error) = self.bulk_result(result, true)?;
        io_error.map_or(Ok(capture), |error| Err(error.into()))
    }

    fn read_capture(
        &self,
        id: u64,
        sink: &mut impl Write,
        deadline: Instant,
    ) -> Result<(Capture, Option<io::Error>)> {
        let mut hash = Sha256::new();
        let mut sink_error = None;
        let total = loop {
            let mut state = self.core.state();
            let capture = state.capture.as_mut().expect("capture admitted");
            if let Some(chunk) = capture.chunks.pop_front() {
                self.core.changed.notify_all();
                drop(state);
                hash.update(&chunk);
                if sink_error.is_none() {
                    sink_error = sink.write_all(&chunk).err();
                }
                continue;
            }
            let total = capture.total;
            if state.pending.get(&id).is_some_and(|p| p.result.is_some()) {
                break total;
            }
            state.check_open()?;
            if Instant::now() >= deadline {
                return Err(io::Error::from(io::ErrorKind::TimedOut).into());
            }
            drop(self.core.deadline(state, deadline));
        };
        let Answer::Capture(CaptureAnswer { omissions }) = self.core.wait_reply(id, deadline)?
        else {
            return Err(wire::violation().into());
        };
        let seal = Seal {
            bytes: total,
            sha256: Digest(hash.finalize()),
        };
        Ok((
            Capture { seal, omissions },
            sink_error.or_else(|| sink.flush().err()),
        ))
    }

    pub fn restore(
        &self,
        source: impl Read + Send,
        seal: Seal,
        codec: &Codec,
        deadline: Instant,
    ) -> Result<()> {
        let _op = self.operation()?;
        self.check_bulk(seal.bytes)?;
        if self.core.state().used || *codec != self.codec {
            return Err(wire::invalid(
                "restore requires a fresh configured generation and its reviewed codec",
            )
            .into());
        }
        let id = self.core.enqueue(&Request::Restore {
            source: seal,
            codec,
        })?;
        self.core.state().used = true;
        let result = self
            .core
            .send_blob(id, source, seal, deadline)
            .and_then(|()| self.core.wait_reply(id, deadline).map(|_| ()));
        self.bulk_result(result, false)
    }

    fn check_bulk(&self, bytes: u64) -> Result<()> {
        let state = self.core.state();
        state.check_open()?;
        if state.revision == 0
            || !usize::try_from(bytes).is_ok_and(|n| n <= state.limits.state_bytes)
        {
            return Err(
                wire::invalid("bulk operation unavailable or exceeds negotiated limit").into(),
            );
        }
        Ok(())
    }

    fn bulk_result<T>(&self, result: Result<T>, capture: bool) -> Result<T> {
        if let Err(error) = &result
            && !(capture && matches!(error, SessionError::Peer(_)))
        {
            self.core.fail(error.to_string());
            let operation = if capture { "capture" } else { "restore" };
            if let Err(cleanup) = self.core.reap() {
                return Err(SessionError::Lost(format!(
                    "{operation} failed: {error}. Worker cleanup failed: {cleanup}"
                )));
            }
        }
        result
    }

    pub fn shutdown(&self, deadline: Instant) -> Result<()> {
        let _op = self.operation()?;
        self.core.state().shutting_down = true;
        let id = self.core.enqueue(&Request::Shutdown {})?;
        let result = self
            .core
            .wait_reply(id, deadline)
            .and_then(|_| self.core.wait_eof(deadline));
        self.core.fail("session shutdown");
        self.core.reap()?;
        result.map(|_| ())
    }
}

impl Drop for Session {
    fn drop(&mut self) {
        self.core.state().shutting_down = true;
        self.core.fail("session closed");
        drop(self.core.reap());
    }
}

struct Connection {
    generation: u64,
    pipes: ControlPipes,
    process: Option<Process>,
    offer: Offer,
    handler: Arc<dyn CallHandler>,
    retired: Arc<Retired>,
    permit: Permit,
}

fn validate_offer(offer: &Offer) -> Result<()> {
    if !offer.limits.within(Limits::MAX) {
        return Err(wire::invalid("invalid session offer limits").into());
    }
    if !offer.codec.is_valid() || !are_features(&offer.features) {
        return Err(wire::violation().into());
    }
    if !offer
        .required_features
        .iter()
        .all(|f| offer.features.contains(f))
    {
        return Err(wire::invalid("required feature missing from offer").into());
    }
    Ok(())
}

impl fmt::Debug for Launch<'_> {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("Launch")
            .field("generation", &self.generation)
            .finish_non_exhaustive()
    }
}

impl fmt::Debug for Session {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("Session")
            .field("generation", &self.core.generation)
            .finish_non_exhaustive()
    }
}
