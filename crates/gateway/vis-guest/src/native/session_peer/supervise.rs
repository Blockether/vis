//! One confined process generation. A reader never waits for a service or writer.

use super::{
    bulk::{self, Seal},
    clock::Clock,
    wire::{self, Codec, Limits},
};
use crate::{
    native::{ControlPipes, LaunchPurpose, LaunchStdio, Launcher, StopScope, process::Process},
    runtime::Fault,
};
use serde::Deserialize;
use serde_json::{Map, Value, json};
use std::{
    collections::{BTreeMap, VecDeque},
    fmt,
    io::{self, BufReader, Read, Write},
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

mod calls;
mod eval;
mod peer;
#[cfg(test)]
mod tests;
mod transfer;
pub use calls::{Call, CallHandler, CallReply, PreparedReply, ReplyEncoder};

/// A configure frame may retain the last acknowledged tool declarations.
pub const REUSE_TOOLS: &str = "reuse-tools";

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
type Reply = std::result::Result<Value, Fault>;
type Retired = dyn Fn(u64) + Send + Sync;

/// The flags of an eval answer. The answer itself stays JSON for the caller.
#[derive(Default, Deserialize)]
#[serde(default)]
struct EvalFlags {
    last_seq: Option<u64>,
    truncated: bool,
    reusable: bool,
}
impl EvalFlags {
    fn read(value: &Value) -> Self {
        Self::deserialize(value).unwrap_or_default()
    }
}

/// The features a hello answer selects.
#[derive(Deserialize)]
struct Selected {
    features: Vec<String>,
}

#[derive(Deserialize)]
struct Captured {
    omissions: Vec<Omission>,
}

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
pub enum InterruptReason {
    User,
    Deadline,
    Stop,
}
impl InterruptReason {
    fn wire(self) -> &'static str {
        match self {
            Self::User => "user",
            Self::Deadline => "deadline",
            Self::Stop => "stop",
        }
    }
}

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq)]
#[serde(rename_all = "lowercase")]
pub enum Stream {
    Stdout,
    Stderr,
}

#[derive(Debug)]
pub struct Output {
    pub seq: u64,
    pub stream: Stream,
    pub text: String,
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
    pub result: Result<Value>,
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

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct Omission {
    pub name: String,
    pub reason: String,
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
    outbound: Option<Vec<u8>>,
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
    def: &'static str,
    sent: bool,
    result: Option<Reply>,
}

struct ReplyBlob {
    header: Vec<u8>,
    id: u64,
    bytes: Vec<u8>,
    offset: usize,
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
    source_offset: Option<usize>,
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

    fn wait_reply(&self, id: u64, deadline: Instant) -> Result<Value> {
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

    fn enqueue(&self, op: &str, def: &'static str, fields: Value) -> Result<u64> {
        self.enqueue_with(op, def, fields, |_, _| {})
    }

    fn enqueue_with(
        &self,
        op: &str,
        def: &'static str,
        mut fields: Value,
        admit: impl FnOnce(&mut State, u64),
    ) -> Result<u64> {
        let mut state = self.state();
        state.check_open()?;
        let id = state.next()?;
        let map = fields
            .as_object_mut()
            .ok_or_else(|| wire::invalid("session request must be an object"))?;
        map.insert("op".into(), op.into());
        map.insert("id".into(), id.into());
        let limits = state.limits;
        drop(state);
        let bytes = if op == "configure" {
            wire::encode_configure(&fields, limits)?
        } else {
            wire::encode(&fields, limits)?
        };
        wire::validate(op, &fields)?;
        let mut state = self.state();
        state.check_open()?;
        admit(&mut state, id);
        state.register(id, def, bytes);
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
        wire::validate("id", &self.next_id.into())?;
        Ok(self.next_id)
    }

    fn register(&mut self, id: u64, def: &'static str, bytes: Vec<u8>) {
        self.pending.insert(
            id,
            Pending {
                def,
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
        let id = self.core.enqueue("hello", "hello_reply", json!({"protocol_version":2,"role":"session","limits":offer.limits,"features":offer.features}))?;
        let reply = self.core.wait_reply(id, deadline)?;
        self.reuse_tools = Selected::deserialize(&reply)
            .is_ok_and(|reply| reply.features.iter().any(|f| f == REUSE_TOOLS));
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
        context: Value,
        tools: Option<Value>,
        deadline: Instant,
    ) -> Result<()> {
        let _op = self.operation()?;
        let previous = self.core.state().revision;
        if revision <= previous {
            return Err(wire::invalid("invalid configure revision").into());
        }
        let mut fields = Map::from_iter([
            ("revision".into(), revision.into()),
            ("context".into(), context),
        ]);
        if let Some(tools) = tools {
            fields.insert("tools".into(), tools);
        } else if previous == 0 || !self.reuse_tools {
            return Err(wire::invalid("missing tool declarations").into());
        }
        let id = self
            .core
            .enqueue("configure", "ack", Value::Object(fields))?;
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
            "capture",
            "capture_reply",
            json!({"sink":{"max_bytes":max_bytes}}),
            |state, id| {
                state.capture = Some(CaptureStream {
                    id,
                    total: 0,
                    max: max_bytes,
                    deadline,
                    ended: false,
                    chunks: VecDeque::new(),
                });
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
        let reply = self.core.wait_reply(id, deadline)?;
        let Captured { omissions } = serde_json::from_value(reply).map_err(io::Error::other)?;
        let seal = Seal {
            bytes: total,
            sha256: bulk::hex(&hash.finalize()),
        };
        Ok((
            Capture { seal, omissions },
            sink_error.or_else(|| sink.flush().err()),
        ))
    }

    pub fn restore(
        &self,
        source: impl Read + Send,
        seal: &Seal,
        codec: Codec,
        deadline: Instant,
    ) -> Result<()> {
        let _op = self.operation()?;
        self.check_bulk(seal.bytes)?;
        if self.core.state().used || codec != self.codec || !wire::sha256(&seal.sha256) {
            return Err(wire::invalid(
                "restore requires a fresh configured generation and its reviewed codec and seal",
            )
            .into());
        }
        let id = self
            .core
            .enqueue("restore", "ack", json!({"source":seal,"codec":codec}))?;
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
        let id = self.core.enqueue("shutdown", "ack", json!({}))?;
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
    if !offer.limits.within(Limits::default()) {
        return Err(wire::invalid("invalid session offer limits").into());
    }
    wire::validate("codec", &json!(offer.codec))?;
    wire::validate("features", &json!(offer.features))?;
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
