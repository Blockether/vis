//! One confined process generation. A reader never waits for a service or writer.

use super::{
    bulk::{self, Seal},
    clock::Clock,
    wire::{self, Codec, Limits, PeerError},
};
use crate::native::{
    LaunchPurpose, LaunchStdio, Launcher, StopScope,
    net::{UnixListener, UnixStream, require_pid},
    process::{PrivateDir, Process},
};
use serde::Deserialize;
use serde_json::{Map, Value, json};
use std::{
    collections::{BTreeMap, VecDeque},
    fmt, fs,
    io::{self, BufReader, Read, Write},
    net::Shutdown,
    path::{Path, PathBuf},
    process::Command,
    sync::{
        Arc, Condvar, Mutex, MutexGuard, Weak,
        atomic::{AtomicBool, AtomicUsize, Ordering},
        mpsc,
    },
    thread,
    time::{Duration, Instant},
};

mod calls;
mod eval;
mod peer;
#[cfg(test)]
mod tests;
pub use calls::{Call, CallHandler, CallReply};

const WRITE_LIMIT: Duration = Duration::from_secs(1);
const START_LIMIT: Duration = Duration::from_secs(10);
const GRACE: Duration = Duration::from_millis(250);
const CALL_GRACE: Duration = Duration::from_secs(1);
const MAX_GENERATIONS: usize = 64;
static GENERATIONS: AtomicUsize = AtomicUsize::new(0);

#[derive(Debug)]
pub enum SessionError {
    Io(io::Error),
    Peer(PeerError),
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
type Reply = std::result::Result<Value, PeerError>;
type Retired = dyn Fn(u64) + Send + Sync;

/// The host supplies the reviewed interpreter command, environment and jail.
/// The retirement hook signals phase 2 to restore the prior checkpoint, never
/// to replay eval. It is called only after confirmed teardown and must return
/// promptly. It may not call back into this generation.
pub struct Launch<'a> {
    pub generation: u64,
    pub launcher: Arc<dyn Launcher>,
    pub control_root: Option<&'a Path>,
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

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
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

struct SocketPath(PathBuf);
impl Drop for SocketPath {
    fn drop(&mut self) {
        drop(fs::remove_file(&self.0));
    }
}

struct Endpoint {
    listener: UnixListener,
    _socket: SocketPath,
    _private: PrivateDir,
}

pub struct Session {
    core: Arc<Core>,
    endpoint: Option<Endpoint>,
    codec: Codec,
    operation: Mutex<()>,
}

struct Core {
    generation: u64,
    sock: UnixStream,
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
    urgent: VecDeque<Message>,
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

struct Pending {
    def: &'static str,
    sent: bool,
    result: Option<Reply>,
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
    invokes: usize,
    last_seq: u64,
    bytes: usize,
    output: Vec<Output>,
    truncated: bool,
    source: Arc<str>,
    bulk_ready: bool,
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
            state.urgent.clear();
            state.urgent_bytes = 0;
            (std::mem::take(&mut state.calls), state.dispatch.take())
        };
        self.changed.notify_all();
        for (_, lease) in cancelled {
            calls::cancel(dispatch.as_ref(), &lease);
        }
    }

    fn reap(&self) -> Result<()> {
        // Capture stable descendant handles before EOF can make the worker exit.
        let mut retired = lock(&self.retirement);
        if let Some(result) = &retired.result {
            return result.clone().map_err(SessionError::Lost);
        }
        let close = || {
            drop(self.sock.shutdown(Shutdown::Both));
        };
        let result = retired.process.take().map_or_else(
            || {
                close();
                Ok(())
            },
            |mut process| {
                let stop = process.stop(StopScope::Tree, close);
                if stop.is_ok() && self.state().recover {
                    (self.retired)(self.generation);
                }
                stop.map_err(|error| error.to_string())
            },
        );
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

    fn enqueue(&self, op: &str, def: &'static str, mut fields: Value) -> Result<u64> {
        let mut state = self.state();
        state.check_open()?;
        let id = state.next()?;
        fields["op"] = op.into();
        fields["id"] = id.into();
        let limits = state.limits;
        drop(state);
        wire::validate(op, &fields)?;
        let bytes = wire::encode(&fields, limits)?;
        let mut state = self.state();
        state.check_open()?;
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
        let charge = message.bytes.capacity();
        // Separate from inbound decode/work. One reserved message and 4 KiB
        // are for the interrupt; replies may not fill that reserve.
        let interrupt = message.request.is_some();
        let cap = self
            .limits
            .inbound_work_bytes
            .saturating_add(if interrupt { 4096 } else { 0 });
        let count = self.limits.pending_invokes * 2 + 4 + usize::from(interrupt);
        if self.urgent.len() >= count || self.urgent_bytes + charge > cap {
            return Err(wire::invalid("control writer overload"));
        }
        self.urgent_bytes += charge;
        if interrupt {
            self.urgent.push_front(message);
        } else {
            self.urgent.push_back(message);
        }
        Ok(())
    }
}

impl Session {
    pub fn launch(
        config: Launch<'_>,
        command: impl FnOnce(&Path) -> io::Result<Command>,
    ) -> Result<Self> {
        let permit = Permit::reserve()?;
        validate_offer(&config.offer)?;
        let root = PrivateDir::control_root(config.control_root)
            .map_err(|e| SessionError::Lost(e.to_string()))?;
        let private = PrivateDir::make(&root).map_err(|e| SessionError::Lost(e.to_string()))?;
        let socket = SocketPath(private.path().join("ctl"));
        let listener = UnixListener::bind(&socket.0)?;
        let command = command(&socket.0)?;
        if !Path::new(command.get_program()).is_absolute() || !config.run_dir.is_absolute() {
            return Err(
                wire::invalid("session worker command and run directory must be absolute").into(),
            );
        }
        let purpose = LaunchPurpose::Worker {
            control_socket: private.path().canonicalize()?.join("ctl"),
            run_dir: config.run_dir.into(),
        };
        let deadline = Instant::now() + START_LIMIT;
        let mut process = Process::spawn_package(
            config.launcher,
            command,
            purpose,
            LaunchStdio::default(),
            deadline,
        )
        .map_err(|e| SessionError::Lost(e.to_string()))?;
        let stream = process
            .accept(&listener, deadline)
            .map_err(|e| SessionError::Lost(e.to_string()))?;
        let pid = process
            .pid()
            .ok_or_else(|| SessionError::Lost("no worker pid".into()))?;
        require_pid(&stream, pid)?;
        let endpoint = Endpoint {
            listener,
            _socket: socket,
            _private: private,
        };
        Self::connect(
            Connection {
                generation: config.generation,
                stream,
                endpoint: Some(endpoint),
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
            sock: config.stream.try_clone()?,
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
        let session = Self {
            core,
            endpoint: config.endpoint,
            codec: config.offer.codec.clone(),
            operation: Mutex::new(()),
        };
        peer::start(&session.core, config.stream)?;
        session.hello(&config.offer, deadline)?;
        Ok(session)
    }

    fn hello(&self, offer: &Offer, deadline: Instant) -> Result<()> {
        let id = self.core.enqueue("hello", "hello_reply", json!({"protocol_version":2,"role":"session","limits":offer.limits,"features":offer.features}))?;
        self.core.wait_reply(id, deadline)?;
        Ok(())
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
        tools: Value,
        deadline: Instant,
    ) -> Result<()> {
        let _op = self.operation()?;
        let limits = self.core.state().limits;
        let fields = Value::Object(Map::from_iter([
            ("revision".into(), revision.into()),
            ("context".into(), context),
            ("tools".into(), tools),
        ]));
        if revision <= self.core.state().revision
            || !wire::fits(&fields, limits.metadata_bytes, limits.depth)
        {
            return Err(wire::invalid("invalid configure revision or metadata size").into());
        }
        let id = self.core.enqueue("configure", "ack", fields)?;
        self.core.wait_reply(id, deadline)?;
        let mut state = self.core.state();
        state.revision = revision;
        Ok(())
    }

    pub fn capture(
        &self,
        sink: impl Write + Send,
        max_bytes: u64,
        deadline: Instant,
    ) -> Result<Capture> {
        let _op = self.operation()?;
        self.check_bulk(max_bytes)?;
        let token = bulk::token()?;
        let id = self.core.enqueue(
            "capture",
            "capture_reply",
            json!({"sink":{"token":token,"max_bytes":max_bytes}}),
        )?;
        let result = (|| {
            let stream = self.bind(&token, deadline, Some(id))?;
            let (seal, sink_error) = bulk::receive(stream, sink, max_bytes, deadline)?;
            let reply = self.core.wait_reply(id, deadline)?;
            let omissions =
                serde_json::from_value(reply["omissions"].clone()).map_err(io::Error::other)?;
            Ok((Capture { seal, omissions }, sink_error))
        })();
        let (capture, sink_error) = self.bulk_result(result, true)?;
        sink_error.map_or(Ok(capture), |error| Err(error.into()))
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
        if self.core.state().used || codec != self.codec {
            return Err(wire::invalid(
                "restore requires a fresh configured generation and its reviewed codec",
            )
            .into());
        }
        let token = bulk::token()?;
        let codec = serde_json::to_value(codec).map_err(io::Error::other)?;
        let id = self.core.enqueue(
            "restore",
            "ack",
            json!({"source":{"token":token,"bytes":seal.bytes,"sha256":seal.sha256},"codec":codec}),
        )?;
        self.core.state().used = true;
        let result = (|| {
            bulk::send(self.bind(&token, deadline, None)?, source, seal, deadline)?;
            self.core.wait_reply(id, deadline)?;
            Ok(())
        })();
        self.bulk_result(result, false)
    }

    fn check_bulk(&self, bytes: u64) -> Result<()> {
        let state = self.core.state();
        state.check_open()?;
        if state.revision == 0
            || !usize::try_from(bytes).is_ok_and(|n| n <= state.limits.state_bytes)
            || self.endpoint.is_none()
        {
            return Err(
                wire::invalid("bulk operation unavailable or exceeds negotiated limit").into(),
            );
        }
        Ok(())
    }

    fn bind(&self, token: &str, deadline: Instant, capture: Option<u64>) -> Result<UnixStream> {
        let endpoint = self
            .endpoint
            .as_ref()
            .ok_or_else(|| wire::invalid("no private bulk endpoint"))?;
        let bound = bulk::bind(&endpoint.listener, token, deadline, || {
            let state = self.core.state();
            state.check_open()?;
            if let Some(Err(error)) = capture
                .and_then(|id| state.pending.get(&id))
                .and_then(|pending| pending.result.as_ref())
            {
                return Err(SessionError::Peer(error.clone()));
            }
            Ok(())
        });
        if let (Err(SessionError::Peer(_)), Some(id)) = (&bound, capture) {
            self.core.wait_reply(id, deadline)?;
        }
        bound
    }

    fn bulk_result<T>(&self, result: Result<T>, capture: bool) -> Result<T> {
        // A validated capture refusal is terminal once the stream is closed or
        // was never opened. Restore failure still poisons the fresh peer.
        if let Err(error) = &result
            && !(capture && matches!(error, SessionError::Peer(_)))
        {
            self.core.fail(error.to_string());
            self.core.reap()?;
        } else if let Some(endpoint) = &self.endpoint {
            match endpoint.listener.accept() {
                Err(e) if e.kind() == io::ErrorKind::WouldBlock => {}
                _ => {
                    self.core.fail("unexpected extra bulk connection");
                    self.core.reap()?;
                    return Err(wire::invalid("unexpected extra bulk connection").into());
                }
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
    stream: UnixStream,
    endpoint: Option<Endpoint>,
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
