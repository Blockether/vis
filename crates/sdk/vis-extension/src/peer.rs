use std::{
    cell::{Cell, RefCell},
    collections::HashMap,
    fmt,
    future::{Future, poll_fn},
    panic::{AssertUnwindSafe, catch_unwind},
    pin::pin,
    rc::Rc,
    task::Poll,
};

use serde::{Deserialize, Serialize, de::DeserializeOwned};
use serde_json::Value;
use tokio::{
    io::{AsyncRead, AsyncWrite},
    runtime::Builder,
    sync::{mpsc, oneshot, watch},
    task::LocalSet,
};

use crate::{
    Error, Extension, Result, encode_result,
    frame::{self, Raw, Reader, Writer},
    wire::{
        self, Answer, Bind, Call, CallId, Cancel, Head, Hello, HostCall, HostOp, Kind, Object,
        Request,
    },
};
use vis_contract::{
    foreign,
    worker::{CALL_OWNED_BUS, CALL_OWNED_INPUT, Capabilities, HostService, PROTOCOL_VERSION},
};

const MAX_CALLS: usize = 32;
const MAX_PENDING: usize = 128;
const QUEUE_SIZE: usize = MAX_CALLS + MAX_PENDING + 16;

/// Call-scoped input, cancellation and access to host services.
pub struct CallContext {
    peer: Rc<Peer>,
    id: CallId,
    cancelled: watch::Receiver<bool>,
    context: Object,
    limits: Rc<Object>,
}

impl fmt::Debug for CallContext {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("CallContext").finish_non_exhaustive()
    }
}

impl CallContext {
    pub fn check_cancelled(&self) -> Result<()> {
        if *self.cancelled.borrow() {
            Err(Error::Cancelled)
        } else {
            Ok(())
        }
    }

    pub async fn cancelled(&self) {
        let mut cancelled = self.cancelled.clone();
        drop(cancelled.wait_for(|flag| *flag).await);
    }

    /// Informational context, not proof of permission.
    pub fn context(&self) -> &Object {
        &self.context
    }

    /// The host omits the session for calls outside one.
    pub fn session_id(&self) -> Option<&str> {
        #[derive(Default, Deserialize)]
        #[serde(default)]
        struct Session<'a> {
            id: Option<&'a str>,
        }
        #[derive(Default, Deserialize)]
        #[serde(default)]
        struct Known<'a> {
            #[serde(borrow, deserialize_with = "foreign::object")]
            session: Session<'a>,
        }
        foreign::view::<Known<'_>>(&self.context).session.id
    }

    pub fn limits(&self) -> &Object {
        &self.limits
    }

    /// Call a host service not yet covered by a typed SDK method.
    pub async fn host_call<T: DeserializeOwned>(
        &self,
        service: HostService,
        payload: impl Serialize,
    ) -> Result<T> {
        self.check_cancelled()?;
        let (pending, reply) = self.peer.host_call(&self.id, service, payload)?;
        let result = tokio::select! {
            biased;
            () = self.cancelled() => Err(Error::Cancelled),
            reply = reply => reply.map_err(|_| Error::Closed)?,
        };
        drop(pending);
        let answer = serde_json::from_str::<Answer<T>>(&result?);
        answer
            .map(|answer| answer.value)
            .map_err(|_| Error::InvalidResult)
    }
}

enum Output {
    Control(Vec<u8>),
    Stop,
}
/// The JSON of a reply that has a value.
type Reply = Result<String>;
type Replies = HashMap<u64, oneshot::Sender<Reply>>;
type Calls = HashMap<CallId, watch::Sender<bool>>;

struct Peer {
    outgoing: mpsc::Sender<Output>,
    last: Cell<u64>,
    pending: RefCell<Replies>,
    calls: RefCell<Calls>,
}

struct Pending<'a> {
    peer: &'a Peer,
    id: u64,
}

impl Drop for Pending<'_> {
    fn drop(&mut self) {
        self.peer.pending.borrow_mut().remove(&self.id);
    }
}

impl Peer {
    fn enqueue(&self, item: Output) -> Result<()> {
        self.outgoing.try_send(item).map_err(|err| {
            if matches!(err, mpsc::error::TrySendError::Full(_)) {
                Error::Busy
            } else {
                Error::Closed
            }
        })
    }

    fn respond(&self, id: u64, result: Result<Value>) -> Result<()> {
        let response = wire::response(id, result);
        let bytes = frame::encode(&response)
            .or_else(|_| frame::encode(&wire::response(id, Err(Error::InvalidResult))))?;
        self.enqueue(Output::Control(bytes))
    }

    fn host_call(
        &self,
        call: &CallId,
        service: HostService,
        payload: impl Serialize,
    ) -> Result<(Pending<'_>, oneshot::Receiver<Reply>)> {
        let mut pending = self.pending.borrow_mut();
        if pending.len() >= MAX_PENDING {
            return Err(Error::Busy);
        }
        let id = self
            .last
            .get()
            .checked_add(1)
            .filter(|id| *id <= wire::MAX_ID)
            .ok_or(Error::Protocol("Host call IDs are exhausted."))?;
        let question = HostCall {
            id,
            op: HostOp::HostCall,
            call,
            service,
            payload,
        };
        let question = serde_json::to_vec(&question).map_err(|_| Error::BadArguments)?;
        self.enqueue(Output::Control(frame::finish(question)?))?;
        let (tx, rx) = oneshot::channel();
        pending.insert(id, tx);
        self.last.set(id);
        Ok((Pending { peer: self, id }, rx))
    }

    fn receive_reply(&self, id: u64, line: String) -> Result<()> {
        if id > self.last.get() {
            return Err(Error::Protocol("Unexpected host reply ID."));
        }
        let fault = wire::reply(&line)?;
        let reply = fault.map_or(Ok(line), |fault| Err(Error::Remote(Box::new(fault))));
        // A cancelled or dropped service future can still receive a late wire reply.
        if let Some(waiter) = self.pending.borrow_mut().remove(&id) {
            drop(waiter.send(reply));
        }
        Ok(())
    }
}

struct Connection {
    extension: Extension,
    limits: Option<Rc<Object>>,
    bound: bool,
    last: u64,
    peer: Rc<Peer>,
    fatal: watch::Sender<bool>,
}

impl Connection {
    async fn read<R: AsyncRead + Unpin>(&mut self, mut reader: Reader<R>) -> Result<()> {
        while let Some(frame) = reader.next().await? {
            let Raw::Control(line) = frame else {
                return Err(Error::Protocol("No extension bulk stream was opened."));
            };
            let line = String::from_utf8(line).map_err(|_| frame::invalid(frame::INVALID_JSON))?;
            if self.dispatch(line)? {
                break;
            }
        }
        Ok(())
    }

    fn dispatch(&mut self, line: String) -> Result<bool> {
        let head = Head::read(&line)?;
        let id = head.id()?;
        let Some(op) = head.op else {
            self.peer.receive_reply(id, line)?;
            return Ok(false);
        };
        if id <= self.last {
            return Err(Error::Protocol("Host request IDs must increase."));
        }
        self.last = id;
        if head.has_package {
            self.peer.respond(
                id,
                Err(Error::fault(
                    "unknown-target",
                    "Use a dedicated extension bind.",
                    None,
                )),
            )?;
            return Ok(false);
        }
        let result = match Request::read(op, &line) {
            Some(Request::Stop) => {
                self.peer.respond(id, Ok(Value::Null))?;
                return Ok(true);
            }
            Some(Request::Call(call)) => match self.start(id, call) {
                Ok(()) => return Ok(false),
                Err(error) => Err(error),
            },
            Some(request) => self.handle(request),
            None => Err(Error::fault(
                "unsupported",
                "Expected a dedicated extension operation.",
                None,
            )),
        };
        self.peer.respond(id, result)?;
        Ok(false)
    }

    fn handle(&mut self, request: Request) -> Result<Value> {
        match request {
            Request::Hello(Hello {
                protocol_version,
                role,
                limits,
                ..
            }) if self.limits.is_none()
                && protocol_version == PROTOCOL_VERSION
                && role == "extension" =>
            {
                self.limits = Some(Rc::new(limits));
                encode_result(Capabilities {
                    protocol_version: PROTOCOL_VERSION.into(),
                    capabilities: vec![CALL_OWNED_INPUT.into(), CALL_OWNED_BUS.into()],
                })
            }
            Request::Bind(Bind {
                package_dir,
                declaration,
                implementation,
                ..
            }) if self.limits.is_some()
                && !self.bound
                && !package_dir.trim().is_empty()
                && !implementation.trim().is_empty() =>
            {
                let bound = self.extension.bind(&declaration)?;
                self.bound = true;
                encode_result(bound)
            }
            Request::Cancel(Cancel { call, .. }) if call.valid() => {
                if let Some(cancelled) = self.peer.calls.borrow().get(&call) {
                    cancelled.send_replace(true);
                }
                Ok(Value::Null)
            }
            Request::Hello(_)
            | Request::Bind(_)
            | Request::Call(_)
            | Request::Cancel(_)
            | Request::Stop => Err(Error::Protocol(
                "Operation does not match the worker state or protocol.",
            )),
        }
    }

    fn start(&self, id: u64, request: Call) -> Result<()> {
        let is_ready = self.bound && request.call.valid();
        let Some(limits) = self.limits.clone().filter(|_| is_ready) else {
            return Err(Error::Protocol(
                "Bind the worker before calling a registered target.",
            ));
        };
        let handler: crate::Handler = match (request.kind, request.target.as_str()) {
            (Kind::Tool, name) => self.extension.tools.get(name).cloned().map(tool_handler),
            (Kind::Callback, "context") => self.extension.context.clone(),
            (Kind::Callback, name) => name
                .strip_prefix("hooks/")
                .and_then(|id| self.extension.hooks.get(id))
                .cloned(),
        }
        .ok_or_else(|| Error::fault("unknown-target", "Select a bound target.", None))?;
        self.spawn(id, request, limits, handler)
    }

    fn spawn(
        &self,
        id: u64,
        request: Call,
        limits: Rc<Object>,
        handler: crate::Handler,
    ) -> Result<()> {
        let Call {
            call,
            arguments,
            context,
            ..
        } = request;
        let (cancel, cancelled) = watch::channel(false);
        {
            let mut active = self.peer.calls.borrow_mut();
            if active.len() >= MAX_CALLS || active.contains_key(&call) {
                return Err(Error::Busy);
            }
            active.insert(call.clone(), cancel);
        }
        let peer = self.peer.clone();
        let fatal = self.fatal.clone();
        let cx = CallContext {
            peer,
            id: call,
            cancelled,
            context,
            limits,
        };
        tokio::task::spawn_local(async move {
            let result = tokio::select! {
                biased;
                result = contained(async { handler(&cx, Value::Object(arguments)).await }) => cx.check_cancelled().and(result),
                () = cx.cancelled() => Err(Error::Cancelled),
            };
            cx.peer.calls.borrow_mut().remove(&cx.id);
            if cx.peer.respond(id, result).is_err() {
                fatal.send_replace(true);
            }
        });
        Ok(())
    }
}

/// Turn a panic into a fault of this call. The panic hook logs the detail.
/// The call's future is never polled again, so its broken state is not seen.
async fn contained(work: impl Future<Output = Result<Value>>) -> Result<Value> {
    let mut work = pin!(work);
    poll_fn(|cx| {
        catch_unwind(AssertUnwindSafe(|| work.as_mut().poll(cx))).unwrap_or_else(|_| {
            Poll::Ready(Err(Error::fault(
                "tool-panic",
                "The tool stopped on an internal error. Vis and its other tools still work.",
                None,
            )))
        })
    })
    .await
}

fn tool_handler(tool: Rc<dyn crate::Tool>) -> crate::Handler {
    Rc::new(move |cx, args| {
        let tool = tool.clone();
        Box::pin(async move { tool.call(cx, args).await })
    })
}

async fn write<W: AsyncWrite + Unpin>(output: W, mut queue: mpsc::Receiver<Output>) -> Result<()> {
    let mut writer = Writer::new(output);
    while let Some(Output::Control(bytes)) = queue.recv().await {
        writer.control(&bytes).await?;
    }
    Ok(())
}

/// Run on arbitrary pipes, including in-memory pipes for tests.
pub async fn serve_on<R: AsyncRead + Unpin, W: AsyncWrite + Unpin>(
    extension: Extension,
    input: R,
    output: W,
) -> Result<()> {
    extension.validate()?;
    LocalSet::new()
        .run_until(run(extension, input, output))
        .await
}

async fn run<R: AsyncRead + Unpin, W: AsyncWrite + Unpin>(
    extension: Extension,
    input: R,
    output: W,
) -> Result<()> {
    let (outgoing, queue) = mpsc::channel(QUEUE_SIZE);
    let (fatal, mut failed) = watch::channel(false);
    let peer = Rc::new(Peer {
        outgoing,
        last: Cell::new(0),
        pending: RefCell::default(),
        calls: RefCell::default(),
    });
    let mut connection = Connection {
        extension,
        limits: None,
        bound: false,
        last: 0,
        peer,
        fatal,
    };
    let write = write(output, queue);
    tokio::pin!(write);
    tokio::select! {
        result = &mut write => result,
        result = connection.read(Reader::new(input)) => {
            result?;
            // Drain replies queued before Stop or EOF.
            let end = connection.peer.outgoing.send(Output::Stop);
            tokio::select! { result = &mut write => return result, _ = end => {} }
            write.await
        }
        _ = failed.wait_for(|flag| *flag) => Err(Error::Closed),
    }
}

/// Serve the inherited pipes on a current-thread Tokio runtime. Keep stdout free
/// of diagnostics; print them to stderr instead.
pub fn serve(extension: Extension) -> Result<()> {
    let runtime = Builder::new_current_thread().enable_time().build()?;
    let result = runtime.block_on(serve_on(extension, tokio::io::stdin(), tokio::io::stdout()));
    // Tokio stdin can be blocked in a native read and cannot be interrupted.
    runtime.shutdown_background();
    result
}
