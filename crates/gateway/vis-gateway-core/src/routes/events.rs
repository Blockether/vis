//! HTTP event routes and the extension points for the stream producers.

use crate::{
    ApiError, Body, Gateway, Handler, Method, Params, Request, Response,
    ports::{Clock, LocalBoxFuture},
};
use futures_core::Stream;
use miniz_oxide::{
    DataFormat, MZFlush, MZStatus,
    deflate::{core::CompressorOxide, stream::deflate},
};
use serde_json::{Value, json};
use std::{
    collections::VecDeque,
    pin::Pin,
    rc::Rc,
    task::{Context, Poll},
};
use vis_codec::sse;
use vis_events::{JobKind, Sleep, Sse, StreamClock, StreamOptions, session_id, since_cursor};

mod attach;
mod signals;

pub use signals::ExtensionSignalOwner;
pub(crate) use signals::Subscriptions;

pub(crate) const ROUTES: &[(Method, &str, Handler)] = &[
    (Method::Get, "/v1/attach", attach::open),
    (Method::Post, "/v1/attach/:stream_id", attach::control),
    (Method::Get, "/v1/events", events),
    (Method::Post, "/v1/notifications", signals::notify),
    (Method::Get, "/v1/sessions/:sid/events-since", events_since),
    (Method::Post, "/v1/events", sdk),
];

pub(crate) const PRODUCER_HANDLERS: &[(Method, &str, Handler)] = &[
    (
        Method::Get,
        "/v1/sessions/:sid/views/live/:view-id/events",
        view,
    ),
    (Method::Get, "/v1/apps/:view-id/events", view),
    (Method::Get, "/v1/voice/jobs/:job-id/events", voice_job),
    (Method::Get, "/v1/speech/jobs/:job-id/events", speech_job),
];

pub(crate) fn producer_handler(route: &vis_contract::Route) -> Option<Handler> {
    PRODUCER_HANDLERS
        .iter()
        .find(|(method, path, _)| *method == route.method && *path == route.path)
        .map(|(_, _, handler)| *handler)
}

pub type ByteStream = Pin<Box<dyn Stream<Item = Vec<u8>>>>;
pub type ValueStream = Pin<Box<dyn Stream<Item = Value>>>;

/// The producer must check ownership, including the named SDK lease for View
/// and topic streams. Authorization cannot be replaced with a path check.
pub trait Sources: std::fmt::Debug {
    /// Cancel private streams, subscriptions and input receipts of this lease.
    fn release_client(&self, _id: &str) {}

    fn topic<'a>(
        &'a self,
        request: &'a Request,
    ) -> LocalBoxFuture<'a, Result<ByteStream, ApiError>>;
    fn sdk<'a>(
        &'a self,
        request: &'a Request,
        params: Params<'a>,
    ) -> LocalBoxFuture<'a, Result<Response, ApiError>>;
    /// Override View ownership and reading only when this source owns Views.
    fn view<'a>(
        &'a self,
        _request: &'a Request,
        _sid: Option<&'a str>,
        _id: &'a str,
    ) -> LocalBoxFuture<'a, Result<Rc<dyn ViewReader>, ApiError>> {
        Box::pin(async {
            Err(ApiError::new(
                501,
                "not-implemented",
                "This source does not own Views.",
            ))
        })
    }
    /// Register the watch before reading current state. Keep up to 64 queued
    /// snapshots. On overflow drop progress, but keep the terminal snapshot.
    fn job<'a>(
        &'a self,
        kind: JobKind,
        id: &'a str,
    ) -> LocalBoxFuture<'a, Result<Option<JobWatch>, ApiError>>;
    fn is_app(&self, _sid: Option<&str>, _id: &str) -> bool {
        false
    }
}

pub trait ViewReader {
    /// A page has events, cursor, is_open, seq, and optional result. A timed
    /// read must return promptly on change, close, or when timeout_ms expires.
    fn read(
        &self,
        after: u64,
        timeout_ms: u64,
        public_only: bool,
    ) -> LocalBoxFuture<'_, Result<Value, ApiError>>;
}

pub struct JobWatch {
    pub current: Option<Value>,
    pub updates: ValueStream,
}

impl std::fmt::Debug for JobWatch {
    fn fmt(&self, fmt: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        fmt.debug_struct("JobWatch")
            .field("current", &self.current)
            .finish_non_exhaustive()
    }
}

#[derive(Clone)]
struct EventClock(Rc<dyn Clock>);

impl StreamClock for EventClock {
    fn wall_ms(&self) -> u64 {
        self.0.wall_ms()
    }

    fn monotonic_ms(&self) -> u64 {
        self.0.monotonic_ms()
    }

    fn sleep(&self, ms: u64) -> Sleep {
        let clock = self.0.clone();
        let until = clock.monotonic_ms().saturating_add(ms);
        Box::pin(async move {
            clock
                .sleep(until.saturating_sub(clock.monotonic_ms()))
                .await
        })
    }
}

fn raw_query(request: &Request, name: &str) -> Option<String> {
    request
        .raw_query
        .as_deref()?
        .split('&')
        .rev()
        .find_map(|pair| {
            let (key, value) = pair.split_once('=').unwrap_or((pair, ""));
            (crate::http::decode(key, true).as_deref() == Some(name))
                .then(|| crate::http::decode(value, true))
                .flatten()
        })
}

fn raw_cursor(request: &Request) -> Option<(String, i64)> {
    let target = request.query_str("sids")?;
    let (sid, after) = target
        .split_once(':')
        .map_or((target.as_str(), None), |(sid, after)| (sid, Some(after)));
    if sid.len() != 36 || !sid.bytes().all(|b| b.is_ascii_hexdigit() || b == b'-') {
        return None;
    }
    let sid = session_id(sid)?;
    if after.is_some_and(|value| {
        let digits = value.strip_prefix('-').unwrap_or(value);
        digits.is_empty() || !digits.bytes().all(|b| b.is_ascii_digit())
    }) {
        return None;
    }
    let after = request
        .headers
        .get("last-event-id")
        .and_then(|value| value.trim().parse::<i64>().ok())
        .or_else(|| after.map_or(Some(0), |value| value.parse().ok()))?;
    (after >= 0).then_some((sid, after))
}

pub(super) fn no_caller() -> ApiError {
    ApiError::new(
        403,
        "permission-denied",
        "A live named SDK client lease is required",
    )
    .public("A live named SDK client lease is required")
}

impl Request {
    // A caller-supplied lease is never the identity of a scoped reader.
    fn event_client(&self) -> Option<&str> {
        self.headers
            .get("x-vis-client-id")
            .filter(|_| self.can_use_lease())
    }

    fn require_session(&self, _sid: &str) -> Result<(), ApiError> {
        match &self.admission {
            #[cfg(test)]
            Some(crate::Admission::Actor(actor)) if actor.owns(_sid) => Ok(()),
            Some(
                crate::Admission::Private
                | crate::Admission::Host
                | crate::Admission::Gateway { .. },
            ) => Ok(()),
            _ => Err(crate::unauthorized()),
        }
    }

    fn attach_owner(&self) -> Result<Option<vis_events::AttachOwner>, ApiError> {
        #[cfg(test)]
        if let Some(crate::Admission::Actor(actor)) = &self.admission {
            return Ok(Some(actor.stream_owner()));
        }
        if !self.can_use_lease() {
            return Err(crate::unauthorized());
        }
        Ok(self
            .event_client()
            .filter(|id| !id.is_empty())
            .map(|id| vis_events::AttachOwner::Lease(id.into())))
    }
}

/// A host-authorized read of one extension session. Not a user credential.
pub struct ExtensionSession<'a> {
    gateway: &'a Gateway,
    sid: &'a str,
    current: Rc<dyn Fn() -> bool>,
}

impl Gateway {
    /// The host must supply its bound session and the liveness of that activation.
    /// Never construct this authority from guest arguments or transport metadata.
    pub fn extension_session<'a>(
        &'a self,
        sid: &'a str,
        current: Rc<dyn Fn() -> bool>,
    ) -> Result<ExtensionSession<'a>, ApiError> {
        if !crate::routes::common::valid_uuid(sid) || !current() {
            return Err(crate::unauthorized());
        }
        Ok(ExtensionSession {
            gateway: self,
            sid,
            current,
        })
    }
}

impl std::fmt::Debug for ExtensionSession<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("ExtensionSession(..)")
    }
}

impl ExtensionSession<'_> {
    fn check(&self) -> Result<(), ApiError> {
        if (self.current)() {
            Ok(())
        } else {
            Err(crate::unauthorized())
        }
    }

    async fn while_current<T>(
        &self,
        work: impl std::future::Future<Output = T>,
    ) -> Result<T, ApiError> {
        let mut work = std::pin::pin!(work);
        std::future::poll_fn(|cx| match self.check() {
            Ok(()) => work.as_mut().poll(cx).map(Ok),
            Err(error) => Poll::Ready(Err(error)),
        })
        .await
    }

    /// Forward only the three session reads exposed by the package SDK.
    pub async fn read(&self, path: &str) -> Result<Response, ApiError> {
        self.check()?;
        let tail = path
            .strip_prefix("/v1/sessions/")
            .and_then(|path| path.strip_prefix(self.sid));
        if !matches!(tail, Some("" | "/context" | "/prompt")) {
            return Err(crate::unauthorized());
        }
        if !self.gateway.ready() {
            return Err(ApiError::new(
                503,
                "store-starting",
                "The gateway store is starting.",
            ));
        }
        let mut req = Request::new("GET", path);
        req.admission = Some(crate::Admission::ExtensionRead);
        let result = self
            .while_current(self.gateway.route(&req, Some(Method::Get)))
            .await?;
        self.check()?;
        result
    }

    pub async fn stream(&self, cursor: i64) -> Result<ByteStream, ApiError> {
        self.check()?;
        let gw = self.gateway;
        let known = self
            .while_current(gw.services().events.load_session(self.sid))
            .await??;
        self.check()?;
        if !known {
            return Err(unknown_session(Some(self.sid)));
        }
        let clock = Rc::new(EventClock(gw.ports().clock.clone()));
        let subscription =
            gw.events()
                .subscribe_raw((self.sid.to_owned(), cursor), clock.wall_ms(), None);
        self.while_current(gw.flush_session_notices(self.sid, clock.wall_ms()))
            .await??;
        self.check()?;
        let mut stream = Some(Sse::raw(subscription, clock));
        let current = self.current.clone();
        let Body::Stream(stream) = Body::from_poll(move |cx| {
            if !current() {
                stream = None;
            }
            stream
                .as_mut()
                .map_or(Poll::Ready(None), |stream| Pin::new(stream).poll_next(cx))
        }) else {
            unreachable!()
        };
        Ok(stream)
    }
}

struct NoticeBatch<'a> {
    hub: &'a vis_events::Hub,
    sid: &'a str,
    pending: VecDeque<vis_events::Fields>,
}

impl Drop for NoticeBatch<'_> {
    fn drop(&mut self) {
        self.hub
            .restore_notices(self.sid, std::mem::take(&mut self.pending).into());
    }
}

impl Gateway {
    async fn flush_session_notices(&self, sid: &str, stamp: u64) -> Result<(), ApiError> {
        let hub = self.events();
        let mut batch = NoticeBatch {
            hub,
            sid,
            pending: hub.take_notices(sid).into(),
        };
        while let Some(notice) = batch.pending.front().cloned() {
            self.services()
                .events
                .publish_view(
                    Some(sid),
                    vis_events::Kind::Notification,
                    stamp,
                    notice,
                    false,
                )
                .await?;
            batch.pending.pop_front();
        }
        Ok(())
    }
}

pub fn events<'a>(
    gw: &'a Gateway,
    request: &'a Request,
    _: Params<'a>,
) -> LocalBoxFuture<'a, Result<Response, ApiError>> {
    Box::pin(async move {
        let gzip = accepts_gzip(request);
        if let Some(pattern) = raw_query(request, "topic") {
            let topic = match gw.services().events.sources() {
                Some(source) => source.topic(request).await?,
                None => signals::stream(gw, request, pattern).await?,
            };
            let stream = IdleStream::new(
                topic,
                EventClock(gw.ports().clock.clone()),
                Some(b": ready\n\n".to_vec()),
            );
            return Ok(sse_response(Box::pin(stream), gzip));
        }
        if request.is_owned_stdio() {
            return Err(ApiError::new(
                403,
                "permission-denied",
                "The host needs a topic",
            ));
        }
        if request.query_raw("scope").is_some()
            || request.query_raw("session").is_some()
            || request
                .query_str("replay")
                .is_some_and(|value| value != "full")
        {
            return Err(ApiError::new(
                400,
                "bad-request",
                "Only one raw session stream is supported.",
            ));
        }
        let (sid, cursor) = raw_cursor(request).ok_or_else(|| {
            ApiError::new(
                400,
                "bad-request",
                "Supply one session id and a nonnegative cursor.",
            )
        })?;
        request.require_session(&sid)?;
        let service = &gw.services().events;
        if !service.load_session(&sid).await? {
            gw.events().forget(&sid);
        }
        let clock = Rc::new(EventClock(gw.ports().clock.clone()));
        let stamp = clock.wall_ms();
        let client = request.event_client();
        let subscription = gw
            .events()
            .subscribe_raw((sid.clone(), cursor), stamp, client);
        gw.flush_session_notices(&sid, stamp).await?;
        let mut stream = Sse::raw(subscription, clock);
        if ["cf-ray", "cf-connecting-ip", "x-forwarded-for", "via"]
            .iter()
            .any(|name| request.headers.get(name).is_some())
        {
            stream = stream.with_initial(proxy_pad(gzip));
        }
        Ok(sse_response(Box::pin(stream), gzip))
    })
}

pub fn events_since<'a>(
    gw: &'a Gateway,
    request: &'a Request,
    params: Params<'a>,
) -> LocalBoxFuture<'a, Result<Response, ApiError>> {
    Box::pin(async move {
        let sid = parse_path_sid(params.get("sid"))?;
        let tasks = request.query_str("tasks").as_deref() == Some("true");
        let cursor = since_cursor(
            request.headers.get("last-event-id"),
            raw_query(request, "cursor").as_deref(),
        );
        if request.query_raw("snapshot").is_some()
            || (!tasks
                && (cursor < 0
                    || request
                        .query_str("replay")
                        .is_some_and(|value| value != "full")))
        {
            return Err(ApiError::new(
                400,
                "bad-request",
                "The replay parameters are not valid.",
            ));
        }
        request.require_session(&sid)?;
        let service = &gw.services().events;
        let known = if tasks {
            service.load_session(&sid).await?
        } else {
            service.session_exists(&sid).await?
        };
        if !known {
            return Err(unknown_session(params.get("sid")));
        }
        let ts = gw.ports().clock.wall_ms();
        let page = if tasks {
            gw.events().tasks_since(&sid, cursor, ts)
        } else if let Some(page) = gw.events().raw_since(&sid, cursor, ts) {
            Some(page)
        } else {
            // An idle session has no in-memory head. The journal's durable
            // high-water still tells a polling client when to repair.
            let head = u64::try_from(service.snapshot_cursor(&sid).await?).unwrap_or_default();
            let empty = vis_events::Hub::default();
            empty.ensure_session(&sid, head);
            empty.raw_since(&sid, cursor, ts)
        }
        .ok_or_else(|| unknown_session(params.get("sid")))?;
        let bytes = vis_codec::wire::canonical_json_str(&page.into_wire()).into_bytes();
        Ok(Response::bytes(200, "application/json", bytes))
    })
}

pub fn sdk<'a>(
    gw: &'a Gateway,
    request: &'a Request,
    params: Params<'a>,
) -> LocalBoxFuture<'a, Result<Response, ApiError>> {
    Box::pin(async move {
        if let Some(source) = gw.services().events.sources() {
            return source.sdk(request, params).await;
        }
        signals::call(gw, request).await
    })
}

pub fn view<'a>(
    gw: &'a Gateway,
    request: &'a Request,
    params: Params<'a>,
) -> LocalBoxFuture<'a, Result<Response, ApiError>> {
    Box::pin(async move {
        let source = gw.services().events.sources();
        let external = if let Some(source) = source {
            let sid = params
                .get("sid")
                .map(|raw| parse_path_sid(Some(raw)))
                .transpose()?;
            match source
                .view(
                    request,
                    sid.as_deref(),
                    params.get("view-id").unwrap_or_default(),
                )
                .await
            {
                Ok(reader) => Some(reader),
                Err(error) if error.status == 501 => None,
                Err(error) => return Err(error),
            }
        } else {
            None
        };
        let reader = match external {
            Some(reader) => reader,
            None => super::views::owned_reader(gw, request, params).await?,
        };
        let stream = request.headers.get("accept").is_some_and(|accept| {
            accept.split(',').any(|entry| {
                entry
                    .split(';')
                    .next()
                    .is_some_and(|mime| mime.trim() == "text/event-stream")
            })
        });
        let public_only = raw_query(request, "include_validations").as_deref() != Some("true");
        let after = nonnegative_sdk_query(request, "after")?;
        if stream {
            let body = ViewStream {
                reader,
                public_only,
                after,
                read: None,
                pending: VecDeque::new(),
                closed: false,
            };
            Ok(sse_response(Box::pin(body), false))
        } else {
            let timeout = nonnegative_sdk_query(request, "wait_ms")?.min(30_000);
            let page = reader.read(after, timeout, public_only).await?;
            let wire = ["events", "cursor", "is_open", "seq", "result"]
                .into_iter()
                .filter_map(|k| page.get(k).map(|v| (k.into(), v.clone())))
                .collect();
            Ok(Response::json(200, &Value::Object(wire)))
        }
    })
}

pub fn voice_job<'a>(
    gw: &'a Gateway,
    request: &'a Request,
    params: Params<'a>,
) -> LocalBoxFuture<'a, Result<Response, ApiError>> {
    job(gw, request, params, JobKind::Voice)
}

pub fn speech_job<'a>(
    gw: &'a Gateway,
    request: &'a Request,
    params: Params<'a>,
) -> LocalBoxFuture<'a, Result<Response, ApiError>> {
    job(gw, request, params, JobKind::Speech)
}

fn job<'a>(
    gw: &'a Gateway,
    _: &'a Request,
    params: Params<'a>,
    kind: JobKind,
) -> LocalBoxFuture<'a, Result<Response, ApiError>> {
    Box::pin(async move {
        let id = params.get("job-id").unwrap_or_default();
        let watch = match gw.services().events.sources() {
            Some(source) => source.job(kind, id).await?,
            None => None,
        };
        let Some(watch) = watch else {
            let text = if kind == JobKind::Speech {
                "unknown speech synthesis job"
            } else {
                "unknown speech transcription job"
            };
            return Err(ApiError::new(404, "job-not-found", text)
                .public(text)
                .extra("job_id", id));
        };
        let frames = JobFrames {
            watch,
            kind,
            current_sent: false,
            closed: false,
        };
        let body = IdleStream::new(Box::pin(frames), EventClock(gw.ports().clock.clone()), None);
        Ok(sse_response(Box::pin(body), false))
    })
}

pub(super) fn nonnegative_sdk_query(request: &Request, name: &str) -> Result<u64, ApiError> {
    match raw_query(request, name) {
        None => Ok(0),
        Some(raw) => raw
            .trim()
            .parse::<i64>()
            .ok()
            .and_then(|n| u64::try_from(n).ok())
            .ok_or_else(|| {
                ApiError::new(400, "invalid-request", "Check the SDK request arguments.")
                    .public("Check the SDK request arguments.")
            }),
    }
}

fn parse_path_sid(raw: Option<&str>) -> Result<String, ApiError> {
    raw.and_then(session_id).ok_or_else(|| unknown_session(raw))
}

fn unknown_session(raw: Option<&str>) -> ApiError {
    ApiError::new(404, "session-not-found", "unknown session")
        .public("unknown session")
        .extra("session_id", raw.unwrap_or_default())
}

fn accepts_gzip(request: &Request) -> bool {
    request
        .headers
        .get("accept-encoding")
        .is_some_and(|header| {
            header.to_ascii_lowercase().split(',').any(|token| {
                let mut fields = token.split(';').map(str::trim);
                fields.next() == Some("gzip")
                    && !fields.any(|field| matches!(field, "q=0" | "q=0.0" | "q=0.00" | "q=0.000"))
            })
        })
}

fn proxy_pad(gzip: bool) -> Vec<u8> {
    const SIZE: usize = 8192;
    const ALPHABET: &[u8; 64] = b"abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789.-";
    let mut pad = Vec::with_capacity(SIZE * if gzip { 2 } else { 1 } + 4);
    pad.extend_from_slice(b": ");
    if gzip {
        // A 48-bit linear congruential generator with seed 1. A compressed pad
        // still needs enough wire bytes.
        let mut seed = 1u64 ^ 0x5deece66d;
        for _ in 0..SIZE * 2 {
            seed = seed.wrapping_mul(0x5deece66d).wrapping_add(11) & ((1 << 48) - 1);
            #[expect(
                clippy::indexing_slicing,
                reason = "seed is below 2^48, so seed >> 42 is below 64"
            )]
            pad.push(ALPHABET[(seed >> 42) as usize]);
        }
    } else {
        pad.resize(2 + SIZE, b' ');
    }
    pad.extend_from_slice(b"\n\n");
    pad
}

fn sse_response(stream: ByteStream, gzip: bool) -> Response {
    if gzip {
        let mut response = Response::sse(Body::Stream(Box::pin(GzipStream::new(stream))));
        response.headers.insert("content-encoding", "gzip");
        response.headers.insert("vary", "Accept-Encoding");
        response
    } else {
        Response::sse(Body::Stream(stream))
    }
}

struct IdleStream {
    body: ByteStream,
    initial: Option<Vec<u8>>,
    clock: EventClock,
    timer: Option<Sleep>,
}

impl IdleStream {
    fn new(body: ByteStream, clock: EventClock, initial: Option<Vec<u8>>) -> Self {
        Self {
            body,
            initial,
            clock,
            timer: None,
        }
    }
}

impl Stream for IdleStream {
    type Item = Vec<u8>;

    fn poll_next(mut self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<Option<Self::Item>> {
        if let Some(initial) = self.initial.take() {
            return Poll::Ready(Some(initial));
        }
        if let Poll::Ready(next) = self.body.as_mut().poll_next(cx) {
            self.timer = None;
            return Poll::Ready(next);
        }
        let mut timer = self
            .timer
            .take()
            .unwrap_or_else(|| self.clock.sleep(sse::HEARTBEAT_MS));
        if timer.as_mut().poll(cx).is_ready() {
            return Poll::Ready(Some(sse::HEARTBEAT.as_bytes().to_vec()));
        }
        self.timer = Some(timer);
        Poll::Pending
    }
}

struct JobFrames {
    kind: JobKind,
    watch: JobWatch,
    current_sent: bool,
    closed: bool,
}

impl Stream for JobFrames {
    type Item = Vec<u8>;
    fn poll_next(mut self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<Option<Self::Item>> {
        if self.closed {
            return Poll::Ready(None);
        }
        let job = if self.current_sent {
            std::task::ready!(self.watch.updates.as_mut().poll_next(cx))
        } else {
            self.current_sent = true;
            self.watch.current.take()
        };
        let Some(job) = job else {
            self.closed = true;
            return Poll::Ready(None);
        };
        self.closed = job["is_done"] == true;
        let encoded = self.kind.frame(&job).ok();
        self.closed |= encoded.is_none();
        Poll::Ready(encoded)
    }
}

struct ViewStream {
    reader: Rc<dyn ViewReader>,
    public_only: bool,
    after: u64,
    read: Option<LocalBoxFuture<'static, Result<Value, ApiError>>>,
    pending: VecDeque<Value>,
    closed: bool,
}

impl Stream for ViewStream {
    type Item = Vec<u8>;
    fn poll_next(mut self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<Option<Self::Item>> {
        if let Some(event) = self.pending.pop_front() {
            return Poll::Ready(sse::encode_job_frame("view.event", &event).ok());
        }
        if self.closed {
            return Poll::Ready(None);
        }
        let mut future = self.read.take().unwrap_or_else(|| {
            let (reader, after, public_only) = (self.reader.clone(), self.after, self.public_only);
            Box::pin(async move { reader.read(after, sse::HEARTBEAT_MS, public_only).await })
        });
        let Poll::Ready(read) = future.as_mut().poll(cx) else {
            self.read = Some(future);
            return Poll::Pending;
        };
        let Ok(mut page) = read else {
            self.closed = true;
            return Poll::Ready(None);
        };
        self.after = page["cursor"].as_u64().unwrap_or(self.after);
        self.closed = page["is_open"] != true;
        if let Some(events) = page["events"].as_array_mut() {
            self.pending.extend(std::mem::take(events));
        }
        match self.pending.pop_front() {
            Some(event) => Poll::Ready(sse::encode_job_frame("view.event", &event).ok()),
            None => Poll::Ready(Some(sse::HEARTBEAT.as_bytes().to_vec())),
        }
    }
}

struct GzipStream {
    inner: ByteStream,
    compressor: Box<CompressorOxide>,
    crc: u32,
    size: u32,
    started: bool,
    ended: bool,
}

impl GzipStream {
    fn new(inner: ByteStream) -> Self {
        let mut compressor = Box::<CompressorOxide>::default();
        compressor.set_format_and_level(DataFormat::Raw, 5);
        Self {
            inner,
            compressor,
            crc: !0,
            size: 0,
            started: false,
            ended: false,
        }
    }

    fn compress(&mut self, mut input: &[u8], finish: bool) -> Option<Vec<u8>> {
        let mut out = Vec::new();
        if !self.started {
            out.extend_from_slice(&[31, 139, 8, 0, 0, 0, 0, 0, 0, 255]);
            self.started = true;
        }
        self.size = self.size.wrapping_add(input.len() as u32);
        for &byte in input {
            self.crc ^= u32::from(byte);
            for _ in 0..8 {
                self.crc = (self.crc >> 1) ^ (0xedb8_8320 & 0u32.wrapping_sub(self.crc & 1));
            }
        }
        let mut buf = [0; 8192];
        loop {
            let result = deflate(
                &mut self.compressor,
                input,
                &mut buf,
                if finish {
                    MZFlush::Finish
                } else {
                    MZFlush::Sync
                },
            );
            let status = result.status.ok()?;
            input = input.get(result.bytes_consumed..)?;
            out.extend_from_slice(buf.get(..result.bytes_written)?);
            if status == MZStatus::StreamEnd {
                out.extend_from_slice(&(!self.crc).to_le_bytes());
                out.extend_from_slice(&self.size.to_le_bytes());
                return Some(out);
            }
            if !finish && input.is_empty() && result.bytes_written < buf.len() {
                return Some(out);
            }
        }
    }
}

impl Stream for GzipStream {
    type Item = Vec<u8>;
    fn poll_next(mut self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<Option<Self::Item>> {
        if self.ended {
            return Poll::Ready(None);
        }
        let next = std::task::ready!(self.inner.as_mut().poll_next(cx));
        self.ended = next.is_none();
        let bytes = self.compress(next.as_deref().unwrap_or_default(), next.is_none());
        self.ended |= bytes.is_none();
        Poll::Ready(bytes)
    }
}

#[cfg(test)]
mod raw_tests {
    use super::*;

    #[test]
    fn raw_cursor_requires_one_sid_and_a_nonnegative_cursor() {
        let sid = "00000000-0000-0000-0000-000000000001";
        let request = |target: &str| Request::new("GET", &format!("/v1/events?{target}"));
        let mut valid = request(&format!("sids={sid}:-1"));
        assert_eq!(raw_cursor(&valid), None);
        valid.headers.insert("last-event-id", " 4 ");
        assert_eq!(raw_cursor(&valid), Some((sid.into(), 4)));
        for query in [
            "".to_owned(),
            format!("sids={sid},{sid}"),
            format!("sids={sid}:bad"),
        ] {
            let mut invalid = request(&query);
            invalid.headers.insert("last-event-id", "4");
            assert_eq!(raw_cursor(&invalid), None);
        }
    }
}
