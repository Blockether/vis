//! Transport-neutral request and response types.

use crate::{coding, ports::BoxFuture};
use futures_core::Stream;
use serde::{Serialize, Serializer, ser::SerializeMap};
use serde_json::{Map, Value};
use std::{
    borrow::Cow,
    fmt,
    future::poll_fn,
    pin::Pin,
    str::FromStr,
    sync::{Arc, OnceLock},
    task::{Context, Poll},
};
use vis_codec::lock::Lock;
use vis_codec::wire::parse_json;

#[derive(Clone, Copy, Debug, Default)]
pub struct Peer {
    pub loopback: bool,
    pub jailed: bool,
}

/// Header names and values. Those that the gateway writes itself are static text.
pub type HeaderText = Cow<'static, str>;

/// The headers of a request or an answer, sorted by their lower-case name.
#[derive(Clone, Default, PartialEq, Eq)]
pub struct Headers(Vec<(HeaderText, HeaderText)>);

impl fmt::Debug for Headers {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_set()
            .entries(self.0.iter().map(|(name, _)| name))
            .finish()
    }
}

impl Headers {
    /// An answer with the CORS and cache headers fits in one block.
    const USUAL: usize = 12;

    fn find(&self, name: &str) -> Result<usize, usize> {
        self.0.binary_search_by(|(held, _)| {
            let name = name.bytes().map(|b| b.to_ascii_lowercase());
            held.bytes().cmp(name)
        })
    }

    pub fn insert(&mut self, name: impl Into<HeaderText>, value: impl Into<HeaderText>) {
        let mut name = name.into();
        let value = value.into();
        match self.find(&name) {
            Ok(at) => {
                if let Some((_, held)) = self.0.get_mut(at) {
                    *held = value;
                }
            }
            Err(at) => {
                if name.bytes().any(|b| b.is_ascii_uppercase()) {
                    name.to_mut().make_ascii_lowercase();
                }
                if self.0.capacity() == 0 {
                    self.0.reserve_exact(Self::USUAL);
                }
                self.0.insert(at, (name, value));
            }
        }
    }

    pub fn get(&self, name: &str) -> Option<&str> {
        let (_, value) = self.0.get(self.find(name).ok()?)?;
        Some(value)
    }

    pub fn remove(&mut self, name: &str) {
        if let Ok(at) = self.find(name) {
            self.0.remove(at);
        }
    }

    pub fn iter(&self) -> impl Iterator<Item = (&str, &str)> {
        self.0.iter().map(|(name, value)| (&**name, &**value))
    }
}

impl IntoIterator for Headers {
    type Item = (HeaderText, HeaderText);
    type IntoIter = std::vec::IntoIter<Self::Item>;

    fn into_iter(self) -> Self::IntoIter {
        self.0.into_iter()
    }
}

type BodyRead = Result<Vec<u8>, ApiError>;

enum InputBody {
    Absent,
    Bytes(Vec<u8>),
    Deferred(Lock<Option<BoxFuture<'static, BodyRead>>>),
    Stream(Lock<Option<BodyChunks>>),
}

pub(crate) type BodyChunks = Pin<Box<dyn Stream<Item = BodyRead> + Send>>;

struct Chunks<F>(F);

impl<F: FnMut(&mut Context<'_>) -> Poll<Option<BodyRead>> + Unpin> Stream for Chunks<F> {
    type Item = BodyRead;
    fn poll_next(mut self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<Option<Self::Item>> {
        (self.0)(cx)
    }
}

pub(crate) async fn next_chunk(stream: &mut BodyChunks) -> Option<BodyRead> {
    poll_fn(|cx| stream.as_mut().poll_next(cx)).await
}

/// Whose login the host checked for a request.
enum Login {
    Unchecked,
    Owner,
    /// The owner row of the member.
    Member(String),
}

type HostCheck =
    Arc<dyn Fn(Option<String>) -> BoxFuture<'static, Result<(), ApiError>> + Send + Sync>;
type HostPicker = Arc<
    dyn Fn(crate::services::FileCall) -> BoxFuture<'static, Result<Value, ApiError>> + Send + Sync,
>;

pub struct Request {
    pub method: String,
    pub path: String,
    pub raw_query: Option<String>,
    pub headers: Headers,
    pub peer: Peer,
    owned_stdio: bool,
    agent_session: Option<String>,
    login: Login,
    host_check: Option<HostCheck>,
    host_picker: Option<HostPicker>,
    pub(super) admission: Option<crate::Admission>,
    body: InputBody,
    gzip: bool,
    decoded: OnceLock<BodyRead>,
    json_refusal: OnceLock<ApiError>,
}

impl fmt::Debug for Request {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("Request")
            .field("method", &self.method)
            .field("headers", &self.headers)
            .field("peer", &self.peer)
            .finish_non_exhaustive()
    }
}

impl Request {
    pub fn new(method: impl Into<String>, target: &str) -> Self {
        let (path, query) = target
            .split_once('?')
            .map_or((target, None), |(p, q)| (p, Some(q.into())));
        Self {
            method: method.into(),
            path: path.into(),
            raw_query: query,
            headers: Headers::default(),
            peer: Peer::default(),
            owned_stdio: false,
            agent_session: None,
            login: Login::Unchecked,
            host_check: None,
            host_picker: None,
            admission: None,
            body: InputBody::Absent,
            gzip: false,
            decoded: OnceLock::new(),
            json_refusal: OnceLock::new(),
        }
    }

    /// Only the serving host may install these checks. Never infer them from headers.
    pub fn with_host_check(mut self, check: HostCheck) -> Self {
        self.host_check = Some(check);
        self
    }

    pub fn with_host_picker(mut self, picker: HostPicker) -> Self {
        self.host_picker = Some(picker);
        self
    }

    pub fn is_remote_host(&self) -> bool {
        self.host_check.is_some()
    }

    pub async fn check_host_folder(&self, root: Option<&str>) -> Result<(), ApiError> {
        match &self.host_check {
            Some(check) => check(root.map(str::to_owned)).await,
            None => Ok(()),
        }
    }

    pub async fn pick_host_folder(
        &self,
        call: crate::services::FileCall,
    ) -> Result<Value, ApiError> {
        let picker = self.host_picker.as_ref().ok_or_else(|| {
            ApiError::new(
                403,
                "host/folders-closed",
                "Host folders are not available.",
            )
        })?;
        picker(call).await
    }

    /// Marks a trusted in-process exchange. Never use this for socket input.
    pub fn owned_stdio(mut self) -> Self {
        self.owned_stdio = true;
        self
    }

    /// Record the host-bound session of a native agent. This grants no transport access.
    /// Never populate it from socket headers or guest input.
    pub fn with_agent_session(mut self, session: &str) -> Self {
        self.agent_session = Some(session.into());
        self
    }

    /// Record the person whose login the host checked for this request, as the owner
    /// of their rows in the store. Never populate it from socket headers.
    pub fn with_member(mut self, owner: &str) -> Self {
        self.login = Login::Member(owner.into());
        self
    }

    pub(crate) fn member(&self) -> Option<&str> {
        match &self.login {
            Login::Member(owner) => Some(owner),
            Login::Unchecked | Login::Owner => None,
        }
    }

    pub fn agent_session(&self) -> Option<&str> {
        self.agent_session.as_deref()
    }

    pub(crate) fn is_owned_stdio(&self) -> bool {
        self.owned_stdio
    }

    /// The host checked that this login belongs to the owner of the gateway.
    /// Never set it from a header.
    pub fn with_owner_login(mut self) -> Self {
        // A member never becomes the owner.
        if self.member().is_none() {
            self.login = Login::Owner;
        }
        self
    }

    pub(crate) fn is_owner_login(&self) -> bool {
        matches!(self.login, Login::Owner)
    }

    pub(super) fn can_use_lease(&self) -> bool {
        matches!(
            self.admission,
            Some(
                crate::Admission::Gateway { .. }
                    | crate::Admission::Host
                    | crate::Admission::Private
            )
        )
    }

    pub fn with_body(mut self, body: Vec<u8>) -> Self {
        self.body = InputBody::Bytes(body);
        self
    }

    /// The host supplies a reader that runs only if a handler needs the request body.
    pub fn with_body_reader(mut self, reader: BoxFuture<'static, BodyRead>) -> Self {
        self.body = InputBody::Deferred(Lock::new(Some(reader)));
        self
    }

    /// Read native body frames on demand. A limited route need not collect the
    /// rest of an upload once it has enough bytes to reject it.
    pub fn with_body_chunks(
        mut self,
        poll: impl FnMut(&mut Context<'_>) -> Poll<Option<BodyRead>> + Unpin + Send + 'static,
    ) -> Self {
        self.body = InputBody::Stream(Lock::new(Some(Box::pin(Chunks(poll)))));
        self
    }

    pub(crate) async fn body_prefix(&self, limit: usize) -> BodyRead {
        if !self.gzip
            && let InputBody::Stream(stream) = &self.body
        {
            let mut chunks = stream.lock().take().ok_or_else(body_taken)?;
            let mut bytes = Vec::new();
            while let Some(chunk) = next_chunk(&mut chunks).await {
                let chunk = chunk?;
                let room = limit - bytes.len();
                bytes.extend_from_slice(chunk.get(..room).unwrap_or(&chunk));
                if bytes.len() == limit {
                    break;
                }
            }
            return Ok(bytes);
        }
        let bytes = self.body_bytes().await?;
        Ok(bytes.iter().take(limit).copied().collect())
    }

    pub fn query_raw(&self, name: &str) -> Option<Cow<'_, str>> {
        self.raw_query
            .as_deref()?
            .split('&')
            .rev()
            .find_map(|pair| {
                let (key, value) = pair.split_once('=').unwrap_or((pair, ""));
                (decode(key, true)? == name).then_some(value)
            })
            .and_then(|value| decode(value, true))
    }

    /// The value without the white space around it. `None` when nothing is left.
    pub fn query_str(&self, name: &str) -> Option<Cow<'_, str>> {
        let value = match self.query_raw(name)? {
            Cow::Borrowed(value) => Cow::Borrowed(value.trim()),
            Cow::Owned(value) => Cow::Owned(value.trim().to_owned()),
        };
        (!value.is_empty()).then_some(value)
    }

    /// [`Self::query_str`] for a caller that keeps the text.
    pub fn query_owned(&self, name: &str) -> Option<String> {
        self.query_str(name).map(Cow::into_owned)
    }

    pub fn query<T: FromStr>(&self, name: &str) -> Option<T> {
        self.query_str(name)?.parse().ok()
    }

    pub(crate) async fn upload_prefix(&self, limit: usize) -> BodyRead {
        if !self.gzip || self.member().is_none() {
            return self.body_prefix(limit).await;
        }
        self.read_bytes(limit).await.map(<[u8]>::to_vec)
    }

    fn body_limit(&self) -> usize {
        if self.member().is_some() {
            MEMBER_BODY
        } else {
            coding::INFLATE_LIMIT
        }
    }

    /// Refuse a chunk that brings the body of a member above its limit.
    fn check_chunk(&self, held: usize, chunk: &[u8], limit: usize) -> Result<(), ApiError> {
        if self.member().is_some() && held.saturating_add(chunk.len()) > limit {
            return Err(
                ApiError::new(413, "payload-too-large", "The request body is too large.").closing(),
            );
        }
        Ok(())
    }

    pub async fn body_bytes(&self) -> Result<&[u8], ApiError> {
        self.read_bytes(self.body_limit()).await
    }

    async fn read_bytes(&self, limit: usize) -> Result<&[u8], ApiError> {
        if matches!(self.body, InputBody::Absent) {
            return if self.gzip {
                self.decoded
                    .get_or_init(|| coding::inflate(&[], limit))
                    .as_deref()
                    .map_err(Clone::clone)
            } else {
                Ok(&[])
            };
        }
        if let InputBody::Bytes(bytes) = &self.body {
            if !self.gzip {
                return Ok(bytes);
            }
            return self
                .decoded
                .get_or_init(|| coding::inflate(bytes, limit))
                .as_deref()
                .map_err(Clone::clone);
        }
        if let Some(result) = self.decoded.get() {
            return result.as_deref().map_err(Clone::clone);
        }
        let result = match &self.body {
            InputBody::Deferred(reader) => {
                let read = reader.lock().take().ok_or_else(body_taken)?;
                read.await
            }
            InputBody::Stream(stream) => {
                let mut stream = stream.lock().take().ok_or_else(body_taken)?;
                let mut bytes = Vec::new();
                while let Some(chunk) = next_chunk(&mut stream).await {
                    let chunk = chunk?;
                    self.check_chunk(bytes.len(), &chunk, limit)?;
                    bytes.extend_from_slice(&chunk);
                }
                Ok(bytes)
            }
            // The checks above return for these bodies.
            InputBody::Bytes(_) | InputBody::Absent => Ok(Vec::new()),
        }
        .and_then(|bytes| {
            if self.gzip {
                coding::inflate(&bytes, limit)
            } else {
                Ok(bytes)
            }
        });
        self.decoded
            .get_or_init(|| result)
            .as_deref()
            .map_err(Clone::clone)
    }

    pub async fn body_json(&self) -> Result<Value, ApiError> {
        let bytes = self.body_bytes().await?;
        let text = String::from_utf8_lossy(bytes);
        if bytes.len() > coding::INFLATE_LIMIT
            && text.encode_utf16().count() > coding::INFLATE_LIMIT
        {
            return Err(self
                .json_refusal
                .get_or_init(|| {
                    ApiError::new(
                        413,
                        "payload-too-large",
                        "The request body is above 67108864 characters.",
                    )
                    .closing()
                })
                .clone());
        }
        Ok(parse_json(&text).unwrap_or_default())
    }

    pub(crate) fn use_gzip(&mut self) {
        self.gzip = true;
        self.headers.remove("content-encoding");
        self.headers.remove("content-length");
    }

    pub(crate) fn coding_refusal(&self) -> Option<&ApiError> {
        self.decoded
            .get()
            .and_then(|body| body.as_ref().err())
            .or_else(|| self.json_refusal.get())
    }
}

/// The largest request body of a member, in bytes.
const MEMBER_BODY: usize = 2 * 1024 * 1024;

fn body_taken() -> ApiError {
    ApiError::new(
        500,
        "engine-error",
        "The request body is already being read.",
    )
}

/// Percent-decode one part of a target. `None` for a bad escape.
pub(crate) fn decode(value: &str, plus: bool) -> Option<Cow<'_, str>> {
    if !value.contains(['%', '+']) {
        return Some(Cow::Borrowed(value));
    }
    let mut out = Vec::with_capacity(value.len());
    let mut bytes = value.bytes();
    while let Some(b) = bytes.next() {
        match b {
            b'%' => {
                let a = char::from(bytes.next()?).to_digit(16)?;
                let b = char::from(bytes.next()?).to_digit(16)?;
                out.push((16 * a + b) as u8);
            }
            b'+' if plus => out.push(b' '),
            _ => out.push(b),
        }
    }
    Some(Cow::Owned(String::from_utf8_lossy(&out).into_owned()))
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct Unsatisfiable;

/// The byte range of a single valid request, or no range for an invalid header.
pub fn byte_range(header: &str, len: u64) -> Option<Result<(u64, u64), Unsatisfiable>> {
    let (unit, range) = header.split_once('=')?;
    if !unit.trim().eq_ignore_ascii_case("bytes") {
        return None;
    }
    let (from, to) = range.split_once('-')?;
    let number = |raw: &str| {
        let s = raw.trim();
        if s.is_empty() {
            Some(None)
        } else if s.bytes().all(|b| b.is_ascii_digit()) {
            s.parse::<i64>().ok().map(|n| Some(n as u64))
        } else {
            None
        }
    };
    let (from, to) = (number(from)?, number(to)?);
    let size = len;
    match (from, to) {
        (Some(start), Some(end)) if end < start => None,
        (Some(start), _) if start >= size => Some(Err(Unsatisfiable)),
        (Some(start), end) => Some(Ok((start, end.unwrap_or(size - 1).min(size - 1)))),
        (None, Some(0)) => Some(Err(Unsatisfiable)),
        (None, Some(_)) if size == 0 => Some(Err(Unsatisfiable)),
        (None, Some(suffix)) => Some(Ok((size.saturating_sub(suffix), len - 1))),
        _ => None,
    }
}

pub enum Body {
    Empty,
    Bytes(Vec<u8>),
    Stream(Pin<Box<dyn Stream<Item = Vec<u8>> + Send>>),
}

impl Body {
    /// A finite binary body supplied by a host on demand.
    pub fn from_poll(
        poll: impl FnMut(&mut Context<'_>) -> Poll<Option<Vec<u8>>> + Unpin + Send + 'static,
    ) -> Self {
        Self::Stream(poll_stream(poll))
    }
}

pub(crate) fn poll_stream(
    poll: impl FnMut(&mut Context<'_>) -> Poll<Option<Vec<u8>>> + Unpin + Send + 'static,
) -> Pin<Box<dyn Stream<Item = Vec<u8>> + Send>> {
    struct StreamBody<F>(F);
    impl<F: FnMut(&mut Context<'_>) -> Poll<Option<Vec<u8>>> + Unpin> Stream for StreamBody<F> {
        type Item = Vec<u8>;
        fn poll_next(mut self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<Option<Vec<u8>>> {
            (self.0)(cx)
        }
    }
    Box::pin(StreamBody(poll))
}

impl fmt::Debug for Body {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Empty => f.write_str("Empty"),
            Self::Bytes(b) => f.debug_tuple("Bytes").field(&b.len()).finish(),
            Self::Stream(_) => f.write_str("Stream"),
        }
    }
}

#[derive(Debug)]
pub struct Response {
    pub status: u16,
    pub headers: Headers,
    pub body: Body,
}

impl Response {
    pub fn empty(status: u16) -> Self {
        Self {
            status,
            headers: Headers::default(),
            body: Body::Empty,
        }
    }

    pub fn bytes(status: u16, media: impl Into<HeaderText>, bytes: Vec<u8>) -> Self {
        let mut response = Self::empty(status);
        response.headers.insert("content-type", media);
        response.body = Body::Bytes(bytes);
        response
    }

    pub fn sse(body: Body) -> Self {
        let mut response = Self::empty(200);
        for (name, value) in vis_codec::sse::HEADERS {
            response.headers.insert(name, value);
        }
        response.body = body;
        response
    }

    /// Write `value` as JSON, without a copy of it as a tree first.
    pub fn json(status: u16, value: &(impl Serialize + ?Sized)) -> Self {
        Self::written(status, value).unwrap_or_else(|error| error.response())
    }

    /// `json`, with the error of a value that JSON cannot hold.
    pub(crate) fn written(
        status: u16,
        value: &(impl Serialize + ?Sized),
    ) -> Result<Self, ApiError> {
        Ok(Self::bytes(status, "application/json", to_json(value)?))
    }
}

/// The JSON text of an answer.
pub(crate) fn to_json(value: &(impl Serialize + ?Sized)) -> Result<Vec<u8>, ApiError> {
    vis_codec::json::to_vec(value).map_err(unwritten)
}

pub(crate) fn unwritten(_: serde_json::Error) -> ApiError {
    ApiError::new(500, "internal-error", "Cannot write the response.")
}

#[derive(Clone, Debug)]
pub struct ApiError {
    pub status: u16,
    kind: &'static str,
    message: String,
    extras: Vec<(&'static str, Value)>,
    close: bool,
}

impl ApiError {
    /// The fixed name of the error, without any detail.
    pub fn kind(&self) -> &'static str {
        self.kind
    }

    pub fn new(status: u16, kind: &'static str, message: impl Into<String>) -> Self {
        Self::with_message(status, kind, message.into())
    }

    #[inline(never)]
    fn with_message(status: u16, kind: &'static str, message: String) -> Self {
        Self {
            status,
            kind,
            message,
            extras: Vec::new(),
            close: false,
        }
    }

    /// 404 `turn-not-found` for the turn `tid`.
    pub fn turn_not_found(tid: &str) -> Self {
        Self::new(404, "turn-not-found", "unknown turn").extra("turn_id", tid)
    }

    pub fn message(&self) -> &str {
        &self.message
    }

    /// No configured provider offers a model at the moment.
    pub(crate) fn is_no_provider(&self) -> bool {
        self.kind == "no-provider"
    }

    /// Use a safe message instead of the original diagnostic. Extras must also be safe.
    /// As the SDK routes do: a View refusal keeps its reason as `invalid-request`.
    pub(crate) fn sdk_view_refusal(mut self) -> Self {
        if matches!(
            self.kind,
            "vis/view-invalid-patch" | "vis/view-invalid-live-view"
        ) {
            self.kind = "invalid-request";
        }
        self
    }

    pub fn public(mut self, safe_message: impl Into<String>) -> Self {
        self.message = safe_message.into();
        self.extra("is_public", Value::Bool(true))
    }

    pub fn extra(mut self, key: &'static str, value: impl Serialize) -> Self {
        let value = serde_json::to_value(value).unwrap_or_default();
        match self.extras.iter_mut().find(|(held, _)| *held == key) {
            Some((_, held)) => *held = value,
            None => self.extras.push((key, value)),
        }
        self
    }

    fn extra_value(&self, key: &str) -> Option<&Value> {
        self.extras
            .iter()
            .find_map(|(held, value)| (*held == key).then_some(value))
    }

    /// The code of a JSON-RPC peer that refused the request.
    pub(crate) fn rpc_code(&self) -> Option<i64> {
        self.extra_value("rpc_code").and_then(Value::as_i64)
    }

    pub fn closing(mut self) -> Self {
        self.close = true;
        self
    }

    /// The type, the message and the other data, as the envelope has them.
    pub fn fields(&self) -> Map<String, Value> {
        match serde_json::to_value(Fields(self)) {
            Ok(Value::Object(fields)) => fields,
            _ => Map::new(),
        }
    }

    pub fn envelope(&self) -> Value {
        Value::Object(Map::from_iter([(
            "error".to_owned(),
            Value::Object(self.fields()),
        )]))
    }

    #[inline(never)]
    pub fn response(&self) -> Response {
        let mut response = Response::json(
            self.status,
            &Envelope {
                error: Fields(self),
            },
        );
        if self.close {
            response.headers.insert("connection", "close");
        }
        response
    }
}

/// The body of an answer that refuses a request.
#[derive(Serialize)]
struct Envelope<'a> {
    error: Fields<'a>,
}

/// The type, the message and the extras of an error. An extra with one of the first two names
/// takes its place.
struct Fields<'a>(&'a ApiError);

impl Serialize for Fields<'_> {
    fn serialize<S: Serializer>(&self, out: S) -> Result<S::Ok, S::Error> {
        let error = self.0;
        let mut map = out.serialize_map(Some(error.extras.len().saturating_add(2)))?;
        for (name, text) in [("type", error.kind), ("message", error.message.as_str())] {
            match error.extra_value(name) {
                Some(value) => map.serialize_entry(name, value)?,
                None => map.serialize_entry(name, text)?,
            }
        }
        for (name, value) in &error.extras {
            if !matches!(*name, "type" | "message") {
                map.serialize_entry(name, value)?;
            }
        }
        map.end()
    }
}
