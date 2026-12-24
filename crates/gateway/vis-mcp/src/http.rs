//! Streamable HTTP and the older SSE transport, without a second HTTP stack.

mod input;

use super::{
    Cause, Features, Rpc, WIRE_LIMIT, connect_initialized, connected, deadline, initial_request,
    initialize, invalid, limit,
    params::{Parameters, header_value},
    read_catalog,
    stateless::{self, DISCOVER, VERSION as STATELESS, probe_fallback},
};
use serde::Deserialize;
use serde_json::{Value, json};
use std::{
    borrow::Cow,
    collections::{BTreeMap, VecDeque},
    future::poll_fn,
    sync::{
        Arc,
        atomic::{AtomicBool, AtomicU64, Ordering},
    },
    task::{Poll, Waker},
};
use vis_codec::lock::Lock;
use vis_codec::sse::{Decoder, Event, Item};
use vis_contract::{
    config::McpTransport,
    foreign::{self, word},
};
use vis_gateway_core::{
    ApiError,
    mcp::{
        CallInput, Connection, Definition, fault,
        rpc::{self, Message},
    },
    ports::{Clock, Spawner},
    services::ApiFuture,
};
use vis_llm_providers::ports::{Headers, HttpPort, HttpRequest, HttpResponse, Method, header};

const PROBE_MS: u64 = 10_000;

/// Signs the DPoP proof (RFC 9449) of one request with a bound token. The
/// arguments are the method, the URL and the last nonce of the server.
pub type Prover = Arc<dyn Fn(&str, &str, Option<&str>) -> Option<String> + Send + Sync>;

/// The supplied HTTP host must not follow redirects with MCP credentials.
#[derive(Clone)]
pub struct HttpMcp {
    http: Arc<dyn HttpPort>,
    clock: Arc<dyn Clock>,
    spawner: Option<Arc<dyn Spawner>>,
    challenges: Arc<Lock<BTreeMap<String, String>>>,
}

impl std::fmt::Debug for HttpMcp {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("HttpMcp { .. }")
    }
}

impl HttpMcp {
    pub fn new(http: Arc<dyn HttpPort>, clock: Arc<dyn Clock>) -> Self {
        Self {
            http,
            clock,
            spawner: None,
            challenges: Arc::default(),
        }
    }

    /// The last `WWW-Authenticate` header that the server at `url` sent. A
    /// sign-in reads the scope and the DPoP demand of the server from it.
    pub fn challenge(&self, url: &str) -> Option<String> {
        self.challenges.lock().get(url).cloned()
    }

    fn remember(&self, url: &str, challenge: &str) {
        let mut challenges = self.challenges.lock();
        if challenge.len() <= 4096 && (challenges.len() < 64 || challenges.contains_key(url)) {
            challenges.insert(url.into(), challenge.into());
        }
    }

    pub fn with_spawner(mut self, spawner: Arc<dyn Spawner>) -> Self {
        self.spawner = Some(spawner);
        self
    }

    /// The caller resolves the definition and supplies credentials only for the
    /// configured server origin.
    pub async fn connect(&self, definition: &Definition) -> Result<Arc<dyn Connection>, ApiError> {
        self.connect_for(definition, None).await
    }

    /// Add a host-verified OAuth bearer token without changing the saved definition.
    pub async fn connect_for(
        &self,
        definition: &Definition,
        access_token: Option<&str>,
    ) -> Result<Arc<dyn Connection>, ApiError> {
        self.open(definition, access_token, None).await
    }

    /// Add a DPoP-bound token: each request has the `DPoP` scheme and a proof.
    pub async fn connect_bound(
        &self,
        definition: &Definition,
        access_token: &str,
        prover: Prover,
    ) -> Result<Arc<dyn Connection>, ApiError> {
        self.open(definition, Some(access_token), Some(prover))
            .await
    }

    async fn open(
        &self,
        definition: &Definition,
        access_token: Option<&str>,
        prover: Option<Prover>,
    ) -> Result<Arc<dyn Connection>, ApiError> {
        let spec = &definition.spec;
        let remote = spec
            .remote()
            .filter(|remote| origin(&remote.url).is_some())
            .ok_or_else(|| {
                fault(
                    400,
                    "mcp/invalid-server",
                    "MCP server URL must be an HTTP URL",
                )
            })?;
        let mut headers = headers(remote.headers.iter().flatten())?;
        let scheme = if prover.is_some() { "DPoP" } else { "Bearer" };
        if let Some(token) = access_token {
            headers.insert("authorization".into(), format!("{scheme} {token}"));
        }
        let rpc = HttpRpc {
            host: self.clone(),
            client: stateless::Client::new(self.clock.clone(), self.spawner.clone()),
            url: remote.url.clone(),
            headers,
            oauth: access_token.is_some(),
            prover,
            nonce: Lock::new(None),
            version: Lock::new(None),
            parameters: Lock::new(Parameters::default()),
            session: Lock::new(None),
            resource_metadata: Lock::new(None),
            legacy: None,
            expired: AtomicBool::new(false),
            listen_stopped: AtomicBool::new(false),
            listen_waker: Lock::new(None),
            callers: input::Active::default(),
            features: Features::new(spec, self.clock.clone()),
            id: AtomicU64::new(0),
            ms: spec.timeout_ms.unwrap_or(30_000).max(1),
        };
        match &spec.transport {
            McpTransport::StreamableHttp(remote) => {
                rpc.set_version(STATELESS);
                match rpc
                    .request(DISCOVER, json!({}), true, rpc.ms.min(PROBE_MS), None)
                    .await
                    .map(foreign::view)
                {
                    Ok(info) if stateless::supported(&info) => {
                        let catalog = read_catalog(&rpc, &info).await.map(|mut catalog| {
                            rpc.parameters.lock().admit(&mut catalog.tools);
                            catalog
                        });
                        return connected(Arc::new(rpc), catalog);
                    }
                    Err(error) if !probe_fallback(&error) => {
                        return connected(Arc::new(rpc), Err(error));
                    }
                    _ => (),
                }
                rpc.version.lock().take();
                let info = initial_request(&rpc).await;
                if let Err(first) = &info
                    && matches!(Cause::of(first).upstream_status, Some(400 | 404 | 405))
                {
                    return rpc.connect_legacy().await.map_err(|_| first.clone());
                }
                let rpc = Arc::new(rpc);
                let connection = connect_initialized(rpc.clone(), info).await?;
                if remote.listen != Some(false)
                    && !connection.catalog().needs_auth
                    && let Some(spawner) = &self.spawner
                {
                    spawner.spawn(Box::pin(async move { rpc.listen().await }));
                }
                Ok(connection)
            }
            McpTransport::Sse(_) => rpc.connect_legacy().await,
            McpTransport::Stdio(_) => Err(fault(
                400,
                "mcp/invalid-server",
                "Expected an MCP HTTP transport",
            )),
        }
    }
}

impl HttpRpc {
    /// The headers that tell a stateless server what the call is for.
    fn annotate(&self, method: &str, params: &Value) -> Headers {
        #[derive(Default, Deserialize)]
        #[serde(default)]
        struct Target<'a> {
            #[serde(borrow, deserialize_with = "word")]
            name: Option<Cow<'a, str>>,
            #[serde(borrow, deserialize_with = "word")]
            uri: Option<Cow<'a, str>>,
        }
        let mut headers = Headers::from([("mcp-method".into(), method.into())]);
        let target: Target<'_> = foreign::view(params);
        let target = match method {
            "tools/call" | "prompts/get" => target.name,
            "resources/read" => target.uri,
            _ => None,
        };
        if let Some(target) = target {
            headers.insert("mcp-name".into(), header_value(&target));
            if method == "tools/call" {
                self.parameters.lock().write(&target, params, &mut headers);
            }
        }
        headers
    }
}

fn metadata_hint(mut params: &str) -> Option<String> {
    if params.len() > 4096 {
        return None;
    }
    while !params.is_empty() {
        let (key, remainder) = params.trim_start().split_once('=')?;
        let remainder = remainder.trim_start();
        let (value, rest) = if let Some(quoted) = remainder.strip_prefix('"') {
            let (value, tail) = quoted.split_once('"')?;
            if value.contains('\\') || tail.trim_start().starts_with(|ch| ch != ',') {
                return None;
            }
            (
                value,
                tail.trim_start().strip_prefix(',').unwrap_or_default(),
            )
        } else {
            remainder.split_once(',').unwrap_or((remainder, ""))
        };
        if key.trim_end().eq_ignore_ascii_case("resource_metadata") {
            return Some(value.trim().into());
        }
        params = rest;
    }
    None
}

struct AuthNeeded(vis_gateway_core::mcp::Catalog, Option<String>);
impl Connection for AuthNeeded {
    fn catalog(&self) -> &vis_gateway_core::mcp::Catalog {
        &self.0
    }
    fn resource_metadata(&self) -> Option<String> {
        self.1.clone()
    }
    fn call<'a>(&'a self, _: &'a str, _: Value) -> ApiFuture<'a, Value> {
        Box::pin(async { Err(auth()) })
    }
}

impl AuthNeeded {
    fn new(metadata: Option<String>) -> Self {
        Self(
            vis_gateway_core::mcp::Catalog {
                needs_auth: true,
                ..vis_gateway_core::mcp::Catalog::default()
            },
            metadata,
        )
    }
}

struct HttpRpc {
    host: HttpMcp,
    client: stateless::Client,
    url: String,
    headers: Headers,
    oauth: bool,
    prover: Option<Prover>,
    nonce: Lock<Option<String>>,
    version: Lock<Option<String>>,
    parameters: Lock<Parameters>,
    session: Lock<Option<String>>,
    resource_metadata: Lock<Option<String>>,
    legacy: Option<Lock<Pipe>>,
    expired: AtomicBool,
    listen_stopped: AtomicBool,
    listen_waker: Lock<Option<Waker>>,
    callers: input::Active,
    features: Arc<Features>,
    id: AtomicU64,
    ms: u64,
}

struct Legacy {
    endpoint: String,
    events: Events,
}

/// The older SSE transport carries one call at a time.
enum Pipe {
    Free(Box<Legacy>),
    Busy,
    Closed,
}

impl Rpc for HttpRpc {
    fn features(&self) -> &Features {
        &self.features
    }
    fn resource_metadata(&self) -> Option<String> {
        self.resource_metadata.lock().clone()
    }
    fn is_closed(&self) -> bool {
        self.expired.load(Ordering::SeqCst)
            || self
                .legacy
                .as_ref()
                .is_some_and(|pipe| matches!(*pipe.lock(), Pipe::Closed))
    }
    fn send<'a>(&'a self, method: &'a str, params: Value, answer: bool) -> ApiFuture<'a, Value> {
        self.request(method, params, answer, self.ms, None)
    }
    fn send_with_input<'a>(
        &'a self,
        method: &'a str,
        params: Value,
        input: Option<&'a dyn CallInput>,
    ) -> ApiFuture<'a, Value> {
        self.request(method, params, true, self.ms, input)
    }
    fn stateless(&self) -> Option<&stateless::Client> {
        self.stateless().then_some(&self.client)
    }
    fn stop_listener(&self) {
        self.listen_stopped.store(true, Ordering::SeqCst);
        let waker = self.listen_waker.lock().take();
        if let Some(waker) = waker {
            waker.wake();
        }
    }
    fn close(&self) -> ApiFuture<'_, ()> {
        Box::pin(async move {
            self.stop_listener();
            if self.expired.swap(true, Ordering::SeqCst)
                || self.legacy.is_some()
                || self.session.lock().is_none()
            {
                return Ok(());
            }
            // Some servers refuse DELETE. Local retirement does not depend on the response.
            let _ = deadline(
                &*self.host.clock,
                self.ms.min(2000),
                self.send(Method::Delete, self.url.clone(), None),
            )
            .await;
            Ok(())
        })
    }
    fn set_version(&self, version: &str) {
        *self.version.lock() = Some(version.into());
    }
}

impl HttpRpc {
    fn stateless(&self) -> bool {
        self.version.lock().as_deref() == Some(STATELESS)
    }

    fn request<'a>(
        &'a self,
        method: &'a str,
        params: Value,
        answer: bool,
        ms: u64,
        input: Option<&'a dyn CallInput>,
    ) -> ApiFuture<'a, Value> {
        Box::pin(async move {
            if self.expired.load(Ordering::SeqCst) {
                return Err(fault(503, "mcp/unavailable", "MCP connection closed."));
            }
            let is_stateless = self.stateless();
            let headers = if is_stateless {
                self.annotate(method, &params)
            } else {
                Headers::new()
            };
            let (id, frame) = crate::frame(
                &self.id,
                is_stateless.then_some(&*self.features),
                method,
                params,
                answer,
            )?;
            let work = async {
                let inbox = input.map(|_| {
                    let inbox = Arc::new(input::Inbox::default());
                    self.callers.register(&inbox);
                    inbox
                });
                let mut exchange =
                    std::pin::pin!(self.exchange(id, frame, headers, inbox.as_deref()));
                if let Some((inbox, input)) = inbox.as_deref().zip(input) {
                    let mut answers = std::pin::pin!(self.answer_inputs(inbox, input));
                    poll_fn(|cx| match exchange.as_mut().poll(cx) {
                        Poll::Ready(value) => Poll::Ready(value),
                        Poll::Pending => answers.as_mut().poll(cx),
                    })
                    .await
                } else {
                    exchange.await
                }
            };
            deadline(&*self.host.clock, ms, Box::pin(work)).await
        })
    }

    async fn connect_legacy(mut self) -> Result<Arc<dyn Connection>, ApiError> {
        match deadline(&*self.host.clock, self.ms, Box::pin(self.open_legacy())).await {
            Ok(legacy) => self.legacy = Some(Lock::new(Pipe::Free(Box::new(legacy)))),
            Err(e) if e.status == 401 => {
                return Ok(Arc::new(AuthNeeded::new(
                    self.resource_metadata.into_inner(),
                )));
            }
            Err(e) => return Err(e),
        }
        initialize(Arc::new(self)).await
    }

    fn send(
        &self,
        method: Method,
        url: String,
        frame: Option<Value>,
    ) -> ApiFuture<'_, HttpResponse> {
        self.send_with(method, url, frame, Headers::new())
    }

    fn send_with(
        &self,
        method: Method,
        url: String,
        frame: Option<Value>,
        more: Headers,
    ) -> ApiFuture<'_, HttpResponse> {
        Box::pin(async move {
            let mut headers = self.headers.clone();
            headers.extend(more);
            let mut body = Vec::new();
            headers.insert(
                "accept".into(),
                if frame.is_some() {
                    "application/json, text/event-stream"
                } else {
                    "text/event-stream"
                }
                .into(),
            );
            if let Some(frame) = frame {
                headers.insert("content-type".into(), "application/json".into());
                body = vis_codec::wire::ordered_json_str(&frame).into_bytes();
                if body.len() > WIRE_LIMIT {
                    return Err(limit());
                }
            }
            if let Some(version) = &*self.version.lock() {
                headers.insert("mcp-protocol-version".into(), version.clone());
            }
            if let Some(id) = &*self.session.lock() {
                headers.insert("mcp-session-id".into(), id.clone());
            }
            let again = self
                .prover
                .as_ref()
                .map(|_| (headers.clone(), body.clone()));
            let first = self.deliver(method, &url, headers, body).await?;
            let response = match again {
                // One refusal for a missing nonce goes again with the new nonce (RFC 9449 section 9).
                Some((headers, body)) if self.nonce_refusal(&first) => {
                    first.abort.abort();
                    self.deliver(method, &url, headers, body).await?
                }
                _ => first,
            };
            if (200..300).contains(&response.status) {
                return Ok(response);
            }
            let status = response.status;
            if method != Method::Get
                && ((status == 404 && self.session.lock().is_some())
                    || (status == 401 && self.oauth))
            {
                self.expired.store(true, Ordering::SeqCst);
            }
            let challenge = header(&response.headers, "www-authenticate")
                .map(|value| {
                    value
                        .split_once(|ch: char| ch.is_ascii_whitespace())
                        .unwrap_or((value, ""))
                })
                .filter(|(scheme, _)| scheme.eq_ignore_ascii_case("bearer"))
                .map(|(_, parameters)| parameters);
            response.abort.abort();
            let bearer = !self.headers.contains_key("authorization") && challenge.is_some();
            let scope = missing_scope(status, &response.headers);
            if status == 401 && (bearer || self.oauth) {
                *self.resource_metadata.lock() = challenge.and_then(metadata_hint);
                Err(auth())
            } else if let Some(grant) = scope {
                // A new sign-in asks for the scope of this challenge (step-up).
                Err(fault(
                    400,
                    "mcp/http-error",
                    format!("MCP server refused the call: the sign-in does not grant {grant}. Sign in again."),
                )
                .extra("upstream_status", status))
            } else {
                Err(fault(
                    400,
                    "mcp/http-error",
                    format!("MCP server returned HTTP {status}"),
                )
                .extra("upstream_status", status))
            }
        })
    }

    /// Send one request. A bound token adds its proof with the last nonce.
    async fn deliver(
        &self,
        method: Method,
        url: &str,
        mut headers: Headers,
        body: Vec<u8>,
    ) -> Result<HttpResponse, ApiError> {
        if let Some(prover) = &self.prover {
            let nonce = self.nonce.lock().clone();
            let proof = prover(method_name(method), url, nonce.as_deref()).ok_or_else(transport)?;
            headers.insert("dpop".into(), proof);
        }
        let response = self
            .host
            .http
            .send(HttpRequest {
                method,
                url: url.into(),
                headers,
                body,
            })
            .await
            .map_err(|_| transport())?;
        if let Some(nonce) = header(&response.headers, "dpop-nonce").filter(|n| valid_nonce(n)) {
            *self.nonce.lock() = Some(nonce.into());
        }
        let challenge = header(&response.headers, "www-authenticate");
        if let Some(challenge) = challenge.filter(|_| !(200..300).contains(&response.status)) {
            self.host.remember(&self.url, challenge);
        }
        Ok(response)
    }

    fn nonce_refusal(&self, response: &HttpResponse) -> bool {
        response.status == 401
            && self.prover.is_some()
            && header(&response.headers, "www-authenticate")
                .is_some_and(|c| c.contains("use_dpop_nonce"))
    }

    async fn open_legacy(&self) -> Result<Legacy, ApiError> {
        let response = self.send(Method::Get, self.url.clone(), None).await?;
        if content_type(&response) != "text/event-stream" {
            return Err(invalid());
        }
        let mut events = Events::new(response);
        loop {
            let event = events.next().await?.ok_or_else(invalid)?;
            if event.event == "endpoint" {
                let endpoint = loopback_endpoint(&self.url, &event.data)
                    .filter(|endpoint| {
                        !self.oauth || endpoint.split('?').next() == self.url.split('?').next()
                    })
                    .ok_or_else(|| {
                        fault(
                            400,
                            "mcp/invalid-server",
                            "MCP SSE endpoint must use the configured origin",
                        )
                    })?;
                return Ok(Legacy { endpoint, events });
            }
        }
    }

    async fn listen(&self) {
        let mut work = std::pin::pin!(self.listen_events());
        poll_fn(|cx| {
            // Register first: a stop after the check then wakes this task.
            *self.listen_waker.lock() = Some(cx.waker().clone());
            if self.listen_stopped.load(Ordering::SeqCst) {
                return Poll::Ready(());
            }
            work.as_mut().poll(cx).map(|_| ())
        })
        .await;
        self.listen_waker.lock().take();
    }

    async fn get_stream(&self, cursor: &Cursor) -> Result<HttpResponse, ApiError> {
        let mut headers = Headers::new();
        if !cursor.id.is_empty() {
            headers.insert("last-event-id".into(), cursor.id.clone());
        }
        deadline(
            &*self.host.clock,
            self.ms,
            self.send_with(Method::Get, self.url.clone(), None, headers),
        )
        .await
    }

    async fn listen_events(&self) -> Result<(), ApiError> {
        let mut cursor = Cursor::default();
        let mut backoff = 1000;
        while !self.expired.load(Ordering::SeqCst) {
            match self.get_stream(&cursor).await {
                Ok(response) if content_type(&response) == "text/event-stream" => {
                    let mut events = cursor.start(response);
                    while let Ok(Some(message)) = events.message().await {
                        if !self.callers.deliver(&self.url, &message, &self.features) {
                            let _ = self.incoming(&self.url, message, None).await;
                        }
                    }
                    cursor.update(&events)?;
                    backoff = 1000;
                    self.host.clock.sleep(cursor.delay()).await;
                }
                Err(error)
                    if Cause::of(&error).upstream_status.is_some_and(|status| {
                        matches!(status, 400..=499) && !matches!(status, 401 | 408 | 429)
                    }) =>
                {
                    return Err(error);
                }
                result => {
                    if let Ok(response) = result {
                        response.abort.abort();
                    }
                    self.host.clock.sleep(backoff).await;
                    backoff = (2 * backoff).min(30_000);
                }
            }
        }
        Ok(())
    }

    async fn answer_stream(
        &self,
        id: u64,
        mut response: HttpResponse,
        inbox: Option<&input::Inbox>,
    ) -> Result<Value, ApiError> {
        let mut cursor = Cursor::default();
        loop {
            let mut events = cursor.start(response);
            let reply = events.answer(id, self, &self.url, inbox).await;
            if let Ok(Some(reply)) = reply {
                return Ok(reply);
            }
            cursor.update(&events)?;
            // Do not POST a call twice. Only a cursor on its own stream can resume it.
            let can_resume = !self.stateless() && !cursor.id.is_empty();
            if !can_resume || (reply.is_err() && !events.is_cut) {
                return Err(reply.err().unwrap_or_else(invalid));
            }
            drop(events);
            response = self.reopen(&cursor).await?;
        }
    }

    /// Continue a stream after its last event. The server or the network can need a moment.
    async fn reopen(&self, cursor: &Cursor) -> Result<HttpResponse, ApiError> {
        let mut delay = cursor.delay();
        let mut tries = 1..=REOPENS;
        loop {
            self.host.clock.sleep(delay).await;
            tries.next();
            match self.get_stream(cursor).await {
                Ok(response)
                    if response.status == 200 && content_type(&response) == "text/event-stream" =>
                {
                    return Ok(response);
                }
                Ok(response) => {
                    response.abort.abort();
                    return Err(invalid());
                }
                Err(error) if tries.is_empty() || !can_pass(&error) => return Err(error),
                Err(_) => delay = delay.saturating_mul(2).min(30_000),
            }
        }
    }

    fn reply_to_server<'a>(&'a self, endpoint: &'a str, reply: Value) -> ApiFuture<'a, ()> {
        Box::pin(async move {
            let response = self
                .send(Method::Post, endpoint.to_owned(), Some(reply))
                .await?;
            response.abort.abort();
            if response.status != 202 {
                return Err(invalid());
            }
            Ok(())
        })
    }

    async fn exchange(
        &self,
        id: Option<u64>,
        frame: Value,
        headers: Headers,
        inbox: Option<&input::Inbox>,
    ) -> Result<Value, ApiError> {
        if let Some(pipe) = &self.legacy {
            let mut lease = PipeLease::take(pipe)?;
            let Some(peer) = lease.peer.as_mut() else {
                return Err(invalid());
            };
            let response = self
                .send(Method::Post, peer.endpoint.clone(), Some(frame))
                .await?;
            if response.status != 202 {
                return Err(invalid());
            }
            response.abort.abort();
            let result = if let Some(id) = id {
                peer.events
                    .answer(id, self, &peer.endpoint, inbox)
                    .await
                    .and_then(|reply| reply.ok_or_else(invalid))
            } else {
                Ok(Value::Null)
            };
            lease.is_reusable = result.is_ok()
                || result
                    .as_ref()
                    .is_err_and(|e| Cause::of(e).rpc_code.is_some());
            return result;
        }
        let mut response = self
            .send_with(Method::Post, self.url.clone(), Some(frame), headers)
            .await?;
        if let Some(session) =
            header(&response.headers, "mcp-session-id").filter(|_| !self.stateless())
        {
            if !session.bytes().all(|b| (0x21..=0x7e).contains(&b))
                || session.is_empty()
                || session.len() > 4096
            {
                return Err(invalid());
            }
            let mut old = self.session.lock();
            if old.as_deref().is_some_and(|value| value != session) {
                return Err(invalid());
            }
            *old = Some(session.into());
        }
        let Some(id) = id else {
            response.abort.abort();
            return Ok(Value::Null);
        };
        match content_type(&response) {
            "text/event-stream" => self.answer_stream(id, response, inbox).await,
            "application/json" => {
                let mut bytes = Vec::new();
                while let Some(chunk) = next(&mut response).await? {
                    if chunk.len() > WIRE_LIMIT - bytes.len() {
                        response.abort.abort();
                        return Err(limit());
                    }
                    bytes.extend(chunk);
                }
                rpc::decode(std::str::from_utf8(&bytes).map_err(|_| invalid())?, id)
            }
            _ => Err(invalid()),
        }
    }
}

struct PipeLease<'a> {
    pipe: &'a Lock<Pipe>,
    peer: Option<Box<Legacy>>,
    is_reusable: bool,
}

impl<'a> PipeLease<'a> {
    fn take(pipe: &'a Lock<Pipe>) -> Result<Self, ApiError> {
        let mut state = pipe.lock();
        match std::mem::replace(&mut *state, Pipe::Busy) {
            Pipe::Free(peer) => Ok(Self {
                pipe,
                peer: Some(peer),
                is_reusable: false,
            }),
            other @ (Pipe::Busy | Pipe::Closed) => {
                *state = other;
                Err(fault(
                    503,
                    "mcp/unavailable",
                    "MCP SSE transport is busy or closed",
                ))
            }
        }
    }
}

impl Drop for PipeLease<'_> {
    fn drop(&mut self) {
        self.pipe.set(match self.peer.take() {
            Some(peer) if self.is_reusable => Pipe::Free(peer),
            _ => Pipe::Closed,
        });
    }
}

/// Tries to continue one broken stream, before its call fails.
const REOPENS: u32 = 4;

#[derive(Default)]
struct Cursor {
    id: String,
    retry: Option<u64>,
}

impl Cursor {
    fn delay(&self) -> u64 {
        self.retry.unwrap_or(1000)
    }

    fn start(&self, response: HttpResponse) -> Events {
        let mut events = Events::new(response);
        events.decoder.resume_from(&self.id);
        events
    }

    fn update(&mut self, events: &Events) -> Result<(), ApiError> {
        let id = events.decoder.last_id();
        if id.len() > 4096 || id.bytes().any(|b| b.is_ascii_control()) {
            return Err(invalid());
        }
        self.id.clear();
        self.id.push_str(id);
        self.retry = events.retry.or(self.retry);
        Ok(())
    }
}

struct Events {
    response: HttpResponse,
    decoder: Decoder,
    pending: VecDeque<Event>,
    retry: Option<u64>,
    /// The connection broke before the server ended the stream.
    is_cut: bool,
}

impl Events {
    fn new(response: HttpResponse) -> Self {
        Self {
            response,
            decoder: Decoder::new(WIRE_LIMIT),
            pending: VecDeque::new(),
            retry: None,
            is_cut: false,
        }
    }
    async fn next(&mut self) -> Result<Option<Event>, ApiError> {
        loop {
            if let Some(event) = self.pending.pop_front() {
                return Ok(Some(event));
            }
            let chunk = next(&mut self.response).await;
            self.is_cut = chunk.is_err();
            let Some(chunk) = chunk? else {
                return Ok(None);
            };
            if chunk.len() > WIRE_LIMIT {
                return Err(limit());
            }
            for item in self.decoder.push(&chunk).map_err(|_| limit())? {
                match item {
                    Item::Event(event) => self.pending.push_back(event),
                    Item::Retry(ms) => self.retry = Some(ms.clamp(1, 30_000)),
                    Item::Comment(_) => (),
                }
            }
        }
    }

    async fn message(&mut self) -> Result<Option<Message>, ApiError> {
        while let Some(event) = self.next().await? {
            if event.event == "message"
                && let Some(message) = Message::parse(&event.data)
            {
                return Ok(Some(message));
            }
        }
        Ok(None)
    }

    async fn answer(
        &mut self,
        id: u64,
        rpc: &HttpRpc,
        endpoint: &str,
        inbox: Option<&input::Inbox>,
    ) -> Result<Option<Value>, ApiError> {
        while let Some(message) = self.message().await? {
            if message.answers() == Some(id) {
                return message.result(id).map(Some);
            }
            if !rpc.stateless() {
                rpc.incoming(endpoint, message, inbox).await?;
            }
        }
        Ok(None)
    }
}
impl Drop for Events {
    fn drop(&mut self) {
        self.response.abort.abort();
    }
}

async fn next(response: &mut HttpResponse) -> Result<Option<Vec<u8>>, ApiError> {
    poll_fn(|cx| response.chunks.as_mut().poll_chunk(cx))
        .await
        .transpose()
        .map_err(|_| transport())
}

fn valid_nonce(nonce: &str) -> bool {
    !nonce.is_empty() && nonce.len() <= 1024 && nonce.bytes().all(|b| (0x21..=0x7e).contains(&b))
}

/// What a 403 `insufficient_scope` challenge says that the sign-in lacks.
fn missing_scope(status: u16, headers: &Headers) -> Option<String> {
    let challenge = header(headers, "www-authenticate").filter(|_| status == 403)?;
    if crate::challenge_param(challenge, "error").as_deref() != Some("insufficient_scope") {
        return None;
    }
    Some(crate::challenge_param(challenge, "scope").map_or_else(
        || "enough access".into(),
        |scope| format!("the scope '{scope}'"),
    ))
}

fn method_name(method: Method) -> &'static str {
    match method {
        Method::Get => "GET",
        Method::Post => "POST",
        Method::Delete => "DELETE",
        Method::Put => "PUT",
        Method::Patch => "PATCH",
    }
}

/// The same request can work later: the connection failed, or the server is busy.
fn can_pass(error: &ApiError) -> bool {
    let cause = Cause::of(error);
    match cause.upstream_status {
        Some(status) => matches!(status, 408 | 429 | 500..=599),
        None => cause.kind.as_deref() == Some("http-error"),
    }
}

fn auth() -> ApiError {
    fault(401, "mcp/oauth-required", "MCP server requires sign-in")
}
fn transport() -> ApiError {
    fault(400, "mcp/http-error", "MCP HTTP transport is unavailable")
}
fn content_type(response: &HttpResponse) -> &str {
    header(&response.headers, "content-type")
        .unwrap_or("")
        .split(';')
        .next()
        .unwrap_or("")
        .trim()
}

fn headers<'a>(input: impl Iterator<Item = (&'a String, &'a String)>) -> Result<Headers, ApiError> {
    let mut out = Headers::new();
    for (name, value) in input {
        let name = name.to_ascii_lowercase();
        let invalid_header = || {
            fault(
                400,
                "mcp/invalid-server",
                "MCP server has an invalid request header",
            )
        };
        if name.is_empty()
            || !name
                .bytes()
                .all(|b| b.is_ascii_alphanumeric() || b"!#$%&'*+-.^_`|~".contains(&b))
            || value.bytes().any(|b| b < 0x20 && b != b'\t' || b == 0x7f)
            || matches!(
                name.as_str(),
                "host"
                    | "connection"
                    | "upgrade"
                    | "content-length"
                    | "transfer-encoding"
                    | "mcp-session-id"
                    | "mcp-protocol-version"
                    | "proxy-authorization"
            )
            || out.insert(name, value.clone()).is_some()
        {
            return Err(invalid_header());
        }
    }
    Ok(out)
}

fn origin(url: &str) -> Option<&str> {
    if url
        .bytes()
        .any(|b| b.is_ascii_whitespace() || b.is_ascii_control() || matches!(b, b'\\' | b'#'))
    {
        return None;
    }
    let (scheme, rest) = url.split_once("://")?;
    if !matches!(scheme, "http" | "https") {
        return None;
    }
    let authority = rest.split(['/', '?']).next()?;
    if authority.is_empty() || authority.contains(['@', '%']) {
        return None;
    }
    url.get(..scheme.len() + 3 + authority.len())
}

fn loopback_endpoint(base: &str, endpoint: &str) -> Option<String> {
    let own = origin(base)?;
    if endpoint.starts_with('/') && !endpoint.starts_with("//") {
        let resolved = format!("{own}{endpoint}");
        return origin(&resolved).map(|_| resolved.clone());
    }
    origin(endpoint)
        .filter(|other| other.eq_ignore_ascii_case(own))
        .map(|_| endpoint.into())
}
