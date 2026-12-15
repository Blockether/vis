//! Hyper front: one HTTP/1.1 request becomes one core request, and the core's
//! answer becomes the reply.

use bytes::Bytes;
use http_body_util::Full;
use hyper::body::Incoming;
use hyper::header::{HeaderName, HeaderValue};
use hyper::server::conn::http1;
use hyper::service::service_fn;
use hyper::{Request as WireRequest, Response as WireResponse, StatusCode};
use hyper_util::rt::{TokioIo, TokioTimer};
use serde_json::json;
use std::convert::Infallible;
use std::fmt;
use std::io;
use std::net::SocketAddr;
use std::rc::Rc;
use std::time::{Duration, SystemTime, UNIX_EPOCH};
use tokio::net::{TcpListener, TcpStream};
use vis_relay_core::{Relay, Request, Response};

use crate::config::{Settings, Setup};
use crate::limits::RateLimits;
use crate::native::{NativeHost, client};

/// One request may not hold a connection longer than this. It bounds a slow body
/// and a provider that never answers, and sits well above the slowest provider
/// round trip the core allows itself.
const REQUEST_TIMEOUT: Duration = Duration::from_secs(30);
/// A header block bigger than this is refused before it is parsed.
const MAX_HEADER_BYTES: usize = 32 * 1024;
/// A client that cannot finish its headers in this long is gone.
const HEADER_TIMEOUT: Duration = Duration::from_secs(10);

/// The relay: settings decided at start, the core, and the two things every
/// request shares — the counters and the HTTPS client.
pub struct RelayServer {
    settings: Settings,
    relay: Relay,
    limits: Rc<RateLimits>,
    client: reqwest::Client,
}

impl fmt::Debug for RelayServer {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter
            .debug_struct("RelayServer")
            .field("settings", &self.settings)
            .finish_non_exhaustive()
    }
}

impl RelayServer {
    pub fn new(settings: Settings) -> Result<Self, Setup> {
        let client = client().map_err(Setup::Client)?;
        let limits = Rc::new(RateLimits::new());
        Ok(Self {
            settings,
            relay: Relay::default(),
            limits,
            client,
        })
    }

    pub fn settings(&self) -> &Settings {
        &self.settings
    }

    /// Listen on `RELAY_BIND` and serve until the listener fails. Run it on a
    /// current-thread runtime inside a `LocalSet`; [`run`] does that.
    pub async fn serve(self: Rc<Self>) -> io::Result<()> {
        let listener = TcpListener::bind(self.settings.bind()).await?;
        self.serve_on(listener).await
    }

    /// Serve on a listener the caller opened, which lets a supervisor bind the
    /// socket itself and a test take an ephemeral port.
    pub async fn serve_on(self: Rc<Self>, listener: TcpListener) -> io::Result<()> {
        loop {
            let (stream, peer) = listener.accept().await?;
            let server = Rc::clone(&self);
            tokio::task::spawn_local(async move {
                connection(server, stream, peer).await.unwrap_or_default();
            });
        }
    }
}

/// Serve the environment on a current-thread runtime with a `LocalSet`: the core
/// is not `Send` on purpose, so it never moves off this thread.
pub fn run() -> io::Result<()> {
    let settings = Settings::from_env().map_err(io::Error::other)?;
    let server = Rc::new(RelayServer::new(settings).map_err(io::Error::other)?);
    let runtime = tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()?;
    tokio::task::LocalSet::new().block_on(&runtime, server.serve())
}

async fn connection(
    server: Rc<RelayServer>,
    stream: TcpStream,
    peer: SocketAddr,
) -> io::Result<()> {
    let service = service_fn(move |request| {
        let server = Rc::clone(&server);
        async move { Ok::<_, Infallible>(answer(&server, request, peer).await) }
    });
    http1::Builder::new()
        .timer(TokioTimer::new())
        .header_read_timeout(HEADER_TIMEOUT)
        .max_buf_size(MAX_HEADER_BYTES)
        .serve_connection(TokioIo::new(stream), service)
        .await
        .map_err(io::Error::other)
}

/// Hand one request to the core under the request budget, then write its answer.
async fn answer(
    server: &RelayServer,
    request: WireRequest<Incoming>,
    peer: SocketAddr,
) -> WireResponse<Full<Bytes>> {
    let described = describe(&request, peer, &server.settings);
    let mut host = NativeHost::new(
        request.into_body(),
        Rc::clone(&server.limits),
        server.client.clone(),
    );
    let budget = tokio::time::timeout(
        REQUEST_TIMEOUT,
        server
            .relay
            .handle(described, server.settings.config(), &mut host),
    );
    reply(&budget.await.unwrap_or_else(|_| timed_out()))
}

/// The core sees an origin from `RELAY_ORIGIN` and an address from the socket,
/// never a header. `Host`, `X-Forwarded-For` and `CF-Connecting-IP` are all the
/// caller's own words on a relay that terminates its own TLS, so trusting one
/// would let a caller pick its rate-limit bucket and the `relay_url` a grant
/// carries. An untrusted proxy in front therefore shares one bucket: bind
/// loopback, or put the relay behind a proxy that is the caller's own.
fn describe<B>(request: &WireRequest<B>, peer: SocketAddr, settings: &Settings) -> Request {
    Request {
        method: request.method().as_str().to_owned(),
        path: request.uri().path().to_owned(),
        origin: settings.origin().to_owned(),
        address: peer.ip().to_string(),
        authorization: header(request, "authorization"),
        length: header(request, "content-length").parse::<u64>().ok(),
        now: now_ms(),
    }
}

fn header<B>(request: &WireRequest<B>, name: &str) -> String {
    request
        .headers()
        .get(name)
        .and_then(|value| value.to_str().ok())
        .unwrap_or_default()
        .trim()
        .to_owned()
}

/// Milliseconds since the epoch, which is the clock a grant's expiry is written
/// against and the one the Worker's `Date.now()` was.
pub(crate) fn now_ms() -> u64 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .ok()
        .and_then(|since| u64::try_from(since.as_millis()).ok())
        .unwrap_or_default()
}

/// Write a core answer. The headers come from the core, so a client parses one
/// set whatever the status, and a 204 carries no body at all.
fn reply(answer: &Response) -> WireResponse<Full<Bytes>> {
    let status = StatusCode::from_u16(answer.status).unwrap_or(StatusCode::INTERNAL_SERVER_ERROR);
    let body = match answer.status {
        204 => Bytes::new(),
        _ => Bytes::from(answer.body.to_string()),
    };
    let mut response = WireResponse::new(Full::new(body));
    *response.status_mut() = status;
    for (name, value) in answer.headers() {
        let Ok(name) = HeaderName::from_bytes(name.as_bytes()) else {
            continue;
        };
        let Ok(value) = HeaderValue::from_str(value) else {
            continue;
        };
        response.headers_mut().insert(name, value);
    }
    response
}

/// The core had no time to answer. The envelope is the core's own, so a caller
/// reads one shape either way; `503` is what a gateway retries on.
fn timed_out() -> Response {
    Response {
        status: 503,
        body: json!({
            "error": { "code": "relay_timeout", "message": "the relay did not answer in time" }
        }),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::config::settings;

    fn wire(method: &str, uri: &str, headers: &[(&str, &str)]) -> WireRequest<Full<Bytes>> {
        let mut builder = WireRequest::builder().method(method).uri(uri);
        for (name, value) in headers {
            builder = builder.header(*name, *value);
        }
        builder.body(Full::new(Bytes::new())).unwrap()
    }

    fn peer() -> SocketAddr {
        "203.0.113.7:51000".parse().unwrap()
    }

    #[test]
    fn the_origin_is_the_configured_one_and_never_the_host_header() {
        let settings = settings("https://relay.example");
        let request = wire(
            "POST",
            "http://evil.example/v1/push",
            &[("host", "evil.example")],
        );
        let described = describe(&request, peer(), &settings);
        assert_eq!(described.origin, "https://relay.example");
        assert_eq!(described.path, "/v1/push");
        assert_eq!(described.method, "POST");
    }

    #[test]
    fn the_address_is_the_socket_and_not_a_proxy_header() {
        let settings = settings("https://relay.example");
        let request = wire(
            "POST",
            "https://relay.example/v1/push",
            &[
                ("x-forwarded-for", "198.51.100.9"),
                ("cf-connecting-ip", "198.51.100.10"),
                ("x-real-ip", "198.51.100.11"),
            ],
        );
        assert_eq!(describe(&request, peer(), &settings).address, "203.0.113.7");
    }

    #[test]
    fn a_bearer_header_and_a_declared_length_are_passed_on() {
        let settings = settings("https://relay.example");
        let request = wire(
            "POST",
            "https://relay.example/v1/push",
            &[
                ("authorization", "  Bearer grant-token "),
                ("content-length", "1234"),
            ],
        );
        let described = describe(&request, peer(), &settings);
        assert_eq!(described.authorization, "Bearer grant-token");
        assert_eq!(described.length, Some(1234));
        assert!(described.now > 0);
    }

    #[test]
    fn a_missing_or_broken_length_is_absent() {
        let settings = settings("https://relay.example");
        let request = wire(
            "GET",
            "https://relay.example/healthz",
            &[("content-length", "abc")],
        );
        assert_eq!(describe(&request, peer(), &settings).length, None);
    }

    #[test]
    fn a_json_answer_carries_the_core_headers() {
        let answer = Response {
            status: 200,
            body: json!({ "is_ok": true }),
        };
        let written = reply(&answer);
        assert_eq!(written.status(), StatusCode::OK);
        assert_eq!(
            written.headers()["content-type"],
            "application/json; charset=utf-8"
        );
        assert_eq!(written.headers()["cache-control"], "no-store");
        assert_eq!(written.headers()["access-control-allow-origin"], "*");
    }

    #[test]
    fn a_no_content_answer_has_no_body_and_a_preflight_header() {
        let answer = Response {
            status: 204,
            body: json!(null),
        };
        let written = reply(&answer);
        assert_eq!(written.status(), StatusCode::NO_CONTENT);
        assert_eq!(
            written.headers()["access-control-allow-methods"],
            "GET, POST, OPTIONS"
        );
        assert_eq!(
            written.headers()["access-control-allow-headers"],
            "authorization, content-type"
        );
        assert_eq!(written.headers()["access-control-max-age"], "86400");
    }

    #[test]
    fn an_unknown_status_falls_back_rather_than_panicking() {
        let written = reply(&Response {
            status: 42,
            body: json!({}),
        });
        assert_eq!(written.status(), StatusCode::INTERNAL_SERVER_ERROR);
    }

    /// Proves the transport end to end: a socket, a `LocalSet`, Hyper, the core
    /// and the headers it answers with. It asserts what every core answer
    /// carries, not a route's body, so it holds for `/healthz` and for a refusal
    /// alike.
    #[tokio::test]
    async fn a_request_is_answered_over_a_tcp_socket() {
        use tokio::io::{AsyncReadExt, AsyncWriteExt};

        let local = tokio::task::LocalSet::new();
        local
            .run_until(async {
                let server = Rc::new(RelayServer::new(settings("https://relay.example")).unwrap());
                let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
                let address = listener.local_addr().unwrap();
                tokio::task::spawn_local(server.serve_on(listener));
                let mut stream = TcpStream::connect(address).await.unwrap();
                let written =
                    b"GET /healthz HTTP/1.1\r\nhost: relay.example\r\nconnection: close\r\n\r\n";
                stream.write_all(written).await.unwrap();
                let mut raw = Vec::new();
                tokio::time::timeout(Duration::from_secs(5), stream.read_to_end(&mut raw))
                    .await
                    .unwrap()
                    .unwrap();
                let text = String::from_utf8_lossy(&raw).to_lowercase();
                assert!(text.starts_with("http/1.1 200 "), "{text}");
                assert!(text.contains(r#""is_ok":true"#), "{text}");
                assert!(text.contains("content-type: application/json"), "{text}");
                assert!(text.contains("access-control-allow-origin: *"), "{text}");
            })
            .await;
    }

    #[test]
    fn a_timeout_is_a_retryable_refusal_in_the_core_envelope() {
        let answer = timed_out();
        assert_eq!(answer.status, 503);
        assert_eq!(answer.body["error"]["code"], "relay_timeout");
        assert_eq!(reply(&answer).status(), StatusCode::SERVICE_UNAVAILABLE);
    }
}
