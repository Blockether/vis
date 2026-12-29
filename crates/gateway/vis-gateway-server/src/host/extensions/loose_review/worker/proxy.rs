//! A jailed process can reach the network only through this proxy. A [`Gate`]
//! checks the session network policy for each destination.

use crate::{host::extensions::approval::document, server::NativeRandom};
use http_body_util::{BodyExt, Full, combinators::UnsyncBoxBody};
use hyper::{
    Method, Request, Response, StatusCode,
    body::{Bytes, Incoming},
    header::{self, HeaderMap, HeaderName, HeaderValue},
    server::conn::http1,
    service::service_fn,
    upgrade::OnUpgrade,
};
use hyper_util::rt::{TokioIo, TokioTimer};
use serde::Deserialize;
use std::{
    convert::Infallible,
    io,
    net::{Ipv4Addr, SocketAddr},
    path::Path,
    sync::{
        Arc,
        atomic::{AtomicBool, Ordering},
    },
    time::Duration,
};
use tokio::{
    net::{TcpListener, TcpStream},
    sync::mpsc,
    task::{JoinHandle, JoinSet},
    time::timeout,
};
use vis_contract::{base64::base64_encode, env::Var};
use vis_gateway_core::ports::Random;
use vis_policy::Network;

type Body = UnsyncBoxBody<Bytes, hyper::Error>;
type Tunnel = (OnUpgrade, TcpStream);
const MAX_CONNECTIONS: usize = 32;
const DIAL: Duration = Duration::from_secs(8);
const CONNECTION: Duration = Duration::from_secs(120);

/// The answer of a [`Gate`]: `None` allows the destination, a text refuses it.
pub(crate) type Verdict<'a> = vis_codec::future::BoxFuture<'a, Option<String>>;

/// Decides which destinations the proxy dials.
pub(crate) trait Gate: Send + Sync {
    /// `method` and `path` are `None` for CONNECT.
    fn refuse<'a>(
        &'a self,
        host: &'a str,
        port: u16,
        method: Option<&'a str>,
        path: Option<&'a str>,
    ) -> Verdict<'a>;
    /// The address floor, and the loopback ports that the proxy must not dial.
    fn floor(&self) -> (Network, Vec<u16>);
}

/// The part of a registry row of a gateway that a jail needs.
#[derive(Deserialize)]
struct Running {
    port: u16,
}

/// The ports of the running gateways, which a jailed process must not reach.
pub(crate) fn gateway_ports(home: &Path) -> Vec<u16> {
    let mut reserved = vec![7890];
    if let Ok(files) = home.join("gateway/registry").read_dir() {
        for entry in files.flatten() {
            if let Ok(Running { port }) = document(&entry.path(), 8192) {
                reserved.push(port);
            }
        }
    }
    reserved
}

/// Block egress until the worker has bound its declaration.
struct WorkerGate {
    home: std::path::PathBuf,
    network: Network,
    bound: Arc<AtomicBool>,
}

impl Gate for WorkerGate {
    fn refuse<'a>(
        &'a self,
        host: &'a str,
        port: u16,
        method: Option<&'a str>,
        path: Option<&'a str>,
    ) -> Verdict<'a> {
        Box::pin(async move {
            if !self.bound.load(Ordering::Acquire) {
                return Some("The extension is not bound.".into());
            }
            self.network
                .decide(host, method, path, Some(port))
                .err()
                .map(|error| error.to_string())
        })
    }
    fn floor(&self) -> (Network, Vec<u16>) {
        (self.network.clone(), gateway_ports(&self.home))
    }
}

pub(crate) struct Proxy {
    pub port: u16,
    pub url: String,
    bound: Arc<AtomicBool>,
    task: JoinHandle<()>,
}

impl Drop for Proxy {
    fn drop(&mut self) {
        self.task.abort();
    }
}

impl Proxy {
    /// The proxy variables that common HTTP clients read.
    pub(in crate::host) const KEYS: [Var; 6] = [
        Var::LowerHttpProxy,
        Var::LowerHttpsProxy,
        Var::LowerAllProxy,
        Var::HttpProxy,
        Var::HttpsProxy,
        Var::AllProxy,
    ];

    /// The variables that send a worker's HTTP clients through this proxy.
    pub(in crate::host::extensions) fn environment(
        &self,
    ) -> std::collections::BTreeMap<String, String> {
        Self::KEYS
            .into_iter()
            .map(|key| (key, self.url.as_str()))
            .chain([
                (Var::LowerNoProxy, ""),
                (Var::NoProxy, ""),
                (Var::NodeUseEnvProxy, "1"),
            ])
            .map(|(key, value)| (key.into(), value.to_owned()))
            .collect()
    }

    pub(in crate::host::extensions) async fn start(
        home: std::path::PathBuf,
        network: Network,
    ) -> io::Result<Self> {
        let bound = Arc::new(AtomicBool::new(false));
        let gate = Arc::new(WorkerGate {
            home,
            network,
            bound: bound.clone(),
        });
        Self::with_gate(gate, bound).await
    }

    /// A proxy for a session. Each request reads the live policy of `gate`.
    pub async fn session(gate: Arc<dyn Gate>) -> io::Result<Self> {
        Self::with_gate(gate, Arc::new(AtomicBool::new(true))).await
    }

    async fn with_gate(gate: Arc<dyn Gate>, bound: Arc<AtomicBool>) -> io::Result<Self> {
        let token = NativeRandom
            .uuid()
            .ok_or_else(|| io::Error::other("Cannot create a worker proxy token."))?;
        let listener = TcpListener::bind((Ipv4Addr::LOCALHOST, 0)).await?;
        let port = listener.local_addr()?.port();
        let key = format!("Basic {}", base64_encode(format!("{token}:vis").as_bytes()));
        let state = Arc::new(State { key, port, gate });
        let task = tokio::spawn(async move {
            let mut active = JoinSet::new();
            loop {
                tokio::select! {
                    result = listener.accept(), if active.len() < MAX_CONNECTIONS => {
                        let Ok((socket, _)) = result else { break; };
                        active.spawn(timeout(CONNECTION, serve(socket, state.clone())));
                    }
                    _ = active.join_next(), if !active.is_empty() => (),
                }
            }
        });
        Ok(Self {
            port,
            url: format!("http://{token}:vis@127.0.0.1:{port}"),
            bound,
            task,
        })
    }

    pub fn bind(&self) {
        self.bound.store(true, Ordering::Release);
    }
}

struct State {
    key: String,
    port: u16,
    gate: Arc<dyn Gate>,
}

async fn serve(socket: TcpStream, state: Arc<State>) {
    let (upgrade, mut tunnel) = mpsc::channel::<Tunnel>(1);
    let conn = http1::Builder::new()
        .timer(TokioTimer::new())
        .header_read_timeout(DIAL)
        .keep_alive(false)
        .serve_connection(
            TokioIo::new(socket),
            service_fn(move |request| proxy(request, state.clone(), upgrade.clone())),
        )
        .with_upgrades();
    if conn.await.is_ok()
        && let Some((upgraded, mut upstream)) = tunnel.recv().await
        && let Ok(upgraded) = upgraded.await
    {
        let _ = tokio::io::copy_bidirectional(&mut TokioIo::new(upgraded), &mut upstream).await;
    }
}

fn answer(status: StatusCode, body: impl Into<Bytes>) -> Response<Body> {
    let mut response = Response::new(
        Full::new(body.into())
            .map_err(|error| match error {})
            .boxed_unsync(),
    );
    *response.status_mut() = status;
    response
}

fn destination(request: &Request<Incoming>) -> Option<(&str, u16)> {
    let uri = request.uri();
    let authority = uri.authority()?;
    if authority.as_str().contains('@') {
        return None;
    }
    let port = if request.method() == Method::CONNECT {
        if uri.scheme().is_some() || uri.path_and_query().is_some() {
            return None;
        }
        authority.port_u16()?
    } else if uri.scheme_str() == Some("http") {
        authority.port_u16().unwrap_or(80)
    } else {
        return None;
    };
    (port != 0).then(|| (authority.host(), port))
}

async fn proxy(
    request: Request<Incoming>,
    state: Arc<State>,
    upgrade: mpsc::Sender<Tunnel>,
) -> Result<Response<Body>, Infallible> {
    if request
        .headers()
        .get(header::PROXY_AUTHORIZATION)
        .and_then(|value| value.to_str().ok())
        != Some(&state.key)
    {
        let mut response = answer(
            StatusCode::PROXY_AUTHENTICATION_REQUIRED,
            "This proxy requires worker credentials.",
        );
        response.headers_mut().insert(
            header::PROXY_AUTHENTICATE,
            HeaderValue::from_static("Basic realm=\"vis\""),
        );
        return Ok(response);
    }
    let Some((host, port)) = destination(&request) else {
        return Ok(answer(
            StatusCode::BAD_REQUEST,
            "Use an HTTP URL or a CONNECT host and port.",
        ));
    };
    let host = host.to_ascii_lowercase();
    let connect = request.method() == Method::CONNECT;
    let method = (!connect).then(|| request.method().as_str());
    let path = (!connect).then(|| request.uri().path());
    if let Some(refusal) = state.gate.refuse(&host, port, method, path).await {
        return Ok(answer(StatusCode::FORBIDDEN, refusal));
    }
    // Dial the checked address, not the name.
    let connected = timeout(DIAL, async {
        let host = host
            .strip_prefix('[')
            .and_then(|h| h.strip_suffix(']'))
            .unwrap_or(&host);
        let answers = tokio::net::lookup_host((host, port))
            .await?
            .map(|addr| addr.ip())
            .collect::<Vec<_>>();
        let (network, mut reserved) = state.gate.floor();
        reserved.push(state.port);
        let ip = network
            .upstream(&answers, &[], port, &reserved)
            .map_err(io::Error::other)?;
        TcpStream::connect(SocketAddr::new(ip, port)).await
    })
    .await;
    let socket = match connected {
        Ok(Ok(socket)) => socket,
        Ok(Err(error))
            if matches!(
                error
                    .get_ref()
                    .and_then(|e| e.downcast_ref::<vis_policy::NetworkRefusal>()),
                Some(vis_policy::NetworkRefusal::ReservedPort)
            ) =>
        {
            return Ok(answer(
                StatusCode::FORBIDDEN,
                "The jail blocks direct access to Vis gateway and proxy ports. Use the functions bound in your session. Do not retry through another HTTP client.",
            ));
        }
        _ => {
            return Ok(answer(
                StatusCode::BAD_GATEWAY,
                "Cannot connect to the approved address.",
            ));
        }
    };
    if request.method() == Method::CONNECT {
        let response = if upgrade
            .try_send((hyper::upgrade::on(request), socket))
            .is_ok()
        {
            answer(StatusCode::OK, "")
        } else {
            answer(
                StatusCode::BAD_REQUEST,
                "Use one CONNECT request per connection.",
            )
        };
        return Ok(response);
    }
    Ok(forward(request, socket).await.unwrap_or_else(|| {
        answer(
            StatusCode::BAD_GATEWAY,
            "The approved address did not answer.",
        )
    }))
}

fn strip(headers: &mut HeaderMap) {
    for value in headers.remove(header::CONNECTION).iter() {
        for name in value.as_bytes().split(|byte| *byte == b',') {
            if let Ok(name) = HeaderName::from_bytes(name.trim_ascii()) {
                headers.remove(name);
            }
        }
    }
    for name in [
        "proxy-connection",
        "keep-alive",
        "proxy-authorization",
        "proxy-authenticate",
        "upgrade",
        "te",
        "trailer",
        "transfer-encoding",
    ] {
        headers.remove(name);
    }
}

async fn forward(mut request: Request<Incoming>, socket: TcpStream) -> Option<Response<Body>> {
    let host = HeaderValue::from_str(request.uri().authority()?.as_str()).ok()?;
    let uri = request
        .uri()
        .path_and_query()
        .map_or("/", |part| part.as_str())
        .parse()
        .ok()?;
    *request.uri_mut() = uri;
    strip(request.headers_mut());
    request.headers_mut().insert(header::HOST, host);
    request
        .headers_mut()
        .insert(header::CONNECTION, HeaderValue::from_static("close"));
    let (mut client, connection) = hyper::client::conn::http1::handshake(TokioIo::new(socket))
        .await
        .ok()?;
    tokio::spawn(timeout(CONNECTION, connection));
    let mut response = client.send_request(request).await.ok()?;
    strip(response.headers_mut());
    Some(response.map(BodyExt::boxed_unsync))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::host::extensions::loose_review::tests::world;
    use tokio::io::{AsyncReadExt, AsyncWriteExt};

    #[tokio::test]
    async fn proxy_checks_binding_and_session_network_rules() {
        let (_temp, home, _) = world();
        let peer = TcpListener::bind((Ipv4Addr::LOCALHOST, 0)).await.unwrap();
        let destination = peer.local_addr().unwrap();
        let pending = Proxy::start(home.clone(), Network::default())
            .await
            .unwrap();
        let pending_key = key(&pending);
        let target = format!("GET http://{destination}/proof HTTP/1.1");
        assert_eq!(response(&pending, &target, "").await.0, 407);
        assert_eq!(response(&pending, &target, &pending_key).await.0, 403);
        let network = Network {
            rules: vec![vis_policy::NetworkRule {
                host: "127.0.0.1".into(),
                ports: vec![destination.port()],
                ..Default::default()
            }],
            ..Default::default()
        };
        let approved = Proxy::start(home, network).await.unwrap();
        approved.bind();
        assert_eq!(response(&approved, &target, &pending_key).await.0, 407);
        let approved_key = key(&approved);
        let other_port = if destination.port() == 1 { 2 } else { 1 };
        let other = format!("CONNECT 127.0.0.1:{other_port} HTTP/1.1");
        assert_eq!(response(&approved, &other, &approved_key).await.0, 403);
        let origin = async {
            let (mut client, _) = peer.accept().await.unwrap();
            let request = header(&mut client).await;
            assert!(request.starts_with("GET /proof HTTP/1.1"), "{request}");
            assert!(!request.contains("proof.invalid") && !request.contains("Basic"));
            client
                .write_all(b"HTTP/1.1 200 OK\r\nContent-Length: 3\r\nConnection: close\r\n\r\nyes")
                .await
                .unwrap();
        };
        let ((), (status, mut socket)) =
            tokio::join!(origin, response(&approved, &target, &approved_key));
        assert_eq!(status, 200);
        let mut bytes = vec![];
        socket.read_to_end(&mut bytes).await.unwrap();
        assert_eq!(bytes, b"yes");
        let tunnel = format!("CONNECT {destination} HTTP/1.1");
        let echo = async {
            let (mut client, _) = peer.accept().await.unwrap();
            let mut probe = [0; 3];
            client.read_exact(&mut probe).await.unwrap();
            client.write_all(&probe).await.unwrap();
        };
        let connect = async {
            let (status, mut socket) = response(&approved, &tunnel, &approved_key).await;
            assert_eq!(status, 200);
            socket.write_all(b"yes").await.unwrap();
            let mut reply = [0; 3];
            socket.read_exact(&mut reply).await.unwrap();
            assert_eq!(&reply, b"yes");
        };
        timeout(Duration::from_secs(3), async {
            tokio::join!(echo, connect)
        })
        .await
        .unwrap();
    }

    fn key(proxy: &Proxy) -> String {
        let username = proxy
            .url
            .trim_start_matches("http://")
            .split_once(':')
            .unwrap()
            .0;
        format!(
            "Proxy-Authorization: Basic {}\r\n",
            base64_encode(format!("{username}:vis").as_bytes())
        )
    }

    async fn header(socket: &mut TcpStream) -> String {
        let mut bytes = vec![];
        while !bytes.ends_with(b"\r\n\r\n") {
            let byte = timeout(Duration::from_secs(3), socket.read_u8())
                .await
                .unwrap()
                .unwrap();
            bytes.push(byte);
            assert!(bytes.len() < 4096);
        }
        String::from_utf8(bytes).unwrap()
    }

    async fn response(proxy: &Proxy, line: &str, key: &str) -> (u16, TcpStream) {
        let mut socket = TcpStream::connect((Ipv4Addr::LOCALHOST, proxy.port))
            .await
            .unwrap();
        socket
            .write_all(format!("{line}\r\nHost: proof.invalid\r\n{key}\r\n").as_bytes())
            .await
            .unwrap();
        let answer = header(&mut socket).await;
        (
            answer.split_whitespace().nth(1).unwrap().parse().unwrap(),
            socket,
        )
    }
}
