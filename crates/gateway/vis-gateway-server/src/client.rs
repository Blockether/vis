//! Native gateway discovery and launcher process plumbing.

mod automations;

use crate::{Options, argument, discovery, release_version};
use http_body_util::{BodyExt, Full};
use hyper::{Method, Request, Uri, body::Bytes};
use hyper_util::rt::TokioIo;
use serde::{
    Deserialize, Serialize,
    de::{DeserializeOwned, IgnoredAny},
};
use serde_json::Value;
use std::{
    env, fs, io,
    net::{TcpStream, ToSocketAddrs},
    path::{Path, PathBuf},
    process::{self, Child, Command, Stdio},
    thread,
    time::{Duration, Instant},
};
use vis_cli::{
    Arguments, GatewayClient, GatewayCommand, Globals, Name, Output, Projects, Providers,
    SessionAction, Sessions,
};
use vis_codec::id::is_uuid;
use vis_contract::{
    env::Var,
    gateway::GatewayState,
    header::Header,
    state::{GatewayBoot, GatewayRegistry},
};
use vis_tools::worker::host::exit;

#[cfg(all(
    feature = "identity-bootstrap",
    any(target_os = "macos", target_os = "linux")
))]
mod local;
mod media;
mod peer;

use peer::{Health, Lease, Peer, Stopping, build_label};

/// The wire protocol of this client. It is the protocol of the gateway in this binary.
pub(crate) const PROTOCOL: i64 = 26;

/// The time that the gateway gets for an answer.
const QUICK: Duration = Duration::from_millis(1_500);
/// The same for work that can take longer, such as a call to a provider.
const SLOW: Duration = Duration::from_secs(30);
const ANSWER_LIMIT: usize = 2_000_000;

/// The error in an answer.
#[derive(Deserialize)]
struct Problem {
    #[serde(rename = "type")]
    kind: String,
    message: String,
}

/// The body of a new session.
#[derive(Default, Serialize)]
struct NewSession<'a> {
    #[serde(skip_serializing_if = "Option::is_none")]
    channel: Option<&'static str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    title: Option<&'a str>,
    root: &'a str,
    #[serde(skip_serializing_if = "Option::is_none")]
    runtime_id: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    sources: Option<Vec<Source>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    extensions: Option<Vec<&'a str>>,
}

/// A place that gives a new session its configuration.
#[derive(Serialize)]
#[serde(rename_all = "snake_case")]
enum Source {
    Global,
    Project,
}

/// The body of an answer that is no success.
#[derive(Deserialize)]
struct Refusal {
    error: Problem,
}

/// The message in an answer that is no success.
pub(crate) fn refusal(answer: &Value) -> Option<String> {
    let refusal = Refusal::deserialize(answer).ok()?;
    Some(refusal.error.message)
}

/// The JSON body of a call.
fn wire(body: &impl Serialize) -> Bytes {
    Bytes::from(crate::json_text(body))
}

/// Text for one part of a URL.
pub(crate) fn escaped(value: &str) -> String {
    use std::fmt::Write as _;
    let mut text = String::new();
    for b in value.bytes() {
        if b.is_ascii_alphanumeric() || matches!(b, b'-' | b'_' | b'.' | b'~') {
            text.push(char::from(b));
        } else {
            let _ = write!(text, "%{b:02X}");
        }
    }
    text
}

fn http_error(status: hyper::StatusCode, message: Option<&str>) -> io::Error {
    let message = message.unwrap_or("request failed");
    io::Error::other(format!("Gateway HTTP {status}: {message}"))
}

/// Read an answer. An empty one reads as null.
fn read<T: DeserializeOwned>(body: &[u8]) -> io::Result<T> {
    let body = if body.is_empty() { b"null" } else { body };
    serde_json::from_slice(body).map_err(|error| {
        io::Error::other(if error.is_data() {
            format!("This client cannot read the answer of the gateway: {error}")
        } else {
            "The gateway did not return JSON.".into()
        })
    })
}

struct Reply {
    status: hyper::StatusCode,
    body: Bytes,
    media: Option<String>,
}

impl Reply {
    /// The body of a success.
    fn accepted(self) -> io::Result<Bytes> {
        if self.status.is_success() {
            return Ok(self.body);
        }
        let problem = self.problem();
        Err(http_error(
            self.status,
            problem.as_ref().map(|p| p.message.as_str()),
        ))
    }

    fn problem(&self) -> Option<Problem> {
        let refusal: Refusal = serde_json::from_slice(&self.body).ok()?;
        Some(refusal.error)
    }
}

pub(crate) struct Client {
    pub(crate) temp: Option<PathBuf>,
}

enum Transport {
    Tcp,
    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    ))]
    Local(PathBuf),
}

struct Endpoint {
    transport: Transport,
    authority: String,
    prefix: String,
    token: Option<String>,
    local_pid: Option<i64>,
    lifecycle_min: Option<i64>,
    lease: Option<String>,
}

/// A process that keeps the gateway up.
#[derive(Serialize)]
struct NewClient {
    kind: &'static str,
    #[serde(skip_serializing_if = "Option::is_none")]
    pid: Option<u32>,
}

impl Endpoint {
    fn local(globals: &Globals, args: &Arguments) -> io::Result<Option<Self>> {
        #[cfg(all(
            feature = "identity-bootstrap",
            any(target_os = "macos", target_os = "linux")
        ))]
        if let Some(root) = local::root()? {
            return Self::pinned(root, globals, args).map(Some);
        }
        let _ = (globals, args);
        Ok(None)
    }

    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    ))]
    fn pinned(root: &Path, globals: &Globals, args: &Arguments) -> io::Result<Self> {
        local::validate(globals, args)?;
        Ok(Self::local_agent(root, globals.gateway.as_deref()))
    }

    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    ))]
    fn local_agent(root: &Path, alias: Option<&str>) -> Self {
        Self {
            transport: Transport::Local(root.to_owned()),
            authority: "localhost".into(),
            prefix: alias.map_or_else(String::new, |alias| format!("/remote/{alias}")),
            token: None,
            local_pid: None,
            lifecycle_min: None,
            lease: None,
        }
    }

    fn is_local_agent(&self) -> bool {
        !matches!(self.transport, Transport::Tcp)
    }

    fn is_named_remote(&self) -> bool {
        self.is_local_agent() && !self.prefix.is_empty()
    }

    /// The error of a gateway that does not accept the connection, as Vis words it.
    fn unanswered(&self, error: &io::Error) -> io::Error {
        io::Error::new(
            error.kind(),
            format!(
                "no gateway answered at http://{}{}. Check that it is running and reachable; a token-gated gateway also needs --gateway-token.",
                self.authority,
                self.prefix.trim_end_matches('/')
            ),
        )
    }

    fn remote(globals: &Globals) -> io::Result<Option<Self>> {
        let explicit = globals.gateway.as_deref();
        let from_env = Var::GatewayUrl.text();
        let missing = || {
            argument(
                "--gateway needs a gateway address: HOST, HOST:PORT or http(s)://HOST[:PORT] (or set VIS_GATEWAY_URL).",
            )
        };
        let Some(address) = explicit.or(from_env.as_deref()) else {
            return if globals.gateway_token.is_some() {
                Err(missing())
            } else {
                Ok(None)
            };
        };
        let address = address.trim();
        if address.is_empty() {
            return Err(missing());
        }
        let uri = if address.contains("://") {
            address.to_owned()
        } else {
            format!("http://{address}")
        };
        let uri: Uri = uri
            .parse()
            .map_err(|_| argument("Invalid gateway address"))?;
        if uri.scheme_str() != Some("http") {
            return Err(argument(
                "This build only attaches to HTTP gateway addresses.",
            ));
        }
        let authority = uri
            .authority()
            .filter(|a| !a.as_str().contains('@'))
            .ok_or_else(|| argument("Invalid gateway address"))?;
        if uri.query().is_some() {
            return Err(argument("Invalid gateway address"));
        }
        let authority = if authority.port_u16().is_some() {
            authority.to_string()
        } else {
            format!("{}:{}", authority.host(), vis_gateway_core::DEFAULT_PORT)
        };
        Ok(Some(Self {
            transport: Transport::Tcp,
            authority,
            prefix: uri.path().trim_end_matches('/').into(),
            token: globals
                .gateway_token
                .clone()
                .or_else(|| Var::GatewayToken.text()),
            local_pid: None,
            lifecycle_min: None,
            lease: None,
        }))
    }

    fn url(&self) -> String {
        format!("http://{}{}", self.authority, self.prefix)
    }

    fn health(&self) -> io::Result<Peer> {
        let peer = match self.get("/healthz")? {
            Health::Full(peer) => *peer,
            // The next route refuses the missing token in the words of the gateway.
            Health::Public {} => self.status()?,
        };
        let is_expected = self.local_pid.is_none()
            || (peer.pid == self.local_pid && peer.secret_match == Some(true));
        if peer.status != GatewayState::Ok || !is_expected {
            return Err(io::Error::other(
                "The listener did not confirm the gateway identity.",
            ));
        }
        Ok(peer)
    }

    fn status(&self) -> io::Result<Peer> {
        self.get("/v1/admin/status")
    }

    /// Tell the gateway about this process, so that it stays up. Gives the id of the client.
    fn register(&self) -> io::Result<String> {
        let client = wire(&NewClient {
            kind: "cli-client",
            pid: self.local_pid.map(|_| process::id()),
        });
        let Lease { client_id } = self.request(Method::POST, "/v1/clients", Some(client))?;
        Ok(client_id)
    }

    fn release(&self, client: &str) {
        let path = format!("/v1/clients/{client}");
        let _ = self.request::<IgnoredAny>(Method::DELETE, &path, None);
    }

    /// A new daemon answers health before its store is open. Wait for the store.
    fn await_ready(&self, limit: Duration) -> io::Result<()> {
        let deadline = Instant::now() + limit;
        loop {
            let reply = self.exchange(
                Method::GET,
                "/readyz",
                None,
                QUICK,
                ANSWER_LIMIT,
                "application/json",
            )?;
            if reply.status != hyper::StatusCode::SERVICE_UNAVAILABLE || Instant::now() >= deadline
            {
                return reply.accepted().map(drop);
            }
            thread::sleep(Duration::from_millis(100));
        }
    }

    fn get<T: DeserializeOwned>(&self, path: &str) -> io::Result<T> {
        self.request(Method::GET, path, None)
    }

    /// Call the gateway and read its answer. `T` is `IgnoredAny` when the answer says nothing.
    fn request<T: DeserializeOwned>(
        &self,
        method: Method,
        path: &str,
        body: Option<Bytes>,
    ) -> io::Result<T> {
        self.request_for(QUICK, method, path, body)
    }

    fn request_for<T: DeserializeOwned>(
        &self,
        timeout: Duration,
        method: Method,
        path: &str,
        body: Option<Bytes>,
    ) -> io::Result<T> {
        let body = body.map(|body| ("application/json", body));
        read(&self.raw_request(method, path, body, timeout, ANSWER_LIMIT)?)
    }

    fn raw_request(
        &self,
        method: Method,
        path: &str,
        body: Option<(&str, Bytes)>,
        timeout: Duration,
        limit: usize,
    ) -> io::Result<Bytes> {
        self.exchange(method, path, body, timeout, limit, "application/json")?
            .accepted()
    }

    fn exchange(
        &self,
        method: Method,
        path: &str,
        body: Option<(&str, Bytes)>,
        timeout: Duration,
        limit: usize,
        accept: &str,
    ) -> io::Result<Reply> {
        exchange_http(timeout, async {
            let (response, driver) = self.send(method, path, body, accept).await?;
            let status = response.status();
            let media = if accept == "application/json" {
                None
            } else {
                response
                    .headers()
                    .get(Header::ContentType.name())
                    .and_then(|value| value.to_str().ok())
                    .map(str::to_owned)
            };
            let body = read_http(response, limit).await?;
            driver.abort();
            Ok(Reply {
                status,
                body,
                media,
            })
        })
    }

    async fn send(
        &self,
        method: Method,
        path: &str,
        body: Option<(&str, Bytes)>,
        accept: &str,
    ) -> io::Result<(
        hyper::Response<hyper::body::Incoming>,
        tokio::task::JoinHandle<Result<(), hyper::Error>>,
    )> {
        let request = self.http_request(method, path, body, accept)?;
        match &self.transport {
            Transport::Tcp => {
                let socket = tokio::net::TcpStream::connect(&self.authority)
                    .await
                    .map_err(|error| self.unanswered(&error))?;
                send_http(socket, request, &hyper::client::conn::http1::Builder::new()).await
            }
            #[cfg(all(
                feature = "identity-bootstrap",
                any(target_os = "macos", target_os = "linux")
            ))]
            Transport::Local(root) => {
                let socket = crate::local_agent::connect(root).await.map_err(|error| {
                    io::Error::new(error.kind(), "Cannot connect to a verified LOCAL gateway. Check that it is running and unlocked.")
                })?;
                send_http(socket, request, &hyper::client::conn::http1::Builder::new()).await
            }
        }
    }

    fn allows_agent_route(&self, method: &Method, path: &str) -> bool {
        let route = path.split('?').next().unwrap_or_default();
        let data = route.starts_with("/v1/")
            && !matches!(route, "/v1/clients" | "/v1/identity")
            && !route.starts_with("/v1/clients/")
            && !route.starts_with("/v1/identity/");
        #[cfg(all(
            feature = "identity-bootstrap",
            any(target_os = "macos", target_os = "linux")
        ))]
        let sdk = crate::local_agent::sdk::Action::parse(method, path).is_some();
        #[cfg(not(all(
            feature = "identity-bootstrap",
            any(target_os = "macos", target_os = "linux")
        )))]
        let sdk = false;
        let remote_control = self.is_named_remote()
            && *method == Method::POST
            && matches!(path, "/pair" | "/login" | "/logout" | "/forget");
        data || remote_control || sdk
    }

    fn http_request(
        &self,
        method: Method,
        path: &str,
        body: Option<(&str, Bytes)>,
        accept: &str,
    ) -> io::Result<Request<Full<Bytes>>> {
        if self.is_local_agent() && !self.allows_agent_route(&method, path) {
            return Err(argument("This route is unavailable through LOCAL CLI."));
        }
        let target = format!("{}{path}", self.prefix);
        let min = if matches!(
            (&method, path),
            (&Method::GET, "/v1/admin/status") | (&Method::POST, "/v1/admin/stop")
        ) {
            self.lifecycle_min.unwrap_or(PROTOCOL)
        } else {
            PROTOCOL
        };
        let mut builder = Request::builder()
            .method(method)
            .uri(target)
            .header(Header::Host.name(), &self.authority)
            .header(Header::Connection.name(), "close")
            .header(Header::Accept.name(), accept)
            .header(Header::AcceptEncoding.name(), "identity")
            .header(Header::Protocol.name(), PROTOCOL)
            .header(Header::MinGateway.name(), min)
            .header(Header::ClientName.name(), "vis")
            .header(Header::ClientVersion.name(), release_version());
        if !self.is_local_agent() {
            if let Some(pid) = self.local_pid.map(|_| process::id()) {
                builder = builder.header(Header::ClientPid.name(), pid);
            }
            if let Some(id) = self.lease.as_ref() {
                builder = builder.header(Header::ClientId.name(), id);
            }
            if let Some(token) = self.token.as_ref() {
                builder = builder
                    .header(Header::Authorization.name(), format!("Bearer {token}"))
                    .header(Header::GatewaySecret.name(), token);
            }
        }
        let bytes = if let Some((media, bytes)) = body {
            builder = builder.header(Header::ContentType.name(), media);
            bytes
        } else {
            Bytes::new()
        };
        builder
            .body(Full::new(bytes))
            .map_err(|_| argument("Invalid gateway request"))
    }
}

pub(crate) fn exchange_http<T>(
    timeout: std::time::Duration,
    request: impl std::future::Future<Output = io::Result<T>>,
) -> io::Result<T> {
    tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()?
        .block_on(async {
            tokio::time::timeout(timeout, request)
                .await
                .map_err(|_| io::Error::new(io::ErrorKind::TimedOut, "Gateway request timed out"))?
        })
}

pub(crate) async fn read_http(
    response: hyper::Response<hyper::body::Incoming>,
    limit: usize,
) -> io::Result<Bytes> {
    Ok(http_body_util::Limited::new(response.into_body(), limit)
        .collect()
        .await
        .map_err(|_| io::Error::other("Invalid gateway response body"))?
        .to_bytes())
}

pub(crate) async fn send_http<S, B>(
    socket: S,
    request: Request<B>,
    config: &hyper::client::conn::http1::Builder,
) -> io::Result<(
    hyper::Response<hyper::body::Incoming>,
    tokio::task::JoinHandle<Result<(), hyper::Error>>,
)>
where
    S: tokio::io::AsyncRead + tokio::io::AsyncWrite + Send + Unpin + 'static,
    B: hyper::body::Body<Data = Bytes> + Send + Unpin + 'static,
    B::Error: Into<Box<dyn std::error::Error + Send + Sync>>,
{
    let (mut client, connection) = config
        .handshake(TokioIo::new(socket))
        .await
        .map_err(io::Error::other)?;
    let driver = tokio::spawn(connection);
    let response = client
        .send_request(request)
        .await
        .map_err(io::Error::other)?;
    Ok((response, driver))
}

struct Target<'a> {
    opt: &'a Options,
    db: PathBuf,
    key: String,
}

impl<'a> Target<'a> {
    fn new(opt: &'a Options) -> io::Result<Self> {
        if crate::store::backend::is_memory(&opt.db) {
            return Err(argument("A memory DB has no gateway registry."));
        }
        let db = discovery::canonical_db(Path::new(&opt.db))?;
        let key = vis_codec::etag::sha256_hex(db.to_string_lossy().as_bytes());
        Ok(Self { opt, db, key })
    }

    fn path(&self, suffix: &str) -> PathBuf {
        self.opt
            .home
            .join("gateway/registry")
            .join(format!("{}{suffix}", self.key))
    }

    fn entry(&self) -> Option<GatewayRegistry> {
        discovery::read(&self.path(".json"))
    }

    fn discover(&self) -> io::Result<Option<(Endpoint, Peer)>> {
        let Some(GatewayRegistry {
            pid,
            port,
            host,
            secret,
            db,
            ..
        }) = self.entry()
        else {
            return Ok(None);
        };
        let Ok(port @ 1..) = u16::try_from(port) else {
            return Ok(None);
        };
        if !discovery::pid_alive(pid) || secret.is_empty() || self.db != Path::new(&db) {
            return Ok(None);
        }
        // Every concrete native bind serves loopback too, which also avoids routing the credential off this host.
        let host = if crate::server::host_name(&host) == "::" {
            "[::1]"
        } else {
            "127.0.0.1"
        };
        let mut endpoint = Endpoint {
            transport: Transport::Tcp,
            authority: format!("{host}:{port}"),
            prefix: String::new(),
            token: Some(secret),
            local_pid: Some(pid),
            lifecycle_min: None,
            lease: None,
        };
        let peer = endpoint.health()?;
        let db = peer
            .db
            .as_ref()
            .ok_or_else(|| io::Error::other("Gateway health did not name its database"))?;
        if discovery::canonical_db(Path::new(db))? != self.db {
            return Err(io::Error::other("The gateway serves another DB."));
        }
        let protocol = peer.protocol.protocol;
        endpoint.lifecycle_min = (1..PROTOCOL).contains(&protocol).then_some(protocol);
        Ok(Some((endpoint, peer)))
    }

    fn start(&self, globals: &Globals) -> io::Result<(Endpoint, Peer)> {
        let lock = self.path(".lock");
        fs::create_dir_all(
            lock.parent()
                .ok_or_else(|| io::Error::other("Missing gateway registry directory."))?,
        )?;
        let deadline = Instant::now() + Duration::from_secs(15);
        let _lock = loop {
            if let Some(lock) = discovery::try_lock(&lock)? {
                break lock;
            }
            if Instant::now() >= deadline {
                return Err(io::Error::new(
                    io::ErrorKind::TimedOut,
                    "Timed out waiting for the gateway spawn lock.",
                ));
            }
            thread::sleep(Duration::from_millis(100));
        };
        let found = match self.discover() {
            Ok(found) => found,
            // A live PID with a failed probe can still own the listener. Wait
            // for it to answer instead of replacing its registry entry.
            Err(_) => Some(self.await_start(None)?),
        };
        if let Some((endpoint, peer)) = found {
            if !peer.should_upgrade() || !endpoint.status()?.is_idle() {
                return Ok((endpoint, peer));
            }
            endpoint.request::<IgnoredAny>(Method::POST, "/v1/admin/stop", None)?;
            let pid = endpoint.local_pid.and_then(|pid| u32::try_from(pid).ok());
            let has_ended =
                pid.is_none_or(|pid| exit::wait(pid, Duration::from_secs(8)).unwrap_or_default());
            if !has_ended || listening(&endpoint.authority) {
                return Err(io::Error::other("The old gateway did not stop."));
            }
        }
        let boot = self.path(".boot.json");
        let live_boot =
            discovery::read(&boot).is_some_and(|boot: GatewayBoot| discovery::pid_alive(boot.pid));
        let port = Var::GatewayStartPort
            .text()
            .map(|v| v.parse())
            .transpose()
            .map_err(|_| argument("Invalid VIS_GATEWAY_START_PORT"))?
            .unwrap_or(self.opt.port);
        let authority = format!("127.0.0.1:{port}");
        if !live_boot && port != 0 && listening(&authority) {
            let deadline = Instant::now() + Duration::from_millis(3000);
            while Instant::now() < deadline {
                if let Ok(Some(found)) = self.discover() {
                    return Ok(found);
                }
                thread::sleep(Duration::from_millis(100));
            }
            return Err(io::Error::new(
                io::ErrorKind::AddrInUse,
                format!("Gateway port {port} is occupied."),
            ));
        }
        let child = if live_boot {
            None
        } else {
            Some(self.spawn(globals, &boot, port)?)
        };
        self.await_start(child)
    }

    fn await_start(&self, mut child: Option<Child>) -> io::Result<(Endpoint, Peer)> {
        let deadline = Instant::now() + Duration::from_secs(15);
        let mut delay = Duration::from_millis(2);
        while Instant::now() < deadline {
            if let Some(status) = child.as_mut().map(Child::try_wait).transpose()?.flatten() {
                return Err(io::Error::other(format!(
                    "Gateway exited before discovery: {status}"
                )));
            }
            if let Ok(Some(found)) = self.discover() {
                return Ok(found);
            }
            thread::sleep(delay);
            delay = delay.saturating_mul(2).min(Duration::from_millis(100));
        }
        Err(io::Error::new(
            io::ErrorKind::TimedOut,
            "Timed out waiting for the gateway registry.",
        ))
    }

    fn spawn(&self, globals: &Globals, boot: &Path, port: u16) -> io::Result<Child> {
        let started_at = crate::server::wall_ms();
        let log_dir = self.opt.home.join("logs").join(utc_date(started_at));
        fs::create_dir_all(&log_dir)?;
        let log = log_dir.join(format!(
            "gateway-boot-{}-{started_at}-{}.log",
            self.key,
            process::id()
        ));
        let out = private_file(&log)?;
        let mut cmd = Command::new(env::current_exe()?);
        if let Some(home) = &globals.user_home {
            cmd.arg(format!("-Duser.home={home}"));
        }
        cmd.args(["gateway", "start", "--db"])
            .arg(&*self.db)
            .args([
                "--port",
                &port.to_string(),
                "--host",
                &self.opt.host,
                "--token-file",
            ])
            .arg(&self.opt.token_file)
            .env(Var::VisHome, &self.opt.home)
            .env(Var::GatewayManaged, "1")
            .env_remove(Var::GatewayUrl)
            .env_remove(Var::GatewayToken)
            .stdin(Stdio::null())
            .stderr(Stdio::from(out.try_clone()?))
            .stdout(Stdio::from(out));
        if self.opt.force_token {
            cmd.arg("--require-token");
        }
        if let Some(runtime) = &globals.runtime {
            cmd.env(Var::Runtime, runtime);
        }
        #[cfg(unix)]
        {
            use std::os::unix::process::CommandExt;
            cmd.process_group(0);
        }
        let mut child = cmd.spawn()?;
        let record = GatewayBoot {
            pid: child.id().into(),
            started_at,
        };
        if let Err(err) = discovery::write_atomic(boot, crate::json_text(&record).as_bytes()) {
            let _ = child.kill();
            let _ = child.wait();
            return Err(err);
        }
        // The daemon can publish before this launcher writes the boot record.
        if self.entry().is_some_and(|entry| entry.pid == record.pid) {
            let _ = fs::remove_file(boot);
        }
        Ok(child)
    }
}

/// A new file that only this user can read.
fn private_file(path: &Path) -> io::Result<fs::File> {
    let mut opts = fs::OpenOptions::new();
    opts.write(true).create_new(true);
    #[cfg(unix)]
    {
        use std::os::unix::fs::OpenOptionsExt;
        opts.mode(0o600);
    }
    opts.open(path)
}

fn listening(authority: &str) -> bool {
    authority.to_socket_addrs().is_ok_and(|mut addrs| {
        addrs.any(|addr| TcpStream::connect_timeout(&addr, Duration::from_millis(300)).is_ok())
    })
}

pub(crate) use vis_gateway_core::snapshot::trajectory::utc_date;

fn await_registry_exit(target: &Target<'_>, endpoint: &Endpoint) -> bool {
    let deadline = Instant::now() + Duration::from_secs(8);
    while Instant::now() < deadline {
        let pid = target.entry().map(|entry| entry.pid);
        if pid != endpoint.local_pid && !listening(&endpoint.authority) {
            return true;
        }
        thread::sleep(Duration::from_millis(50));
    }
    false
}

fn stop(target: &Target<'_>, if_idle: bool) -> io::Result<Output> {
    let Some((endpoint, health)) = target.discover()? else {
        return Ok(if if_idle {
            Output::default()
        } else {
            Output::stdout("gateway stopped\n")
        });
    };
    let peer = if if_idle { endpoint.status()? } else { health };
    let pid = endpoint
        .local_pid
        .ok_or_else(|| io::Error::other("The gateway is not local."))?;
    let version = build_label();
    if if_idle && !peer.is_idle() {
        return Ok(Output::stdout(if peer.managed {
            format!(
                "gateway still running ({}, {}) - left alone, still serving the old build.\n  Quit those sessions and the next vis picks up {version} by itself; to bounce it now:\n  vis-agent gateway stop\n",
                peer.client_count(),
                peer.turn_count()
            )
        } else {
            format!(
                "gateway is user-owned (pid {pid}) - restart it yourself when ready:\n  vis-agent gateway stop && vis-agent gateway start\n"
            )
        }));
    }
    let answer: Stopping = endpoint.request(Method::POST, "/v1/admin/stop", None)?;
    if !answer.stopping {
        return Err(io::Error::other("The gateway did not confirm stop."));
    }
    let is_clear = await_registry_exit(target, &endpoint);
    Ok(Output::stdout(match (is_clear, if_idle) {
        (true, true) => format!("gateway stopped - next session starts on {version}\n"),
        (true, false) => "gateway stopped\n".to_owned(),
        (false, _) => format!("gateway stopping (pid {pid}){}\n", stop_cost(&peer)),
    }))
}

/// The clients and the turns that a stop ends.
fn stop_cost(peer: &Peer) -> String {
    let mut cost = Vec::new();
    if peer.clients > 0 {
        cost.push(format!("releasing {}", peer.client_count()));
    }
    if peer.running_turns > 0 {
        cost.push(format!("draining {}", peer.turn_count()));
    }
    if cost.is_empty() {
        String::new()
    } else {
        format!(" - {}", cost.join(", "))
    }
}

fn with_child(
    endpoint: &Endpoint,
    peer: &Peer,
    globals: &Globals,
    args: &[String],
    temp: Option<&Path>,
) -> io::Result<Output> {
    if !peer.is_compatible() {
        return Err(io::Error::other(
            "The gateway protocol is incompatible with this engine.",
        ));
    }
    let client = endpoint.register()?;
    let (program, rest) = args
        .split_first()
        .ok_or_else(|| io::Error::other("Missing client command."))?;
    let mut child = Command::new(program);
    let url = endpoint.url();
    child.args(rest).env(Var::GatewayUrl, &url).env(
        Var::GatewayToken,
        endpoint.token.as_deref().unwrap_or_default(),
    );
    if let Some(runtime) = &globals.runtime {
        child.env(Var::Runtime, runtime);
    }
    if let Some(temp) = temp {
        child.env(Var::TmpDir, temp);
    }
    let result = child.status();
    endpoint.release(&client);
    let status = result?;
    #[cfg(unix)]
    let code = status.code().unwrap_or_else(|| {
        use std::os::unix::process::ExitStatusExt;
        status.signal().map_or(1, |s| 128 + s)
    });
    #[cfg(not(unix))]
    let code = status.code().unwrap_or(1);
    Ok(Output {
        code: code as u8,
        ..Output::default()
    })
}

impl GatewayClient for Client {
    fn execute(&mut self, globals: &Globals, command: GatewayCommand, args: Arguments) -> Output {
        execute(globals, command, &args, self.temp.as_deref()).unwrap_or_else(Output::user_error)
    }
}

mod history;
mod infer;
pub(crate) mod launch;
mod mcp;
mod one_shot;
pub(crate) mod plugins;
mod provider;
mod set;
mod structured;
mod table;

/// The time that a client waits for a new daemon to open its store.
const STORE_WAIT: Duration = Duration::from_secs(60);

fn attached(globals: &Globals, args: &Arguments) -> io::Result<Endpoint> {
    if let Some(endpoint) = Endpoint::local(globals, args)? {
        return Ok(endpoint);
    }
    legacy_attached(globals, args)
}

fn legacy_attached(globals: &Globals, args: &Arguments) -> io::Result<Endpoint> {
    if let Some(endpoint) = Endpoint::remote(globals)? {
        endpoint.health()?;
        endpoint.await_ready(STORE_WAIT)?;
        return Ok(endpoint);
    }
    let opt = Options::new(globals, args)?;
    let (endpoint, _) = Target::new(&opt)?.start(globals)?;
    endpoint.await_ready(STORE_WAIT)?;
    Ok(endpoint)
}

pub(crate) fn session_ids() -> io::Result<Vec<(String, String)>> {
    history::session_ids()
}

fn require_legacy(globals: &Globals, args: &Arguments, message: &str) -> io::Result<()> {
    if Endpoint::local(globals, args)?.is_some() {
        return Err(argument(message));
    }
    Ok(())
}

pub(crate) fn doctor_command(globals: &Globals, args: &Arguments) -> Output {
    require_legacy(globals, args, "Doctor is unavailable for LOCAL CLI.")
        .and_then(|()| launch::doctor(globals, args))
        .unwrap_or_else(Output::user_error)
}

pub(crate) fn print_command(globals: &Globals, args: &Arguments) -> Output {
    one_shot::execute(globals, args).unwrap_or_else(Output::user_error)
}

pub(crate) fn set_runtime(globals: &Globals, args: &Arguments) -> Output {
    set::runtime(globals, args).unwrap_or_else(Output::user_error)
}

pub(crate) fn sessions_command(globals: &Globals, command: Sessions, args: &Arguments) -> Output {
    history::sessions(globals, command, args).unwrap_or_else(Output::user_error)
}

pub(crate) fn projects_command(globals: &Globals, command: Projects, args: &Arguments) -> Output {
    history::projects(globals, command, args).unwrap_or_else(Output::user_error)
}

fn inference_endpoint(globals: &Globals, args: &Arguments) -> io::Result<Endpoint> {
    if let Some(endpoint) = Endpoint::local(globals, args)? {
        return Ok(endpoint);
    }
    match Endpoint::remote(globals)? {
        Some(remote) => Ok(remote),
        None => Ok(Target::new(&Options::new(globals, args)?)?
            .start(globals)?
            .0),
    }
}

/// The remote gateway, or the local one after a start.
fn live_endpoint(globals: &Globals, args: &Arguments) -> io::Result<Endpoint> {
    if let Some(endpoint) = Endpoint::local(globals, args)? {
        return Ok(endpoint);
    }
    if let Some(remote) = Endpoint::remote(globals)? {
        remote.health()?;
        return Ok(remote);
    }
    let options = Options::new(globals, args)?;
    Ok(Target::new(&options)?.start(globals)?.0)
}

fn sdk_command(
    globals: &Globals,
    command: vis_cli::SdkCommand,
    args: &Arguments,
) -> io::Result<Output> {
    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    ))]
    if let Some(endpoint) = Endpoint::local(globals, args)? {
        return local::sdk(&endpoint, globals, command, args);
    }
    let _ = (globals, command, args);
    Err(argument(
        "SDK access requires the verified LOCAL executable.",
    ))
}

fn execute(
    globals: &Globals,
    command: GatewayCommand,
    args: &Arguments,
    temp: Option<&Path>,
) -> io::Result<Output> {
    match command {
        GatewayCommand::Infer => {
            let body = infer::body(args)?;
            infer::execute(&inference_endpoint(globals, args)?, body)
        }
        // Without local inference, the gateway gives typed absent-backend answers.
        GatewayCommand::DecisionModels => {
            media::decisions_status(&inference_endpoint(globals, args)?)
        }
        GatewayCommand::Speech(command) => {
            media::execute(&inference_endpoint(globals, args)?, command, args)
        }
        GatewayCommand::Automations(command) => {
            automations::call(&live_endpoint(globals, args)?, command, args)
        }
        GatewayCommand::Providers(command) => provider::execute(globals, command, args),
        GatewayCommand::Mcp(command) => mcp::execute(globals, command, args),
        GatewayCommand::Pair => {
            #[cfg(all(
                feature = "identity-bootstrap",
                any(target_os = "macos", target_os = "linux")
            ))]
            if let Some(root) = local::root()? {
                if let Some(alias) = globals.gateway.as_deref() {
                    return local::pair(&Endpoint::pinned(root, globals, args)?, alias);
                }
                local::reject_gateway_overrides(globals)?;
                return crate::local_operator::run(
                    Some(root),
                    crate::local_operator::Action::Pair,
                    globals,
                    args,
                )
                .ok_or_else(|| io::Error::other("The protected LOCAL grant is unavailable."));
            }
            if args.flag(Name::Exchange) {
                return Err(argument(
                    "Offline pairing requires a protected LOCAL launcher.",
                ));
            }
            launch::pair(globals, args)
        }
        GatewayCommand::Web => {
            require_legacy(
                globals,
                args,
                "Use the paired browser to open the LOCAL gateway.",
            )?;
            launch::web(globals, args)
        }
        GatewayCommand::Login => {
            remote_control_command(globals, args, "/login")?;
            Ok(Output::stdout("Signed in to REMOTE.\n"))
        }
        GatewayCommand::Logout => {
            remote_control_command(globals, args, "/logout")?;
            Ok(Output::stdout("Signed out of REMOTE.\n"))
        }
        GatewayCommand::Forget => {
            remote_control_command(globals, args, "/forget")?;
            Ok(Output::stdout("Forgot REMOTE alias.\n"))
        }
        GatewayCommand::Sdk(command) => sdk_command(globals, command, args),
        GatewayCommand::Status => status_command(globals, args),
        GatewayCommand::Stop => stop_command(globals, args),
        GatewayCommand::Desktop => {
            require_legacy(globals, args, "Desktop is unavailable for LOCAL CLI.")?;
            desktop(globals, args, temp)
        }
    }
}

#[cfg(all(
    test,
    debug_assertions,
    feature = "identity-bootstrap",
    any(target_os = "macos", target_os = "linux")
))]
#[test]
fn local_agent_status_process() {
    if std::env::var_os("VIS_TEST_LOCAL_STATUS_PROCESS").is_none() {
        return;
    }
    let root = std::env::current_dir().unwrap().into_boxed_path();
    local::FIXTURE.with(|slot| slot.set(Some(Box::leak(root))));
    assert!(local::root().unwrap().is_some());
    crate::main_with(["gateway", "status"].map(str::to_owned).into()).unwrap();
}

fn remote_control_command(globals: &Globals, args: &Arguments, path: &str) -> io::Result<()> {
    let Some(endpoint) = Endpoint::local(globals, args)?.filter(Endpoint::is_named_remote) else {
        return Err(argument("Use a pinned LOCAL CLI with --gateway NAME."));
    };
    let reply = endpoint.exchange(Method::POST, path, None, SLOW, ANSWER_LIMIT, "text/plain")?;
    if reply.accepted()?.as_ref() != b"ok" {
        return Err(io::Error::other("Invalid REMOTE control response."));
    }
    Ok(())
}

fn status_command(globals: &Globals, args: &Arguments) -> io::Result<Output> {
    if args.flag(Name::Native) {
        #[cfg(all(
            feature = "identity-bootstrap",
            any(target_os = "linux", target_os = "macos")
        ))]
        if globals.gateway.is_none() && globals.gateway_token.is_none() && !args.flag(Name::Db) {
            return crate::client_proof::native::agent::inherited_status()
                .map_err(|_| io::Error::other("Native status refused."));
        }
        return Err(io::Error::other("Native status unavailable."));
    }
    if let Some(endpoint) = Endpoint::local(globals, args)? {
        let peer = endpoint.status()?;
        let report = if endpoint.is_named_remote() {
            peer.report_remote_identity()
        } else {
            peer.report_local_identity()
        };
        return Ok(Output::stdout(report));
    }
    if let Some(endpoint) = Endpoint::remote(globals)? {
        endpoint.health()?;
        return Ok(Output::stdout(endpoint.status()?.report(false)));
    }
    let opt = Options::new(globals, args)?;
    if crate::store::backend::is_memory(&opt.db) {
        return Ok(Output::stdout("gateway stopped\n"));
    }
    let local = Target::new(&opt)?;
    Ok(Output::stdout(match local.discover()? {
        Some((endpoint, _)) => endpoint.status()?.report(true),
        None => format!("gateway stopped db={}\n", local.db.display()),
    }))
}

fn stop_command(globals: &Globals, args: &Arguments) -> io::Result<Output> {
    let if_idle = args.flag(Name::IfIdle);
    if Endpoint::local(globals, args)?.is_some() {
        return if if_idle {
            Ok(Output::stdout(
                "The LOCAL gateway is user-owned - left alone.\n",
            ))
        } else {
            Err(argument(
                "Stop the LOCAL gateway from its foreground terminal.",
            ))
        };
    }
    match stop_legacy(globals, args, if_idle) {
        Err(error) if if_idle => Ok(Output::stdout(format!(
            "gateway status is unknown - left alone: {error}\n"
        ))),
        result => result,
    }
}

fn stop_legacy(globals: &Globals, args: &Arguments, if_idle: bool) -> io::Result<Output> {
    if globals.gateway.is_some() || Var::GatewayUrl.text().is_some() {
        return Ok(if if_idle {
            Output::stdout("gateway is a --gateway target on another machine - left alone\n")
        } else {
            Output::user_error(
                "connected to a remote gateway (--gateway / VIS_GATEWAY_URL): vis stops only the daemon it manages for this DB. Stop that gateway on the machine that runs it.",
            )
        });
    }
    let opt = Options::new(globals, args)?;
    if crate::store::backend::is_memory(&opt.db) {
        return Ok(if if_idle {
            Output::default()
        } else {
            Output::stdout("gateway stopped\n")
        });
    }
    stop(&Target::new(&opt)?, if_idle)
}

/// Run the desktop app with a gateway.
fn desktop(globals: &Globals, args: &Arguments, temp: Option<&Path>) -> io::Result<Output> {
    require_legacy(
        globals,
        args,
        "Desktop launching is unavailable for LOCAL CLI.",
    )?;
    let remote = Endpoint::remote(globals)?;
    let argv = args.raw.trim_ascii_separator();
    if argv.is_empty() {
        return Err(argument("desktop executable is required"));
    }
    let (endpoint, peer) = if let Some(endpoint) = remote {
        let peer = endpoint.health()?;
        (endpoint, peer)
    } else {
        let opt = Options::new(globals, args)?;
        if let Some(refusal) = crate::config::refusal(
            &opt.home,
            Some(&env::current_dir()?),
            vis_config::ConfigSources::default(),
        ) {
            return Ok(refusal);
        }
        Target::new(&opt)?.start(globals)?
    };
    with_child(&endpoint, &peer, globals, argv, temp)
}

trait RawArgs {
    fn trim_ascii_separator(&self) -> &[String];
}

impl RawArgs for [String] {
    fn trim_ascii_separator(&self) -> &[String] {
        let offset = self.iter().take_while(|a| a.as_str() == "--").count();
        self.get(offset..).unwrap_or_default()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn this_client_speaks_the_protocol_of_the_contract() {
        let schema: Value =
            serde_json::from_str(include_str!("../../../../contract/schema/gateway.json")).unwrap();
        let handshake = &schema["$defs"]["handshake"]["properties"];
        assert_eq!(handshake["protocol"]["const"], PROTOCOL);
        // The client sends the same number as its oldest gateway.
        assert_eq!(handshake["min_gateway"]["const"], PROTOCOL);
    }

    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    ))]
    #[test]
    fn local_requests_keep_origin_form_and_carry_no_legacy_credentials() {
        let endpoint = Endpoint::local_agent(Path::new("/protected"), None);
        let request = endpoint
            .http_request(
                Method::GET,
                "/v1/sessions?limit=1",
                None,
                "application/json",
            )
            .unwrap();
        assert_eq!(
            request.uri().path_and_query().unwrap().as_str(),
            "/v1/sessions?limit=1"
        );
        assert_eq!(request.headers()[Header::Host.name()], "localhost");
        for header in [Header::Protocol, Header::MinGateway] {
            assert_eq!(
                request.headers()[header.name()].to_str().unwrap(),
                PROTOCOL.to_string()
            );
        }
        for header in [
            Header::Authorization,
            Header::GatewaySecret,
            Header::ClientId,
            Header::ClientPid,
        ] {
            assert!(!request.headers().contains_key(header.name()));
        }
        for path in ["/healthz", "http://localhost/v1/sessions", "/v1/clients"] {
            assert!(
                endpoint
                    .http_request(Method::GET, path, None, "application/json")
                    .is_err()
            );
        }
    }

    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    ))]
    #[test]
    fn named_remote_argv_uses_the_pinned_transport_without_legacy_credentials() {
        use vis_cli::{Command, LocalCommand};

        let root = Path::new("/protected");
        let prefix = "/remote/office-2";
        let commands = [
            (
                ["projects", "list"],
                None,
                Method::GET,
                "/v1/projects?archived=include",
            ),
            (
                ["sessions", "list"],
                None,
                Method::GET,
                "/v1/sessions?archived=include&include_empty=true",
            ),
            (
                ["gateway", "status"],
                Some(GatewayCommand::Status),
                Method::GET,
                "/v1/admin/status",
            ),
            (
                ["gateway", "pair"],
                Some(GatewayCommand::Pair),
                Method::POST,
                "/pair",
            ),
            (
                ["gateway", "login"],
                Some(GatewayCommand::Login),
                Method::POST,
                "/login",
            ),
            (
                ["gateway", "logout"],
                Some(GatewayCommand::Logout),
                Method::POST,
                "/logout",
            ),
            (
                ["gateway", "forget"],
                Some(GatewayCommand::Forget),
                Method::POST,
                "/forget",
            ),
        ];
        for (words, expected, method, path) in commands {
            let (globals, command) = vis_cli::parse(
                ["--gateway", "office-2"]
                    .into_iter()
                    .chain(words)
                    .map(str::to_owned),
            );
            let args = match command {
                Command::Gateway(command, args) if Some(command) == expected => args,
                Command::Local(LocalCommand::Projects(Projects::List), args)
                    if words[0] == "projects" =>
                {
                    args
                }
                Command::Local(LocalCommand::Sessions(Sessions::List), args)
                    if words[0] == "sessions" =>
                {
                    args
                }
                _ => panic!("unexpected dispatch for {words:?}"),
            };
            let endpoint = Endpoint::pinned(root, &globals, &args).unwrap();
            assert!(matches!(&endpoint.transport, Transport::Local(pinned) if pinned == root));
            let body = (expected == Some(GatewayCommand::Pair))
                .then(|| ("text/plain", Bytes::from_static(b"invitation fixture")));
            let request = endpoint
                .http_request(method, path, body, "text/plain")
                .unwrap();
            assert_eq!(
                request.uri().path_and_query().unwrap().as_str(),
                format!("{prefix}{path}")
            );
            assert_eq!(request.headers()[Header::Host.name()], "localhost");
            assert_eq!(
                request
                    .headers()
                    .get(Header::ContentType.name())
                    .and_then(|value| value.to_str().ok()),
                (expected == Some(GatewayCommand::Pair)).then_some("text/plain")
            );
            for header in [
                Header::Authorization,
                Header::GatewaySecret,
                Header::ClientId,
                Header::ClientPid,
            ] {
                assert!(!request.headers().contains_key(header.name()));
            }
        }
        let endpoint = Endpoint::local_agent(root, Some("office-2"));
        for (method, path) in [
            (Method::POST, "/pair?other=1"),
            (Method::GET, "/logout"),
            (Method::GET, "/forget"),
            (Method::GET, "/v1/identity/state"),
            (Method::POST, "/v1/clients"),
            (Method::GET, "/healthz"),
        ] {
            assert!(
                endpoint
                    .http_request(method, path, None, "text/plain")
                    .is_err()
            );
        }
    }

    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    ))]
    #[tokio::test]
    async fn unix_http_returns_a_redirect_without_following_it() {
        let (client, server) = tokio::net::UnixStream::pair().unwrap();
        let endpoint = Endpoint::local_agent(Path::new("/protected"), None);
        let request = endpoint
            .http_request(Method::GET, "/v1/admin/status", None, "application/json")
            .unwrap();
        let service =
            hyper::service::service_fn(|request: Request<hyper::body::Incoming>| async move {
                assert_eq!(request.uri().path(), "/v1/admin/status");
                assert_eq!(request.headers()[Header::Host.name()], "localhost");
                Ok::<_, std::convert::Infallible>(
                    hyper::Response::builder()
                        .status(hyper::StatusCode::FOUND)
                        .header(Header::Location.name(), "http://localhost/v1/sessions")
                        .body(Full::new(Bytes::new()))
                        .unwrap(),
                )
            });
        let server = tokio::spawn(async move {
            hyper::server::conn::http1::Builder::new()
                .serve_connection(TokioIo::new(server), service)
                .await
        });
        let (answer, driver) = tokio::time::timeout(
            SLOW,
            send_http(client, request, &hyper::client::conn::http1::Builder::new()),
        )
        .await
        .unwrap()
        .unwrap();
        assert_eq!(answer.status(), hyper::StatusCode::FOUND);
        driver.abort();
        server.abort();
    }

    const STARTING: &str =
        r#"{"error":{"type":"gateway-starting","message":"The gateway is starting."}}"#;

    fn answer(listener: &std::net::TcpListener, status: &str, body: &str) {
        use std::io::{Read as _, Write as _};
        let (mut stream, _) = listener.accept().unwrap();
        let mut request = [0; 4096];
        let _ = stream.read(&mut request).unwrap();
        write!(
            stream,
            "HTTP/1.1 {status}\r\nContent-Type: application/json\r\nContent-Length: {}\r\nConnection: close\r\n\r\n{body}",
            body.len()
        )
        .unwrap();
    }

    fn endpoint(listener: &std::net::TcpListener) -> Endpoint {
        Endpoint {
            transport: Transport::Tcp,
            authority: listener.local_addr().unwrap().to_string(),
            prefix: String::new(),
            token: None,
            local_pid: None,
            lifecycle_min: None,
            lease: None,
        }
    }

    #[test]
    fn client_waits_for_the_store_until_the_deadline() {
        const BUSY: &str = "503 Service Unavailable";
        for (replies, timeout, expected) in [
            (
                &[BUSY, BUSY, BUSY, "200 OK"][..],
                Duration::from_secs(10),
                Ok(()),
            ),
            (
                &[BUSY][..],
                Duration::ZERO,
                Err("Gateway HTTP 503 Service Unavailable: The gateway is starting."),
            ),
        ] {
            let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
            let endpoint = endpoint(&listener);
            let server = thread::spawn(move || {
                for reply in replies {
                    answer(&listener, reply, STARTING);
                }
            });
            let ready = endpoint.await_ready(timeout);
            match expected {
                Ok(()) => ready.unwrap_or_else(|error| panic!("{replies:?}: {error}")),
                Err(status) => {
                    let error = ready.unwrap_err();
                    assert_eq!(error.to_string(), status, "{replies:?}");
                }
            }
            server.join().unwrap();
        }
    }

    #[test]
    fn an_empty_answer_is_a_success() {
        let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let endpoint = endpoint(&listener);
        let server = thread::spawn(move || answer(&listener, "204 No Content", ""));
        let deleted = endpoint.request::<IgnoredAny>(Method::DELETE, "/v1/sessions/1", None);
        deleted.unwrap();
        server.join().unwrap();
    }
}
