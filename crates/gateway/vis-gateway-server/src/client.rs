//! Native gateway discovery and launcher process plumbing.

mod automations;

use crate::{Options, argument, build_id, discovery, nonblank, release_version};
use http_body_util::{BodyExt, Full};
use hyper::{Method, Request, Uri, body::Bytes};
use hyper_util::rt::TokioIo;
use serde_json::{Value, json};
use std::{
    env, fs, io,
    net::{TcpStream, ToSocketAddrs},
    path::{Path, PathBuf},
    process::{self, Child, Command, Stdio},
    thread,
    time::{Duration, Instant},
};
use vis_cli::{Arguments, GatewayClient, GatewayCommand, Globals, Output};
use vis_codec::id::is_uuid;

mod media;

/// The wire protocol of this client. It is the protocol of the gateway in this binary.
pub(crate) const PROTOCOL: i64 = 26;

fn http_error(status: hyper::StatusCode, value: &Value) -> io::Error {
    let error = value.get("error").unwrap_or(value);
    let message = error["message"]
        .as_str()
        .or_else(|| error.as_str())
        .unwrap_or("request failed");
    io::Error::other(format!("Gateway HTTP {status}: {message}"))
}

struct Reply {
    status: hyper::StatusCode,
    body: Bytes,
    media: Option<String>,
}

pub(crate) struct Client {
    pub(crate) temp: Option<PathBuf>,
}

struct Endpoint {
    authority: String,
    prefix: String,
    token: Option<String>,
    local_pid: Option<i64>,
    lifecycle_min: Option<i64>,
    lease: Option<String>,
}

impl Endpoint {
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
        let from_env = nonblank("VIS_GATEWAY_URL");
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
            authority,
            prefix: uri.path().trim_end_matches('/').into(),
            token: globals
                .gateway_token
                .clone()
                .or_else(|| nonblank("VIS_GATEWAY_TOKEN")),
            local_pid: None,
            lifecycle_min: None,
            lease: None,
        }))
    }

    fn url(&self) -> String {
        format!("http://{}{}", self.authority, self.prefix)
    }

    fn health(&self) -> io::Result<Value> {
        let data = self.request(Method::GET, "/healthz", None)?;
        if data["status"] != "ok"
            || (self.local_pid.is_some()
                && (data["pid"].as_i64() != self.local_pid || data["secret_match"] != true))
        {
            return Err(io::Error::other(
                "The listener did not confirm the gateway identity.",
            ));
        }
        Ok(data)
    }

    /// A new daemon answers health before its store is open. Wait for the store.
    fn await_ready(&self, limit: Duration) -> io::Result<()> {
        let deadline = Instant::now() + limit;
        loop {
            let Reply { status, body, .. } = self.exchange(
                Method::GET,
                "/readyz",
                None,
                Duration::from_millis(1_500),
                2_000_000,
                "application/json",
            )?;
            if status.is_success() {
                return Ok(());
            }
            if status != hyper::StatusCode::SERVICE_UNAVAILABLE || Instant::now() >= deadline {
                return Err(http_error(
                    status,
                    &serde_json::from_slice(&body).unwrap_or_default(),
                ));
            }
            thread::sleep(Duration::from_millis(100));
        }
    }

    fn request(&self, method: Method, path: &str, body: Option<Value>) -> io::Result<Value> {
        let reply = self.raw_request(
            method,
            path,
            body.map(|v| ("application/json", Bytes::from(v.to_string()))),
            Duration::from_millis(1_500),
            2_000_000,
        )?;
        serde_json::from_slice(&reply)
            .map_err(|_| io::Error::other("The gateway did not return JSON."))
    }

    fn raw_request(
        &self,
        method: Method,
        path: &str,
        body: Option<(&str, Bytes)>,
        timeout: Duration,
        limit: usize,
    ) -> io::Result<Bytes> {
        let Reply { status, body, .. } =
            self.exchange(method, path, body, timeout, limit, "application/json")?;
        if !status.is_success() {
            return Err(http_error(
                status,
                &serde_json::from_slice(&body).unwrap_or_default(),
            ));
        }
        Ok(body)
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
        let rt = tokio::runtime::Builder::new_current_thread()
            .enable_all()
            .build()?;
        rt.block_on(async {
            tokio::time::timeout(timeout, async {
                let (response, driver) = self.send(method, path, body, accept).await?;
                let status = response.status();
                let media = if accept == "application/json" {
                    None
                } else {
                    response
                        .headers()
                        .get("content-type")
                        .and_then(|value| value.to_str().ok())
                        .map(str::to_owned)
                };
                let body = http_body_util::Limited::new(response.into_body(), limit)
                    .collect()
                    .await
                    .map_err(|_| io::Error::other("Invalid gateway response body"))?
                    .to_bytes();
                driver.abort();
                Ok(Reply {
                    status,
                    body,
                    media,
                })
            })
            .await
            .map_err(|_| io::Error::new(io::ErrorKind::TimedOut, "Gateway request timed out"))?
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
        let socket = tokio::net::TcpStream::connect(&self.authority)
            .await
            .map_err(|error| self.unanswered(&error))?;
        let (mut client, connection) = hyper::client::conn::http1::handshake(TokioIo::new(socket))
            .await
            .map_err(io::Error::other)?;
        let driver = tokio::spawn(connection);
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
            .header("host", &self.authority)
            .header("connection", "close")
            .header("accept", accept)
            .header("accept-encoding", "identity")
            .header("x-vis-protocol", PROTOCOL)
            .header("x-vis-min-gateway-protocol", min)
            .header("x-vis-client", "vis")
            .header("x-vis-client-version", release_version());
        if let Some(pid) = self.local_pid.map(|_| process::id()) {
            builder = builder.header("x-vis-client-pid", pid);
        }
        if let Some(id) = self.lease.as_ref() {
            builder = builder.header("x-vis-client-id", id);
        }
        if let Some(token) = self.token.as_ref() {
            builder = builder
                .header("authorization", format!("Bearer {token}"))
                .header("x-vis-gateway-secret", token);
        }
        let bytes = if let Some((media, bytes)) = body {
            builder = builder.header("content-type", media);
            bytes
        } else {
            Bytes::new()
        };
        let request = builder
            .body(Full::new(bytes))
            .map_err(|_| argument("Invalid gateway request"))?;
        let response = client
            .send_request(request)
            .await
            .map_err(io::Error::other)?;
        Ok((response, driver))
    }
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

    fn discover(&self) -> io::Result<Option<(Endpoint, Value)>> {
        let entry = discovery::Registry::read(&self.path(".json"));
        let (Some(pid), Some(host), Some(port), Some(secret), Some(db)) = (
            entry["pid"].as_i64(),
            entry["host"].as_str(),
            entry["port"].as_u64().and_then(|p| u16::try_from(p).ok()),
            entry["secret"].as_str(),
            entry["db"].as_str(),
        ) else {
            return Ok(None);
        };
        if !discovery::pid_alive(pid) || port == 0 || secret.is_empty() || self.db != Path::new(db)
        {
            return Ok(None);
        }
        // Every concrete native bind serves loopback too, which also avoids routing the credential off this host.
        let host = if crate::server::host_name(host) == "::" {
            "[::1]"
        } else {
            "127.0.0.1"
        };
        let mut endpoint = Endpoint {
            authority: format!("{host}:{port}"),
            prefix: String::new(),
            token: Some(secret.into()),
            local_pid: Some(pid),
            lifecycle_min: None,
            lease: None,
        };
        let health = endpoint.health()?;
        let health_db = health["db"]
            .as_str()
            .ok_or_else(|| io::Error::other("Gateway health did not name its database"))?;
        if discovery::canonical_db(Path::new(health_db))? != self.db {
            return Err(io::Error::other("The gateway serves another DB."));
        }
        endpoint.lifecycle_min = health["protocol"]["protocol"]
            .as_i64()
            .filter(|n| (1..PROTOCOL).contains(n));
        Ok(Some((endpoint, health)))
    }

    fn start(&self, globals: &Globals) -> io::Result<(Endpoint, Value)> {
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
        if let Some((endpoint, health)) = found {
            if !should_upgrade(&health)
                || !idle(&endpoint.request(Method::GET, "/v1/admin/status", None)?)
            {
                return Ok((endpoint, health));
            }
            endpoint.request(Method::POST, "/v1/admin/stop", None)?;
            let deadline = Instant::now() + Duration::from_secs(8);
            while (endpoint.local_pid.is_some_and(discovery::pid_alive)
                || listening(&endpoint.authority))
                && Instant::now() < deadline
            {
                thread::sleep(Duration::from_millis(100));
            }
            if listening(&endpoint.authority)
                || endpoint.local_pid.is_some_and(discovery::pid_alive)
            {
                return Err(io::Error::other("The old gateway did not stop."));
            }
        }
        let boot = self.path(".boot.json");
        let live_boot = discovery::Registry::read(&boot)["pid"]
            .as_i64()
            .is_some_and(discovery::pid_alive);
        let port = nonblank("VIS_GATEWAY_START_PORT")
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

    fn await_start(&self, mut child: Option<Child>) -> io::Result<(Endpoint, Value)> {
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
        let mut opts = fs::OpenOptions::new();
        opts.write(true).create_new(true);
        #[cfg(unix)]
        {
            use std::os::unix::fs::OpenOptionsExt;
            opts.mode(0o600);
        }
        let out = opts.open(&log)?;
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
            .env("VIS_HOME", &self.opt.home)
            .env("VIS_GATEWAY_MANAGED", "1")
            .env_remove("VIS_GATEWAY_URL")
            .env_remove("VIS_GATEWAY_TOKEN")
            .stdin(Stdio::null())
            .stderr(Stdio::from(out.try_clone()?))
            .stdout(Stdio::from(out));
        if self.opt.force_token {
            cmd.arg("--require-token");
        }
        if let Some(runtime) = &globals.runtime {
            cmd.env("VIS_RUNTIME", runtime);
        }
        #[cfg(unix)]
        {
            use std::os::unix::process::CommandExt;
            cmd.process_group(0);
        }
        let mut child = cmd.spawn()?;
        let data = json!({"pid": child.id(), "started_at": started_at});
        if let Err(err) = discovery::write_atomic(boot, data.to_string().as_bytes()) {
            let _ = child.kill();
            let _ = child.wait();
            return Err(err);
        }
        // The daemon can publish before this launcher writes the boot record.
        if discovery::Registry::read(&self.path(".json"))["pid"] == child.id() {
            let _ = fs::remove_file(boot);
        }
        Ok(child)
    }
}

fn listening(authority: &str) -> bool {
    authority.to_socket_addrs().is_ok_and(|mut addrs| {
        addrs.any(|addr| TcpStream::connect_timeout(&addr, Duration::from_millis(300)).is_ok())
    })
}

pub(crate) use vis_gateway_core::snapshot::trajectory::utc_date;

fn idle(status: &Value) -> bool {
    status["status"] == "running"
        && status["managed"] == true
        && status["clients"].as_u64() == Some(0)
        && status["running_turns"].as_u64() == Some(0)
}

fn release(v: &str) -> Option<Vec<i64>> {
    let mut parts: Vec<_> = v
        .trim()
        .split(['-', '+'])
        .next()?
        .split('.')
        .map(|s| {
            (!s.is_empty() && s.bytes().all(|b| b.is_ascii_digit()))
                .then(|| s.parse::<i64>().ok())
                .flatten()
        })
        .collect::<Option<_>>()?;
    while parts.last() == Some(&0) {
        parts.pop();
    }
    Some(parts)
}

fn should_upgrade(status: &Value) -> bool {
    let protocol = &status["protocol"];
    let ours = release(release_version());
    let peer = protocol["version"].as_str().and_then(release);
    if let Some((ours, peer)) = ours.zip(peer)
        && ours != peer
    {
        return ours > peer;
    }
    build_id()
        .zip(protocol["build"].as_str())
        .is_some_and(|(ours, peer)| ours != peer)
}

fn build_label(version: &str, build: Option<&str>) -> String {
    match build {
        Some(b) if version == "dev" => format!("{version} ({b})"),
        _ => version.into(),
    }
}

fn status_line(data: &Value) -> String {
    let host = data["host"].as_str().unwrap_or_default();
    let host = if host.contains(':') {
        format!("[{}]", crate::server::host_name(host))
    } else {
        host.into()
    };
    let auth = if data["require_token"] == true {
        "token"
    } else {
        "loopback-disabled"
    };
    let number = |name| {
        data[name]
            .as_i64()
            .map(|n| n.to_string())
            .unwrap_or_default()
    };
    let version = data["protocol"]["version"].as_str().unwrap_or("unknown");
    let build = data["protocol"]["build"]
        .as_str()
        .map_or_else(String::new, |s| format!(" build={s}"));
    format!(
        "gateway running pid={} url=http://{host}:{} db={} clients={} running-turns={} auth={auth} version={version}{build}\n",
        number("pid"),
        number("port"),
        data["db"].as_str().unwrap_or_default(),
        number("clients"),
        number("running_turns")
    )
}

fn status_report(data: &Value, local: bool) -> String {
    if data["status"] != "running" {
        return data["db"].as_str().map_or_else(
            || "gateway stopped\n".to_owned(),
            |db| format!("gateway stopped db={db}\n"),
        );
    }
    let mut report = status_line(data);
    let version = data["protocol"]["version"].as_str().unwrap_or("unknown");
    let ours = build_label(release_version(), build_id().as_deref());
    if release(version)
        .zip(release(release_version()))
        .is_some_and(|(peer, our)| peer > our)
    {
        report.push_str(&format!("a newer Vis is running the gateway: {version} - this build is {ours} - install it here with: vis-agent update\n"));
    } else if local && should_upgrade(data) {
        let note = if idle(data) {
            "the next session starts on it".to_owned()
        } else if data["managed"] == false {
            let pid = data["pid"]
                .as_i64()
                .map_or_else(String::new, |p| format!(" (pid {p})"));
            format!(
                "the running daemon is user-owned{pid} - stop and start it yourself to pick it up"
            )
        } else if let Some((clients, turns)) =
            data["clients"].as_u64().zip(data["running_turns"].as_u64())
        {
            format!(
                "it is picked up once nothing is using this one ({}, {})",
                plural(clients, "client"),
                plural(turns, "running turn")
            )
        } else {
            "it is picked up once this one is no longer in use".to_owned()
        };
        report.push_str(&format!("this build is {ours} - {note}\n"));
    }
    report
}

fn await_registry_exit(target: &Target<'_>, endpoint: &Endpoint) -> bool {
    let deadline = Instant::now() + Duration::from_secs(8);
    let registry = target.path(".json");
    while Instant::now() < deadline {
        let entry = discovery::Registry::read(&registry);
        if entry["pid"].as_i64() != endpoint.local_pid && !listening(&endpoint.authority) {
            return true;
        }
        thread::sleep(Duration::from_millis(50));
    }
    false
}

fn plural(n: u64, unit: &str) -> String {
    format!("{n} {unit}{}", if n == 1 { "" } else { "s" })
}

fn stop(target: &Target<'_>, if_idle: bool) -> io::Result<Output> {
    let Some((endpoint, health)) = target.discover()? else {
        return Ok(if if_idle {
            Output::default()
        } else {
            Output::stdout("gateway stopped\n")
        });
    };
    let status = if if_idle {
        endpoint.request(Method::GET, "/v1/admin/status", None)?
    } else {
        health
    };
    let pid = endpoint
        .local_pid
        .ok_or_else(|| io::Error::other("The gateway is not local."))?;
    let clients = status["clients"].as_u64().unwrap_or(0);
    let turns = status["running_turns"].as_u64().unwrap_or(0);
    let version = build_label(release_version(), build_id().as_deref());
    let output = if if_idle && !idle(&status) {
        if status["managed"] == false {
            format!(
                "gateway is user-owned (pid {pid}) - restart it yourself when ready:\n  vis-agent gateway stop && vis-agent gateway start\n"
            )
        } else {
            format!(
                "gateway still running ({}, {}) - left alone, still serving the old build.\n  Quit those sessions and the next vis picks up {version} by itself; to bounce it now:\n  vis-agent gateway stop\n",
                plural(clients, "client"),
                plural(turns, "running turn")
            )
        }
    } else {
        let response = endpoint.request(Method::POST, "/v1/admin/stop", None)?;
        if response["stopping"] != true {
            return Err(io::Error::other("The gateway did not confirm stop."));
        }
        let clear = await_registry_exit(target, &endpoint);
        if if_idle && clear {
            format!("gateway stopped - next session starts on {version}\n")
        } else if clear {
            "gateway stopped\n".to_owned()
        } else {
            let mut cost = Vec::new();
            if clients > 0 {
                cost.push(format!("releasing {}", plural(clients, "client")));
            }
            if turns > 0 {
                cost.push(format!("draining {}", plural(turns, "running turn")));
            }
            let cost = if cost.is_empty() {
                String::new()
            } else {
                format!(" - {}", cost.join(", "))
            };
            format!("gateway stopping (pid {pid}){cost}\n")
        }
    };
    Ok(Output::stdout(output))
}

fn with_child(
    endpoint: Endpoint,
    health: Value,
    globals: &Globals,
    args: &[String],
    temp: Option<&Path>,
) -> io::Result<Output> {
    let protocol = &health["protocol"];
    if protocol["protocol"].as_i64().is_none_or(|n| n < PROTOCOL)
        || protocol["min_client"].as_i64().is_none_or(|n| n > PROTOCOL)
    {
        return Err(io::Error::other(
            "The gateway protocol is incompatible with this engine.",
        ));
    }
    let mut register = json!({"kind": "cli-client"});
    if endpoint.local_pid.is_some() {
        register["pid"] = json!(process::id());
    }
    let lease = endpoint.request(Method::POST, "/v1/clients", Some(register))?;
    let id = lease["client_id"]
        .as_str()
        .filter(|s| is_uuid(s))
        .ok_or_else(|| io::Error::other("Gateway response omitted the client id"))?;
    let (program, rest) = args
        .split_first()
        .ok_or_else(|| io::Error::other("Missing client command."))?;
    let mut child = Command::new(program);
    let url = endpoint.url();
    child.args(rest).env("VIS_GATEWAY_URL", &url).env(
        "VIS_GATEWAY_TOKEN",
        endpoint.token.as_deref().unwrap_or_default(),
    );
    if let Some(runtime) = &globals.runtime {
        child.env("VIS_RUNTIME", runtime);
    }
    if let Some(temp) = temp {
        child.env("TMPDIR", temp);
    }
    let result = child.status();
    let _ = endpoint.request(Method::DELETE, &format!("/v1/clients/{id}"), None);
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
        let result = execute(globals, command, &args, self.temp.as_deref());
        match result {
            Ok(out) => out,
            Err(err) if command == GatewayCommand::Stop && args.flag("if-idle") => {
                Output::stdout(format!("gateway status is unknown - left alone: {err}\n"))
            }
            Err(err) => Output::user_error(err),
        }
    }
}

mod history;
mod infer;
pub(crate) mod launch;
mod mcp;
mod one_shot;
mod provider;
mod set;
mod structured;
mod table;

/// The time that a client waits for a new daemon to open its store.
const STORE_WAIT: Duration = Duration::from_secs(60);

fn attached(globals: &Globals, args: &Arguments) -> io::Result<Endpoint> {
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

pub(crate) fn doctor_command(globals: &Globals, args: &Arguments) -> Output {
    launch::doctor(globals, args).unwrap_or_else(Output::user_error)
}

pub(crate) fn print_command(globals: &Globals, args: &Arguments) -> Output {
    one_shot::execute(globals, args).unwrap_or_else(Output::user_error)
}

pub(crate) fn provider_command(globals: &Globals, op: &str, args: &Arguments) -> Output {
    provider::execute(globals, op, args).unwrap_or_else(Output::user_error)
}

pub(crate) fn history_command(
    globals: &Globals,
    path: &[&str],
    args: &Arguments,
) -> Option<Output> {
    if path == ["set", "runtime"] {
        return Some(set::runtime(globals, args).unwrap_or_else(Output::user_error));
    }
    // A bare `sessions` or `projects` lists them, as in Vis.
    let path = match path {
        ["sessions"] => &["sessions", "list"][..],
        ["projects"] => &["projects", "list"],
        _ => path,
    };
    if !matches!(path, ["sessions" | "projects", _]) {
        return None;
    }
    Some(history::execute(globals, path, args).unwrap_or_else(Output::user_error))
}

fn inference_endpoint(globals: &Globals, args: &Arguments) -> io::Result<Endpoint> {
    match Endpoint::remote(globals)? {
        Some(remote) => Ok(remote),
        None => Ok(Target::new(&Options::new(globals, args)?)?
            .start(globals)?
            .0),
    }
}

fn execute(
    globals: &Globals,
    command: GatewayCommand,
    args: &Arguments,
    temp: Option<&Path>,
) -> io::Result<Output> {
    if let GatewayCommand::Domain(["infer"]) = command {
        let body = infer::body(args)?;
        return infer::execute(&inference_endpoint(globals, args)?, body);
    }
    // Without local inference, the gateway gives typed absent-backend answers.
    if let GatewayCommand::Domain(path @ (["speech", ..] | ["decisions", "models", "status"])) =
        command
    {
        return media::execute(&inference_endpoint(globals, args)?, path, args);
    }
    if let GatewayCommand::Domain(["automations", operation]) = command {
        let endpoint = match Endpoint::remote(globals)? {
            Some(remote) => {
                remote.health()?;
                remote
            }
            None => {
                Target::new(&Options::new(globals, args)?)?
                    .start(globals)?
                    .0
            }
        };
        return automations::call(&endpoint, operation, args);
    }
    if let GatewayCommand::Domain(["providers", provider]) = command {
        return provider::execute(globals, provider, args);
    }
    if let GatewayCommand::Domain(["mcp", operation]) = command {
        return mcp::execute(globals, operation, args);
    }
    match command {
        GatewayCommand::Pair => return launch::pair(globals, args),
        GatewayCommand::Web => return launch::web(globals, args),
        GatewayCommand::Domain(_) => return Ok(Output::unimplemented()),
        _ => {}
    }
    if command == GatewayCommand::Stop
        && (globals.gateway.is_some() || nonblank("VIS_GATEWAY_URL").is_some())
    {
        return Ok(if args.flag("if-idle") {
            Output::stdout("gateway is a --gateway target on another machine - left alone\n")
        } else {
            Output::user_error(
                "connected to a remote gateway (--gateway / VIS_GATEWAY_URL): vis stops only the daemon it manages for this DB. Stop that gateway on the machine that runs it.",
            )
        });
    }
    let remote = Endpoint::remote(globals)?;
    match command {
        GatewayCommand::Status => {
            if let Some(endpoint) = remote {
                endpoint.health()?;
                let data = endpoint.request(Method::GET, "/v1/admin/status", None)?;
                return Ok(Output::stdout(status_report(&data, false)));
            }
            let opt = Options::new(globals, args)?;
            if crate::store::backend::is_memory(&opt.db) {
                return Ok(Output::stdout("gateway stopped\n"));
            }
            let local = Target::new(&opt)?;
            if let Some((endpoint, _)) = local.discover()? {
                let data = endpoint.request(Method::GET, "/v1/admin/status", None)?;
                Ok(Output::stdout(status_report(&data, true)))
            } else {
                Ok(Output::stdout(format!(
                    "gateway stopped db={}\n",
                    local.db.display()
                )))
            }
        }
        GatewayCommand::Stop => {
            let opt = Options::new(globals, args)?;
            if crate::store::backend::is_memory(&opt.db) {
                return Ok(if args.flag("if-idle") {
                    Output::default()
                } else {
                    Output::stdout("gateway stopped\n")
                });
            }
            stop(&Target::new(&opt)?, args.flag("if-idle"))
        }
        GatewayCommand::Desktop => {
            let argv = args.raw.trim_ascii_separator();
            if argv.is_empty() {
                return Err(argument("desktop executable is required"));
            }
            let (endpoint, health) = if let Some(endpoint) = remote {
                let health = endpoint.health()?;
                (endpoint, health)
            } else {
                let opt = Options::new(globals, args)?;
                if let Some(refusal) = crate::config::refusal(
                    &opt.home,
                    Some(&env::current_dir()?),
                    vis_config::ConfigSources::default(),
                ) {
                    return Ok(refusal);
                }
                Target::new(&Options::new(globals, args)?)?.start(globals)?
            };
            with_child(endpoint, health, globals, argv, temp)
        }
        _ => Ok(Output::unimplemented()),
    }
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

    #[test]
    fn release_order_matches_numeric_dotted_segments() {
        assert_eq!(release(" 0.2-rc1 "), release("0.2.0+build"));
        assert!(release("0.1.10") > release("0.1.9"));
        assert!(release("dev").is_none());
        assert!(release("0..2").is_none());
    }

    fn answer(listener: &std::net::TcpListener, status: &str) {
        use std::io::{Read as _, Write as _};
        let (mut stream, _) = listener.accept().unwrap();
        let mut request = [0; 4096];
        let _ = stream.read(&mut request).unwrap();
        let body = r#"{"error":{"message":"The gateway is starting."}}"#;
        write!(
            stream,
            "HTTP/1.1 {status}\r\nContent-Type: application/json\r\nContent-Length: {}\r\nConnection: close\r\n\r\n{body}",
            body.len()
        )
        .unwrap();
    }

    fn endpoint(listener: &std::net::TcpListener) -> Endpoint {
        Endpoint {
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
        const STARTING: &str = "503 Service Unavailable";
        for (replies, timeout, expected) in [
            (
                &[STARTING, STARTING, STARTING, "200 OK"][..],
                Duration::from_secs(10),
                Ok(()),
            ),
            (&[STARTING][..], Duration::ZERO, Err("503")),
        ] {
            let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
            let endpoint = endpoint(&listener);
            let server = thread::spawn(move || {
                for reply in replies {
                    answer(&listener, reply);
                }
            });
            let ready = endpoint.await_ready(timeout);
            match expected {
                Ok(()) => ready.unwrap_or_else(|error| panic!("{replies:?}: {error}")),
                Err(status) => {
                    let error = ready.unwrap_err();
                    assert!(error.to_string().contains(status), "{replies:?}: {error}");
                }
            }
            server.join().unwrap();
        }
    }
}
