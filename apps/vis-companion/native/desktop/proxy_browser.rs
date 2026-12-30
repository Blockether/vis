//! The in-app browsers for private links: links to hosts that only the gateway can reach.
//!
//! A web view proxy cannot send credentials, and the proxy of the gateway needs the gateway
//! token. So a relay on the loopback interface is the proxy of the browser. The relay sends
//! the allowed domains to the gateway proxy with the token, and the other hosts direct.
//!
//! The private link window and each Browser profile have separate relays. Tabs in a Space
//! share one port because WebKit assigns the proxy to the website data store and WebView2
//! uses one proxy argument per data directory.
//!
//! The rules are the rules of the gateway and of `src/lib/private-links.ts`. The shared cases
//! are in `contract/fixtures/proxy-routes.json`.

use std::collections::HashMap;
use std::io;
use std::sync::{Arc, LazyLock, Mutex};
use std::time::Duration;
use tokio::io::{AsyncReadExt, AsyncWriteExt, copy_bidirectional};
use tokio::net::{TcpListener, TcpStream};
use tokio::sync::watch;

/// The label of the browser window. The capability of the main window does not name it, so
/// the pages in it get no Vis commands.
const LABEL: &str = "vis-private-link";
/// The largest request head that the relay reads.
const MAX_HEAD: usize = 64 * 1024;
/// The time that a client has to send its request head.
const HEAD_TIMEOUT: Duration = Duration::from_secs(30);

/// The relay of the private link window.
static PRIVATE_LINKS: LazyLock<Relay> = LazyLock::new(Relay::new);
/// A random tab ID names the native child, never its persistent storage.
#[derive(Clone, Copy, Hash, Eq, PartialEq, serde::Deserialize)]
pub struct PanelId(pub [u8; 16]);

impl PanelId {
    pub fn label(self) -> String {
        format!("vis-browser-{:032x}", u128::from_be_bytes(self.0))
    }
}

/// Companion keeps a distinct UUID v4 for each Space on each gateway.
#[derive(Clone, Copy, Hash, Eq, PartialEq, serde::Deserialize)]
#[serde(try_from = "[u8; 16]")]
pub struct ProfileId(pub [u8; 16]);

impl TryFrom<[u8; 16]> for ProfileId {
    type Error = &'static str;

    fn try_from(bytes: [u8; 16]) -> Result<Self, Self::Error> {
        if bytes[6] & 0xf0 != 0x40 || bytes[8] & 0xc0 != 0x80 {
            return Err("Invalid Browser profile.");
        }
        Ok(Self(bytes))
    }
}

struct ProfileRelay {
    profile: ProfileId,
    relay: Relay,
}

// Each tab owns exactly one reference. The last close drops the route sender.
static PANELS: LazyLock<Mutex<HashMap<PanelId, Arc<ProfileRelay>>>> = LazyLock::new(Mutex::default);

fn panels() -> std::sync::MutexGuard<'static, HashMap<PanelId, Arc<ProfileRelay>>> {
    PANELS.lock().unwrap_or_else(|error| error.into_inner())
}

/// The proxy of the gateway and its rules. All connections share one route.
#[derive(PartialEq)]
struct Route {
    host: String,
    port: u16,
    /// The `Proxy-Authorization` value with the gateway token. Secret: keep it out of logs.
    authorization: String,
    /// Domains from `domain_key`.
    allowed: Vec<String>,
    denied: Vec<String>,
    ports: Vec<u16>,
}

fn host_key(host: &str) -> String {
    host.trim()
        .trim_start_matches('[')
        .trim_end_matches(']')
        .to_ascii_lowercase()
        .trim_end_matches('.')
        .to_string()
}

/// The domain of `example.com` or `*.example.com`. A pattern without a domain matches nothing.
fn domain_key(pattern: &str) -> Option<String> {
    let key = host_key(pattern);
    let domain = key.strip_prefix("*.").unwrap_or(&key);
    (!domain.is_empty() && domain != "*").then(|| domain.to_string())
}

/// True when `host` is one of the domains or a subdomain of one.
fn in_domains(domains: &[String], host: &str) -> bool {
    domains.iter().any(|domain| {
        host.strip_suffix(domain.as_str())
            .is_some_and(|rest| rest.is_empty() || rest.ends_with('.'))
    })
}

impl Route {
    fn new(options: ProxyRouteOptions) -> Result<Self, String> {
        let host = host_key(&options.proxy_host);
        if host.is_empty() || options.token.is_empty() {
            return Err("The gateway proxy is not valid.".into());
        }
        let domains = |patterns: &[String]| -> Vec<String> {
            patterns.iter().filter_map(|p| domain_key(p)).collect()
        };
        let credentials = format!("{}:vis", options.token);
        Ok(Self {
            host,
            port: options.proxy_port,
            authorization: format!("Basic {}", base64(credentials.as_bytes())),
            allowed: domains(&options.allowed_domains),
            denied: domains(&options.denied_domains),
            ports: options.ports,
        })
    }

    /// True when the gateway opens this host and port.
    fn covers(&self, host: &str, port: u16) -> bool {
        let host = host_key(host);
        self.ports.contains(&port)
            && !in_domains(&self.denied, &host)
            && in_domains(&self.allowed, &host)
    }
}

type SharedRoute = Option<Arc<Route>>;

/// One loopback proxy with its own port and route.
struct Relay {
    route: watch::Sender<SharedRoute>,
    port: Mutex<Option<u16>>,
}

impl Relay {
    fn new() -> Self {
        Self {
            route: watch::Sender::new(None),
            port: Mutex::new(None),
        }
    }

    /// Use `route` from now on. A different route closes the gateway connections of the old one.
    fn set_route(&self, route: Option<Route>) {
        self.route.send_if_modified(|current| {
            let changed = current.as_deref() != route.as_ref();
            if changed {
                *current = route.map(Arc::new);
            }
            changed
        });
    }

    /// The port of the relay. The first call starts it.
    fn port(&self) -> io::Result<u16> {
        let mut started = self.port.lock().unwrap_or_else(|error| error.into_inner());
        if let Some(port) = *started {
            return Ok(port);
        }
        let listener = std::net::TcpListener::bind(("127.0.0.1", 0))?;
        listener.set_nonblocking(true)?;
        let port = listener.local_addr()?.port();
        let runtime = tauri::async_runtime::handle();
        let _context = runtime.inner().enter();
        let listener = TcpListener::from_std(listener)?;
        tauri::async_runtime::spawn(accept(listener, self.route.subscribe()));
        *started = Some(port);
        Ok(port)
    }

    /// Start the relay, use `route`, and give the proxy URL for the web view.
    fn open(&self, route: Option<Route>) -> Result<tauri::Url, String> {
        let port = self.port().map_err(|error| error.to_string())?;
        let url = tauri::Url::parse(&format!("http://127.0.0.1:{port}"))
            .map_err(|error| error.to_string())?;
        self.set_route(route);
        Ok(url)
    }
}

async fn accept(listener: TcpListener, mut routes: watch::Receiver<SharedRoute>) {
    loop {
        let accepted = tokio::select! {
            biased;
            changed = routes.changed() => {
                if changed.is_err() { return; }
                continue;
            }
            accepted = listener.accept() => accepted,
        };
        match accepted {
            Ok((client, _)) => {
                tauri::async_runtime::spawn(relay(client, routes.clone()));
            }
            // For example no free file descriptors. Give open connections time to close.
            Err(_) => tokio::time::sleep(Duration::from_millis(100)).await,
        }
    }
}

/// True when this build can send a browser window through a proxy. A macOS build needs the
/// `macos-proxy` feature, which Pake sets on macOS 14 and later.
#[tauri::command]
pub fn proxy_browser_available() -> bool {
    cfg!(any(not(target_os = "macos"), feature = "macos-proxy"))
}

/// The gateway proxy, its token and its rules. `token` is secret: keep it out of logs.
#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct ProxyRouteOptions {
    proxy_host: String,
    proxy_port: u16,
    token: String,
    allowed_domains: Vec<String>,
    denied_domains: Vec<String>,
    ports: Vec<u16>,
}

/// The desktop command receives the same options as the phone plugin.
#[derive(serde::Deserialize)]
pub struct ProxyBrowserOptions {
    url: String,
    #[serde(flatten)]
    route: ProxyRouteOptions,
}

/// Keep the same proxy argument for the lifetime of the browser profile.
/// With no gateway policy, connections go directly to the host.
pub fn panel_proxy(
    panel: PanelId,
    profile: ProfileId,
    options: Option<ProxyRouteOptions>,
) -> Result<tauri::Url, String> {
    let route = options.map(Route::new).transpose()?;
    let mut registry = panels();
    if registry
        .get(&panel)
        .is_some_and(|entry| entry.profile != profile)
    {
        return Err("Browser tab belongs to another profile.".into());
    }
    let shared = registry
        .values()
        .find(|entry| entry.profile == profile)
        .cloned()
        .unwrap_or_else(|| {
            Arc::new(ProfileRelay {
                profile,
                relay: Relay::new(),
            })
        });
    let url = shared.relay.open(route)?;
    registry.insert(panel, shared);
    Ok(url)
}

#[cfg(not(target_os = "macos"))]
pub fn owns_profile(panel: PanelId, profile: ProfileId) -> bool {
    panels()
        .get(&panel)
        .is_some_and(|entry| entry.profile == profile)
}

/// Updating a live policy must preserve form input, zoom and history.
pub fn set_panel_route(panel: PanelId, options: Option<ProxyRouteOptions>) -> Result<(), String> {
    panels()
        .get(&panel)
        .ok_or("Browser closed.")?
        .relay
        .set_route(options.map(Route::new).transpose()?);
    Ok(())
}

/// The listener and tunnels survive closing any tab except the profile's last one.
pub fn close_panel_proxy(panel: PanelId) {
    panels().remove(&panel);
}

/// Retire the private window's old gateway credentials as soon as Vis changes routes.
#[tauri::command]
pub fn proxy_browser_clear() {
    PRIVATE_LINKS.set_route(None);
}

/// Open `url` in the browser window, through the gateway proxy for the allowed domains.
#[tauri::command]
pub async fn proxy_browser_open(
    app: tauri::AppHandle,
    options: ProxyBrowserOptions,
) -> Result<(), String> {
    use tauri::Manager;

    if !proxy_browser_available() {
        return Err("This build cannot send a window through a proxy.".into());
    }
    let page = tauri::Url::parse(&options.url).map_err(|error| error.to_string())?;
    if !matches!(page.scheme(), "http" | "https") {
        return Err("The private link is not valid.".into());
    }
    let proxy = PRIVATE_LINKS.open(Some(Route::new(options.route)?))?;
    let title = page.host_str().unwrap_or("Private link").to_string();
    if let Some(window) = app.get_webview_window(LABEL) {
        window.navigate(page).map_err(|error| error.to_string())?;
        let _ = window.set_title(&title);
        let _ = window.unminimize();
        return window.set_focus().map_err(|error| error.to_string());
    }
    let builder = tauri::WebviewWindowBuilder::new(&app, LABEL, tauri::WebviewUrl::External(page))
        .title(title)
        .inner_size(1100.0, 800.0)
        .proxy_url(proxy);
    // A data directory of its own keeps the proxy away from the main window: a WebView2
    // environment on Windows, a web context on Linux. On macOS a private data store does that.
    #[cfg(not(target_os = "macos"))]
    let builder = builder.data_directory(
        app.path()
            .app_local_data_dir()
            .map_err(|error| error.to_string())?
            .join("private-links"),
    );
    #[cfg(target_os = "macos")]
    let builder = builder.incognito(true);
    builder
        .build()
        .map(|_| ())
        .map_err(|error| error.to_string())
}

/// The parts of one proxy request head.
struct Head<'a> {
    method: &'a str,
    host: &'a str,
    port: u16,
    /// The path of a plain HTTP request. A CONNECT request has none.
    path: Option<&'a str>,
    version: &'a str,
    /// The header lines without the request line.
    headers: &'a str,
}

fn split_host_port(authority: &str, default_port: u16) -> Option<(&str, u16)> {
    if let Some(rest) = authority.strip_prefix('[') {
        let (host, tail) = rest.split_once(']')?;
        let port = match tail.strip_prefix(':') {
            Some(port) => port.parse().ok()?,
            None => default_port,
        };
        return Some((host, port));
    }
    match authority.rsplit_once(':') {
        Some((host, port)) => Some((host, port.parse().ok()?)),
        None => Some((authority, default_port)),
    }
}

fn parse_head(text: &str) -> Option<Head<'_>> {
    let (request, headers) = text.split_once("\r\n")?;
    let mut request = request.split(' ');
    let (method, target, version) = (request.next()?, request.next()?, request.next()?);
    let (authority, path, default_port) = if method.eq_ignore_ascii_case("CONNECT") {
        (target, None, 443)
    } else {
        // A browser sends plain HTTP to a proxy in absolute form. It sends HTTPS through CONNECT.
        let rest = target.strip_prefix("http://")?;
        let (authority, path) = match rest.find('/') {
            Some(at) => rest.split_at(at),
            None => (rest, "/"),
        };
        (authority, Some(path), 80)
    };
    let (host, port) = split_host_port(authority, default_port)?;
    Some(Head {
        method,
        host,
        port,
        path,
        version,
        headers,
    })
}

impl Head<'_> {
    /// The head that goes on, to the gateway when there is a route. A direct CONNECT has none.
    fn forwarded(&self, route: Option<&Route>) -> Option<String> {
        let Self {
            method,
            host,
            port,
            version,
            ..
        } = self;
        let mut text = match (route, self.path) {
            (None, None) => return None,
            (None, Some(path)) => format!("{method} {path} {version}\r\n"),
            (Some(route), path) => {
                let authority = if host.contains(':') {
                    format!("[{host}]:{port}")
                } else {
                    format!("{host}:{port}")
                };
                let (scheme, path) = path.map_or(("", ""), |path| ("http://", path));
                let authorization = &route.authorization;
                format!(
                    "{method} {scheme}{authority}{path} {version}\r\n\
                     Proxy-Authorization: {authorization}\r\n"
                )
            }
        };
        let plain = self.path.is_some();
        for line in self.headers.split("\r\n").filter(|line| !line.is_empty()) {
            let name = line.split(':').next().unwrap_or("").trim();
            let is = |other: &str| name.eq_ignore_ascii_case(other);
            let dropped = is("proxy-authorization")
                || (plain && (is("proxy-connection") || is("connection") || is("keep-alive")));
            if !dropped {
                text.push_str(line);
                text.push_str("\r\n");
            }
        }
        // One plain request on each connection, so that a second request to another host does
        // not use the route of the first.
        text.push_str(if plain {
            "Connection: close\r\n\r\n"
        } else {
            "\r\n"
        });
        Some(text)
    }
}

/// Read until the end of the request head and give its length, or `None` when it is too large.
async fn read_head(client: &mut TcpStream, buffer: &mut Vec<u8>) -> io::Result<Option<usize>> {
    let mut searched = 0;
    loop {
        if client.read_buf(buffer).await? == 0 {
            return Err(io::ErrorKind::UnexpectedEof.into());
        }
        let end = buffer[searched..]
            .windows(4)
            .position(|window| window == b"\r\n\r\n");
        if let Some(at) = end {
            let size = searched + at + 4;
            return Ok((size <= MAX_HEAD).then_some(size));
        }
        if buffer.len() > MAX_HEAD {
            return Ok(None);
        }
        // The end can start in the last three bytes.
        searched = buffer.len().saturating_sub(3);
    }
}

// Direct connections survive policy edits, but never outlive their browser.
async fn retired(routes: &mut watch::Receiver<SharedRoute>, gateway: bool) {
    while routes.changed().await.is_ok() {
        if gateway {
            return;
        }
    }
}

async fn relay(mut client: TcpStream, mut routes: watch::Receiver<SharedRoute>) -> io::Result<()> {
    let _ = client.set_nodelay(true);
    let mut buffer = Vec::with_capacity(8192);
    let read = tokio::time::timeout(HEAD_TIMEOUT, read_head(&mut client, &mut buffer)).await;
    let Ok(end) = read else {
        return Ok(());
    };
    let Some(end) = end? else {
        return refuse(&mut client, "431 Request Header Fields Too Large").await;
    };
    let Some(head) = std::str::from_utf8(&buffer[..end])
        .ok()
        .and_then(parse_head)
    else {
        return refuse(&mut client, "400 Bad Request").await;
    };
    let route = routes
        .borrow_and_update()
        .clone()
        .filter(|route| route.covers(head.host, head.port));
    let address = match &route {
        Some(route) => (route.host.as_str(), route.port),
        None => (head.host, head.port),
    };
    let connected = tokio::select! {
        biased;
        _ = retired(&mut routes, route.is_some()) => return Ok(()),
        stream = TcpStream::connect(address) => stream,
    };
    let Ok(mut upstream) = connected else {
        return refuse(&mut client, "502 Bad Gateway").await;
    };
    let _ = upstream.set_nodelay(true);
    match head.forwarded(route.as_deref()) {
        Some(text) => upstream.write_all(text.as_bytes()).await?,
        None => {
            client
                .write_all(b"HTTP/1.1 200 Connection Established\r\n\r\n")
                .await?
        }
    }
    upstream.write_all(&buffer[end..]).await?;
    drop(buffer);
    tokio::select! {
        biased;
        _ = retired(&mut routes, route.is_some()) => Ok(()),
        result = copy_bidirectional(&mut client, &mut upstream) => result.map(|_| ()),
    }
}

async fn refuse(client: &mut TcpStream, status: &str) -> io::Result<()> {
    let text = format!("HTTP/1.1 {status}\r\nContent-Length: 0\r\nConnection: close\r\n\r\n");
    client.write_all(text.as_bytes()).await
}

fn base64(bytes: &[u8]) -> String {
    const ALPHABET: &[u8; 64] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
    let mut text = String::new();
    for group in bytes.chunks(3) {
        let n = group
            .iter()
            .enumerate()
            .fold(0u32, |n, (i, byte)| n | u32::from(*byte) << (16 - 8 * i));
        for i in 0..4 {
            text.push(if i <= group.len() {
                ALPHABET[(n >> (18 - 6 * i) & 63) as usize] as char
            } else {
                '='
            });
        }
    }
    text
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::io::{Read, Write};
    use std::net::{TcpListener, TcpStream};
    use std::sync::mpsc::{Receiver, channel};
    use std::thread;

    const WAIT: Duration = Duration::from_secs(10);

    fn profile(seed: u8) -> ProfileId {
        let mut bytes = [seed; 16];
        bytes[6] = 0x40;
        bytes[8] = 0x80;
        ProfileId::try_from(bytes).unwrap()
    }

    fn options(port: u16, token: &str, allowed: &str, ports: &[u16]) -> ProxyRouteOptions {
        ProxyRouteOptions {
            proxy_host: "127.0.0.1".into(),
            proxy_port: port,
            token: token.into(),
            allowed_domains: vec![allowed.into()],
            denied_domains: Vec::new(),
            ports: ports.to_vec(),
        }
    }

    fn receive_head(stream: &mut TcpStream) -> String {
        let (mut head, mut byte) = (Vec::new(), [0]);
        while !head.ends_with(b"\r\n\r\n") {
            stream.read_exact(&mut byte).unwrap();
            head.push(byte[0]);
        }
        String::from_utf8(head).unwrap()
    }

    fn echo(stream: &mut TcpStream, sender: std::sync::mpsc::Sender<String>) {
        let _ = sender.send(receive_head(stream));
        let _ = stream.write_all(b"HTTP/1.1 200 OK\r\n\r\n");
        let mut input = stream.try_clone().unwrap();
        let _ = io::copy(&mut input, stream);
    }

    /// A server that reports each request head, answers 200 and then echoes.
    fn server() -> (u16, Receiver<String>) {
        let listener = TcpListener::bind(("127.0.0.1", 0)).unwrap();
        let port = listener.local_addr().unwrap().port();
        let (sender, heads) = channel();
        thread::spawn(move || {
            for mut stream in listener.incoming().flatten() {
                let sender = sender.clone();
                thread::spawn(move || echo(&mut stream, sender));
            }
        });
        (port, heads)
    }

    /// Send a request head to a relay. The result is the stream and the answer head.
    fn send(relay: u16, request: &str) -> (TcpStream, String) {
        let mut stream = TcpStream::connect(("127.0.0.1", relay)).unwrap();
        stream.set_read_timeout(Some(WAIT)).unwrap();
        stream.write_all(request.as_bytes()).unwrap();
        let answer = receive_head(&mut stream);
        (stream, answer)
    }

    fn check_echo(stream: &mut TcpStream) {
        let mut answer = [0; 4];
        stream.write_all(b"ping").unwrap();
        stream.read_exact(&mut answer).unwrap();
        assert_eq!(&answer, b"ping");
    }

    /// Wait for the end of the stream. A timeout is not an end.
    fn is_closed(stream: &mut TcpStream) -> bool {
        match stream.read(&mut [0; 1]) {
            Ok(read) => read == 0,
            Err(error) => error.kind() == io::ErrorKind::ConnectionReset,
        }
    }

    fn authorization(token: &str) -> String {
        let credentials = base64(format!("{token}:vis").as_bytes());
        format!("Proxy-Authorization: Basic {credentials}\r\n")
    }

    #[derive(serde::Deserialize)]
    struct Fixture {
        groups: Vec<Group>,
    }

    #[derive(serde::Deserialize)]
    struct Group {
        allowed_domains: Vec<String>,
        denied_domains: Vec<String>,
        ports: Vec<u16>,
        cases: Vec<Case>,
    }

    #[derive(serde::Deserialize)]
    struct Case {
        url: String,
        is_proxied: bool,
    }

    /// The tests run in the Pake crate, which is in `build/` of the Companion.
    fn fixture() -> Fixture {
        let start = std::env::current_dir().unwrap();
        let path = start
            .ancestors()
            .map(|parent| parent.join("contract/fixtures/proxy-routes.json"))
            .find(|path| path.is_file())
            .expect("run the tests in the Vis checkout");
        serde_json::from_slice(&std::fs::read(path).unwrap()).unwrap()
    }

    fn is_proxied(route: &Route, text: &str) -> bool {
        tauri::Url::parse(text).is_ok_and(|url| {
            matches!(url.scheme(), "http" | "https")
                && route.covers(
                    url.host_str().unwrap(),
                    url.port_or_known_default().unwrap(),
                )
        })
    }

    #[test]
    fn follows_the_shared_rules() {
        for group in fixture().groups {
            let route = Route::new(ProxyRouteOptions {
                allowed_domains: group.allowed_domains,
                denied_domains: group.denied_domains,
                ports: group.ports,
                ..options(1, "token", "", &[])
            })
            .unwrap();
            for case in group.cases {
                let is_proxied = is_proxied(&route, &case.url);
                assert_eq!(is_proxied, case.is_proxied, "{}", case.url);
            }
        }
    }

    #[test]
    fn a_pattern_without_a_domain_matches_nothing() {
        for pattern in ["", "*", "*.", " . "] {
            let route = Route::new(options(1, "token", pattern, &[443])).unwrap();
            assert!(!route.covers("example.com", 443), "{pattern:?}");
        }
    }

    #[test]
    fn both_browsers_read_the_same_option_names() {
        let json = r#"{"url":"https://wiki.corp/","proxyHost":"gateway","proxyPort":7000,
            "token":"token","allowedDomains":["corp"],"deniedDomains":["no.corp"],"ports":[443]}"#;
        let window: ProxyBrowserOptions = serde_json::from_str(json).unwrap();
        let panel: ProxyRouteOptions = serde_json::from_str(json).unwrap();
        assert_eq!(window.url, "https://wiki.corp/");
        let route = Route::new(panel).unwrap();
        assert!(Route::new(window.route).unwrap() == route);
        assert_eq!((route.host.as_str(), route.port), ("gateway", 7000));
        assert_eq!(route.authorization, "Basic dG9rZW46dmlz");
        assert!(route.covers("wiki.corp", 443));
        assert!(!route.covers("no.corp", 443));
    }

    /// The only test that uses the private window relay.
    #[test]
    fn the_panel_and_the_window_share_no_route() {
        let id = PanelId([1; 16]);
        let (window_gateway, window_heads) = server();
        let (panel_gateway, panel_heads) = server();
        let (origin, origin_heads) = server();
        let window_options = options(window_gateway, "window-token", "both.test", &[443]);
        let window_url = PRIVATE_LINKS
            .open(Some(Route::new(window_options).unwrap()))
            .unwrap();
        let window = window_url.port().unwrap();
        // The panel also sends the origin through its gateway. The window does not.
        let panel_options = || ProxyRouteOptions {
            allowed_domains: vec!["both.test".into(), "127.0.0.1".into()],
            ..options(panel_gateway, "panel-token", "", &[443, origin])
        };
        let url = panel_proxy(id, profile(1), Some(panel_options())).unwrap();
        let panel = url.port().unwrap();
        assert_eq!(url.host_str(), Some("127.0.0.1"));
        assert_ne!(window, panel);

        let connect = "CONNECT both.test:443 HTTP/1.1\r\nHost: both.test:443\r\n\r\n";
        send(window, connect);
        let head = window_heads.recv_timeout(WAIT).unwrap();
        assert!(head.starts_with("CONNECT both.test:443 HTTP/1.1\r\n"));
        assert!(head.contains(&authorization("window-token")));
        send(panel, connect);
        let head = panel_heads.recv_timeout(WAIT).unwrap();
        assert!(head.contains(&authorization("panel-token")));

        let get = format!("GET http://127.0.0.1:{origin}/a HTTP/1.1\r\nHost: x\r\n\r\n");
        send(panel, &get);
        let head = panel_heads.recv_timeout(WAIT).unwrap();
        assert!(head.starts_with(&format!("GET http://127.0.0.1:{origin}/a HTTP/1.1\r\n")));
        assert!(head.contains(&authorization("panel-token")));
        send(window, &get);
        let head = origin_heads.recv_timeout(WAIT).unwrap();
        assert_eq!(
            head,
            "GET /a HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n"
        );

        // An error keeps the route. A cleared panel goes direct and leaves the window alone.
        assert!(panel_proxy(id, profile(1), Some(options(1, "", "both.test", &[443]))).is_err());
        assert!(panels()[&id].relay.route.borrow().is_some());
        assert_eq!(set_panel_route(id, None), Ok(()));
        send(panel, &get);
        let head = origin_heads.recv_timeout(WAIT).unwrap();
        assert!(!head.contains("Proxy-Authorization"));
        send(window, connect);
        let head = window_heads.recv_timeout(WAIT).unwrap();
        assert!(head.contains(&authorization("window-token")));

        // The panel keeps its port after a clear.
        assert_eq!(panel_proxy(id, profile(1), None), Ok(url.clone()));
        assert_eq!(panel_proxy(id, profile(1), Some(panel_options())), Ok(url));
        assert_eq!(set_panel_route(id, None), Ok(()));
        close_panel_proxy(id);
        proxy_browser_clear();
        assert!(PRIVATE_LINKS.route.borrow().is_none());
        assert!(window_heads.try_recv().is_err());
        assert!(panel_heads.try_recv().is_err());
    }

    #[test]
    fn separate_spaces_have_independent_ports_and_routes() {
        let a = PanelId([2; 16]);
        let b = PanelId([3; 16]);
        let (gateway, heads) = server();
        let first = panel_proxy(
            a,
            profile(2),
            Some(options(gateway, "first", "both.test", &[443])),
        )
        .unwrap();
        let second = panel_proxy(b, profile(3), None).unwrap();
        assert_ne!(first, second);
        assert_ne!(a.label(), b.label());
        close_panel_proxy(b);
        assert!(set_panel_route(b, None).is_err());
        send(
            first.port().unwrap(),
            "CONNECT both.test:443 HTTP/1.1\r\nHost: both.test:443\r\n\r\n",
        );
        assert!(
            heads
                .recv_timeout(WAIT)
                .unwrap()
                .contains(&authorization("first"))
        );
        close_panel_proxy(a);
    }

    #[test]
    fn sibling_tabs_share_the_proxy_until_the_last_tab_closes() {
        let a = PanelId([4; 16]);
        let b = PanelId([5; 16]);
        let space = profile(4);
        let (gateway, _heads) = server();
        let route = |token| Some(options(gateway, token, "site.test", &[443]));
        let first = panel_proxy(a, space, route("first")).unwrap();
        let port = first.port().unwrap();
        let connect = "CONNECT site.test:443 HTTP/1.1\r\n\r\n";
        let (mut original, _) = send(port, connect);
        assert_eq!(panel_proxy(b, space, route("first")), Ok(first));
        assert!(panel_proxy(a, profile(5), None).is_err());
        check_echo(&mut original);
        set_panel_route(b, route("second")).unwrap();
        assert!(is_closed(&mut original));
        let (mut replacement, _) = send(port, connect);
        close_panel_proxy(b);
        close_panel_proxy(b);
        assert!(set_panel_route(b, None).is_err());
        check_echo(&mut replacement);
        close_panel_proxy(a);
        assert!(is_closed(&mut replacement));
        assert!(set_panel_route(a, None).is_err());
    }

    #[test]
    fn a_new_route_closes_only_the_gateway_connections_of_the_old_route() {
        let (gateway, _gateway_heads) = server();
        let (origin, _origin_heads) = server();
        let route = |token| Route::new(options(gateway, token, "corp.test", &[443])).unwrap();
        let relay = Relay::new();
        let port = relay.open(Some(route("first"))).unwrap().port().unwrap();
        let connect = "CONNECT corp.test:443 HTTP/1.1\r\n\r\n";
        let (mut tunnel, _) = send(port, connect);
        let direct = format!("CONNECT 127.0.0.1:{origin} HTTP/1.1\r\n\r\n");
        let (mut direct, answer) = send(port, &direct);
        assert!(answer.starts_with("HTTP/1.1 200 Connection Established"));
        direct.write_all(b"HEAD\r\n\r\n").unwrap();
        receive_head(&mut direct);

        relay.set_route(Some(route("first")));
        check_echo(&mut tunnel);
        relay.set_route(Some(route("second")));
        assert!(is_closed(&mut tunnel));
        let (mut tunnel, _) = send(port, connect);
        check_echo(&mut tunnel);
        relay.set_route(None);
        assert!(is_closed(&mut tunnel));
        check_echo(&mut direct);
    }

    #[test]
    fn drops_proxy_headers_and_refuses_bad_requests() {
        let (origin, heads) = server();
        let relay = Relay::new();
        let port = relay.port().unwrap();
        let get = format!(
            "GET http://127.0.0.1:{origin} HTTP/1.1\r\nproxy-authorization: Basic eA==\r\n\
             Keep-Alive: 5\r\nAccept: */*\r\n\r\n"
        );
        send(port, &get);
        assert_eq!(
            heads.recv_timeout(WAIT).unwrap(),
            "GET / HTTP/1.1\r\nAccept: */*\r\nConnection: close\r\n\r\n"
        );
        // A page that uses the relay as a web server gets nothing.
        let (_, answer) = send(port, "GET / HTTP/1.1\r\nHost: 127.0.0.1\r\n\r\n");
        assert!(answer.starts_with("HTTP/1.1 400 "));
    }
}
