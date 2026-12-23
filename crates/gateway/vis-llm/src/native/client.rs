use std::{
    cell::RefCell,
    fmt::Write as _,
    future::poll_fn,
    net::IpAddr,
    pin::Pin,
    rc::Rc,
    sync::Arc,
    task::{Context, Poll},
    time::{Duration, Instant},
};

use http::{HeaderName, HeaderValue, Uri};
use hyper_util::client::proxy::matcher::Matcher;
use tokio::{
    io::{AsyncRead, AsyncWriteExt, ReadBuf},
    net::TcpStream,
};
use tokio_rustls::TlsConnector;
use vis_llm_providers::ports::{HttpRequest, Method, PortError};

use crate::native::wire::{Body, HeadError, Response, Stream, Wire};

const POOL_LIMIT: usize = 16;
const IDLE: Duration = Duration::from_secs(12);
/// The most bytes that may follow a finished message on its connection.
const TAIL_LIMIT: usize = 64 * 1024;

pub(super) struct Client {
    tls: TlsConnector,
    proxy: Matcher,
    pool: Pool,
}

impl std::fmt::Debug for Client {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.debug_struct("Client").finish_non_exhaustive()
    }
}

type Pool = Rc<RefCell<Vec<Idle>>>;

struct Idle {
    origin: String,
    since: Instant,
    wire: Wire,
    /// The end of the last reply. Its bytes can come after the reader left.
    tail: Body,
}

impl Idle {
    /// True when the last reply ended and the peer sent nothing after it. Never waits.
    fn is_quiet(&mut self, cx: &mut Context<'_>) -> bool {
        let mut seen = 0_usize;
        loop {
            match self.wire.poll_body(&mut self.tail, cx) {
                Poll::Ready(Ok(None)) => break,
                Poll::Ready(Ok(Some(data))) => {
                    seen = seen.saturating_add(data.len());
                    if seen > TAIL_LIMIT {
                        return false;
                    }
                }
                Poll::Ready(Err(_)) | Poll::Pending => return false,
            }
        }
        if !self.wire.is_empty() {
            return false;
        }
        // Test for EOF or unsolicited data before writing any request bytes.
        let mut byte = [0];
        let mut buf = ReadBuf::new(&mut byte);
        Pin::new(&mut self.wire.io)
            .poll_read(cx, &mut buf)
            .is_pending()
    }
}

pub(super) struct Lease {
    pub(super) wire: Wire,
    origin: String,
    pool: Pool,
}

impl Lease {
    /// Keep the connection. `tail` is what the last reply still has to send.
    pub(super) fn idle(self, tail: Body) {
        let mut pool = self.pool.borrow_mut();
        if pool.len() == POOL_LIMIT {
            pool.remove(0);
        }
        pool.push(Idle {
            origin: self.origin,
            since: Instant::now(),
            wire: self.wire,
            tail,
        });
    }
}

impl Client {
    pub(super) fn new(mut config: rustls::ClientConfig, proxy: Matcher) -> Self {
        config.alpn_protocols = vec![b"http/1.1".to_vec()];
        Self {
            tls: TlsConnector::from(Arc::new(config)),
            proxy,
            pool: Pool::default(),
        }
    }

    pub(super) async fn request(
        &self,
        request: HttpRequest,
    ) -> Result<(Response, Lease), PortError> {
        let target = Destination::parse(request.url.parse().map_err(|_| PortError::Unavailable)?)?;
        let proxy = self.proxy.intercept(&target.uri);
        let proxy_auth = proxy.as_ref().and_then(|route| route.basic_auth());
        let origin = format!(
            "{}://{}",
            target.uri.scheme_str().unwrap_or_default(),
            target.authority()
        );
        let absolute = proxy.is_some() && !target.secure;
        let head = encode(&request, &target, absolute, proxy_auth)?;
        let lease = |wire, origin| Lease {
            wire,
            origin,
            pool: self.pool.clone(),
        };
        if let Some(mut wire) = self.open_idle(&origin).await {
            match exchange(&mut wire, &head, &request.body).await {
                Ok(response) => return Ok((response, lease(wire, origin))),
                // The peer can close after the idle probe. Retry a read once on a new socket.
                Err(HeadError::Disconnected)
                    if matches!(request.method, Method::Get) && request.body.is_empty() => {}
                Err(error) => return Err(error.into()),
            }
        }
        let mut wire = if let Some(proxy) = &proxy {
            let proxy = Destination::parse(proxy.uri().clone())?;
            let mut socket = self.dial(&proxy).await?;
            if target.secure {
                connect(&mut socket, &target, proxy_auth).await?;
                Wire::new(self.encrypt(&target, socket.io, false).await?)
            } else {
                socket
            }
        } else {
            self.dial(&target).await?
        };
        let response = exchange(&mut wire, &head, &request.body).await?;
        Ok((response, lease(wire, origin)))
    }

    /// Send one bounded HTTP/2 push request. TLS must negotiate `h2`.
    pub(super) async fn bounded_h2_post(
        &self,
        request: HttpRequest,
    ) -> Result<(u16, Vec<u8>), PortError> {
        let target = Destination::parse(request.url.parse().map_err(|_| PortError::Unavailable)?)?;
        let head = crate::native::h2::request_head(&request, &target.uri)?;
        let mut io = if target.secure {
            let socket = if let Some(proxy) = self.proxy.intercept(&target.uri) {
                let mut wire = self.dial(&Destination::parse(proxy.uri().clone())?).await?;
                connect(&mut wire, &target, proxy.basic_auth()).await?;
                wire.io
            } else {
                tcp(&target).await?
            };
            self.encrypt(&target, socket, true).await?
        } else {
            // Plaintext prior knowledge is only for local fixtures.
            if !matches!(target.host(), "127.0.0.1" | "::1" | "localhost") {
                return Err(PortError::Unavailable);
            }
            tcp(&target).await?
        };
        crate::native::h2::post(&mut *io, head, request.body).await
    }

    /// Deliver only to a public TLS address. This path does not use a proxy or
    /// a pooled socket, and never follows a redirect.
    pub(super) async fn public_https(
        &self,
        request: HttpRequest,
    ) -> Result<(Response, Wire), PortError> {
        let target = Destination::parse(request.url.parse().map_err(|_| PortError::Unavailable)?)?;
        if !target.secure || target.port != 443 || target.authority().contains('%') {
            return Err(PortError::Unavailable);
        }
        let addresses: Vec<_> = tokio::net::lookup_host((target.host(), target.port))
            .await
            .map_err(|_| PortError::Transport)?
            .collect();
        if addresses.is_empty() || addresses.iter().any(|a| !public_address(a.ip())) {
            return Err(PortError::Unavailable);
        }
        // Dial only the checked socket addresses. TLS still verifies the URI host.
        let io = TcpStream::connect(&addresses[..])
            .await
            .map_err(|_| PortError::Transport)?;
        let mut wire = Wire::new(self.encrypt(&target, Box::new(io), false).await?);
        let head = encode(&request, &target, false, None)?;
        Ok((exchange(&mut wire, &head, &request.body).await?, wire))
    }

    async fn dial(&self, target: &Destination) -> Result<Wire, PortError> {
        let io = tcp(target).await?;
        let io = if target.secure {
            self.encrypt(target, io, false).await?
        } else {
            io
        };
        Ok(Wire::new(io))
    }

    async fn encrypt(
        &self,
        target: &Destination,
        io: Box<dyn Stream>,
        h2: bool,
    ) -> Result<Box<dyn Stream>, PortError> {
        let name = rustls::pki_types::ServerName::try_from(target.host().to_owned())
            .map_err(|_| PortError::Unavailable)?;
        let handshake = if h2 {
            self.tls.with_alpn(vec![b"h2".to_vec()]).connect(name, io)
        } else {
            self.tls.connect(name, io)
        };
        let stream = handshake.await.map_err(|_| PortError::Transport)?;
        if h2 && stream.get_ref().1.alpn_protocol() != Some(b"h2") {
            return Err(PortError::Transport);
        }
        Ok(Box::new(stream))
    }

    async fn open_idle(&self, origin: &str) -> Option<Wire> {
        while let Some(mut idle) = self.checkout(origin) {
            if poll_fn(|cx| Poll::Ready(idle.is_quiet(cx))).await {
                return Some(idle.wire);
            }
        }
        None
    }

    fn checkout(&self, origin: &str) -> Option<Idle> {
        let mut pool = self.pool.borrow_mut();
        pool.retain(|entry| entry.since.elapsed() < IDLE);
        let index = pool.iter().rposition(|entry| entry.origin == origin)?;
        Some(pool.remove(index))
    }
}

async fn tcp(target: &Destination) -> Result<Box<dyn Stream>, PortError> {
    let io = TcpStream::connect((target.host(), target.port))
        .await
        .map_err(|_| PortError::Transport)?;
    let _ = io.set_nodelay(true);
    Ok(Box::new(io))
}

fn public_address(ip: IpAddr) -> bool {
    match ip {
        IpAddr::V4(ip) => {
            let [a, b, c, _] = ip.octets();
            !matches!(
                (a, b, c),
                (0 | 10 | 127 | 224..=255, _, _)
                    | (100, 64..=127, _)
                    | (169, 254, _)
                    | (172, 16..=31, _)
                    | (192, 168, _)
                    | (192, 0, 0 | 2)
                    | (192, 88, 99)
                    | (198, 18 | 19, _)
                    | (198, 51, 100)
                    | (203, 0, 113)
            )
        }
        IpAddr::V6(ip) => {
            let [a, b, ..] = ip.segments();
            (0x2000..=0x3fff).contains(&a)
                && !matches!((a, b), (0x2001, 0..=0x01ff | 0x0db8) | (0x2002 | 0x3fff, _))
        }
    }
}

struct Destination {
    uri: Uri,
    secure: bool,
    port: u16,
}

impl Destination {
    fn parse(uri: Uri) -> Result<Self, PortError> {
        let secure = match uri.scheme_str() {
            Some("https") => true,
            Some("http") => false,
            _ => return Err(PortError::Unavailable),
        };
        if uri.authority().is_none_or(|a| a.as_str().contains('@')) {
            return Err(PortError::Unavailable);
        }
        let port = uri.port_u16().unwrap_or(if secure { 443 } else { 80 });
        if port == 0 {
            return Err(PortError::Unavailable);
        }
        Ok(Self { uri, secure, port })
    }

    // `new` refuses a URI without an authority, so the empty fallbacks are never used.
    fn authority(&self) -> &str {
        self.uri.authority().map_or("", |a| a.as_str())
    }

    fn host(&self) -> &str {
        let host = self.uri.host().unwrap_or_default();
        host.strip_prefix('[')
            .and_then(|s| s.strip_suffix(']'))
            .unwrap_or(host)
    }
}

fn encode(
    request: &HttpRequest,
    target: &Destination,
    absolute: bool,
    proxy_auth: Option<&HeaderValue>,
) -> Result<Vec<u8>, PortError> {
    let method = match request.method {
        Method::Get => "GET",
        Method::Post => "POST",
        Method::Delete => "DELETE",
        Method::Put => "PUT",
        Method::Patch => "PATCH",
    };
    let mut head = String::new();
    let _ = write!(head, "{method} ");
    if absolute {
        let _ = write!(
            head,
            "{}://{}",
            target.uri.scheme_str().unwrap_or_default(),
            target.authority()
        );
    }
    head.push_str(target.uri.path());
    if let Some(query) = target.uri.query() {
        head.push('?');
        head.push_str(query);
    }
    let _ = write!(
        head,
        " HTTP/1.1\r\nHost: {}\r\nContent-Length: {}\r\n",
        target.authority(),
        request.body.len()
    );
    let mut head = head.into_bytes();
    for (name, value) in &request.headers {
        let name = HeaderName::from_bytes(name.as_bytes()).map_err(|_| PortError::Unavailable)?;
        match name.as_str() {
            // These fields belong to the transport. Never forward a proxy key to the origin.
            "host"
            | "content-length"
            | "transfer-encoding"
            | "connection"
            | "proxy-authorization"
            | "expect"
            | "upgrade" => continue,
            _ => {}
        }
        let value =
            HeaderValue::from_bytes(value.as_bytes()).map_err(|_| PortError::Unavailable)?;
        head.extend_from_slice(name.as_str().as_bytes());
        head.extend_from_slice(b": ");
        head.extend_from_slice(value.as_bytes());
        head.extend_from_slice(b"\r\n");
    }
    if absolute {
        append_proxy_auth(&mut head, proxy_auth);
    }
    head.extend_from_slice(b"\r\n");
    if head.len() > crate::native::wire::MAX_HEAD {
        return Err(PortError::LimitExceeded);
    }
    Ok(head)
}

fn append_proxy_auth(head: &mut Vec<u8>, auth: Option<&HeaderValue>) {
    if let Some(value) = auth {
        head.extend_from_slice(b"Proxy-Authorization: ");
        head.extend_from_slice(value.as_bytes());
        head.extend_from_slice(b"\r\n");
    }
}

async fn write(wire: &mut Wire, bytes: &[u8]) -> Result<(), PortError> {
    wire.io
        .write_all(bytes)
        .await
        .map_err(|_| PortError::Transport)
}

async fn exchange(wire: &mut Wire, head: &[u8], body: &[u8]) -> Result<Response, HeadError> {
    wire.io
        .write_all(head)
        .await
        .map_err(|_| HeadError::Disconnected)?;
    wire.io
        .write_all(body)
        .await
        .map_err(|_| HeadError::Disconnected)?;
    wire.io.flush().await.map_err(|_| HeadError::Disconnected)?;
    wire.head(false).await
}

async fn connect(
    wire: &mut Wire,
    target: &Destination,
    auth: Option<&HeaderValue>,
) -> Result<(), PortError> {
    let name = target.uri.host().unwrap_or_default();
    let port = target.port;
    let mut request =
        format!("CONNECT {name}:{port} HTTP/1.1\r\nHost: {name}:{port}\r\n").into_bytes();
    append_proxy_auth(&mut request, auth);
    request.extend_from_slice(b"\r\n");
    write(wire, &request).await?;
    wire.io.flush().await.map_err(|_| PortError::Transport)?;
    let response = wire.head(true).await?;
    if !(200..300).contains(&response.status) || !wire.is_empty() {
        return Err(PortError::Transport);
    }
    Ok(())
}

#[cfg(test)]
mod tests;
