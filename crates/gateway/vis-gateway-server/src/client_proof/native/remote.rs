//! Single-origin HTTP exchanges for paired REMOTE devices.

use crate::endpoint::{Endpoint, RemoteEndpoint};
use http_body_util::Full;
use hyper::{Request, StatusCode, body::Bytes, client::conn::http1, header::HeaderValue};
use std::time::Duration;
use tokio::net::TcpStream;
use vis_contract::identity::{
    LOGIN_BEGIN_PATH, LOGIN_FINISH_PATH, LOGIN_RENEW_PATH, LOGOUT_PATH, SESSION_PATH,
    proof::{DEVICE_BEGIN, DEVICE_FINISH},
};
use vis_crypto::jws::Invalid;
use vis_gateway_core::Header;
use vis_identity_client::Pinned;
use zeroize::Zeroizing;

const TIMEOUT: Duration = Duration::from_secs(5);
const MAX_REQUEST: usize = 384 * 1024;
const MAX_BODY: usize = 16 * 1024;
const MAX_HEAD: usize = 8 * 1024;

/// A direct connection to the pinned origin. No redirects, ambient proxy or
/// cleartext fallback. The application still verifies the gateway identity.
pub(crate) trait Wire: tokio::io::AsyncRead + tokio::io::AsyncWrite + Send + Unpin {}
impl<T: tokio::io::AsyncRead + tokio::io::AsyncWrite + Send + Unpin> Wire for T {}

impl RemoteEndpoint {
    pub(crate) fn authority(&self) -> String {
        match self {
            Self::Loopback(address) => crate::server::ingress::authority(*address),
            Self::Https(origin) => origin.to_string().trim_start_matches("https://").to_owned(),
        }
    }

    pub(crate) async fn connect(&self) -> std::io::Result<Box<dyn Wire>> {
        tokio::time::timeout(TIMEOUT, self.dial()).await?
    }

    async fn dial(&self) -> std::io::Result<Box<dyn Wire>> {
        match self {
            Self::Loopback(address) if address.ip().is_loopback() && address.port() != 0 => {
                Ok(Box::new(TcpStream::connect(address).await?))
            }
            Self::Loopback(_) => Err(std::io::Error::other("Invalid local endpoint")),
            Self::Https(origin) => {
                let connector = tokio::task::spawn_blocking(vis_transport::tls::system).await??;
                let (host, socket) = match origin.endpoint() {
                    Endpoint::Ip(ip) => (ip.ip().to_string(), TcpStream::connect(ip).await?),
                    Endpoint::Dns {
                        absolute_name,
                        port,
                    } => {
                        let name = absolute_name.trim_end_matches('.');
                        (
                            name.to_owned(),
                            TcpStream::connect((absolute_name.as_str(), *port)).await?,
                        )
                    }
                };
                let tls = vis_transport::tls::Connector::new(connector)
                    .connect(&host, socket, vis_transport::tls::Protocol::Http1)
                    .await?;
                Ok(Box::new(tls))
            }
        }
    }
}

/// Run blocking calls outside the async executor.
pub(crate) struct Channel(RemoteEndpoint);

impl Channel {
    pub(crate) fn new(address: RemoteEndpoint) -> Self {
        Self(address)
    }
}

impl Pinned for Channel {
    fn post(
        &mut self,
        path: &'static str,
        authorization: Option<&str>,
        body: &[u8],
    ) -> Result<Vec<u8>, Invalid> {
        if body.len() > MAX_REQUEST
            || !matches!(
                path,
                DEVICE_BEGIN
                    | DEVICE_FINISH
                    | LOGIN_BEGIN_PATH
                    | LOGIN_FINISH_PATH
                    | LOGIN_RENEW_PATH
                    | LOGOUT_PATH
                    | SESSION_PATH
            )
        {
            return Err(Invalid);
        }
        let authority = self.0.authority();
        let mut request = Request::post(path)
            .header(Header::Host.name(), authority)
            .header(Header::Connection.name(), "close")
            .header(Header::ContentType.name(), "application/json");
        if let Some(value) = authorization {
            if value.len() > 256 {
                return Err(Invalid);
            }
            let mut value = HeaderValue::from_str(value).map_err(|_| Invalid)?;
            value.set_sensitive(true);
            request = request.header(Header::Authorization.name(), value);
        }
        let request = request
            .body(Full::new(Bytes::from_owner(Zeroizing::new(body.to_vec()))))
            .map_err(|_| Invalid)?;
        crate::client::exchange_http(TIMEOUT, async {
            send(&self.0, request)
                .await
                .map_err(|_| std::io::Error::other("Invalid identity reply"))
        })
        .map_err(|_| Invalid)
    }
}

async fn send(address: &RemoteEndpoint, request: Request<Full<Bytes>>) -> Result<Vec<u8>, Invalid> {
    let socket = address.connect().await.map_err(|_| Invalid)?;
    let mut config = http1::Builder::new();
    config.max_buf_size(MAX_HEAD).max_headers(32);
    let (reply, _driver) = crate::client::send_http(socket, request, &config)
        .await
        .map_err(|_| Invalid)?;
    let mut media = reply.headers().get_all(Header::ContentType.name()).iter();
    if reply.status() != StatusCode::OK
        || !media
            .next()
            .is_some_and(|value| value == "application/json")
        || media.next().is_some()
    {
        return Err(Invalid);
    }
    Ok(crate::client::read_http(reply, MAX_BODY)
        .await
        .map_err(|_| Invalid)?
        .to_vec())
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::{
        io::{Read, Write},
        net::TcpListener,
    };

    #[test]
    fn remote_channel_only_allows_plaintext_on_nonzero_loopback() {
        for address in ["0.0.0.0:80", "192.0.2.1:80", "127.0.0.1:0", "[::]:80"] {
            assert!(address.parse::<RemoteEndpoint>().is_err());
        }
        for address in ["127.0.0.1:80", "[::1]:80"] {
            assert!(address.parse::<RemoteEndpoint>().is_ok());
        }
    }

    #[tokio::test]
    async fn remote_channel_never_sends_plaintext_on_tls_failure() {
        use tokio::io::{AsyncReadExt, AsyncWriteExt};
        let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let address = listener.local_addr().unwrap();
        let endpoint = format!("https://{address}").parse().unwrap();
        let client = tokio::task::spawn_blocking(move || {
            Channel::new(endpoint).post(DEVICE_BEGIN, None, b"synthetic-offer")
        });
        tokio::time::timeout(TIMEOUT, async {
            let (mut socket, _) = listener.accept().await.unwrap();
            let mut header = [0; 5];
            socket.read_exact(&mut header).await.unwrap();
            assert_eq!(header[0], 22); // TLS handshake
            let mut hello = vec![0; usize::from(u16::from_be_bytes([header[3], header[4]]))];
            socket.read_exact(&mut hello).await.unwrap();
            socket.write_all(b"HTTP/1.1 200 OK\r\n\r\n").await.unwrap();
            let mut rest = Vec::new();
            let _ = socket.read_to_end(&mut rest).await;
            assert!(!rest.windows(4).any(|s| s == b"POST"));
        })
        .await
        .unwrap();
        assert_eq!(client.await.unwrap(), Err(Invalid));
        let listener = listener.into_std().unwrap();
        assert_eq!(
            listener.accept().unwrap_err().kind(),
            std::io::ErrorKind::WouldBlock
        );
    }
    fn reply(status: &str, body: &[u8]) -> Result<Vec<u8>, Invalid> {
        let listener = TcpListener::bind("127.0.0.1:0").unwrap();
        let address = listener.local_addr().unwrap();
        std::thread::scope(|scope| {
            scope.spawn(move || {
                let (mut socket, _) = listener.accept().unwrap();
                socket.set_read_timeout(Some(TIMEOUT)).unwrap();
                let mut head = Vec::new();
                while !head.ends_with(b"\r\n\r\n{}") {
                    assert!(head.len() < 2048);
                    let mut byte = [0];
                    socket.read_exact(&mut byte).unwrap();
                    head.push(byte[0]);
                }
                assert!(head.starts_with(b"POST /v1/identity/session HTTP/1.1\r\n"));
                assert!(head.windows(b"authorization: Vis-Identity fixture".len())
                    .any(|part| part == b"authorization: Vis-Identity fixture"));
                write!(socket, "HTTP/1.1 {status}\r\ncontent-type: application/json\r\ncontent-length: {}\r\nlocation: http://{address}/other\r\nconnection: close\r\n\r\n", body.len()).unwrap();
                let _ = socket.write_all(body);
            });
            Channel::new(RemoteEndpoint::Loopback(address)).post(
                SESSION_PATH,
                Some("Vis-Identity fixture"),
                b"{}",
            )
        })
    }

    #[test]
    fn remote_channel_posts_once_and_bounds_reply() {
        assert_eq!(reply("200 OK", b"{}"), Ok(b"{}".to_vec()));
        assert_eq!(reply("307 Temporary Redirect", b"{}"), Err(Invalid));
        assert_eq!(reply("200 OK", &vec![b' '; MAX_BODY + 1]), Err(Invalid));
    }
}
