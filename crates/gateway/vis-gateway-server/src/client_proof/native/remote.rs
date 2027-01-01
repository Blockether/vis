//! Single-origin HTTP exchanges for paired REMOTE devices.

use super::{
    ClientPurpose, Context, Invalid, NativeClient, Pinned, Purpose, SigningPair, Surface, Target,
    Zeroizing, hex, millis,
};
use crate::{
    endpoint::{Endpoint, RemoteEndpoint},
    identity_files::bootstrap::verify_genesis,
};
use http_body_util::Full;
use hyper::{Request, StatusCode, body::Bytes, client::conn::http1, header::HeaderValue};
use std::time::{Duration, SystemTime};
use tokio::net::TcpStream;
use vis_contract::identity::{
    LOGIN_BEGIN_PATH, LOGIN_FINISH_PATH, LOGIN_RENEW_PATH, LOGOUT_PATH, LoginChallenge,
    LoginFinish, SESSION_PATH,
};
use vis_crypto::genesis::Kind;
use vis_gateway_core::Header;

use crate::client_proof::{
    enrollment::validate_native_document,
    portal::{BeginDevice, DEVICE_BEGIN, DEVICE_FINISH, DeviceApproval},
};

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

    pub(crate) fn enroll(
        &mut self,
        target: Target,
        keys: &SigningPair,
        evidence: &[u8],
        secret: [u8; 32],
    ) -> Result<String, Invalid> {
        enroll(self, target, keys, evidence, secret)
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

impl<T: Pinned> NativeClient<'_, T> {
    pub(crate) fn authorization(&self) -> Result<&str, Invalid> {
        self.access
            .as_ref()
            .map(|access| access.header.as_str())
            .ok_or(Invalid)
    }

    pub(crate) fn check(&mut self) -> Result<(), Invalid> {
        self.status().map(|_| ())
    }
}

fn enroll(
    channel: &mut impl Pinned,
    target: Target,
    keys: &SigningPair,
    evidence: &[u8],
    secret: [u8; 32],
) -> Result<String, Invalid> {
    let secret = Zeroizing::new(secret);
    if target.surface != Surface::Native
        || target.client_purpose != ClientPurpose::Interactive
        || target.human == target.client
        || target.gateway == target.human
        || target.gateway == target.client
    {
        return Err(Invalid);
    }
    let genesis = verify_genesis(Kind::Client, evidence).map_err(|_| Invalid)?;
    let public = keys.public_keys()?;
    if genesis.id() != target.client
        || genesis.identity().ed.fingerprint() != public.ed.fingerprint()
        || genesis.identity().ml.fingerprint() != public.ml.fingerprint()
    {
        return Err(Invalid);
    }
    let code = Zeroizing::new(hex(secret.as_ref()));
    let mut nonce = [0; 32];
    getrandom::fill(&mut nonce).map_err(|_| Invalid)?;
    let begin = Zeroizing::new(
        vis_codec::json::to_vec(&BeginDevice {
            secret: code.as_str(),
            client: std::str::from_utf8(evidence).map_err(|_| Invalid)?,
            nonce,
        })
        .map_err(|_| Invalid)?,
    );
    let reply = channel.post(DEVICE_BEGIN, None, &begin)?;
    let LoginChallenge { attempt, document } =
        serde_json::from_slice(&reply).map_err(|_| Invalid)?;
    validate_native_document(
        target,
        nonce,
        document.as_bytes(),
        millis(SystemTime::now())?,
    )?;
    let proof = keys.sign(
        Context {
            signer: target.client,
            epoch: 0,
            purpose: Purpose::ClientProof,
        },
        document.as_bytes(),
    )?;
    let finish = vis_codec::json::to_vec(&LoginFinish {
        attempt,
        proof: String::from_utf8(proof).map_err(|_| Invalid)?,
    })
    .map_err(|_| Invalid)?;
    let reply = channel.post(DEVICE_FINISH, None, &finish)?;
    let DeviceApproval { number } = serde_json::from_slice(&reply).map_err(|_| Invalid)?;
    if number.len() != 6 || !number.bytes().all(|byte| byte.is_ascii_digit()) {
        return Err(Invalid);
    }
    Ok(number)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::client_proof::{Action, Body, LIFETIME, Terms, enrollment};
    use std::{
        io::{Read, Write},
        net::TcpListener,
    };
    use vis_crypto::IdentityId;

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

    struct Fixture {
        keys: SigningPair,
        evidence: Vec<u8>,
        target: Target,
    }

    impl Fixture {
        fn new() -> Self {
            use crate::client_proof::tests::pair;
            use vis_crypto::genesis::body;

            let keys = pair(19);
            let recovery = pair(40);
            let document = body(
                Kind::Client,
                &keys.public_keys().unwrap(),
                &recovery.public_keys().unwrap(),
            )
            .unwrap();
            let client = IdentityId::from_genesis(&document).unwrap();
            let sign = |pair: &SigningPair, purpose| {
                pair.sign(
                    Context {
                        signer: client,
                        epoch: 0,
                        purpose,
                    },
                    &document,
                )
                .unwrap()
            };
            let evidence = vis_codec::json::to_vec(
                &[
                    document.as_slice(),
                    &sign(&keys, Purpose::Genesis),
                    &sign(&recovery, Purpose::GenesisRecovery),
                ]
                .map(|bytes| std::str::from_utf8(bytes).unwrap()),
            )
            .unwrap();
            Self {
                keys,
                evidence,
                target: Target {
                    gateway: IdentityId::from_digest([61; 32]),
                    human: IdentityId::from_digest([62; 32]),
                    client,
                    surface: Surface::Native,
                    client_purpose: ClientPurpose::Interactive,
                },
            }
        }
    }

    type Change = fn(&mut Body<'_>, &mut Target, &mut [u8; 32]);

    struct Exchange<'a> {
        fixture: &'a Fixture,
        sent: Option<LoginChallenge>,
        finished: bool,
        change: Change,
        number: &'static str,
    }

    impl Pinned for Exchange<'_> {
        fn post(
            &mut self,
            path: &'static str,
            authorization: Option<&str>,
            body: &[u8],
        ) -> Result<Vec<u8>, Invalid> {
            assert!(authorization.is_none());
            let fixture = self.fixture;
            match path {
                DEVICE_BEGIN => {
                    assert!(self.sent.is_none());
                    let BeginDevice::<String> {
                        client,
                        nonce,
                        secret,
                    } = serde_json::from_slice(body).unwrap();
                    assert_eq!(client.as_bytes(), fixture.evidence);
                    assert_eq!(secret, hex(&[44; 32]));
                    let issued_at = millis(SystemTime::now()).unwrap();
                    let window = u64::try_from(LIFETIME.as_millis()).unwrap();
                    let mut document = Body {
                        action: Action::Enroll,
                        client: fixture.target.client.as_bytes(),
                        terms: None,
                        epoch: 0,
                        expires_at: issued_at + window,
                        gateway: fixture.target.gateway.as_bytes(),
                        issued_at,
                        nonce: [32; 32],
                    };
                    let mut target = fixture.target;
                    let mut nonce = nonce;
                    (self.change)(&mut document, &mut target, &mut nonce);
                    document.terms = Some(Terms::Enrollment(enrollment::Terms::new(
                        target, nonce, 0, 0,
                    )));
                    let sent = LoginChallenge {
                        attempt: [23; 32],
                        document: vis_codec::json::to_string(&document).unwrap(),
                    };
                    let response = vis_codec::json::to_vec(&sent).unwrap();
                    self.sent = Some(sent);
                    Ok(response)
                }
                DEVICE_FINISH => {
                    assert!(!self.finished);
                    self.finished = true;
                    let sent = self.sent.as_ref().unwrap();
                    let LoginFinish { attempt, proof } = serde_json::from_slice(body).unwrap();
                    assert_eq!(attempt, sent.attempt);
                    fixture
                        .keys
                        .public_keys()
                        .unwrap()
                        .verify(
                            Context {
                                signer: fixture.target.client,
                                epoch: 0,
                                purpose: Purpose::ClientProof,
                            },
                            sent.document.as_bytes(),
                            proof.as_bytes(),
                        )
                        .unwrap();
                    Ok(vis_codec::json::to_vec(&DeviceApproval {
                        number: self.number.into(),
                    })
                    .unwrap())
                }
                _ => panic!("Unexpected enrollment operation"),
            }
        }
    }

    #[test]
    fn remote_channel_enrolls_and_checks_the_approval_number() {
        let fixture = Fixture::new();
        for number in ["012345", "12345", "１２３４５６"] {
            let mut channel = Exchange {
                fixture: &fixture,
                sent: None,
                finished: false,
                change: |_, _, _| {},
                number,
            };
            let result = enroll(
                &mut channel,
                fixture.target,
                &fixture.keys,
                &fixture.evidence,
                [44; 32],
            );
            assert_eq!(
                result,
                if number == "012345" {
                    Ok(number.into())
                } else {
                    Err(Invalid)
                }
            );
            assert!(channel.finished);
        }
    }

    #[test]
    fn remote_channel_never_signs_tampered_enrollment() {
        let fixture = Fixture::new();
        let changes: [Change; 9] = [
            |doc, _, _| doc.gateway = &[7; 32],
            |doc, _, _| doc.client = &[8; 32],
            |_, target, _| target.human = IdentityId::from_digest([9; 32]),
            |_, _, nonce| nonce[0] ^= 1,
            |_, target, _| target.client_purpose = ClientPurpose::Automation,
            |_, target, _| target.surface = Surface::Browser,
            |doc, _, _| doc.epoch = 1,
            |doc, _, _| doc.expires_at += 1,
            |doc, _, _| {
                let window = u64::try_from(LIFETIME.as_millis()).unwrap();
                doc.issued_at -= window;
                doc.expires_at -= window;
            },
        ];
        for change in changes {
            let mut channel = Exchange {
                fixture: &fixture,
                sent: None,
                finished: false,
                change,
                number: "012345",
            };
            assert_eq!(
                enroll(
                    &mut channel,
                    fixture.target,
                    &fixture.keys,
                    &fixture.evidence,
                    [44; 32]
                ),
                Err(Invalid)
            );
            assert!(channel.sent.is_some());
            assert!(!channel.finished);
        }
    }

    #[test]
    fn remote_channel_rejects_mismatched_evidence_before_posting() {
        let fixture = Fixture::new();
        let wrong_keys = crate::client_proof::tests::pair(50);
        let mut channel = Exchange {
            fixture: &fixture,
            sent: None,
            finished: false,
            change: |_, _, _| {},
            number: "012345",
        };
        assert_eq!(
            enroll(
                &mut channel,
                fixture.target,
                &wrong_keys,
                &fixture.evidence,
                [44; 32]
            ),
            Err(Invalid)
        );
        assert!(channel.sent.is_none());
    }
}
