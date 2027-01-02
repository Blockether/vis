//! The verified LOCAL socket is the only entry. Never accept a destination on
//! a data request. Each paired name has its own generation and logout state.
use super::{
    super::{Body, Header, WireBody},
    sdk,
};
use crate::{
    client_proof::{native::remote::Channel, portal::unhex},
    endpoint::RemoteEndpoint,
    identity_files::protection::host::password::local::cli::RemoteVault,
    local_agent::{
        sdk::{Action as SdkAction, PROJECTS_ROUTE},
        valid_alias,
    },
};
use http_body_util::{BodyExt, Limited, combinators::UnsyncBoxBody};
use hyper::{
    Method, Request, Response, Uri,
    body::{Bytes, Incoming},
    header::{self, HeaderValue},
};
use std::{collections::BTreeMap, net::SocketAddr, sync::Arc};
use tokio::sync::{Mutex, mpsc, oneshot, watch};
use vis_identity_client::NativeClient;
use zeroize::Zeroizing;

type Payload = UnsyncBoxBody<Bytes, hyper::Error>;
pub(super) type Reply = Response<Payload>;
pub(super) fn local(response: Response<WireBody>) -> Reply {
    response.map(|body| body.map_err(|never| match never {}).boxed_unsync())
}
pub(super) fn text(value: String) -> Reply {
    let mut reply = Response::new(WireBody::from(Body::Bytes(value.into_bytes())));
    reply
        .headers_mut()
        .insert(header::CACHE_CONTROL, HeaderValue::from_static("no-store"));
    local(reply)
}

struct Offer {
    address: RemoteEndpoint,
    gateway: [u8; 32],
    human: [u8; 32],
    secret: Zeroizing<[u8; 32]>,
}
impl Offer {
    fn parse(line: &str, local: SocketAddr) -> Option<Self> {
        let (endpoint, code) = line.split_once(" vis-remote:")?;
        let address: RemoteEndpoint = endpoint.parse().ok()?;
        if address == RemoteEndpoint::Loopback(local) {
            return None;
        }
        let mut fields = code.split(':');
        let gateway = unhex(fields.next()?)?;
        let human = unhex(fields.next()?)?;
        let secret = Zeroizing::new(unhex(fields.next()?)?);
        if fields.next().is_some() || gateway == human {
            return None;
        }
        Some(Self {
            address,
            gateway,
            human,
            secret,
        })
    }
}

enum Action {
    Login,
    Logout,
    Data(Uri),
}
fn action(method: &Method, path: &str) -> Option<Action> {
    match path {
        "/login" if method == Method::POST => Some(Action::Login),
        "/logout" if method == Method::POST => Some(Action::Logout),
        _ => {
            let uri: Uri = path.parse().ok()?;
            let route = uri.path();
            if !route.starts_with("/v1/")
                || route.contains('%') && route.to_ascii_lowercase().contains("%2f")
                || route.split('/').any(|part| matches!(part, "." | ".."))
                || matches!(
                    route.split('/').nth(2)?,
                    "identity" | "clients" | "web" | ""
                )
                || route == "/v1/admin/stop"
            {
                return None;
            }
            Some(Action::Data(uri))
        }
    }
}
struct Permit {
    header: HeaderValue,
    // Held until the last frame is consumed or the local client disconnects.
    done: oneshot::Sender<()>,
}
enum Operation {
    Login,
    Logout,
    Authorize,
    AuthorizeSdk,
}
#[derive(Clone, Copy)]
enum Access {
    Ready,
    SignedOut,
    Expired,
}

impl Access {
    fn begin(&mut self, operation: &Operation) -> bool {
        match operation {
            // Only a successful explicit login can leave Expired. Even a failed
            // connection attempt or subsequent logout must keep both paths closed.
            Operation::Login => *self = Self::Expired,
            Operation::Logout if matches!(self, Self::Expired) => {}
            Operation::Logout => *self = Self::SignedOut,
            Operation::Authorize => return matches!(self, Self::Ready),
            Operation::AuthorizeSdk => return !matches!(self, Self::Expired),
        }
        true
    }

    fn login_checked(&mut self, ok: bool) {
        *self = if ok { Self::Ready } else { Self::Expired };
    }
}

enum ResultKind {
    Ok,
    Authorized(Permit),
}
struct Command {
    operation: Operation,
    reply: oneshot::Sender<ResultKind>,
}
type Updates = mpsc::UnboundedSender<Option<watch::Receiver<()>>>;
struct Seat {
    address: RemoteEndpoint,
    commands: mpsc::Sender<Command>,
    admission: watch::Sender<()>,
}

impl Seat {
    fn enqueue(
        &self,
        operation: Operation,
        updates: &Updates,
    ) -> Option<oneshot::Receiver<ResultKind>> {
        let slot = self.commands.try_reserve().ok()?;
        match operation {
            Operation::Logout => self.admission.send_replace(()),
            Operation::Authorize | Operation::AuthorizeSdk => {
                updates.send(Some(self.admission.subscribe())).ok()?
            }
            Operation::Login => (),
        }
        let (reply, rx) = oneshot::channel();
        slot.send(Command { operation, reply });
        Some(rx)
    }
}

struct Session<'a>(NativeClient<'a, Channel>);
impl Drop for Session<'_> {
    fn drop(&mut self) {
        let _ = self.0.logout();
    }
}

/// One bounded worker per active, verified alias. Closing the socket service
/// drops every sender, so idle workers sign out and release their signing key.
fn run(
    mut commands: mpsc::Receiver<Command>,
    address: RemoteEndpoint,
    target: crate::client_proof::enrollment::Target,
    keys: vis_crypto::jws::SigningPair,
) {
    let mut session: Option<Session<'_>> = None;
    let mut access = Access::Ready;
    while let Some(Command { operation, reply }) = commands.blocking_recv() {
        if reply.is_closed() && !matches!(operation, Operation::Logout) {
            continue;
        }
        if !access.begin(&operation) {
            continue;
        }
        match operation {
            Operation::Logout => {
                if session
                    .take()
                    .is_none_or(|mut client| client.0.logout().is_ok())
                {
                    let _ = reply.send(ResultKind::Ok);
                }
                continue;
            }
            Operation::Login => session = None,
            Operation::Authorize | Operation::AuthorizeSdk => {}
        }
        if let Some(client) = session.as_mut() {
            if client.0.renew().is_err() {
                session = None;
                // Both consumers use this generation. Never silently sign back in.
                access = Access::Expired;
                continue;
            }
        } else {
            let channel = Channel::new(address.clone());
            let Ok(client) = NativeClient::login(channel, target, [0; 3], &keys) else {
                continue;
            };
            session = Some(Session(client));
        }
        let Some(client) = session.as_mut() else {
            continue;
        };
        if matches!(operation, Operation::Login) {
            let ok = client.0.status().is_ok();
            access.login_checked(ok);
            if ok {
                let _ = reply.send(ResultKind::Ok);
            } else {
                session = None;
            }
            continue;
        }
        let Some(mut header) = client
            .0
            .authorization()
            .ok()
            .and_then(|value| value.parse::<HeaderValue>().ok())
        else {
            continue;
        };
        header.set_sensitive(true);
        let (done, drain) = oneshot::channel();
        if reply
            .send(ResultKind::Authorized(Permit { header, done }))
            .is_ok()
        {
            let _ = drain.blocking_recv();
        }
    }
}

// Do not hold the seat table across a network exchange. Only edits of
// the same alias must wait for one another, even after CLI disconnect.
#[derive(Default)]
struct Pairings(Mutex<BTreeMap<String, std::sync::Weak<Mutex<()>>>>);
impl Pairings {
    async fn lock(&self, alias: &str) -> Arc<Mutex<()>> {
        let mut locks = self.0.lock().await;
        locks.retain(|_, lock| lock.strong_count() > 0);
        if let Some(lock) = locks.get(alias).and_then(std::sync::Weak::upgrade) {
            return lock;
        }
        let lock = Arc::new(Mutex::new(()));
        locks.insert(alias.to_owned(), Arc::downgrade(&lock));
        lock
    }
}

#[tokio::test]
async fn pairing_reserves_only_the_edited_alias() {
    let locks = Pairings::default();
    let held = locks.lock("office").await.lock_owned().await;
    assert!(locks.lock("office").await.try_lock_owned().is_err());
    assert!(locks.lock("other").await.try_lock_owned().is_ok());
    drop(held);
    assert!(locks.lock("office").await.try_lock_owned().is_ok());
}

pub(super) struct Pool {
    pub(super) sdk: sdk::Grants,
    pairings: Pairings,
    vault: Arc<RemoteVault>,
    seats: Arc<Mutex<BTreeMap<String, Seat>>>,
}
impl Pool {
    pub(super) fn new(vault: RemoteVault) -> Self {
        Self {
            sdk: sdk::Grants::default(),
            vault: Arc::new(vault),
            seats: Arc::default(),
            pairings: Pairings::default(),
        }
    }
    async fn enqueue(
        &self,
        name: &str,
        operation: Operation,
        updates: &Updates,
    ) -> Option<(RemoteEndpoint, oneshot::Receiver<ResultKind>)> {
        let mut seats = self.seats.lock().await;
        if let Some(existing) = seats.get(name) {
            return Some((
                existing.address.clone(),
                existing.enqueue(operation, updates)?,
            ));
        }
        if seats.len() >= 16 {
            return None;
        }
        let vault = self.vault.clone();
        let alias = name.to_owned();
        let (address, target, keys, _) = tokio::task::spawn_blocking(move || vault.load(&alias))
            .await
            .ok()?
            .ok()?;
        let (commands, rx) = mpsc::channel(16);
        let worker = address.clone();
        tokio::task::spawn_blocking(move || run(rx, worker, target, keys));
        let seat = Seat {
            address: address.clone(),
            commands,
            admission: watch::channel(()).0,
        };
        let pending = seat.enqueue(operation, updates)?;
        seats.insert(name.into(), seat);
        Some((address, pending))
    }
    async fn pair(&self, name: String, offer: Offer) -> Option<Reply> {
        let vault = self.vault.clone();
        let guard = self.pairings.lock(&name).await.try_lock_owned().ok()?;
        let table = self.seats.clone().lock_owned().await;
        let number = tokio::task::spawn_blocking(move || {
            let _guard = guard;
            vault
                .create(&name, &offer.address, offer.gateway, offer.human)
                .ok()?;
            let (address, target, keys, evidence) = vault.load(&name).ok()?;
            if address != offer.address
                || target.gateway.as_bytes() != &offer.gateway
                || target.human.as_bytes() != &offer.human
            {
                return None;
            }
            drop(table);
            vis_identity_client::enroll(
                &mut Channel::new(address),
                target,
                &keys,
                &evidence,
                *offer.secret,
            )
            .ok()
        })
        .await
        .ok()??;
        Some(text(number))
    }
    async fn handle_sdk(
        &self,
        mut req: Request<Incoming>,
        name: String,
        action: SdkAction,
        updates: &Updates,
        revoke: &mpsc::UnboundedSender<watch::Receiver<()>>,
    ) -> Option<Reply> {
        if !sdk::bodyless(&req) {
            return None;
        }
        let alias = Some(name.clone());
        if matches!(action, SdkAction::Check | SdkAction::Revoke) {
            return self.sdk.control(alias, action);
        }
        // Forget cannot replace an alias between grant/admission and selecting its seat.
        let reservation = self.pairings.lock(&name).await.lock_owned().await;
        if let SdkAction::ProjectsList(id) = action {
            revoke.send(self.sdk.admit(&alias, id)?).ok()?;
            *req.uri_mut() = Uri::from_static(PROJECTS_ROUTE);
            let (address, pending) = self
                .enqueue(&name, Operation::AuthorizeSdk, updates)
                .await?;
            drop(reservation);
            let ResultKind::Authorized(permit) = pending.await.ok()? else {
                return None;
            };
            return forward(req, address, permit).await;
        }
        let vault = self.vault.clone();
        // A scope cannot be granted for an alias that has no stored verified destination.
        let reservation = tokio::task::spawn_blocking(move || {
            vault.load(&name).ok()?;
            Some(reservation)
        })
        .await
        .ok()??;
        let reply = self.sdk.control(alias, action);
        drop(reservation);
        reply
    }

    async fn forget(&self, alias: String) -> Option<Reply> {
        let vault = self.vault.clone();
        let reservation = self.pairings.lock(&alias).await.lock_owned().await;
        self.sdk.revoke(&Some(alias.clone()))?;
        let mut seats = self.seats.clone().lock_owned().await;
        tokio::task::spawn_blocking(move || {
            let _reservation = reservation;
            seats.remove(&alias);
            vault.forget(&alias)
        })
        .await
        .ok()?
        .ok()?;
        Some(text("ok".into()))
    }

    pub(super) async fn handle(
        &self,
        mut req: Request<Incoming>,
        local: SocketAddr,
        updates: &Updates,
        revoke: &mpsc::UnboundedSender<watch::Receiver<()>>,
    ) -> Option<Reply> {
        let route = req
            .uri()
            .path_and_query()?
            .as_str()
            .strip_prefix("/remote/")?;
        let (name, _) = route.split_once('/')?;
        if !valid_alias(name) {
            return None;
        }
        let path = route.strip_prefix(name)?;
        if let Some(action) = SdkAction::parse(req.method(), path) {
            let name = name.to_owned();
            return self.handle_sdk(req, name, action, updates, revoke).await;
        }
        if path == "/pair" && req.method() == Method::POST {
            let name = name.to_owned();
            let bytes = Limited::new(req.into_body(), 512)
                .collect()
                .await
                .ok()?
                .to_bytes();
            let offer = Offer::parse(std::str::from_utf8(&bytes).ok()?, local)?;
            return self.pair(name, offer).await;
        }
        if path == "/forget" && req.method() == Method::POST {
            return self.forget(name.to_owned()).await;
        }
        let action = action(req.method(), path)?;
        let alias = name.to_owned();
        let op = match action {
            Action::Login => Operation::Login,
            Action::Logout => Operation::Logout,
            Action::Data(uri) => {
                *req.uri_mut() = uri;
                Operation::Authorize
            }
        };
        let (address, pending) = self.enqueue(&alias, op, updates).await?;
        match pending.await.ok()? {
            ResultKind::Ok => Some(text("ok".into())),
            ResultKind::Authorized(permit) => forward(req, address, permit).await,
        }
    }
}

struct Pump(tokio::task::JoinHandle<Result<(), hyper::Error>>);
impl Drop for Pump {
    fn drop(&mut self) {
        self.0.abort();
    }
}

async fn forward(
    mut req: Request<Incoming>,
    address: RemoteEndpoint,
    permit: Permit,
) -> Option<Reply> {
    let Permit { header, done } = permit;
    req.headers_mut()
        .insert(header::HOST, address.authority().parse().ok()?);
    req.headers_mut()
        .insert(Header::Authorization.name(), header);
    req.headers_mut()
        .insert(header::CONNECTION, HeaderValue::from_static("close"));
    let stream = address.connect().await.ok()?;
    let (response, driver) =
        crate::client::send_http(stream, req, &hyper::client::conn::http1::Builder::new())
            .await
            .ok()?;
    let pump = Pump(driver);
    if (response.status().is_redirection() && response.status() != hyper::StatusCode::NOT_MODIFIED)
        || response.headers().contains_key(header::AUTHORIZATION)
    {
        return None;
    }
    Some(response.map(|body| {
        body.map_frame(move |frame| {
            let _ = (&done, &pump);
            frame
        })
        .boxed_unsync()
    }))
}

#[cfg(test)]
mod tests {
    use super::*;
    #[tokio::test]
    async fn alias_writes_use_their_own_permit_without_replay() {
        use http_body_util::Full;
        use tokio::{
            io::{AsyncBufReadExt, AsyncReadExt, BufReader},
            net::TcpListener,
        };
        let (_scratch, vault) = RemoteVault::for_test();
        let pool = Arc::new(Pool::new(vault));
        async fn write(pool: Arc<Pool>, name: &'static str, marker: &'static str) {
            let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
            let (commands, mut rx) = mpsc::channel(2);
            let address = listener.local_addr().unwrap();
            pool.seats.lock().await.insert(
                name.to_owned(),
                Seat {
                    address: RemoteEndpoint::Loopback(address),
                    commands,
                    admission: watch::channel(()).0,
                },
            );
            let (tx, rx_io) = tokio::io::duplex(8192);
            let (updates, _events) = mpsc::unbounded_channel();
            let agent = tokio::spawn(async move {
                let svc = hyper::service::service_fn(move |request| {
                    let pool = pool.clone();
                    let updates = updates.clone();
                    async move {
                        assert!(
                            pool.handle(
                                request,
                                "127.0.0.1:1".parse().unwrap(),
                                &updates,
                                &mpsc::unbounded_channel().0
                            )
                            .await
                            .is_none()
                        );
                        Ok::<_, std::convert::Infallible>(hyper::Response::new(Full::new(
                            Bytes::new(),
                        )))
                    }
                });
                hyper::server::conn::http1::Builder::new()
                    .serve_connection(hyper_util::rt::TokioIo::new(rx_io), svc)
                    .await
                    .unwrap();
            });
            let request = Request::post(format!("/remote/{name}/v1/sessions"))
                .header(header::CONNECTION, "close")
                .header(header::HOST, "localhost")
                .body(Full::new(Bytes::from_static(b"{}")))
                .unwrap();
            let caller = tokio::spawn(async move {
                crate::client::send_http(tx, request, &hyper::client::conn::http1::Builder::new())
                    .await
                    .unwrap()
            });
            let cmd = rx.recv().await.unwrap();
            assert!(matches!(cmd.operation, Operation::Authorize));
            let (done, finished) = oneshot::channel();
            assert!(
                cmd.reply
                    .send(ResultKind::Authorized(Permit {
                        header: HeaderValue::from_static(marker),
                        done
                    }))
                    .is_ok()
            );
            let mut socket = BufReader::new(listener.accept().await.unwrap().0);
            let mut head = String::new();
            while !head.ends_with("\r\n\r\n") {
                assert_ne!(socket.read_line(&mut head).await.unwrap(), 0);
            }
            assert!(head.starts_with("POST /v1/sessions HTTP/1.1\r\n"));
            assert_eq!(
                head.lines()
                    .filter_map(|line| line.strip_prefix("authorization: "))
                    .collect::<Vec<_>>(),
                [marker]
            );
            let mut body = [0; 2];
            socket.read_exact(&mut body).await.unwrap();
            assert_eq!(&body, b"{}");
            drop(socket);
            let (_, driver) = caller.await.unwrap();
            driver.await.unwrap().unwrap();
            agent.await.unwrap();
            assert!(finished.await.is_err());
            assert!(rx.try_recv().is_err());
            assert_eq!(
                listener.into_std().unwrap().accept().unwrap_err().kind(),
                std::io::ErrorKind::WouldBlock
            );
        }
        tokio::time::timeout(std::time::Duration::from_secs(8), async {
            tokio::join!(
                write(pool.clone(), "office", "office-test"),
                write(pool, "home", "home-test")
            );
        })
        .await
        .unwrap();
    }
    async fn sdk_exchange(
        pool: Arc<Pool>,
        method: Method,
        path: String,
        body: &'static [u8],
    ) -> (hyper::StatusCode, Bytes) {
        use http_body_util::Full;
        let (client, server) = tokio::io::duplex(8192);
        let task = tokio::spawn(async move {
            let svc = hyper::service::service_fn(|request| {
                let pool = pool.clone();
                async move {
                    let (updates, _events) = mpsc::unbounded_channel();
                    let (revoke, _sdk_uses) = mpsc::unbounded_channel();
                    let reply = pool
                        .handle(request, "127.0.0.1:1".parse().unwrap(), &updates, &revoke)
                        .await
                        .unwrap_or_else(|| local(super::super::super::identity_login_required()));
                    Ok::<_, std::convert::Infallible>(reply)
                }
            });
            hyper::server::conn::http1::Builder::new()
                .keep_alive(false)
                .serve_connection(hyper_util::rt::TokioIo::new(server), svc)
                .await
                .unwrap();
        });
        let request = Request::builder()
            .method(method)
            .uri(path)
            .header(header::HOST, "localhost")
            .body(Full::new(Bytes::from_static(body)))
            .unwrap();
        let (response, driver) =
            crate::client::send_http(client, request, &hyper::client::conn::http1::Builder::new())
                .await
                .unwrap();
        let status = response.status();
        let body = response.into_body().collect().await.unwrap().to_bytes();
        driver.await.unwrap().unwrap();
        task.await.unwrap();
        (status, body)
    }

    #[tokio::test]
    async fn sdk_remote_requires_grant_and_forwards_only_projects_without_revoking_cli() {
        use crate::local_agent::sdk::{CHECK, GRANT, GrantId, REVOKE};
        use hyper::StatusCode;
        use tokio::{
            io::{AsyncBufReadExt, AsyncWriteExt, BufReader},
            net::TcpListener,
        };

        let (_scratch, vault) = RemoteVault::for_test();
        let upstream = TcpListener::bind("127.0.0.1:0").await.unwrap();
        let address = RemoteEndpoint::Loopback(upstream.local_addr().unwrap());
        vault.create("office", &address, [1; 32], [2; 32]).unwrap();
        let pool = Arc::new(Pool::new(vault));
        let call = |method, path: &str, body| {
            sdk_exchange(pool.clone(), method, format!("/remote/office{path}"), body)
        };
        assert_eq!(
            call(Method::GET, CHECK, b"").await.0,
            StatusCode::UNAUTHORIZED
        );
        assert_eq!(
            call(Method::POST, GRANT, b"not allowed").await.0,
            StatusCode::UNAUTHORIZED
        );
        assert_eq!(call(Method::POST, GRANT, b"").await.0, StatusCode::OK);
        let (status, grant) = call(Method::GET, CHECK, b"").await;
        assert_eq!(status, StatusCode::OK);
        let data = GrantId::parse(std::str::from_utf8(&grant).unwrap().trim_end())
            .unwrap()
            .projects_path();
        assert_eq!(
            call(Method::GET, &format!("{data}?root=/etc"), b"").await.0,
            StatusCode::UNAUTHORIZED
        );
        assert_eq!(
            sdk_exchange(
                pool.clone(),
                Method::GET,
                format!("/remote/home{data}"),
                b""
            )
            .await
            .0,
            StatusCode::UNAUTHORIZED
        );

        let (commands, mut rx) = mpsc::channel(2);
        pool.seats.lock().await.insert(
            "office".into(),
            Seat {
                address: address.clone(),
                commands,
                admission: watch::channel(()).0,
            },
        );
        let mut expected = async |sdk| {
            let command: Command = rx.recv().await.unwrap();
            if sdk {
                assert!(matches!(command.operation, Operation::AuthorizeSdk));
            } else {
                assert!(matches!(command.operation, Operation::Authorize));
            }
            let (done, drain) = oneshot::channel();
            assert!(
                command
                    .reply
                    .send(ResultKind::Authorized(Permit {
                        header: HeaderValue::from_static("test-only"),
                        done,
                    }))
                    .is_ok()
            );
            let mut socket = BufReader::new(upstream.accept().await.unwrap().0);
            let mut first = String::new();
            socket.read_line(&mut first).await.unwrap();
            assert_eq!(first, "GET /v1/projects HTTP/1.1\r\n");
            loop {
                let mut header = String::new();
                assert_ne!(socket.read_line(&mut header).await.unwrap(), 0);
                if header == "\r\n" {
                    break;
                }
            }
            socket.get_mut().write_all(b"HTTP/1.1 200 OK\r\ncontent-length: 15\r\nconnection: close\r\n\r\n{\"projects\":[]}").await.unwrap();
            drop(socket);
            assert!(drain.await.is_err());
        };
        tokio::time::timeout(std::time::Duration::from_secs(8), async {
            let ((status, body), ()) = tokio::join!(call(Method::GET, &data, b""), expected(true));
            assert_eq!(status, StatusCode::OK);
            assert_eq!(body, Bytes::from_static(br#"{"projects":[]}"#));
            assert_eq!(call(Method::POST, REVOKE, b"").await.0, StatusCode::OK);
            assert_eq!(
                call(Method::GET, &data, b"").await.0,
                StatusCode::UNAUTHORIZED
            );
            let ((status, _), ()) =
                tokio::join!(call(Method::GET, PROJECTS_ROUTE, b""), expected(false));
            assert_eq!(status, StatusCode::OK);
            assert_eq!(call(Method::POST, GRANT, b"").await.0, StatusCode::OK);
            assert_eq!(call(Method::POST, "/forget", b"").await.0, StatusCode::OK);
            pool.vault
                .create("office", &address, [3; 32], [4; 32])
                .unwrap();
            assert_eq!(
                call(Method::GET, CHECK, b"").await.0,
                StatusCode::UNAUTHORIZED
            );
        })
        .await
        .unwrap();
    }

    #[test]
    fn failed_sdk_renewal_requires_explicit_login() {
        let mut access = Access::Ready;
        assert!(access.begin(&Operation::Logout));
        assert!(access.begin(&Operation::AuthorizeSdk));
        assert!(!access.begin(&Operation::Authorize));
        access = Access::Expired;
        for action in [Operation::Logout, Operation::Login, Operation::Logout] {
            assert!(access.begin(&action));
            // No successful login check was received.
            assert!(!access.begin(&Operation::Authorize));
            assert!(!access.begin(&Operation::AuthorizeSdk));
        }
        assert!(access.begin(&Operation::Login));
        access.login_checked(true);
        assert!(access.begin(&Operation::Authorize));
        assert!(access.begin(&Operation::AuthorizeSdk));
        assert!(access.begin(&Operation::Login));
        access.login_checked(false);
        assert!(!access.begin(&Operation::Authorize));
    }

    #[tokio::test]
    async fn logout_cancels_the_alias_stream_even_if_the_caller_disconnects() {
        let (commands, mut rx) = mpsc::channel(16);
        let seat = Seat {
            address: "127.0.0.1:7891".parse().unwrap(),
            commands,
            admission: watch::channel(()).0,
        };
        let (updates, mut events) = mpsc::unbounded_channel();
        let _pending = seat.enqueue(Operation::Authorize, &updates).unwrap();
        let generation = events.try_recv().unwrap().unwrap();
        assert!(!generation.has_changed().unwrap());
        drop(seat.enqueue(Operation::Logout, &updates).unwrap());
        assert!(generation.has_changed().unwrap());
        assert!(matches!(
            rx.try_recv().unwrap().operation,
            Operation::Authorize
        ));
        let logout = rx.try_recv().unwrap();
        assert!(logout.reply.is_closed() && matches!(logout.operation, Operation::Logout));
    }
    #[test]
    fn remote_offers_require_https_or_another_loopback_endpoint() {
        let local = "127.0.0.1:7890".parse().unwrap();
        let code = format!(
            "vis-remote:{}:{}:{}",
            "01".repeat(32),
            "02".repeat(32),
            "03".repeat(32)
        );
        assert!(Offer::parse(&format!("127.0.0.1:7891 {code}"), local).is_some());
        for host in [
            "https://office.example",
            "https://[::1]:8443",
            "https://10.1.2.3",
        ] {
            assert!(Offer::parse(&format!("{host} {code}"), local).is_some());
        }
        for host in [
            "http://office.example",
            "https://office.example/path",
            "https://user@office.example",
            "https://office.example?other",
            "https://office.example#other",
            "127.0.0.1:7890",
            "127.0.0.1:0",
            "localhost:7891",
            "192.0.2.1:7891",
        ] {
            assert!(Offer::parse(&format!("{host} {code}"), local).is_none());
        }
    }
    #[test]
    fn aliases_cannot_select_credentials_or_a_legacy_route() {
        for name in ["local", "", "a/b", "A", "a:12", "a.b", "-a"] {
            assert!(!valid_alias(name));
        }
        assert!(valid_alias("office-2"));
        for path in [
            "/logout",
            "/login",
            "/v1/identity/session",
            "/v1/web/launches",
            "/v1/admin/stop",
            "/v1/clients",
            "/v1/../v1/settings",
        ] {
            assert!(action(&Method::GET, path).is_none());
        }
        assert!(matches!(
            action(&Method::GET, "/v1/sessions?limit=12"),
            Some(Action::Data(_))
        ));
    }
}
