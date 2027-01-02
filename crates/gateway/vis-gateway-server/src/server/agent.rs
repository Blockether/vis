//! One verified command per stream. Admission and session rechecks use the gateway itself.
mod remote;
mod sdk;
use super::{Gateway, Header, IdentityConnection, Peer, TokioIo, answer, identity, ingress, voice};
use crate::{
    client_proof::portal::Bearer,
    local_agent::{
        Device, Listener,
        sdk::{Action as SdkAction, PREFIX as SDK_PREFIX, PROJECTS_ROUTE},
    },
};
use hyper::{Request, body::Incoming, service::service_fn};
use std::{net::SocketAddr, sync::Arc, time::Duration};
use tokio::{sync::watch, task::JoinSet};

use vis_identity_client::NativeClient;
struct Session<'a>(NativeClient<'a, identity::LocalChannel>);
impl Drop for Session<'_> {
    fn drop(&mut self) {
        let _ = self.0.logout();
    }
}

const DATA_SLOTS: usize = 16;

fn control(method: &hyper::Method, path: &str) -> bool {
    *method == hyper::Method::POST
        && (path == crate::local_agent::sdk::REVOKE
            || path
                .strip_prefix("/remote/")
                .and_then(|route| route.split_once('/'))
                .is_some_and(|(alias, command)| {
                    crate::local_agent::valid_alias(alias)
                        && (matches!(command, "logout" | "forget")
                            || command == crate::local_agent::sdk::REVOKE.trim_start_matches('/'))
                }))
}

#[test]
fn reserve_only_admits_remote_shutdown_and_sdk_revocation() {
    use hyper::Method;
    assert!(control(&Method::POST, "/remote/office/logout"));
    assert!(control(&Method::POST, "/remote/office/forget"));
    assert!(!control(&Method::POST, "/remote/office/v1/logout"));
    assert!(!control(&Method::GET, "/remote/office/logout"));
    assert!(control(&Method::POST, crate::local_agent::sdk::REVOKE));
    assert!(control(
        &Method::POST,
        "/remote/office/sdk/projects-read/revoke"
    ));
    assert!(!control(&Method::POST, crate::local_agent::sdk::GRANT));
    assert!(!control(
        &Method::POST,
        "/remote/office/sdk/projects-read/grant"
    ));
}

pub(super) async fn serve(
    listener: Listener,
    device: Device,
    address: SocketAddr,
    gateway: Arc<Gateway>,
    requested: watch::Sender<bool>,
    voice: Arc<voice::Registry>,
) {
    // One generation per device. Rotate between commands, never underneath a request.
    // Bound a batch to less than the five-minute access lifetime, even under
    // sustained load. Let admitted requests drain before replacing their ticket.
    let remotes = Arc::new(remote::Pool::new(device.remotes));
    let (mut batch, _) = watch::channel(());
    let (mut next, _) = watch::channel(());
    let mut current = watch::channel(None).0;
    let mut tickets = watch::channel(None).0;
    let mut rotate = tokio::time::Instant::now();
    let mut tasks = JoinSet::new();
    let mut session: Option<Session<'_>> = None;
    loop {
        // Keep accepting control operations while LOCAL drains. Connections
        // admitted during a drain can only use the following LOCAL ticket.
        let socket = tokio::select! {
            biased;
            _ = tasks.join_next(), if !tasks.is_empty() => {continue;}
            () = batch.closed(), if !next.is_closed() => None,
            result = listener.accept(), if tasks.len()<DATA_SLOTS+2 => match result {Ok(socket)=>Some(socket),Err(_)=>return},
        };
        let control_only = tasks.len() >= DATA_SLOTS;
        if batch.is_closed() {
            batch = std::mem::replace(&mut next, watch::channel(()).0);
            rotate = tokio::time::Instant::now() + Duration::from_secs(30);
            let client = match &mut session {
                None => {
                    let Ok(client) = NativeClient::login(
                        identity::LocalChannel,
                        device.target,
                        [0; 3],
                        &device.keys,
                    ) else {
                        return;
                    };
                    session.insert(Session(client))
                }
                Some(client) => {
                    if client.0.renew().is_err() {
                        return;
                    }
                    client
                }
            };
            let Some(bearer) = client.0.authorization().ok().and_then(Bearer::parse) else {
                return;
            };
            let Ok(policy) = super::identity_policy(address) else {
                return;
            };
            tickets.send_replace(Some(Arc::new(IdentityConnection {
                policy,
                finish: Default::default(),
                native: Some(bearer.into()),
            })));
            current = std::mem::replace(&mut tickets, watch::channel(None).0);
        }
        let waiting = tokio::time::Instant::now() >= rotate;
        #[cfg(test)]
        if !waiting {
            println!(
                "LOCAL test admission generation {}",
                session.as_ref().unwrap().0.generation().unwrap()
            );
        }
        let Some(socket) = socket else { continue };
        let (local, access) = if waiting {
            (next.subscribe(), tickets.subscribe())
        } else {
            (batch.subscribe(), current.subscribe())
        };
        let gateway = gateway.clone();
        let requested = requested.clone();
        let voice = voice.clone();
        let remotes = remotes.clone();
        tasks.spawn(async move {
            let (updates, mut events) = tokio::sync::mpsc::unbounded_channel();
            let (revoke, mut sdk_uses) = tokio::sync::mpsc::unbounded_channel();
            let service = service_fn(move |mut request: Request<Incoming>| {
                let remotes = remotes.clone();
                let updates = updates.clone();
                let revoke = revoke.clone();
                let (mut access, gateway, requested, voice) = (
                    access.clone(),
                    gateway.clone(),
                    requested.clone(),
                    voice.clone(),
                );
                async move {
                    let headers = request.headers();
                    if (control_only && !control(request.method(),request.uri().path())) || !ingress::allows(headers, request.uri(), Some("localhost"))
                        || headers.contains_key(Header::Authorization.name())
                        || headers.contains_key(Header::Origin.name())
                        || headers.contains_key(hyper::header::UPGRADE)
                    {
                        return Ok(remote::local(super::identity_login_required()));
                    }
                    if request.uri().path().starts_with("/remote/") {
                        let _ = updates.send(None);
                        return Ok(remotes
                            .handle(request, address, &updates, &revoke)
                            .await
                            .unwrap_or_else(|| remote::local(super::identity_login_required())));
                    }
                    if request.uri().path().starts_with(SDK_PREFIX) {
                        let action = request.uri().path_and_query().and_then(|route| {
                            SdkAction::parse(request.method(), route.as_str())
                        });
                        let Some(action) = action.filter(|_| sdk::bodyless(&request)) else {
                            return Ok(remote::local(super::identity_login_required()));
                        };
                        if let SdkAction::ProjectsList(id) = action {
                            let Some(permit) = remotes.sdk.admit(&None, id) else {
                                return Ok(remote::local(super::identity_login_required()));
                            };
                            if revoke.send(permit).is_err() {
                                return Ok(remote::local(super::identity_login_required()));
                            }
                            *request.uri_mut() = hyper::Uri::from_static(PROJECTS_ROUTE);
                        } else {
                            let _ = updates.send(None);
                            return Ok(remotes.sdk.control(None, action)
                                .unwrap_or_else(|| remote::local(super::identity_login_required())));
                        }
                    }
                    if !request.uri().path().starts_with("/v1/")
                        || request.uri().path().starts_with("/v1/identity/")
                    {
                        return Ok(remote::local(super::identity_login_required()));
                    }
                    let Ok(Some(ingress)) = access.wait_for(Option::is_some).await.map(|ticket|ticket.clone()) else {
                        return Ok(remote::local(super::identity_login_required()));
                    };
                    let Ok(host) = ingress::authority(address).parse() else {
                        return Ok(remote::local(super::identity_login_required()));
                    };
                    request.headers_mut().insert(Header::Host.name(), host);
                    answer(
                        request,
                        Peer {
                            loopback: true,
                            jailed: false,
                        },
                        gateway,
                        None,
                        requested,
                        voice,
                        Some(&ingress),
                    )
                    .await
                    .map(remote::local)
                }
            });
            let connection = hyper::server::conn::http1::Builder::new()
                .keep_alive(false)
                .serve_connection(TokioIo::new(socket), service);
            // REMOTE streams do not hold up the LOCAL generation. Drop the
            // entire HTTP connection on logout, including a stalled body.
            let cancelled = async move {
                let mut local = Some(local);
                while let Some(event) = events.recv().await {
                    drop(local.take());
                    if let Some(mut generation) = event {
                        let _ = generation.changed().await;
                        return;
                    }
                }
                std::future::pending::<()>().await;
            };
            let revoked = async move {
                if let Some(mut grant) = sdk_uses.recv().await {
                    let _ = grant.changed().await;
                } else {
                    std::future::pending::<()>().await;
                }
            };
            tokio::select! {
                biased;
                _ = revoked => {},
                _ = cancelled => {},
                _ = tokio::time::timeout(Duration::from_secs(if control_only { 10 } else { 240 }), connection) => {},
            }
        });
    }
}
