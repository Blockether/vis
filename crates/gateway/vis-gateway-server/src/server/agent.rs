//! One verified command per stream. Admission and session rechecks use the gateway itself.
use super::{Gateway, Header, IdentityConnection, Peer, TokioIo, answer, identity, ingress, voice};
use crate::{
    client_proof::native::NativeClient,
    local_agent::{Device, Listener},
};
use hyper::{Request, body::Incoming, service::service_fn};
use std::{net::SocketAddr, sync::Arc, time::Duration};
use tokio::{sync::watch, task::JoinSet};

struct Session<'a>(NativeClient<'a, identity::LocalChannel>);
impl Drop for Session<'_> {
    fn drop(&mut self) {
        let _ = self.0.logout();
    }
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
    let mut rotate = tokio::time::Instant::now();
    let mut tasks = JoinSet::new();
    let mut session: Option<Session<'_>> = None;
    loop {
        let socket = tokio::select! {
            biased;
            _ = tasks.join_next(), if !tasks.is_empty() => {continue;}
            () = tokio::time::sleep_until(rotate), if !tasks.is_empty() => {
                while tasks.join_next().await.is_some() {}
                continue;
            }
            result = listener.accept(), if tasks.len()<16 => match result {Ok(socket)=>socket,Err(_)=>return},
        };
        if tasks.is_empty() {
            rotate = tokio::time::Instant::now() + Duration::from_secs(30);
        }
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
                if tasks.is_empty() && client.0.renew().is_err() {
                    return;
                }
                client
            }
        };
        let Ok(bearer) = client.0.bearer() else {
            return;
        };
        #[cfg(test)]
        println!(
            "LOCAL test admission generation {}",
            client.0.test_generation()
        );
        let Ok(policy) = super::identity_policy(address) else {
            return;
        };
        let ingress = Arc::new(IdentityConnection {
            policy,
            finish: Default::default(),
            native: Some(bearer.into()),
        });
        let gateway = gateway.clone();
        let requested = requested.clone();
        let voice = voice.clone();
        tasks.spawn(async move {
            let service = service_fn(move |mut request: Request<Incoming>| {
                let (ingress, gateway, requested, voice) = (
                    ingress.clone(),
                    gateway.clone(),
                    requested.clone(),
                    voice.clone(),
                );
                async move {
                    let headers = request.headers();
                    if !ingress::allows(headers, request.uri(), Some("localhost"))
                        || headers.contains_key(Header::Authorization.name())
                        || headers.contains_key(Header::Origin.name())
                        || headers.contains_key(hyper::header::UPGRADE)
                        || !request.uri().path().starts_with("/v1/")
                        || request.uri().path().starts_with("/v1/identity/")
                    {
                        return Ok(super::identity_login_required());
                    }
                    let Ok(host) = ingress::authority(address).parse() else {
                        return Ok(super::identity_login_required());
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
                }
            });
            let connection = hyper::server::conn::http1::Builder::new()
                .keep_alive(false)
                .serve_connection(TokioIo::new(socket), service);
            let _ = tokio::time::timeout(Duration::from_secs(240), connection).await;
        });
    }
}
