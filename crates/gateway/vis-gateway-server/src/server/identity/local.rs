//! The LOCAL listener borrows the verified site. It has no legacy handler,
//! token, discovery registry or process-global portal to fall back to.
use super::{PREFIX, denied, route};
use crate::identity_files::protection::host::password::terminal;
use crate::{
    Options,
    client_proof::site::Site,
    identity_files::bootstrap::LocalOwner,
    server::{WireBody, ambiguous_credentials},
};
use hyper::{Request, Response, server::conn::http1, service::service_fn};
use hyper_util::rt::TokioIo;
use std::{cell::RefCell, convert::Infallible, io, time::Duration};
use vis_gateway_core::Header;

// Only AUTH-12.6 may change this. Not selectable via flags or environment.
const ENABLED: bool = false;

fn authority(address: std::net::SocketAddr) -> String {
    match (address.ip(), address.port()) {
        (std::net::IpAddr::V4(ip), 80) => ip.to_string(),
        (std::net::IpAddr::V6(ip), 80) => format!("[{ip}]"),
        _ => address.to_string(),
    }
}

fn loopback(host: &str) -> Result<(), &'static str> {
    if host
        .parse::<std::net::IpAddr>()
        .is_ok_and(|ip| ip.is_loopback())
    {
        Ok(())
    } else {
        Err("LOCAL requires a numeric loopback address without TLS.")
    }
}

#[cfg(test)]
#[test]
fn no_plaintext_login_off_host() {
    assert_eq!(authority("[::1]:80".parse().unwrap()), "[::1]");
    assert_eq!(authority("127.0.0.1:80".parse().unwrap()), "127.0.0.1");
    assert_eq!(
        authority("127.0.0.1:7890".parse().unwrap()),
        "127.0.0.1:7890"
    );
    for host in ["127.0.0.1", "::1"] {
        assert!(loopback(host).is_ok());
    }
    for host in ["", "localhost", "0.0.0.0", "::", "192.0.2.1"] {
        assert!(loopback(host).is_err());
    }
}

async fn completed<F: Future<Output = io::Result<()>>>(
    active: &mut Vec<std::pin::Pin<Box<F>>>,
) -> io::Result<()> {
    std::future::poll_fn(|cx| {
        for (index, task) in active.iter_mut().enumerate() {
            if let std::task::Poll::Ready(result) = task.as_mut().poll(cx) {
                drop(active.swap_remove(index));
                return std::task::Poll::Ready(result);
            }
        }
        std::task::Poll::Pending
    })
    .await
}

pub(crate) struct LocalHttp<'a, 'slot> {
    host: Option<String>,
    pairing: std::cell::Cell<bool>,
    site: RefCell<&'a mut Site<LocalOwner<'slot>>>,
}

impl<'a, 'slot> LocalHttp<'a, 'slot> {
    pub(crate) fn new(site: &'a mut Site<LocalOwner<'slot>>) -> Self {
        Self {
            host: None,
            pairing: std::cell::Cell::new(false),
            site: RefCell::new(site),
        }
    }

    #[cfg(test)]
    pub(crate) fn test_origin(mut self, address: std::net::SocketAddr) -> Self {
        self.host = Some(authority(address));
        self
    }

    pub(crate) fn start(mut self, options: &Options, pair: bool) -> Result<(), &'static str> {
        if !ENABLED {
            return Err(
                "LOCAL unlocked. Authenticated serving is not enabled. No listener started.",
            );
        }
        crate::require_operator_separation()
            .map_err(|_| "LOCAL serving requires a separate worker identity.")?;
        loopback(&options.host)?;
        let runtime = tokio::runtime::Builder::new_current_thread()
            .enable_all()
            .build()
            .map_err(|_| "Cannot prepare LOCAL runtime.")?;
        runtime
            .block_on(async {
                let address = std::net::SocketAddr::new(options.host.parse().map_err(io::Error::other)?, options.port);
                if address.port() == 0 || crate::site::local_web_root().is_none() {
                    return Err(io::Error::other("Missing stable LOCAL Web origin"));
                }
                let listener = tokio::net::TcpListener::bind(address).await?;
                let authority = authority(address);
                self.host = Some(authority.clone());
                if pair {
                    let code = self.site.borrow_mut().offer_browser().map_err(|_| io::Error::other("Device offer failed"))?;
                    let link = zeroize::Zeroizing::new(format!("http://{authority}/#/identity?device={}", crate::client_proof::portal::hex(&code)));
                    terminal::show_pair_link(&link).map_err(|_| io::Error::other("Cannot display device link"))?;
                    self.pairing.set(true);
                }
                tokio::select! {
                    result = tokio::signal::ctrl_c() => result,
                    result = self.serve(async || listener.accept().await.map(|(socket, _)| socket)) => result,
                }
            })
            .map_err(|_: io::Error| "LOCAL listener failed.")
    }

    // Keep connection futures scoped to this lease, including on cancellation.
    pub(crate) async fn serve<S: tokio::io::AsyncRead + tokio::io::AsyncWrite + Unpin>(
        &self,
        mut accept: impl AsyncFnMut() -> io::Result<S>,
    ) -> io::Result<()> {
        const LIMIT: usize = 16;
        let mut active = Vec::with_capacity(LIMIT);
        let expires = tokio::time::Instant::now() + Duration::from_secs(300);
        loop {
            tokio::select! {
                biased;
                _ = tokio::time::sleep_until(expires), if self.pairing.get() => return Err(io::Error::other("Device link expired")),
                result = completed(&mut active) => result?,
                socket = accept(), if active.len() < LIMIT => {
                    active.push(Box::pin(self.connection(socket?)));
                }
            }
        }
    }

    // No detached work can retain the site beyond the host lease.
    async fn connection(
        &self,
        stream: impl tokio::io::AsyncRead + tokio::io::AsyncWrite + Unpin,
    ) -> io::Result<()> {
        let finished = std::cell::Cell::new(false);
        let connection = http1::Builder::new().keep_alive(false).serve_connection(
            TokioIo::new(stream),
            service_fn(|request: Request<hyper::body::Incoming>| async {
                let finish = request.uri().path().strip_prefix(PREFIX) == Some("device/finish");
                let response = self.answer(request).await;
                finished.set(finish && response.status().is_success());
                Ok::<_, Infallible>(response)
            }),
        );
        // Only prompt after this client's successful code response has flushed.
        if matches!(
            tokio::time::timeout(Duration::from_secs(10), connection).await,
            Ok(Ok(()))
        ) && finished.get()
            && self.pairing.get()
        {
            let approved = self
                .site
                .borrow_mut()
                .confirm_browser(|target, number, deadline| {
                    terminal::approve_browser(target, number, deadline)
                        .map_err(|_| vis_crypto::jws::Invalid)
                })
                .map_err(|_| io::Error::other("Device not confirmed"))?;
            self.pairing.set(!approved);
        }
        Ok(())
    }

    async fn answer(&self, request: Request<hyper::body::Incoming>) -> Response<WireBody> {
        let headers = request.headers();
        if ambiguous_credentials(headers)
            || headers.contains_key(Header::GatewaySecret.name())
            || headers.contains_key(Header::ClientId.name())
            || request.uri().authority().is_some()
            || request.uri().query().is_some()
        {
            return denied();
        }
        let authorized = headers.contains_key(Header::Authorization.name());
        if let Some(host) = &self.host {
            let mut hosts = headers.get_all(Header::Host.name()).iter();
            if hosts.next().map(|value| value.as_bytes()) != Some(host.as_bytes())
                || hosts.next().is_some()
                || !super::same_origin(headers)
                || headers
                    .get(Header::Origin.name())
                    .is_some_and(|value| value.as_bytes() != format!("http://{host}").as_bytes())
            {
                return denied();
            }
            if !authorized
                && matches!(*request.method(), hyper::Method::GET | hyper::Method::HEAD)
                && !request.uri().path().starts_with(PREFIX)
            {
                return crate::site::web_asset_from(
                    request.method(),
                    request.uri().path(),
                    headers,
                    crate::site::local_web_root,
                )
                .await
                .map_or_else(denied, crate::server::into_http);
            }
        }
        // No remote claim, invitations, discovery or legacy data routes.
        match (request.uri().path().strip_prefix(PREFIX), authorized) {
            (Some("signer" | "status" | "login/begin" | "login/finish"), false)
            | (Some("session" | "logout" | "people" | "login/renew"), true) => (),
            (Some("device/begin" | "device/finish"), false) => (),
            _ => return denied(),
        }
        route(
            request,
            |operation, bearer, body| {
                self.site
                    .try_borrow_mut()
                    .ok()?
                    .dispatch_http(operation, bearer, body)
                    .ok()
            },
            |_| None,
        )
        .await
    }
}
