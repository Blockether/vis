//! The LOCAL listener borrows the verified site. It has no legacy handler,
//! token, discovery registry or process-global portal to fall back to.
use super::{PREFIX, denied, route};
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
    for host in ["127.0.0.1", "::1"] {
        assert!(loopback(host).is_ok());
    }
    for host in ["", "localhost", "0.0.0.0", "::", "192.0.2.1"] {
        assert!(loopback(host).is_err());
    }
}

async fn completed<F: Future<Output = ()>>(active: &mut Vec<std::pin::Pin<Box<F>>>) {
    std::future::poll_fn(|cx| {
        if let Some(index) = active
            .iter_mut()
            .position(|task| task.as_mut().poll(cx).is_ready())
        {
            drop(active.swap_remove(index));
            std::task::Poll::Ready(())
        } else {
            std::task::Poll::Pending
        }
    })
    .await
}

pub(crate) struct LocalHttp<'a, 'slot> {
    site: RefCell<&'a mut Site<LocalOwner<'slot>>>,
}

impl<'a, 'slot> LocalHttp<'a, 'slot> {
    pub(crate) fn new(site: &'a mut Site<LocalOwner<'slot>>) -> Self {
        Self {
            site: RefCell::new(site),
        }
    }

    pub(crate) fn start(self, options: &Options) -> Result<(), &'static str> {
        if !ENABLED {
            return Err(
                "LOCAL unlocked. Authenticated serving is not enabled. No listener started.",
            );
        }
        loopback(&options.host)?;
        let runtime = tokio::runtime::Builder::new_current_thread()
            .enable_all()
            .build()
            .map_err(|_| "Cannot prepare LOCAL runtime.")?;
        runtime
            .block_on(async {
                let listeners = crate::server::open(&options.host, options.port).await?;
                tokio::select! {
                    result = tokio::signal::ctrl_c() => result,
                    result = self.serve(async || crate::server::accept(&listeners).await.map(|(socket, _)| socket)) => result,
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
        loop {
            tokio::select! {
                biased;
                () = completed(&mut active) => (),
                socket = accept(), if active.len() < LIMIT => {
                    active.push(Box::pin(self.connection(socket?)));
                }
            }
        }
    }

    // No detached work can retain the site beyond the host lease.
    async fn connection(&self, stream: impl tokio::io::AsyncRead + tokio::io::AsyncWrite + Unpin) {
        let connection = http1::Builder::new().keep_alive(false).serve_connection(
            TokioIo::new(stream),
            service_fn(|request| async { Ok::<_, Infallible>(self.answer(request).await) }),
        );
        let _ = tokio::time::timeout(Duration::from_secs(10), connection).await;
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
        // Never allow owner claims, enrollment, discovery or data routes by default.
        match (request.uri().path().strip_prefix(PREFIX), authorized) {
            (Some("signer" | "status" | "login/begin" | "login/finish"), false)
            | (Some("session" | "logout"), true) => (),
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
