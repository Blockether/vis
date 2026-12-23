//! Native request transport. The host calls it from a Tokio runtime.
use core::{
    pin::Pin,
    task::{Context, Poll, Waker},
};
use hyper_util::client::proxy::matcher::Matcher;
use std::{cell::RefCell, io, path::Path, rc::Rc};
use vis_llm_providers::ports::{
    Abort, ByteStream, HttpPort, HttpRequest, HttpResponse, LocalFuture, PortError,
};
use wire::Body;

pub mod accounts;
mod calibration;
mod client;
mod credentials;
pub(crate) use credentials::write_at;
mod h2;
mod host;
pub mod oauth_loopback;
mod routes;
mod threads;
mod tls;
mod wire;
#[cfg(target_os = "macos")]
pub use credentials::macos_copilot_keychain;
pub use credentials::migrate_auth;
pub use host::{
    BindCallback, ConfigChange, ConfiguredModel, ConfiguredProvider, CopilotKeychain, HostHooks,
    NativeOptions, NativeProviders, OAuthClient, ProjectProviderRow, ProviderConfig,
    native_providers, native_providers_with_http,
};
pub use routes::context::{bound_limits, bound_status};

#[cfg(feature = "native-websocket")]
mod ws;
#[cfg(feature = "native-websocket")]
pub use ws::NativeWebSocket;

/// HTTP/1.1 connections with platform trust and TLS 1.2 or 1.3.
#[derive(Clone, Debug)]
pub struct NativeHttp(Rc<client::Client>);

impl Default for NativeHttp {
    fn default() -> Self {
        Self::with_tls_config(tls::system_or_no_roots())
    }
}

impl NativeHttp {
    /// Send an HTTPS request to a public address and discard the response body.
    /// Use this path only for capabilities that must not reach private hosts.
    pub async fn send_public_https_status(&self, request: HttpRequest) -> Result<u16, PortError> {
        Ok(self.0.public_https(request).await?.0.status)
    }

    /// As for public push, pin the public addresses and never follow redirects.
    pub async fn public_https_bytes(
        &self,
        request: HttpRequest,
        limit: usize,
    ) -> Result<(u16, vis_llm_providers::ports::Headers, Vec<u8>), PortError> {
        let (mut response, mut wire) = self.0.public_https(request).await?;
        let mut bytes = Vec::new();
        if response.status == 200 {
            while let Some(chunk) =
                std::future::poll_fn(|cx| wire.poll_body(&mut response.body, cx)).await?
            {
                if chunk.len() > limit.saturating_sub(bytes.len()) {
                    return Err(PortError::LimitExceeded);
                }
                bytes.extend(chunk);
            }
        }
        Ok((response.status, response.headers, bytes))
    }

    /// Use the same TLS and proxy settings for one bounded HTTP/2 POST.
    pub fn bounded_h2_post(
        &self,
        request: HttpRequest,
    ) -> LocalFuture<'_, Result<(u16, Vec<u8>), PortError>> {
        Box::pin(async move {
            tokio::time::timeout(
                std::time::Duration::from_secs(15),
                self.0.bounded_h2_post(request),
            )
            .await
            .map_err(|_| PortError::Transport)?
        })
    }

    /// Load the machine trust and proxy settings for the gateway at startup.
    pub fn from_env() -> io::Result<Self> {
        Ok(Self(Rc::new(client::Client::new(
            tls::from_env()?,
            Matcher::from_env(),
        ))))
    }

    /// Add the PEM certificates to the machine trust store. Do not use a proxy.
    pub fn with_ca_bundle(path: &Path) -> io::Result<Self> {
        Ok(Self::with_tls_config(tls::from_file(path)?))
    }

    /// A caller-supplied trust store. Do not use a proxy.
    pub fn with_tls_config(tls: rustls::ClientConfig) -> Self {
        Self(Rc::new(client::Client::new(
            tls,
            Matcher::builder().build(),
        )))
    }
}

struct ResponseState {
    lease: Option<client::Lease>,
    framing: Body,
    reuse: bool,
    aborted: bool,
    /// The reader has the whole message, so only the end of the framing can be missing.
    finished: bool,
    reader: Option<Waker>,
}

impl ResponseState {
    fn release(&mut self) -> bool {
        let Some(lease) = self.lease.take() else {
            return false;
        };
        if self.reuse && (self.finished || matches!(self.framing, Body::Fixed(0))) {
            lease.idle(core::mem::replace(&mut self.framing, Body::Fixed(0)));
        }
        true
    }
}

type Shared = Rc<RefCell<ResponseState>>;
struct ResponseBody(Shared);

impl ByteStream for ResponseBody {
    fn poll_chunk(
        self: Pin<&mut Self>,
        cx: &mut Context<'_>,
    ) -> Poll<Option<Result<Vec<u8>, PortError>>> {
        let mut state = self.0.borrow_mut();
        if core::mem::take(&mut state.aborted) {
            return Poll::Ready(Some(Err(PortError::Cancelled)));
        }
        state.reader = None;
        let ResponseState {
            lease,
            framing,
            reader,
            ..
        } = &mut *state;
        let Some(active) = lease.as_mut() else {
            return Poll::Ready(None);
        };
        match active.wire.poll_body(framing, cx) {
            Poll::Pending => {
                *reader = Some(cx.waker().clone());
                Poll::Pending
            }
            Poll::Ready(Ok(Some(data))) => Poll::Ready(Some(Ok(data))),
            Poll::Ready(Err(error)) => {
                lease.take();
                Poll::Ready(Some(Err(error)))
            }
            Poll::Ready(Ok(None)) => {
                state.release();
                Poll::Ready(None)
            }
        }
    }

    fn finish(self: Pin<&mut Self>) {
        self.0.borrow_mut().finished = true;
    }
}

impl Drop for ResponseBody {
    fn drop(&mut self) {
        let mut state = self.0.borrow_mut();
        state.release();
        state.reader = None;
    }
}

struct CancelBody(Shared);

impl Abort for CancelBody {
    fn abort(&self) {
        let reader = {
            let mut state = self.0.borrow_mut();
            if !state.release() {
                return;
            }
            state.aborted = true;
            state.reader.take()
        };
        if let Some(reader) = reader {
            reader.wake();
        }
    }
}

impl HttpPort for NativeHttp {
    fn send(&self, request: HttpRequest) -> LocalFuture<'_, Result<HttpResponse, PortError>> {
        Box::pin(async move {
            let (response, lease) = self.0.request(request).await?;
            let state = Rc::new(RefCell::new(ResponseState {
                lease: Some(lease),
                framing: response.body,
                reuse: response.reuse,
                aborted: false,
                finished: false,
                reader: None,
            }));
            Ok(HttpResponse {
                status: response.status,
                headers: response.headers,
                chunks: Box::pin(ResponseBody(state.clone())),
                abort: Box::new(CancelBody(state)),
            })
        })
    }
}
