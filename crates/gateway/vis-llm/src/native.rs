//! Native request transport. The host calls it from a Tokio runtime.
use core::{
    pin::Pin,
    task::{Context, Poll, Waker},
};
use hyper_util::client::proxy::matcher::Matcher;
use std::{io, path::Path, sync::Arc};
use tokio::sync::OnceCell;
use vis_codec::lock::Lock;
use vis_contract::env::{Var, login};
use vis_llm_providers::ports::{
    Abort, BoxFuture, ByteStream, HttpPort, HttpRequest, HttpResponse, PortError,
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
pub use credentials::printed_secret;
pub use host::{
    BindCallback, ConfigChange, CopilotKeychain, HostHooks, NativeOptions, NativeProviders,
    OAuthClient, ProjectProviderRow, ProviderConfig, SecretField, native_providers,
    native_providers_with_http,
};
pub use routes::context::{bound_limits, bound_status};

#[cfg(feature = "native-websocket")]
mod ws;
#[cfg(feature = "native-websocket")]
pub use ws::NativeWebSocket;

/// HTTP/1.1 connections with platform trust and TLS 1.2 or 1.3.
#[derive(Clone, Debug)]
pub struct NativeHttp(Arc<OnceCell<client::Client>>);

impl Default for NativeHttp {
    fn default() -> Self {
        Self::with_tls_config(vis_transport::tls::system_or_no_roots())
    }
}

/// The client with the trust and the proxy that the variables of this process name.
fn machine() -> io::Result<client::Client> {
    let tls = tls::from_env(Var::os)?;
    Ok(client::Client::new(tls, Matcher::from_env()))
}

impl NativeHttp {
    fn of(client: client::Client) -> Self {
        Self(Arc::new(OnceCell::new_with(Some(client))))
    }

    async fn client(&self) -> io::Result<&client::Client> {
        let build = || async {
            login::ready().await;
            machine()
        };
        self.0.get_or_try_init(build).await
    }

    /// Send an HTTPS request to a public address and discard the response body.
    /// Use this path only for capabilities that must not reach private hosts.
    pub async fn send_public_https_status(&self, request: HttpRequest) -> Result<u16, PortError> {
        let client = self.client().await.map_err(|_| PortError::Unavailable)?;
        Ok(client.public_https(request).await?.0.status)
    }

    /// As for public push, pin the public addresses and never follow redirects.
    pub async fn public_https_bytes(
        &self,
        request: HttpRequest,
        limit: usize,
    ) -> Result<(u16, vis_llm_providers::ports::Headers, Vec<u8>), PortError> {
        let client = self.client().await.map_err(|_| PortError::Unavailable)?;
        let (mut response, mut wire) = client.public_https(request).await?;
        let mut bytes = Vec::new();
        while let Some(chunk) =
            std::future::poll_fn(|cx| wire.poll_body(&mut response.body, cx)).await?
        {
            if chunk.len() > limit.saturating_sub(bytes.len()) {
                if response.status == 200 {
                    return Err(PortError::LimitExceeded);
                }
                // The status is the answer. Its page is only an extra.
                bytes.clear();
                break;
            }
            bytes.extend(chunk);
        }
        Ok((response.status, response.headers, bytes))
    }

    /// Use the same TLS and proxy settings for one bounded HTTP/2 POST.
    pub fn bounded_h2_post(
        &self,
        request: HttpRequest,
    ) -> BoxFuture<'_, Result<(u16, Vec<u8>), PortError>> {
        Box::pin(async move {
            let client = self.client().await.map_err(|_| PortError::Unavailable)?;
            tokio::time::timeout(
                std::time::Duration::from_secs(15),
                client.bounded_h2_post(request),
            )
            .await
            .map_err(|_| PortError::Transport)?
        })
    }

    /// The trust and the proxy of this machine. The login shell can name both, so while it
    /// has not answered, only a wrong file that this process names is an error. The first
    /// request then builds the client.
    pub fn from_env() -> io::Result<Self> {
        if !login::is_pending() {
            return machine().map(Self::of);
        }
        tls::from_env(Var::now)?;
        Ok(Self(Arc::default()))
    }

    /// Build the client when the login shell answered. The error names the wrong file.
    pub async fn ready(&self) -> io::Result<()> {
        self.client().await.map(|_| ())
    }

    /// Add the PEM certificates to the machine trust store. Do not use a proxy.
    pub fn with_ca_bundle(path: &Path) -> io::Result<Self> {
        Ok(Self::with_tls_config(vis_transport::tls::from_file(path)?))
    }

    /// A caller-supplied trust store. Do not use a proxy.
    pub fn with_tls_config(tls: rustls::ClientConfig) -> Self {
        Self::of(client::Client::new(tls, Matcher::builder().build()))
    }
}

/// When the connection may serve the next request.
enum Keep {
    /// The peer closes it, or did not promise to keep it.
    Never,
    /// After the last byte of the body.
    AtEnd,
    /// Now: the reader has the whole message, only the end of the framing can be missing.
    Now,
}

struct ResponseState {
    lease: Option<client::Lease>,
    framing: Body,
    keep: Keep,
    aborted: bool,
    reader: Option<Waker>,
}

impl ResponseState {
    fn release(&mut self) -> bool {
        let Some(lease) = self.lease.take() else {
            return false;
        };
        let keep = match self.keep {
            Keep::Never => false,
            Keep::AtEnd => matches!(self.framing, Body::Fixed(0)),
            Keep::Now => true,
        };
        if keep {
            lease.idle(core::mem::replace(&mut self.framing, Body::Fixed(0)));
        }
        true
    }
}

type Shared = Arc<Lock<ResponseState>>;
struct ResponseBody(Shared);

impl ByteStream for ResponseBody {
    fn poll_chunk(
        self: Pin<&mut Self>,
        cx: &mut Context<'_>,
    ) -> Poll<Option<Result<Vec<u8>, PortError>>> {
        let mut state = self.0.lock();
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
        let mut state = self.0.lock();
        if matches!(state.keep, Keep::AtEnd) {
            state.keep = Keep::Now;
        }
    }
}

impl Drop for ResponseBody {
    fn drop(&mut self) {
        let mut state = self.0.lock();
        state.release();
        state.reader = None;
    }
}

struct CancelBody(Shared);

impl Abort for CancelBody {
    fn abort(&self) {
        let reader = {
            let mut state = self.0.lock();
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
    fn send(&self, request: HttpRequest) -> BoxFuture<'_, Result<HttpResponse, PortError>> {
        Box::pin(async move {
            let client = self.client().await.map_err(|_| PortError::Unavailable)?;
            let (response, lease) = client.request(request).await?;
            let state = Arc::new(Lock::new(ResponseState {
                lease: Some(lease),
                framing: response.body,
                keep: if response.reuse {
                    Keep::AtEnd
                } else {
                    Keep::Never
                },
                aborted: false,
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
