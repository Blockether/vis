//! Optional Responses WebSocket port. Keep one connection per continuation.
use core::{
    fmt,
    pin::Pin,
    task::{Context, Poll, Waker},
};
use futures_util::{Sink, Stream};
use std::{cell::RefCell, future::poll_fn, rc::Rc};
use tokio::net::TcpStream;
use tokio_tungstenite::{
    Connector, MaybeTlsStream, WebSocketStream, connect_async_tls_with_config,
    tungstenite::{
        Error as WsError, Message,
        client::IntoClientRequest,
        protocol::{WebSocketConfig, frame::coding::CloseCode},
    },
};

/// The largest request frame the server accepts, as Codex reads it.
const MAX_MESSAGE_HEADER: &str = "x-codex-websocket-max-message-bytes";
use vis_llm_providers::{
    ports::{
        Abort, ByteStream, Headers, LocalFuture, PortError, SocketLease, SocketSender,
        WebSocketPort,
    },
    sse::MAX_EVENT_BYTES,
};

#[derive(Clone, Debug)]
pub struct NativeWebSocket {
    tls: std::sync::Arc<rustls::ClientConfig>,
}
impl Default for NativeWebSocket {
    fn default() -> Self {
        Self::with_tls_config(super::tls::system_or_no_roots())
    }
}

impl NativeWebSocket {
    pub fn with_tls_config(mut config: rustls::ClientConfig) -> Self {
        config.alpn_protocols.clear();
        Self { tls: config.into() }
    }
}

type Connection = WebSocketStream<MaybeTlsStream<TcpStream>>;
#[derive(Default)]
struct State {
    socket: Option<Connection>,
    reader: Option<Waker>,
    writer: Option<Waker>,
    aborted: bool,
    /// The largest request frame: the server's header, else our event limit.
    limit: usize,
}
type Shared = Rc<RefCell<State>>;
struct Frames(Shared);
struct Writer(Shared);
struct Stop(Shared);

impl fmt::Debug for State {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("State")
            .field("aborted", &self.aborted)
            .finish_non_exhaustive()
    }
}

impl Abort for Stop {
    fn abort(&self) {
        let (reader, writer) = {
            let mut s = self.0.borrow_mut();
            s.socket = None;
            s.aborted = true;
            (s.reader.take(), s.writer.take())
        };
        for w in reader.into_iter().chain(writer) {
            w.wake();
        }
    }
}

impl ByteStream for Frames {
    fn poll_chunk(
        self: Pin<&mut Self>,
        cx: &mut Context<'_>,
    ) -> Poll<Option<Result<Vec<u8>, PortError>>> {
        let mut state = self.0.borrow_mut();
        if core::mem::take(&mut state.aborted) {
            return Poll::Ready(Some(Err(PortError::Cancelled)));
        }
        state.reader = None;
        loop {
            let Some(socket) = state.socket.as_mut() else {
                return Poll::Ready(None);
            };
            match Pin::new(socket).poll_next(cx) {
                Poll::Pending => {
                    state.reader = Some(cx.waker().clone());
                    return Poll::Pending;
                }
                Poll::Ready(Some(Ok(Message::Text(text)))) => {
                    return Poll::Ready(Some(Ok(text.as_bytes().to_vec())));
                }
                Poll::Ready(Some(Ok(Message::Binary(data)))) => {
                    return Poll::Ready(Some(Ok(data.to_vec())));
                }
                // As in Codex: the server closes with 1009 when the request was too large.
                Poll::Ready(Some(Ok(Message::Close(Some(frame)))))
                    if frame.code == CloseCode::Size =>
                {
                    state.socket = None;
                    return Poll::Ready(Some(Err(PortError::LimitExceeded)));
                }
                Poll::Ready(Some(Ok(Message::Close(_))) | None) => {
                    state.socket = None;
                    return Poll::Ready(None);
                }
                Poll::Ready(Some(Err(_))) => {
                    state.socket = None;
                    return Poll::Ready(Some(Err(PortError::Transport)));
                }
                Poll::Ready(Some(Ok(_))) => {}
            }
        }
    }
}
impl Drop for Frames {
    fn drop(&mut self) {
        Stop(self.0.clone()).abort();
    }
}

impl SocketSender for Writer {
    fn send(&mut self, frame: Vec<u8>) -> LocalFuture<'_, Result<(), PortError>> {
        Box::pin(async move {
            if frame.len() > self.0.borrow().limit {
                return Err(PortError::LimitExceeded);
            }
            let text = String::from_utf8(frame).map_err(|_| PortError::Unavailable)?;
            let mut frame = Some(Message::Text(text.into()));
            poll_fn(|cx| poll_write(&mut self.0.borrow_mut(), &mut frame, cx)).await
        })
    }
}
/// Send `frame` once, then flush; the waker is kept while the socket is busy.
fn poll_write(
    state: &mut State,
    frame: &mut Option<Message>,
    cx: &mut Context<'_>,
) -> Poll<Result<(), PortError>> {
    state.writer = None;
    let Some(socket) = state.socket.as_mut() else {
        return Poll::Ready(Err(PortError::Cancelled));
    };
    let mut socket = Pin::new(socket);
    if frame.is_some() {
        match socket.as_mut().poll_ready(cx) {
            Poll::Pending => {
                state.writer = Some(cx.waker().clone());
                return Poll::Pending;
            }
            Poll::Ready(Err(_)) => return Poll::Ready(Err(PortError::Transport)),
            Poll::Ready(Ok(())) => {}
        }
    }
    if let Some(message) = frame.take() {
        socket
            .as_mut()
            .start_send(message)
            .map_err(|_| PortError::Transport)?;
    }
    let flushed = socket.poll_flush(cx);
    if flushed.is_pending() {
        state.writer = Some(cx.waker().clone());
    }
    flushed.map_err(|_| PortError::Transport)
}

/// The upgrade request with the caller's headers, without the ones the handshake owns.
fn upgrade_request(url: String, headers: Headers) -> Result<http::Request<()>, PortError> {
    let mut request = url
        .into_client_request()
        .map_err(|_| PortError::Unavailable)?;
    let owned = |key: &str| {
        let key = key.to_ascii_lowercase();
        matches!(key.as_str(), "host" | "connection" | "upgrade")
            || key.starts_with("sec-websocket-")
    };
    for (key, value) in headers.into_iter().filter(|(key, _)| !owned(key)) {
        request.headers_mut().insert(
            key.parse::<http::header::HeaderName>()
                .map_err(|_| PortError::Unavailable)?,
            value
                .parse::<http::header::HeaderValue>()
                .map_err(|_| PortError::Unavailable)?,
        );
    }
    Ok(request)
}

/// A refused upgrade keeps its status and headers; every other failure is transport.
fn upgrade_error(error: WsError) -> PortError {
    let WsError::Http(response) = error else {
        return PortError::Transport;
    };
    PortError::Rejected {
        status: response.status().as_u16(),
        headers: response
            .headers()
            .iter()
            .filter_map(|(k, v)| Some((k.as_str().to_owned(), v.to_str().ok()?.to_owned())))
            .collect(),
    }
}

impl Drop for Writer {
    fn drop(&mut self) {
        Stop(self.0.clone()).abort();
    }
}

impl WebSocketPort for NativeWebSocket {
    fn connect(
        &self,
        url: String,
        headers: Headers,
    ) -> LocalFuture<'_, Result<SocketLease, PortError>> {
        Box::pin(async move {
            let request = upgrade_request(url, headers)?;
            let config = WebSocketConfig::default()
                .max_message_size(Some(MAX_EVENT_BYTES))
                .max_frame_size(Some(MAX_EVENT_BYTES));
            let (socket, response) = connect_async_tls_with_config(
                request,
                Some(config),
                true,
                Some(Connector::Rustls(self.tls.clone())),
            )
            .await
            .map_err(upgrade_error)?;
            let limit = response
                .headers()
                .get(MAX_MESSAGE_HEADER)
                .and_then(|value| value.to_str().ok()?.parse().ok())
                .unwrap_or(MAX_EVENT_BYTES);
            let state = Rc::new(RefCell::new(State {
                socket: Some(socket),
                limit,
                ..State::default()
            }));
            Ok(SocketLease {
                sender: Box::new(Writer(state.clone())),
                frames: Box::pin(Frames(state.clone())),
                abort: Box::new(Stop(state)),
            })
        })
    }
}
