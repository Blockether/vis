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
    tungstenite::{Message, client::IntoClientRequest, protocol::WebSocketConfig},
};
use vis_providers::{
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
        Self {
            tls: super::tls::system()
                .expect("system certificate verifier")
                .into(),
        }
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
            if frame.len() > MAX_EVENT_BYTES {
                return Err(PortError::LimitExceeded);
            }
            let text = String::from_utf8(frame).map_err(|_| PortError::Unavailable)?;
            let mut frame = Some(Message::Text(text.into()));
            poll_fn(|cx| {
                let mut state = self.0.borrow_mut();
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
                    socket
                        .as_mut()
                        .start_send(frame.take().expect("unsent frame"))
                        .map_err(|_| PortError::Transport)?;
                }
                match socket.poll_flush(cx) {
                    Poll::Pending => {
                        state.writer = Some(cx.waker().clone());
                        Poll::Pending
                    }
                    Poll::Ready(result) => Poll::Ready(result.map_err(|_| PortError::Transport)),
                }
            })
            .await
        })
    }
}
impl Drop for Writer {
    fn drop(&mut self) {
        Stop(self.0.clone()).abort();
    }
}

impl WebSocketPort for NativeWebSocket {
    fn can_set_headers(&self) -> bool {
        true
    }
    fn connect(
        &self,
        url: String,
        headers: Headers,
    ) -> LocalFuture<'_, Result<SocketLease, PortError>> {
        Box::pin(async move {
            let mut request = url
                .into_client_request()
                .map_err(|_| PortError::Unavailable)?;
            for (key, value) in headers {
                if key.eq_ignore_ascii_case("host")
                    || key.eq_ignore_ascii_case("connection")
                    || key.eq_ignore_ascii_case("upgrade")
                    || key.to_ascii_lowercase().starts_with("sec-websocket-")
                {
                    continue;
                }
                request.headers_mut().insert(
                    key.parse::<http::header::HeaderName>()
                        .map_err(|_| PortError::Unavailable)?,
                    value
                        .parse::<http::header::HeaderValue>()
                        .map_err(|_| PortError::Unavailable)?,
                );
            }
            let config = WebSocketConfig::default()
                .max_message_size(Some(MAX_EVENT_BYTES))
                .max_frame_size(Some(MAX_EVENT_BYTES));
            let (socket, _) = connect_async_tls_with_config(
                request,
                Some(config),
                true,
                Some(Connector::Rustls(self.tls.clone())),
            )
            .await
            .map_err(|_| PortError::Transport)?;
            let state = Rc::new(RefCell::new(State {
                socket: Some(socket),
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
