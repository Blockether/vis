//! Local, object-safe host I/O. None of these types requires `Send`.
use core::{
    future::Future,
    pin::Pin,
    task::{Context, Poll},
};
use std::collections::BTreeMap;

pub type LocalFuture<'a, T> = Pin<Box<dyn Future<Output = T> + 'a>>;
pub type Headers = BTreeMap<String, String>;

/// The value of the header `name` in any letter case. HTTP header names ignore case.
pub fn header<'a>(headers: &'a Headers, name: &str) -> Option<&'a str> {
    headers
        .iter()
        .find(|(k, _)| k.eq_ignore_ascii_case(name))
        .map(|(_, v)| v.as_str())
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Method {
    Get,
    Post,
    Delete,
    Put,
    Patch,
}

#[derive(Clone, PartialEq, Eq)]
pub struct HttpRequest {
    pub method: Method,
    pub url: String,
    pub headers: Headers,
    pub body: Vec<u8>,
}

impl core::fmt::Debug for HttpRequest {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        f.debug_struct("HttpRequest")
            .field("method", &self.method)
            .finish_non_exhaustive()
    }
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum PortError {
    Cancelled,
    Unavailable,
    Transport,
    HeadersUnavailable,
    LimitExceeded,
    /// The server answered a WebSocket upgrade with this HTTP status.
    Rejected {
        status: u16,
        headers: Headers,
    },
}

pub trait ByteStream: Send {
    fn poll_chunk(
        self: Pin<&mut Self>,
        cx: &mut Context<'_>,
    ) -> Poll<Option<Result<Vec<u8>, PortError>>>;

    /// The reader has the whole message and needs no more bytes. The host can then keep
    /// the connection for the next request. A stream dropped without this stops the peer.
    fn finish(self: Pin<&mut Self>) {}
}

pub trait Abort: Send + Sync {
    fn abort(&self);
}

pub struct HttpResponse {
    pub status: u16,
    pub headers: Headers,
    pub chunks: Pin<Box<dyn ByteStream>>,
    pub abort: Box<dyn Abort>,
}

impl core::fmt::Debug for HttpResponse {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        f.debug_struct("HttpResponse")
            .field("status", &self.status)
            .finish_non_exhaustive()
    }
}

pub trait HttpPort: Send + Sync {
    /// The host stops a pending send when its future is dropped.
    fn send(&self, request: HttpRequest) -> LocalFuture<'_, Result<HttpResponse, PortError>>;
}

pub trait ClockPort: Send + Sync {
    fn wall_ms(&self) -> i64;
    fn monotonic_ms(&self) -> u64;
}

pub trait TimerPort: Send + Sync {
    /// Dropping the future cancels the timer.
    fn sleep_ms(&self, duration: u64) -> LocalFuture<'_, ()>;
}

pub trait EntropyPort: Send + Sync {
    fn fill(&self, bytes: &mut [u8]) -> Result<(), PortError>;
}

pub trait WebSocketPort: Send + Sync {
    fn connect(
        &self,
        url: String,
        headers: Headers,
    ) -> LocalFuture<'_, Result<SocketLease, PortError>>;
}

pub trait SocketSender: Send + Sync {
    fn send(&mut self, frame: Vec<u8>) -> LocalFuture<'_, Result<(), PortError>>;
}

pub struct SocketLease {
    pub sender: Box<dyn SocketSender>,
    pub frames: Pin<Box<dyn ByteStream>>,
    pub abort: Box<dyn Abort>,
}

impl core::fmt::Debug for SocketLease {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        f.debug_struct("SocketLease").finish_non_exhaustive()
    }
}
