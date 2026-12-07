//! HTTP/1 response framing for a non-pipelining client.

use std::task::{Context, Poll, ready};

use tokio::io::{AsyncRead, AsyncReadExt, AsyncWrite, ReadBuf};
use vis_providers::ports::{Headers, PortError};

pub(super) const MAX_HEAD: usize = 16 * 1024;
const MAX_LINE: usize = 1024;
const READ: usize = 4096;

pub(super) trait Stream: AsyncRead + AsyncWrite + Unpin + Send {}
impl<T: AsyncRead + AsyncWrite + Unpin + Send> Stream for T {}

pub(super) struct Wire {
    pub(super) io: Box<dyn Stream>,
    pending: Vec<u8>,
    start: usize,
}

pub(super) struct Response {
    pub(super) status: u16,
    pub(super) headers: Headers,
    pub(super) body: Body,
    pub(super) reuse: bool,
}

pub(super) enum HeadError {
    Disconnected,
    Invalid(PortError),
}

impl From<PortError> for HeadError {
    fn from(error: PortError) -> Self {
        Self::Invalid(error)
    }
}

impl From<HeadError> for PortError {
    fn from(error: HeadError) -> Self {
        match error {
            HeadError::Disconnected => Self::Transport,
            HeadError::Invalid(error) => error,
        }
    }
}

pub(super) enum Body {
    Fixed(u64),
    Close,
    Chunked(Chunked),
}

pub(super) struct Chunked {
    state: Chunk,
    trailers: usize,
}

enum Chunk {
    Size,
    Data(u64),
    CrLf,
    Trailers,
}

enum Coding {
    Length(u64),
    Chunked,
    Close,
}

impl Wire {
    pub(super) fn new(io: Box<dyn Stream>) -> Self {
        Self {
            io,
            pending: vec![],
            start: 0,
        }
    }

    pub(super) fn is_empty(&self) -> bool {
        self.start == self.pending.len()
    }

    pub(super) async fn head(&mut self, connect: bool) -> Result<Response, HeadError> {
        let mut interim = 0;
        let mut bytes = [0; READ];
        loop {
            match parse(self.pending.get(self.start..).unwrap_or_default(), connect)? {
                Some((used, response)) => {
                    self.start += used;
                    if (100..200).contains(&response.status) {
                        interim += 1;
                        if interim > 8 || response.status == 101 {
                            return Err(PortError::Transport.into());
                        }
                    } else {
                        return Ok(response);
                    }
                }
                None => {
                    if self.pending.len() - self.start >= MAX_HEAD {
                        return Err(PortError::LimitExceeded.into());
                    }
                    let n = match self.io.read(&mut bytes).await {
                        Ok(n) if n != 0 => n,
                        _ if interim == 0 && self.is_empty() => {
                            return Err(HeadError::Disconnected);
                        }
                        _ => return Err(PortError::Transport.into()),
                    };
                    self.compact();
                    self.pending
                        .extend_from_slice(bytes.get(..n).unwrap_or_default());
                }
            }
        }
    }

    fn compact(&mut self) {
        self.pending.drain(..self.start);
        self.start = 0;
    }

    fn fill(&mut self, cx: &mut Context<'_>) -> Poll<Result<bool, PortError>> {
        let mut bytes = [0; READ];
        let mut read = ReadBuf::new(&mut bytes);
        ready!(std::pin::Pin::new(&mut self.io).poll_read(cx, &mut read))
            .map_err(|_| PortError::Transport)?;
        self.compact();
        self.pending.extend_from_slice(read.filled());
        Poll::Ready(Ok(!read.filled().is_empty()))
    }

    pub(super) fn poll_body(
        &mut self,
        body: &mut Body,
        cx: &mut Context<'_>,
    ) -> Poll<Result<Option<Vec<u8>>, PortError>> {
        loop {
            let available = self.pending.get(self.start..).unwrap_or_default();
            match body {
                Body::Fixed(0) => return Poll::Ready(Ok(None)),
                Body::Fixed(left) if !available.is_empty() => {
                    let n = (*left).min(available.len() as u64) as usize;
                    let data = available.get(..n).unwrap_or_default().to_vec();
                    self.start += n;
                    *left -= n as u64;
                    return Poll::Ready(Ok(Some(data)));
                }
                Body::Close if !available.is_empty() => {
                    let data = available.to_vec();
                    self.start = self.pending.len();
                    return Poll::Ready(Ok(Some(data)));
                }
                Body::Chunked(chunks) => match &mut chunks.state {
                    Chunk::Size | Chunk::Trailers => {
                        let trailer = matches!(chunks.state, Chunk::Trailers);
                        if let Some(end) = available.windows(2).position(|w| w == b"\r\n") {
                            let line = available.get(..end).unwrap_or_default();
                            self.start += end + 2;
                            if line.len() > MAX_LINE {
                                return Poll::Ready(Err(PortError::LimitExceeded));
                            }
                            if trailer {
                                if line.is_empty() {
                                    *body = Body::Fixed(0);
                                    return Poll::Ready(Ok(None));
                                }
                                chunks.trailers += end + 2;
                                if chunks.trailers > MAX_HEAD {
                                    return Poll::Ready(Err(PortError::LimitExceeded));
                                }
                                if !line.contains(&b':') {
                                    return Poll::Ready(Err(PortError::Transport));
                                }
                            } else {
                                let n = chunk_size(line)?;
                                chunks.state = if n == 0 {
                                    Chunk::Trailers
                                } else {
                                    Chunk::Data(n)
                                };
                            }
                            continue;
                        }
                        if available.len() > MAX_LINE + 1 {
                            return Poll::Ready(Err(PortError::LimitExceeded));
                        }
                    }
                    Chunk::Data(left) if !available.is_empty() => {
                        let n = (*left).min(available.len() as u64) as usize;
                        let data = available.get(..n).unwrap_or_default().to_vec();
                        self.start += n;
                        *left -= n as u64;
                        if *left == 0 {
                            chunks.state = Chunk::CrLf;
                        }
                        return Poll::Ready(Ok(Some(data)));
                    }
                    Chunk::CrLf if available.len() >= 2 => {
                        if !available.starts_with(b"\r\n") {
                            return Poll::Ready(Err(PortError::Transport));
                        }
                        self.start += 2;
                        chunks.state = Chunk::Size;
                        continue;
                    }
                    _ => {}
                },
                _ => {}
            }
            if !ready!(self.fill(cx))? {
                if matches!(body, Body::Close) {
                    return Poll::Ready(Ok(None));
                }
                return Poll::Ready(Err(PortError::Transport));
            }
        }
    }
}

fn chunk_size(line: &[u8]) -> Result<u64, PortError> {
    let digits = line.split(|&b| b == b';').next().unwrap_or_default();
    if digits.is_empty() || !digits.iter().all(u8::is_ascii_hexdigit) {
        return Err(PortError::Transport);
    }
    u64::from_str_radix(
        std::str::from_utf8(digits).map_err(|_| PortError::Transport)?,
        16,
    )
    .map_err(|_| PortError::Transport)
}

fn parse(input: &[u8], connect: bool) -> Result<Option<(usize, Response)>, PortError> {
    let mut buffer = [httparse::EMPTY_HEADER; 96];
    let mut parse = httparse::Response::new(&mut buffer);
    let used = match parse.parse(input).map_err(|_| PortError::Transport)? {
        httparse::Status::Complete(n) => n,
        httparse::Status::Partial => return Ok(None),
    };
    if used > MAX_HEAD {
        return Err(PortError::LimitExceeded);
    }
    let status = parse.code.ok_or(PortError::Transport)?;
    if !(100..600).contains(&status) {
        return Err(PortError::Transport);
    }
    let mut close = false;
    let mut keep_alive = false;
    let mut transfer = false;
    let mut length = None;
    let mut headers = Headers::new();
    for field in parse.headers {
        let name = field.name.to_ascii_lowercase();
        let raw = field.value;
        match name.as_str() {
            "content-length" => {
                let size = parse_length(raw)?;
                if length.replace(size).is_some_and(|prior| prior != size) {
                    return Err(PortError::Transport);
                }
            }
            "transfer-encoding" => {
                if transfer || !raw.eq_ignore_ascii_case(b"chunked") {
                    return Err(PortError::Transport);
                }
                transfer = true;
            }
            "connection" => {
                for token in raw.split(|&b| b == b',') {
                    close |= token.trim_ascii().eq_ignore_ascii_case(b"close");
                    keep_alive |= token.trim_ascii().eq_ignore_ascii_case(b"keep-alive");
                }
            }
            _ => {}
        }
        if let Ok(value) = std::str::from_utf8(raw) {
            headers
                .entry(name)
                .and_modify(|previous| {
                    previous.push_str(", ");
                    previous.push_str(value);
                })
                .or_insert_with(|| value.into());
        }
    }
    let (body, framed) =
        if connect && (200..300).contains(&status) || matches!(status, 100..=199 | 204 | 304) {
            (Body::Fixed(0), true)
        } else {
            let coding = match (transfer, length) {
                (true, Some(_)) => return Err(PortError::Transport),
                (true, None) => Coding::Chunked,
                (false, Some(n)) => Coding::Length(n),
                (false, None) => Coding::Close,
            };
            match coding {
                Coding::Chunked => (
                    Body::Chunked(Chunked {
                        state: Chunk::Size,
                        trailers: 0,
                    }),
                    true,
                ),
                Coding::Length(n) => (Body::Fixed(n), true),
                Coding::Close => (Body::Close, false),
            }
        };
    Ok(Some((
        used,
        Response {
            status,
            headers,
            body,
            reuse: !close && framed && (parse.version == Some(1) || keep_alive),
        },
    )))
}

fn parse_length(value: &[u8]) -> Result<u64, PortError> {
    if value.is_empty() || !value.iter().all(u8::is_ascii_digit) {
        return Err(PortError::Transport);
    }
    std::str::from_utf8(value)
        .map_err(|_| PortError::Transport)?
        .parse()
        .map_err(|_| PortError::Transport)
}
