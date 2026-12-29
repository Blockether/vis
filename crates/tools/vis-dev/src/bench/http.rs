//! A small HTTP/1.1 client for loopback benchmarks. It keeps one connection
//! open, reads fixed-length and chunked bodies, and reads SSE frames.

use std::io::{self, BufRead, BufReader, Read, Write};
use std::net::{SocketAddr, TcpStream};
use std::path::Path;
use std::time::Duration;

use serde::de::DeserializeOwned;
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::borrow::Cow;

const WAIT: Duration = Duration::from_secs(120);

/// The status and the body of one response.
#[derive(Debug)]
pub(crate) struct Reply {
    pub(crate) status: u16,
    pub(crate) body: Vec<u8>,
}

impl Reply {
    pub(crate) fn read<T: DeserializeOwned>(&self) -> io::Result<T> {
        serde_json::from_slice(&self.body).map_err(io::Error::other)
    }

    pub(crate) fn ok(self, what: &str) -> io::Result<Self> {
        if (200..300).contains(&self.status) {
            return Ok(self);
        }
        let text = String::from_utf8_lossy(&self.body);
        Err(io::Error::other(format!(
            "{what}: HTTP {}: {}",
            self.status,
            text.chars().take(400).collect::<String>()
        )))
    }
}

#[derive(Debug)]
pub(crate) struct Client {
    addr: SocketAddr,
    headers: String,
    conn: Option<BufReader<TcpStream>>,
}

impl Client {
    pub(crate) fn new(addr: SocketAddr, token: Option<&str>) -> Self {
        let mut headers = String::from(
            "Host: 127.0.0.1\r\nX-Vis-Protocol: 26\r\nX-Vis-Min-Gateway-Protocol: 26\r\nX-Vis-Client: vis-bench\r\n",
        );
        if let Some(token) = token {
            headers.push_str(&format!("Authorization: Bearer {token}\r\n"));
        }
        Self {
            addr,
            headers,
            conn: None,
        }
    }

    fn connect(&self) -> io::Result<BufReader<TcpStream>> {
        let stream = TcpStream::connect_timeout(&self.addr, WAIT)?;
        stream.set_nodelay(true)?;
        stream.set_read_timeout(Some(WAIT))?;
        Ok(BufReader::with_capacity(1 << 16, stream))
    }

    fn head(&self, method: &str, path: &str, body: &[u8], extra: &str) -> Vec<u8> {
        let mut head = format!("{method} {path} HTTP/1.1\r\n{}{extra}", self.headers);
        if !body.is_empty() || method != "GET" {
            head.push_str(&format!(
                "Content-Type: application/json\r\nContent-Length: {}\r\n",
                body.len()
            ));
        }
        head.push_str("\r\n");
        let mut bytes = head.into_bytes();
        bytes.extend_from_slice(body);
        bytes
    }

    /// Send one request on the kept connection. Retry once on a fresh
    /// connection when the server closed the kept one.
    pub(crate) fn call(
        &mut self,
        method: &str,
        path: &str,
        body: Option<&Sent<'_>>,
    ) -> io::Result<Reply> {
        let body = match body {
            Some(body) => serde_json::to_vec(body).map_err(io::Error::other)?,
            None => Vec::new(),
        };
        let request = self.head(method, path, &body, "");
        let reused = self.conn.is_some();
        match self.exchange(&request) {
            Ok(reply) => Ok(reply),
            Err(_) if reused => {
                self.conn = None;
                self.exchange(&request)
            }
            Err(error) => Err(error),
        }
    }

    /// Read a page as a browser does: the answer can be gzip. The body stays as it came.
    pub(crate) fn page(&mut self, path: &str) -> io::Result<Reply> {
        let request = self.head("GET", path, &[], "Accept-Encoding: gzip\r\n");
        self.exchange(&request)
    }

    fn exchange(&mut self, request: &[u8]) -> io::Result<Reply> {
        let mut conn = match self.conn.take() {
            Some(conn) => conn,
            None => self.connect()?,
        };
        conn.get_mut().write_all(request)?;
        let opening = Opening::read(&mut conn)?;
        let body = opening.body(&mut conn)?;
        if !opening.closes {
            self.conn = Some(conn);
        }
        let status = opening.status.unwrap_or_default();
        Ok(Reply { status, body })
    }

    /// Open an event stream on its own connection.
    pub(crate) fn stream(&self, path: &str) -> io::Result<Events> {
        let mut conn = self.connect()?;
        let request = self.head("GET", path, &[], "Accept: text/event-stream\r\n");
        conn.get_mut().write_all(&request)?;
        let opening = Opening::read(&mut conn)?;
        let status = opening.status.unwrap_or_default();
        if status != 200 {
            let body = opening.body(&mut conn).unwrap_or_default();
            return Err(io::Error::other(format!(
                "stream {path}: HTTP {status}: {}",
                String::from_utf8_lossy(&body)
            )));
        }
        Ok(Events {
            reader: BufReader::new(Body::new(conn, opening.is_chunked)),
        })
    }
}

/// The first line and the headers of a message, as far as the benchmarks need them. This crate
/// generates `vis-contract`, so it cannot use the header names of that crate.
#[derive(Debug, Default)]
pub(crate) struct Opening {
    /// Absent for a request.
    status: Option<u16>,
    length: Option<u64>,
    is_chunked: bool,
    closes: bool,
}

impl Opening {
    pub(crate) fn read(conn: &mut impl BufRead) -> io::Result<Self> {
        let mut line = String::new();
        if conn.read_line(&mut line)? == 0 {
            return Err(io::Error::new(io::ErrorKind::UnexpectedEof, "closed"));
        }
        let status = line
            .strip_prefix("HTTP/")
            .and_then(|rest| rest.split_whitespace().nth(1)?.parse().ok());
        let mut opening = Self {
            status,
            ..Self::default()
        };
        loop {
            line.clear();
            conn.read_line(&mut line)?;
            let text = line.trim_end();
            if text.is_empty() {
                return Ok(opening);
            }
            let Some((name, value)) = text.split_once(':') else {
                continue;
            };
            let is = |known: &str| name.trim().eq_ignore_ascii_case(known);
            if is("content-length") {
                opening.length = value.trim().parse().ok();
            } else if is("transfer-encoding") {
                opening.is_chunked = value.to_ascii_lowercase().contains("chunked");
            } else if is("connection") {
                opening.closes = value.to_ascii_lowercase().contains("close");
            }
        }
    }

    pub(crate) fn body(&self, conn: &mut impl BufRead) -> io::Result<Vec<u8>> {
        let mut body = Vec::new();
        if self.is_chunked {
            Body::new(conn, true).read_to_end(&mut body)?;
        } else if let Some(length) = self.length {
            conn.take(length).read_to_end(&mut body)?;
        } else if self.status.is_some() {
            conn.read_to_end(&mut body)?;
        }
        // A request without a length or chunks has no body.
        Ok(body)
    }
}

/// A response body that removes the chunked framing.
#[derive(Debug)]
struct Body<R> {
    inner: R,
    chunked: bool,
    left: usize,
    done: bool,
}

impl<R> Body<R> {
    fn new(inner: R, chunked: bool) -> Self {
        Self {
            inner,
            chunked,
            left: 0,
            done: false,
        }
    }
}

impl<R: BufRead> Read for Body<R> {
    fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
        if !self.chunked {
            return self.inner.read(buf);
        }
        if self.done {
            return Ok(0);
        }
        if self.left == 0 {
            let mut line = String::new();
            self.inner.read_line(&mut line)?;
            if line.trim().is_empty() {
                line.clear();
                self.inner.read_line(&mut line)?;
            }
            let size = line.trim().split(';').next().unwrap_or_default();
            self.left = usize::from_str_radix(size, 16)
                .map_err(|_| io::Error::other(format!("bad chunk size {line:?}")))?;
            if self.left == 0 {
                self.done = true;
                let mut end = String::new();
                self.inner.read_line(&mut end)?;
                return Ok(0);
            }
        }
        let limit = buf.len().min(self.left);
        let count = self.inner.read(buf.get_mut(..limit).unwrap_or_default())?;
        if count == 0 {
            return Err(io::Error::new(io::ErrorKind::UnexpectedEof, "chunk"));
        }
        self.left = self.left.saturating_sub(count);
        Ok(count)
    }
}

/// The body of a request of a measurement.
#[derive(Debug, Serialize)]
#[serde(untagged)]
pub(crate) enum Sent<'a> {
    Session {
        channel: &'a str,
        root: &'a Path,
        runtime_id: &'a str,
    },
    Turn {
        request: &'a str,
    },
    Attach {
        attach: [Attached<'a>; 1],
    },
}

/// A session that a stream shall send.
#[derive(Debug, Serialize)]
pub(crate) struct Attached<'a> {
    pub(crate) session_id: &'a str,
    pub(crate) attach_id: u64,
}

/// The answer to a new turn.
#[derive(Debug, Deserialize)]
pub(crate) struct Submitted {
    pub(crate) turn_id: String,
}

/// One server-sent event: the `event:` name (empty if none) and the parsed `data:`.
#[derive(Debug)]
pub(crate) struct Event {
    name: String,
    /// Each event has its own fields: [`Event::view`] reads those that a measurement needs.
    pub(crate) data: Value,
}

/// The type and the owner of an event. Not each event has them.
#[derive(Debug, Default, Deserialize)]
#[serde(default)]
pub(crate) struct Head<'a> {
    #[serde(rename = "type", borrow)]
    kind: Option<Cow<'a, str>>,
    #[serde(borrow)]
    pub(crate) turn_id: Option<Cow<'a, str>>,
    #[serde(borrow)]
    pub(crate) stream_id: Option<Cow<'a, str>>,
}

/// What a measurement reads of the event `step.text`.
#[derive(Debug, Default, Deserialize)]
#[serde(default)]
pub(crate) struct StepText<'a> {
    #[serde(borrow)]
    pub(crate) field: Cow<'a, str>,
    #[serde(borrow)]
    pub(crate) text: Cow<'a, str>,
}

impl Event {
    /// The fields of `T`, or the default when the data has another shape.
    pub(crate) fn view<'a, T: Deserialize<'a> + Default>(&'a self) -> T {
        T::deserialize(&self.data).unwrap_or_default()
    }

    pub(crate) fn head(&self) -> Head<'_> {
        self.view()
    }

    /// The event type: the `event:` name, or the `type` field of the data.
    pub(crate) fn kind(&self) -> Cow<'_, str> {
        if self.name.is_empty() {
            self.head().kind.unwrap_or_default()
        } else {
            Cow::Borrowed(&self.name)
        }
    }
}

#[derive(Debug)]
pub(crate) struct Events {
    reader: BufReader<Body<BufReader<TcpStream>>>,
}

/// Add one `data:` line to the data of an event.
fn push_data(data: &mut String, line: &str) {
    if !data.is_empty() {
        data.push('\n');
    }
    data.push_str(line.trim_start());
}

impl Events {
    pub(crate) fn next(&mut self) -> io::Result<Event> {
        let mut name = String::new();
        let mut data = String::new();
        let mut line = String::new();
        loop {
            line.clear();
            if self.reader.read_line(&mut line)? == 0 {
                return Err(io::Error::new(
                    io::ErrorKind::UnexpectedEof,
                    "event stream closed",
                ));
            }
            let text = line.trim_end_matches(['\r', '\n']);
            if text.is_empty() && data.is_empty() {
                name.clear();
            } else if text.is_empty() {
                let data = serde_json::from_str(&data).map_err(io::Error::other)?;
                return Ok(Event { name, data });
            } else if let Some(value) = text.strip_prefix("event:") {
                value.trim().clone_into(&mut name);
            } else if let Some(value) = text.strip_prefix("data:") {
                push_data(&mut data, value);
            }
        }
    }

    /// Read events until `stop` returns true for one. Return that event.
    pub(crate) fn until(&mut self, mut stop: impl FnMut(&Event) -> bool) -> io::Result<Event> {
        loop {
            let event = self.next()?;
            if stop(&event) {
                return Ok(event);
            }
        }
    }
}
