//! A small HTTP/1.1 client for loopback benchmarks. It keeps one connection
//! open, reads fixed-length and chunked bodies, and reads SSE frames.

use std::io::{self, BufRead, BufReader, Read, Write};
use std::net::{SocketAddr, TcpStream};
use std::time::Duration;

use serde::Deserialize;
use serde::de::DeserializeOwned;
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
        body: Option<&Value>,
    ) -> io::Result<Reply> {
        let body = match body {
            Some(value) => serde_json::to_vec(value).map_err(io::Error::other)?,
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
        let (status, headers) = read_head(&mut conn)?;
        let body = read_body(&mut conn, &headers)?;
        if !header_has(&headers, "connection", "close") {
            self.conn = Some(conn);
        }
        Ok(Reply { status, body })
    }

    /// Open an event stream on its own connection.
    pub(crate) fn stream(&self, path: &str) -> io::Result<Events> {
        let mut conn = self.connect()?;
        let request = self.head("GET", path, &[], "Accept: text/event-stream\r\n");
        conn.get_mut().write_all(&request)?;
        let (status, headers) = read_head(&mut conn)?;
        if status != 200 {
            let body = read_body(&mut conn, &headers).unwrap_or_default();
            return Err(io::Error::other(format!(
                "stream {path}: HTTP {status}: {}",
                String::from_utf8_lossy(&body)
            )));
        }
        let chunked = header_has(&headers, "transfer-encoding", "chunked");
        Ok(Events {
            reader: BufReader::new(Body {
                inner: conn,
                chunked,
                left: 0,
                done: false,
            }),
        })
    }
}

type Headers = Vec<(String, String)>;

fn header_has(headers: &Headers, name: &str, value: &str) -> bool {
    headers
        .iter()
        .any(|(key, v)| key == name && v.to_ascii_lowercase().contains(value))
}

pub(crate) fn read_head(conn: &mut impl BufRead) -> io::Result<(u16, Headers)> {
    let mut line = String::new();
    if conn.read_line(&mut line)? == 0 {
        return Err(io::Error::new(io::ErrorKind::UnexpectedEof, "closed"));
    }
    // A request line has no status code; its status is 0.
    let status = line
        .split_whitespace()
        .nth(1)
        .and_then(|code| code.parse().ok())
        .unwrap_or(0);
    let mut headers = Vec::new();
    loop {
        line.clear();
        conn.read_line(&mut line)?;
        let text = line.trim_end();
        if text.is_empty() {
            return Ok((status, headers));
        }
        if let Some((key, value)) = text.split_once(':') {
            headers.push((key.trim().to_ascii_lowercase(), value.trim().to_owned()));
        }
    }
}

pub(crate) fn read_body(conn: &mut impl BufRead, headers: &Headers) -> io::Result<Vec<u8>> {
    let mut body = Vec::new();
    if header_has(headers, "transfer-encoding", "chunked") {
        Body {
            inner: conn,
            chunked: true,
            left: 0,
            done: false,
        }
        .read_to_end(&mut body)?;
        return Ok(body);
    }
    let length = headers
        .iter()
        .find(|(key, _)| key == "content-length")
        .and_then(|(_, value)| value.parse::<u64>().ok());
    match length {
        Some(length) => {
            conn.take(length).read_to_end(&mut body)?;
        }
        None if chunk_free_request(headers) => {}
        None => {
            conn.read_to_end(&mut body)?;
        }
    }
    Ok(body)
}

/// A request without a length or chunks has no body.
fn chunk_free_request(headers: &Headers) -> bool {
    headers.iter().any(|(key, _)| key == "x-bench-request")
}

/// A response body that removes the chunked framing.
#[derive(Debug)]
struct Body<R> {
    inner: R,
    chunked: bool,
    left: usize,
    done: bool,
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

/// The answer to a new turn.
#[derive(Debug, Deserialize)]
pub(crate) struct Submitted {
    pub(crate) turn_id: String,
}

/// The `key` field of a JSON object, or null.
pub(crate) fn at<'a>(value: &'a Value, key: &str) -> &'a Value {
    value.get(key).unwrap_or(&Value::Null)
}

/// One server-sent event: the `event:` name (empty if none) and the parsed `data:`.
#[derive(Debug)]
pub(crate) struct Event {
    name: String,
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
