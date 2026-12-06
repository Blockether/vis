//! Captures HTTP responses without interpreting the gateway event vocabulary.

use anyhow::{Context, Result, ensure};
use reqwest::{Url, blocking::Client, header};
use serde::{Deserialize, Serialize};
use std::{
    collections::HashMap,
    fs,
    io::{self, BufRead, BufReader, Cursor, Read},
    path::{Path, PathBuf},
    sync::{Arc, Mutex},
    thread,
    time::{Duration, Instant},
};
use tiny_http::{Header, Request, Response, Server, StatusCode};

const FORMAT: &str = "tuidiff-world/1";
const REQUEST_HEADERS: &[&str] = &[
    "accept",
    "content-type",
    "last-event-id",
    "if-none-match",
    "x-vis-protocol",
    "x-vis-min-gateway-protocol",
    "x-vis-client",
    "x-vis-client-version",
];
const RESPONSE_HEADERS: &[&str] = &["content-type", "etag", "cache-control"];
const MAX_BODY: u64 = 16 * 1024 * 1024;

#[derive(Clone, Debug, Default, PartialEq, Eq, Hash, Serialize, Deserialize)]
#[serde(untagged)]
enum Bytes {
    #[default]
    Empty,
    Text(String),
    Binary(Vec<u8>),
}

impl From<Vec<u8>> for Bytes {
    fn from(bytes: Vec<u8>) -> Self {
        if bytes.is_empty() {
            Self::Empty
        } else {
            match String::from_utf8(bytes) {
                Ok(text) => Self::Text(text),
                Err(err) => Self::Binary(err.into_bytes()),
            }
        }
    }
}

impl Bytes {
    fn as_slice(&self) -> &[u8] {
        match self {
            Self::Empty => &[],
            Self::Text(text) => text.as_bytes(),
            Self::Binary(bytes) => bytes,
        }
    }
}

#[derive(Debug, PartialEq, Eq, Hash, Serialize, Deserialize)]
struct Key {
    method: String,
    path: String,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    query: Vec<(String, String)>,
    #[serde(default, skip_serializing_if = "Bytes::is_empty")]
    body: Bytes,
    // These headers can change the SSE cursor or turn a GET into a 304.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    validators: Vec<(String, String)>,
}

impl Bytes {
    fn is_empty(&self) -> bool {
        self.as_slice().is_empty()
    }
}

impl Key {
    fn for_replay(mut self, workspaces: &HashMap<String, serde_json::Value>) -> Self {
        let turn = self.path.strip_prefix("/v1/sessions/").is_some_and(|tail| {
            tail.split_once('/')
                .is_some_and(|(_, action)| action == "turns")
        });
        if self.method == "POST"
            && (self.path == "/v1/sessions" || turn)
            && let Ok(serde_json::Value::Object(mut object)) =
                serde_json::from_slice(self.body.as_slice())
        {
            // Retry keys originate in the client. A local cancellation token is
            // not a turn parameter, and omitted workspace means the held one.
            if let Some(value) = object.get_mut("idempotency_key").filter(|v| v.is_string()) {
                *value = serde_json::Value::String(String::new());
            }
            if turn {
                object.remove("cancel_token");
                if object.get("display_request") == object.get("request") {
                    object.remove("display_request");
                }
                if object
                    .get("turn_features")
                    .and_then(|v| v.as_object())
                    .is_some_and(|m| m.is_empty())
                {
                    object.remove("turn_features");
                }
                if self
                    .path
                    .strip_suffix("/turns")
                    .and_then(|path| workspaces.get(path))
                    == object.get("workspace")
                {
                    object.remove("workspace");
                }
            }
            if let Ok(data) = serde_json::to_vec(&object) {
                self.body = data.into();
            }
        }
        self
    }

    fn new(method: &str, url: &Url, body: &[u8], headers: &[(String, String)]) -> Self {
        let mut query = url
            .query_pairs()
            .map(|(key, value)| (key.into_owned(), value.into_owned()))
            .collect::<Vec<_>>();
        // Sort names, but do not change the order of repeated values for a name.
        query.sort_by(|a, b| a.0.cmp(&b.0));
        let body = serde_json::from_slice::<serde_json::Value>(body)
            .ok()
            .and_then(|value| serde_json::to_vec(&value).ok())
            .unwrap_or_else(|| body.to_vec())
            .into();
        let mut validators = headers
            .iter()
            .filter(|(key, _)| matches!(key.as_str(), "last-event-id" | "if-none-match"))
            .cloned()
            .collect::<Vec<_>>();
        validators.sort();
        Self {
            method: method.into(),
            path: url.path().into(),
            query,
            body,
            validators,
        }
    }
}

#[derive(Clone, Debug, Serialize, Deserialize)]
struct Chunk {
    at_ms: u64,
    data: Bytes,
}

#[derive(Clone, Debug, Serialize, Deserialize)]
#[serde(tag = "type", rename_all = "snake_case")]
enum Body {
    Http { data: Bytes },
    Sse { chunks: Vec<Chunk>, closed: bool },
}

#[derive(Clone, Debug, Serialize, Deserialize)]
struct Reply {
    status: u16,
    headers: Vec<(String, String)>,
    #[serde(flatten)]
    body: Body,
}

#[derive(Debug, Serialize, Deserialize)]
struct Exchange {
    request: Key,
    response: Reply,
}

#[derive(Debug, Serialize, Deserialize)]
struct World {
    format: String,
    exchanges: Vec<Exchange>,
}

impl World {
    fn read(path: &Path) -> Result<Self> {
        let world: World = serde_json::from_slice(&fs::read(path)?)?;
        ensure!(
            world.format == FORMAT,
            "unsupported world format {}",
            world.format
        );
        ensure!(!world.exchanges.is_empty(), "world has no exchanges");
        Ok(world)
    }

    fn write(&self, path: &Path) -> Result<()> {
        let mut text = serde_json::to_string_pretty(self)?;
        text.push('\n');
        let mut temp = path.as_os_str().to_os_string();
        temp.push(".tmp");
        fs::write(&temp, text)?;
        fs::rename(&temp, path)?;
        Ok(())
    }
}

struct Incoming {
    key: Key,
    url: Url,
    headers: Vec<(String, String)>,
    data: Vec<u8>,
}

impl Incoming {
    fn read(request: &mut Request) -> Result<Self> {
        let target = request.url();
        ensure!(
            target.starts_with('/') && !target.starts_with("//") && !target.contains('#'),
            "expected an origin-form request target"
        );
        let url = Url::parse(&format!("http://127.0.0.1{target}"))?;
        let mut data = Vec::new();
        request
            .as_reader()
            .take(MAX_BODY + 1)
            .read_to_end(&mut data)?;
        ensure!(data.len() as u64 <= MAX_BODY, "request body exceeds 16 MiB");
        let headers = request
            .headers()
            .iter()
            .filter_map(|header| {
                let name = header.field.to_string().to_ascii_lowercase();
                REQUEST_HEADERS
                    .contains(&name.as_str())
                    .then(|| (name, header.value.to_string()))
            })
            .collect::<Vec<_>>();
        let key = Key::new(request.method().as_str(), &url, &data, &headers);
        Ok(Self {
            key,
            url,
            headers,
            data,
        })
    }
}

fn serve(port: u16, handle: impl Fn(Request) + Send + Sync + 'static) -> Result<()> {
    let server = Server::http(("127.0.0.1", port)).map_err(anyhow::Error::from_boxed)?;
    eprintln!("Gateway: http://{}", server.server_addr());
    let handle = Arc::new(handle);
    for request in server.incoming_requests() {
        let handle = handle.clone();
        thread::spawn(move || handle(request));
    }
    Ok(())
}

fn handle(
    mut request: Request,
    replay: bool,
    f: impl FnOnce(Incoming) -> Result<(Reply, Box<dyn Read + Send>)>,
) {
    let result = Incoming::read(&mut request).and_then(f);
    let result = match result {
        Ok((reply, reader)) => match reply.body {
            Body::Sse { .. } => stream(request, reply.status, reply.headers, reader, replay),
            Body::Http { data } if replay => {
                replay_http(request, reply.status, reply.headers, data.as_slice())
            }
            Body::Http { data } => {
                let headers = reply
                    .headers
                    .into_iter()
                    .filter_map(|(name, value)| Header::from_bytes(name, value).ok())
                    .collect();
                request.respond(Response::new(
                    StatusCode(reply.status),
                    headers,
                    reader,
                    Some(data.as_slice().len()),
                    None,
                ))
            }
        },
        Err(err) => {
            eprintln!("Gateway: {err:#}");
            request.respond(Response::from_string(err.to_string()).with_status_code(502))
        }
    };
    if let Err(err) = result {
        eprintln!("Gateway write: {err}");
    }
}

// Do not reuse a replay connection for concurrent reads and an open stream.
// The recorder forwards to a gateway, which does not have this constraint.
fn replay_http(
    request: Request,
    status: u16,
    headers: Vec<(String, String)>,
    data: &[u8],
) -> io::Result<()> {
    let body_allowed = status >= 200 && !matches!(status, 204 | 304);
    let head = request.method() == &tiny_http::Method::Head;
    let mut writer = request.into_writer();
    let reason = StatusCode(status).default_reason_phrase();
    write!(
        writer,
        "HTTP/1.1 {status} {reason}\r\nConnection: close\r\n"
    )?;
    if body_allowed {
        write!(writer, "Content-Length: {}\r\n", data.len())?;
    }
    write_headers(&mut writer, headers)?;
    if body_allowed && !head {
        writer.write_all(data)?;
    }
    writer.flush()
}

fn write_headers(writer: &mut dyn io::Write, headers: Vec<(String, String)>) -> io::Result<()> {
    for (name, value) in headers {
        if RESPONSE_HEADERS.contains(&name.as_str())
            && let Ok(header) = Header::from_bytes(name, value)
        {
            write!(writer, "{header}\r\n")?;
        }
    }
    writer.write_all(b"\r\n")
}

// tiny_http buffers chunked replies. Write and flush each SSE chunk explicitly so a
// client can receive the first event while the upstream waits for another event.
fn stream(
    request: Request,
    status: u16,
    headers: Vec<(String, String)>,
    mut reader: Box<dyn Read + Send>,
    replay: bool,
) -> io::Result<()> {
    let mut writer = request.into_writer();
    write!(
        writer,
        "HTTP/1.1 {status} \r\nTransfer-Encoding: chunked\r\n"
    )?;
    if replay {
        writer.write_all(b"Connection: close\r\n")?;
    }
    write_headers(&mut writer, headers)?;
    writer.flush()?;
    let mut buf = [0; 8192];
    loop {
        let n = reader.read(&mut buf)?;
        write!(writer, "{n:x}\r\n")?;
        writer.write_all(&buf[..n])?;
        writer.write_all(b"\r\n")?;
        writer.flush()?;
        if n == 0 {
            return Ok(());
        }
    }
}

type Recorder = Arc<Mutex<(PathBuf, World)>>;

fn extend_record(record: &Recorder, change: impl FnOnce(&mut World)) -> io::Result<()> {
    let mut lock = record
        .lock()
        .map_err(|_| io::Error::other("recording lock failed"))?;
    change(&mut lock.1);
    lock.1.write(&lock.0).map_err(io::Error::other)
}

struct SseRecord {
    source: BufReader<reqwest::blocking::Response>,
    current: Cursor<Vec<u8>>,
    started: Instant,
    record: Recorder,
    index: usize,
    closed: bool,
}

impl Read for SseRecord {
    fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
        if self.closed || buf.is_empty() {
            return Ok(0);
        }
        let n = self.current.read(buf)?;
        if n != 0 {
            return Ok(n);
        }
        // Capture HTTP-decoded SSE lines as bytes so CRLF, fields, comments, and exact
        // order all survive. Flush the world during a stream, not only after EOF.
        let mut line = Vec::new();
        self.source
            .by_ref()
            .take(MAX_BODY + 1)
            .read_until(b'\n', &mut line)?;
        if line.len() as u64 > MAX_BODY {
            return Err(io::Error::other("SSE line exceeds 16 MiB"));
        }
        self.closed = line.is_empty();
        extend_record(&self.record, |world| {
            if let Body::Sse { chunks, closed } = &mut world.exchanges[self.index].response.body {
                *closed = self.closed;
                if !self.closed {
                    chunks.push(Chunk {
                        at_ms: u64::try_from(self.started.elapsed().as_millis())
                            .unwrap_or(u64::MAX),
                        data: line.clone().into(),
                    });
                }
            }
        })?;
        self.current = Cursor::new(line);
        self.current.read(buf)
    }
}

fn forward(
    incoming: Incoming,
    upstream: &Url,
    token: &header::HeaderValue,
    client: &Client,
    record: &Recorder,
) -> Result<(Reply, Box<dyn Read + Send>)> {
    let mut url = upstream.clone();
    url.set_path(incoming.url.path());
    url.set_query(incoming.url.query());
    let mut req = client
        .request(incoming.key.method.parse::<reqwest::Method>()?, url)
        .header(header::AUTHORIZATION, token.clone());
    for (name, value) in incoming.headers {
        req = req.header(name, value);
    }
    if !incoming.data.is_empty() {
        req = req.body(incoming.data);
    }
    let upstream = req
        .send()
        .map_err(reqwest::Error::without_url)
        .context("upstream request failed")?;
    let headers = upstream
        .headers()
        .iter()
        .filter_map(|(name, value)| {
            RESPONSE_HEADERS
                .contains(&name.as_str())
                .then(|| {
                    value
                        .to_str()
                        .ok()
                        .map(|val| (name.to_string(), val.to_owned()))
                })
                .flatten()
        })
        .collect::<Vec<_>>();
    let is_sse = headers
        .iter()
        .any(|(name, value)| name == "content-type" && value.starts_with("text/event-stream"));
    let status = upstream.status().as_u16();
    if !is_sse {
        let mut data = Vec::new();
        upstream.take(MAX_BODY + 1).read_to_end(&mut data)?;
        ensure!(
            data.len() as u64 <= MAX_BODY,
            "upstream body exceeds 16 MiB"
        );
        let reply = Reply {
            status,
            headers,
            body: Body::Http {
                data: data.clone().into(),
            },
        };
        extend_record(record, |world| {
            world.exchanges.push(Exchange {
                request: incoming.key,
                response: reply.clone(),
            })
        })?;
        return Ok((reply, Box::new(Cursor::new(data))));
    }
    let reply = Reply {
        status,
        headers,
        body: Body::Sse {
            chunks: vec![],
            closed: false,
        },
    };
    let mut index = 0;
    extend_record(record, |world| {
        index = world.exchanges.len();
        world.exchanges.push(Exchange {
            request: incoming.key,
            response: reply.clone(),
        });
    })?;
    Ok((
        reply,
        Box::new(SseRecord {
            source: BufReader::new(upstream),
            current: Cursor::default(),
            started: Instant::now(),
            record: record.clone(),
            index,
            closed: false,
        }),
    ))
}

pub fn record(port: u16, upstream: &str, token: &str, path: &Path) -> Result<()> {
    let upstream = Url::parse(upstream).context("invalid upstream URL")?;
    ensure!(
        matches!(upstream.scheme(), "http" | "https")
            && upstream.path() == "/"
            && upstream.query().is_none()
            && upstream.username().is_empty()
            && upstream.password().is_none()
            && upstream.fragment().is_none(),
        "upstream must be an HTTP(S) origin without credentials or a path"
    );
    ensure!(!path.exists(), "recording file already exists");
    let mut token: header::HeaderValue =
        format!("Bearer {token}").parse().context("invalid token")?;
    token.set_sensitive(true);
    let client = Client::builder()
        .no_proxy()
        .redirect(reqwest::redirect::Policy::none())
        .connect_timeout(Duration::from_secs(5))
        .build()?;
    let state = World {
        format: FORMAT.into(),
        exchanges: vec![],
    };
    let record = Arc::new(Mutex::new((path.to_owned(), state)));
    serve(port, move |request| {
        handle(request, false, |req| {
            forward(req, &upstream, &token, &client, &record)
        })
    })
}

struct SseReplay {
    chunks: std::vec::IntoIter<Chunk>,
    current: Cursor<Vec<u8>>,
    start: Instant,
    timing: bool,
    closed: bool,
}

impl Read for SseReplay {
    fn read(&mut self, out: &mut [u8]) -> io::Result<usize> {
        if out.is_empty() {
            return Ok(0);
        }
        let n = self.current.read(out)?;
        if n != 0 {
            return Ok(n);
        }
        let bytes = if let Some(chunk) = self.chunks.next() {
            if self.timing {
                thread::sleep(
                    Duration::from_millis(chunk.at_ms).saturating_sub(self.start.elapsed()),
                );
            }
            chunk.data.as_slice().to_vec()
        } else if self.closed {
            return Ok(0);
        } else {
            // Avoid fabricating a disconnect (and a new subscription) when recording stopped
            // with a stream still open. Periodically write a comment to detect dropped clients.
            thread::sleep(Duration::from_secs(15));
            b": tuidiff\n\n".to_vec()
        };
        self.current = Cursor::new(bytes);
        self.current.read(out)
    }
}

struct Replies {
    items: Vec<Reply>,
    used: usize,
}

impl Replies {
    fn next(&mut self, method: &str) -> Option<Reply> {
        if let Some(item) = self.items.get(self.used) {
            self.used += 1;
            Some(item.clone())
        } else if matches!(method, "GET" | "HEAD") {
            self.items.last().cloned()
        } else {
            None
        }
    }
}

pub fn replay(port: u16, path: &Path, timing: bool) -> Result<()> {
    let World { exchanges, .. } =
        World::read(path).with_context(|| format!("read {}", path.display()))?;
    let workspace_by_session = exchanges
        .iter()
        .filter_map(|exchange| {
            let request = &exchange.request;
            let tail = request.path.strip_prefix("/v1/sessions/")?;
            if request.method != "GET" || tail.is_empty() || tail.contains('/') {
                return None;
            }
            let Body::Http { data } = &exchange.response.body else {
                return None;
            };
            let value: serde_json::Value = serde_json::from_slice(data.as_slice()).ok()?;
            value
                .pointer("/resume/workspace")
                .cloned()
                .map(|workspace| (request.path.clone(), workspace))
        })
        .collect();
    let mut map = HashMap::<Key, Replies>::new();
    for exchange in exchanges {
        map.entry(exchange.request.for_replay(&workspace_by_session))
            .or_insert_with(|| Replies {
                items: vec![],
                used: 0,
            })
            .items
            .push(exchange.response);
    }
    let map = Mutex::new(map);
    serve(port, move |request| {
        handle(request, true, |req| {
            let key = req.key.for_replay(&workspace_by_session);
            let reply = map
                .lock()
                .map_err(|_| anyhow::anyhow!("replay lock failed"))?
                .get_mut(&key)
                .and_then(|item| item.next(&key.method))
                .with_context(|| format!("not recorded: {} {}", key.method, key.path))?;
            let reader: Box<dyn Read + Send> = match reply.body.clone() {
                Body::Http { data } => Box::new(Cursor::new(data.as_slice().to_vec())),
                Body::Sse { chunks, closed } => Box::new(SseReplay {
                    chunks: chunks.into_iter(),
                    current: Cursor::default(),
                    start: Instant::now(),
                    timing,
                    closed,
                }),
            };
            Ok((reply, reader))
        })
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn matches_query_and_object_body_without_losing_repeated_values() {
        let url = |tail| Url::parse(&format!("http://127.0.0.1/v1/demo?{tail}")).unwrap();
        let a = Key::new(
            "POST",
            &url("x=a+b&y=2&x=c"),
            br#"{ "foo": 1, "bar": 2 }"#,
            &[],
        );
        let b = Key::new(
            "POST",
            &url("y=2&x=a%20b&x=c"),
            br#"{"bar":2,"foo":1}"#,
            &[],
        );
        assert_eq!(a, b);
        let c = Key::new("POST", &url("x=c&y=2&x=a+b"), b.body.as_slice(), &[]);
        assert_ne!(a, c);
    }

    #[test]
    fn replay_ignores_only_the_session_create_retry_key() {
        let create = Url::parse("http://127.0.0.1/v1/sessions?include=resume").unwrap();
        let first = Key::new(
            "POST",
            &create,
            br#"{"idempotency_key":"before","root":"/project"}"#,
            &[],
        );
        let second = Key::new(
            "POST",
            &create,
            br#"{"idempotency_key":"after","root":"/project"}"#,
            &[],
        );
        let third = Key::new(
            "POST",
            &create,
            br#"{"idempotency_key":"after","root":"/another"}"#,
            &[],
        );
        assert_ne!(first, second);
        let first = first.for_replay(&HashMap::new());
        assert_eq!(first, second.for_replay(&HashMap::new()));
        assert_ne!(first, third.for_replay(&HashMap::new()));
    }

    #[test]
    fn sse_replay_preserves_comments_fields_and_line_endings() {
        let input = [
            b": hello\r\n".as_slice(),
            b"id: 2\nevent: test\n",
            b"data: one\ndata: two\n\n",
        ];
        let mut replay = SseReplay {
            chunks: input
                .iter()
                .enumerate()
                .map(|(i, data)| Chunk {
                    at_ms: 999 * i as u64,
                    data: data.to_vec().into(),
                })
                .collect::<Vec<_>>()
                .into_iter(),
            current: Cursor::default(),
            start: Instant::now(),
            timing: false,
            closed: true,
        };
        let mut output = Vec::new();
        replay.read_to_end(&mut output).unwrap();
        assert_eq!(output, input.concat());
    }
}
