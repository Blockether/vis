//! Captures HTTP responses without interpreting the gateway event vocabulary.

use anyhow::{Context, Result, ensure};
use reqwest::{Url, blocking::Client, header};
use serde::{Deserialize, Serialize};
use std::{
    collections::{BTreeMap, HashMap},
    fs,
    io::{self, BufRead, BufReader, Cursor, Read},
    path::{Path, PathBuf},
    sync::{Arc, Condvar, Mutex},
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
    fn attach_control(&self) -> bool {
        self.method == "POST" && self.path.starts_with("/v1/attach/")
    }

    fn triggers_stream(&self) -> bool {
        if self.attach_control() {
            return true;
        }
        let Some(tail) = self.path.strip_prefix("/v1/sessions/") else {
            return false;
        };
        self.method == "POST"
            && tail.split_once('/').is_some_and(|(_, action)| {
                action == "turns"
                    || action == "cancel-current"
                    || action.strip_prefix("turns/").is_some_and(|turn| {
                        turn.split_once('/').is_some_and(|(_, op)| op == "cancel")
                    })
            })
    }

    fn retry_key(&self) -> Option<String> {
        serde_json::from_slice::<serde_json::Value>(self.body.as_slice())
            .ok()?
            .get("idempotency_key")?
            .as_str()
            .map(str::to_owned)
    }

    fn for_replay(mut self, workspaces: &HashMap<String, serde_json::Value>) -> Self {
        let create = self.method == "POST" && self.path == "/v1/sessions";
        if (create || self.triggers_stream())
            && let Ok(serde_json::Value::Object(mut object)) =
                serde_json::from_slice(self.body.as_slice())
        {
            // Retry keys are local to each process; keep distinct replies in record order.
            if let Some(value) = object.get_mut("idempotency_key").filter(|v| v.is_string()) {
                *value = serde_json::Value::String(String::new());
            }
            if self.method == "POST"
                && let Some(sid_path) = self.path.strip_suffix("/turns")
            {
                // A client can include its local cancellation token, which the gateway ignores.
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
                // Omission means use the session's workspace. Preserve explicit overrides.
                if object.get("workspace") == workspaces.get(sid_path) {
                    object.remove("workspace");
                }
            }
            if let Ok(data) = serde_json::to_vec(&canonical(serde_json::Value::Object(object))) {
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
            .and_then(|value| serde_json::to_vec(&canonical(value)).ok())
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
    #[serde(default, skip_serializing_if = "Option::is_none")]
    after_request: Option<u64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    after_step: Option<u32>,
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
    #[serde(default, skip_serializing_if = "Option::is_none")]
    trigger: Option<u64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    from_step: Option<u32>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    after_step: Option<u32>,
    response: Reply,
}

#[derive(Debug, Serialize, Deserialize)]
struct World {
    format: String,
    exchanges: Vec<Exchange>,
}

/// The project root that a world recorded, from its project or session creation body.
fn recorded_root(world: &World) -> Option<String> {
    world.exchanges.iter().find_map(|exchange| {
        let request = &exchange.request;
        if request.method != "POST"
            || !matches!(
                request.path.as_str(),
                "/v1/projects/actions/ensure" | "/v1/sessions"
            )
        {
            return None;
        }
        let body: serde_json::Value = serde_json::from_slice(request.body.as_slice()).ok()?;
        Some(body.get("root")?.as_str()?.to_owned())
    })
}

/// Use `live` in place of the recorded project root in every request and response.
/// A client sends its canonical working directory, which differs between hosts.
fn rewrite_root(text: String, world: &World, live: &str) -> Result<String> {
    ensure!(
        !live.contains(['"', '\\']) && !live.chars().any(char::is_control),
        "workspace path cannot be stored in JSON text: {live}"
    );
    let Some(old) = recorded_root(world).filter(|old| old != live && !old.is_empty()) else {
        return Ok(text);
    };
    Ok(text
        .replace(&old, live)
        .replace(&old.replace('/', "\\/"), &live.replace('/', "\\/")))
}

impl World {
    /// Parse a world. With `workspace`, replace its recorded project root first.
    fn parse(text: &str, workspace: Option<&str>) -> Result<Self> {
        let mut world: World = serde_json::from_str(text)?;
        if let Some(live) = workspace {
            let rewritten = rewrite_root(text.to_owned(), &world, live)?;
            world = serde_json::from_str(&rewritten)?;
        }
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

fn handle(mut request: Request, f: impl FnOnce(Incoming) -> Result<(Reply, Box<dyn Read + Send>)>) {
    let result = Incoming::read(&mut request).and_then(f);
    let result = match result {
        Ok((reply, reader)) => match reply.body {
            Body::Sse { .. } => stream(request, reply.status, reply.headers, reader),
            Body::Http { data } => {
                reply_http(request, reply.status, reply.headers, data.as_slice())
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

// Do not reuse a connection for concurrent reads and an open stream.
fn reply_http(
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
// client can receive the first event while the origin waits for another event.
fn stream(
    request: Request,
    status: u16,
    headers: Vec<(String, String)>,
    mut reader: Box<dyn Read + Send>,
) -> io::Result<()> {
    let mut writer = request.into_writer();
    write!(
        writer,
        "HTTP/1.1 {status} \r\nTransfer-Encoding: chunked\r\nConnection: close\r\n"
    )?;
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

struct Recording {
    path: PathBuf,
    world: World,
    trigger: Option<(u64, Instant)>,
    capabilities: HashMap<String, String>,
}

type Recorder = Arc<Mutex<Recording>>;

fn extend_record(record: &Recorder, change: impl FnOnce(&mut Recording)) -> io::Result<()> {
    let mut lock = record
        .lock()
        .map_err(|_| io::Error::other("recording lock failed"))?;
    change(&mut lock);
    lock.world.write(&lock.path).map_err(io::Error::other)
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
        extend_record(&self.record, |record| {
            let stored = fixture_frame(&line, self.index, &mut record.capabilities);
            let (after_request, anchor) = record
                .trigger
                .map_or((None, self.started), |(id, at)| (Some(id), at));
            if let Body::Sse { chunks, closed } =
                &mut record.world.exchanges[self.index].response.body
            {
                *closed = self.closed;
                if !self.closed {
                    chunks.push(Chunk {
                        after_request,
                        after_step: None,
                        at_ms: u64::try_from(anchor.elapsed().as_millis()).unwrap_or(u64::MAX),
                        data: stored.into(),
                    });
                }
            }
        })?;
        self.current = Cursor::new(line);
        self.current.read(buf)
    }
}

// Keep the real capability in memory. Persist only the matching fixture ID.
fn fixture_frame(line: &[u8], index: usize, capabilities: &mut HashMap<String, String>) -> Vec<u8> {
    if let Some(data) = line.strip_prefix(b"data:")
        && let Ok(mut frame) = serde_json::from_slice::<serde_json::Value>(data)
        && frame["type"] == "stream.ready"
        && let Some(capability) = frame["stream_id"].as_str()
    {
        let fixture_id = format!("fixture-stream-{index}");
        capabilities.insert(capability.to_owned(), fixture_id.clone());
        frame["stream_id"] = fixture_id.into();
        format!("data: {frame}\n").into_bytes()
    } else {
        line.to_vec()
    }
}

fn forward(
    mut incoming: Incoming,
    origin: &Url,
    token: &header::HeaderValue,
    client: &Client,
    record: &Recorder,
) -> Result<(Reply, Box<dyn Read + Send>)> {
    let mut url = origin.clone();
    url.set_path(incoming.url.path());
    url.set_query(incoming.url.query());
    if incoming.key.attach_control() {
        let state = record
            .lock()
            .map_err(|_| anyhow::anyhow!("recording lock failed"))?;
        let suffix = incoming
            .key
            .path
            .strip_prefix("/v1/attach/")
            .unwrap_or_default();
        let key = state
            .capabilities
            .get(suffix)
            .map_or("unknown-stream", String::as_str);
        incoming.key.path = format!("/v1/attach/{key}");
    }
    let mut req = client
        .request(incoming.key.method.parse::<reqwest::Method>()?, url)
        .header(header::AUTHORIZATION, token.clone());
    for (name, value) in incoming.headers {
        req = req.header(name, value);
    }
    if !incoming.data.is_empty() {
        req = req.body(incoming.data);
    }
    let trigger = if incoming.key.triggers_stream() {
        let mut state = record
            .lock()
            .map_err(|_| anyhow::anyhow!("recording lock failed"))?;
        let id = state.trigger.map_or(1, |(id, _)| id + 1);
        state.trigger = Some((id, Instant::now()));
        Some(id)
    } else {
        None
    };
    let origin = req
        .send()
        .map_err(reqwest::Error::without_url)
        .context("origin request failed")?;
    let headers = origin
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
    let status = origin.status().as_u16();
    if !is_sse {
        let mut data = Vec::new();
        origin.take(MAX_BODY + 1).read_to_end(&mut data)?;
        ensure!(data.len() as u64 <= MAX_BODY, "origin body exceeds 16 MiB");
        let reply = Reply {
            status,
            headers,
            body: Body::Http {
                data: data.clone().into(),
            },
        };
        extend_record(record, |record| {
            record.world.exchanges.push(Exchange {
                request: incoming.key,
                trigger,
                from_step: None,
                after_step: None,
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
    extend_record(record, |record| {
        index = record.world.exchanges.len();
        record.world.exchanges.push(Exchange {
            request: incoming.key,
            trigger,
            from_step: None,
            after_step: None,
            response: reply.clone(),
        });
    })?;
    Ok((
        reply,
        Box::new(SseRecord {
            source: BufReader::new(origin),
            current: Cursor::default(),
            started: Instant::now(),
            record: record.clone(),
            index,
            closed: false,
        }),
    ))
}

pub fn record(port: u16, origin: &str, token: &str, path: &Path) -> Result<()> {
    let origin = Url::parse(origin).context("invalid origin URL")?;
    ensure!(
        matches!(origin.scheme(), "http" | "https")
            && origin.path() == "/"
            && origin.query().is_none()
            && origin.username().is_empty()
            && origin.password().is_none()
            && origin.fragment().is_none(),
        "the origin must be an HTTP(S) URL without credentials or a path"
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
    let record = Arc::new(Mutex::new(Recording {
        path: path.to_owned(),
        world: state,
        trigger: None,
        capabilities: HashMap::new(),
    }));
    serve(port, move |request| {
        handle(request, |req| {
            forward(req, &origin, &token, &client, &record)
        })
    })
}

#[derive(Default)]
struct ReplayTimeline {
    state: Mutex<ReplayState>,
    changed: Condvar,
}

#[derive(Default)]
struct ReplayState {
    triggers: HashMap<u64, Instant>,
    retry_keys: HashMap<String, String>,
}

impl ReplayTimeline {
    fn trigger(&self, id: u64, retry_key: Option<String>, live_key: Option<String>) {
        let mut state = self.state.lock().unwrap();
        if let Some((old, live)) = retry_key.zip(live_key) {
            state.retry_keys.entry(old).or_insert(live);
        }
        state.triggers.entry(id).or_insert_with(Instant::now);
        self.changed.notify_all();
    }

    fn wait_for(&self, id: u64) -> io::Result<Instant> {
        let state = self.state.lock().unwrap();
        let (state, _) = self
            .changed
            .wait_timeout_while(state, Duration::from_secs(60), |s| {
                !s.triggers.contains_key(&id)
            })
            .unwrap();
        state.triggers.get(&id).copied().ok_or_else(|| {
            io::Error::new(
                io::ErrorKind::TimedOut,
                format!("waiting for recorded request {id}"),
            )
        })
    }

    fn bytes(&self, data: &Bytes) -> Vec<u8> {
        let Bytes::Text(text) = data else {
            return data.as_slice().to_vec();
        };
        let state = self.state.lock().unwrap();
        let mut output = text.clone();
        for (old, live) in &state.retry_keys {
            // Replace JSON string values only. Keep binary responses and SSE fields intact.
            let old = serde_json::to_string(old).unwrap();
            let live = serde_json::to_string(live).unwrap();
            output = output.replace(&old, &live);
            // Some encoders escape slashes in JSON strings, including tab-scoped keys.
            if old.contains('/') {
                output = output.replace(&old.replace('/', "\\/"), &live);
            }
        }
        output.into_bytes()
    }
}

struct SseReplay {
    chunks: std::vec::IntoIter<Chunk>,
    current: Cursor<Vec<u8>>,
    start: Instant,
    timing: bool,
    closed: bool,
    timeline: Arc<ReplayTimeline>,
    gates: Option<Arc<Path>>,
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
            let anchor = match chunk.after_request {
                Some(id) => self.timeline.wait_for(id)?,
                None => self.start,
            };
            if self.timing {
                thread::sleep(Duration::from_millis(chunk.at_ms).saturating_sub(anchor.elapsed()));
            }
            if let Some(step) = chunk.after_step {
                let root = self
                    .gates
                    .as_ref()
                    .ok_or_else(|| io::Error::other("missing TUIDIFF_GATE_DIR"))?;
                let path = root.join(step.to_string());
                let deadline = Instant::now() + Duration::from_secs(60);
                while !path.is_file() {
                    if Instant::now() >= deadline {
                        return Err(io::Error::new(
                            io::ErrorKind::TimedOut,
                            format!("waiting for replay step {step}"),
                        ));
                    }
                    thread::sleep(Duration::from_millis(10));
                }
            }
            self.timeline.bytes(&chunk.data)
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

#[derive(Clone)]
struct Captured {
    reply: Reply,
    trigger: Option<u64>,
    after_step: Option<u32>,
    retry_key: Option<String>,
}

struct Replies {
    items: Vec<Captured>,
    used: usize,
    stages: BTreeMap<u32, Captured>,
}

impl Replies {
    fn next(&mut self, method: &str, gates: Option<&Path>) -> Option<Captured> {
        if let Some(gate) = gates
            && let Some((_, answer)) = self
                .stages
                .iter()
                .rev()
                .find(|(step, _)| gate.join(step.to_string()).is_file())
        {
            return Some(answer.clone());
        }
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

fn wait_reply_step(root: &Path, step: u32) -> Result<()> {
    let path = root.join(step.to_string());
    let deadline = Instant::now() + Duration::from_secs(60);
    while !path.is_file() {
        ensure!(Instant::now() < deadline, "waiting for replay step {step}");
        thread::sleep(Duration::from_millis(10));
    }
    Ok(())
}

/// The answer of `GET /v1/sessions/:sid/vc` for a world that did not record the route. It
/// takes the git facts of the recorded workspace. A workspace without git gives `kind: none`.
fn recorded_vc(workspace: &serde_json::Value) -> serde_json::Value {
    let git = &workspace["git"];
    let mut vc =
        serde_json::json!({"kind": "none", "computed_at": 1, "stale": false, "computing": false});
    if git["is_workspace"] == true {
        vc["kind"] = "git".into();
        for key in [
            "repo",
            "branch",
            "modified",
            "created",
            "deleted",
            "is_upstream",
            "ahead",
            "behind",
        ] {
            if !git[key].is_null() {
                vc[key] = git[key].clone();
            }
        }
    }
    vc
}

/// The vc answer for a world that did not record `GET /v1/sessions/:sid/vc`. Older worlds
/// recorded no such route, and a session without a recorded workspace has no git.
fn vc_answer(key: &Key, workspaces: &HashMap<String, serde_json::Value>) -> Option<Captured> {
    let session = key
        .path
        .strip_suffix("/vc")
        .filter(|session| key.method == "GET" && session.starts_with("/v1/sessions/"))?;
    let vc = recorded_vc(workspaces.get(session).unwrap_or(&serde_json::Value::Null));
    Some(Captured {
        reply: Reply {
            status: 200,
            headers: vec![("content-type".into(), "application/json".into())],
            body: Body::Http {
                data: vc.to_string().into_bytes().into(),
            },
        },
        trigger: None,
        after_step: None,
        retry_key: None,
    })
}

pub fn replay(port: u16, path: &Path, timing: bool, workspace: Option<&str>) -> Result<()> {
    let World { exchanges, .. } = fs::read_to_string(path)
        .map_err(anyhow::Error::from)
        .and_then(|text| World::parse(&text, workspace))
        .with_context(|| format!("read {}", path.display()))?;
    let gates =
        std::env::var_os("TUIDIFF_GATE_DIR").map(|path| Arc::<Path>::from(PathBuf::from(path)));
    ensure!(
        gates.is_some()
            || !exchanges.iter().any(|e| e.from_step.is_some()
                || e.after_step.is_some()
                || matches!(&e.response.body,
                    Body::Sse { chunks, .. } if chunks.iter().any(|c| c.after_step.is_some())
                )),
        "this replay world needs TUIDIFF_GATE_DIR"
    );
    let workspaces = exchanges
        .iter()
        .filter_map(|exchange| {
            let session = exchange.request.path.strip_suffix("/workspace")?;
            let Body::Http { data } = &exchange.response.body else {
                return None;
            };
            let reply: serde_json::Value = serde_json::from_slice(data.as_slice()).ok()?;
            Some((session.to_owned(), reply.get("workspace")?.clone()))
        })
        .collect::<HashMap<_, _>>();
    let mut map = HashMap::<Key, Replies>::new();
    for exchange in exchanges {
        let retry_key = exchange.trigger.and_then(|_| exchange.request.retry_key());
        let answers = map
            .entry(exchange.request.for_replay(&workspaces))
            .or_insert_with(|| Replies {
                items: vec![],
                used: 0,
                stages: BTreeMap::new(),
            });
        let answer = Captured {
            reply: exchange.response,
            trigger: exchange.trigger,
            after_step: exchange.after_step,
            retry_key,
        };
        if let Some(step) = exchange.from_step {
            ensure!(
                answers.stages.insert(step, answer).is_none(),
                "duplicate replay step {step}"
            );
        } else {
            answers.items.push(answer);
        }
    }
    let map = Mutex::new(map);
    let timeline = Arc::new(ReplayTimeline::default());
    serve(port, move |request| {
        handle(request, |req| {
            let live_key = req.key.retry_key();
            let key = req.key.for_replay(&workspaces);
            let Captured {
                mut reply,
                trigger,
                after_step,
                retry_key,
            } = map
                .lock()
                .map_err(|_| anyhow::anyhow!("replay lock failed"))?
                .get_mut(&key)
                .and_then(|item| item.next(&key.method, gates.as_deref()))
                .or_else(|| vc_answer(&key, &workspaces))
                .with_context(|| format!("not recorded: {} {}", key.method, key.path))?;
            if let Some(step) = after_step {
                wait_reply_step(gates.as_deref().context("missing TUIDIFF_GATE_DIR")?, step)?;
            }
            if let Some(id) = trigger {
                timeline.trigger(id, retry_key, live_key);
            }
            let reader: Box<dyn Read + Send> = match reply.body.clone() {
                Body::Http { data } => {
                    let bytes = timeline.bytes(&data);
                    reply.body = Body::Http {
                        data: bytes.clone().into(),
                    };
                    Box::new(Cursor::new(bytes))
                }
                Body::Sse { chunks, closed } => Box::new(SseReplay {
                    chunks: chunks.into_iter(),
                    current: Cursor::default(),
                    start: Instant::now(),
                    timing,
                    closed,
                    timeline: timeline.clone(),
                    gates: gates.clone(),
                }),
            };
            Ok((reply, reader))
        })
    })
}

/// The value with the keys of each object in sorted order. A build with the `preserve_order`
/// feature of serde_json keeps the input order, so two equal bodies can give other bytes.
fn canonical(value: serde_json::Value) -> serde_json::Value {
    match value {
        serde_json::Value::Object(object) => {
            let mut rows: Vec<_> = object.into_iter().collect();
            rows.sort_by(|a, b| a.0.cmp(&b.0));
            serde_json::Value::Object(
                rows.into_iter()
                    .map(|(key, value)| (key, canonical(value)))
                    .collect(),
            )
        }
        serde_json::Value::Array(items) => {
            serde_json::Value::Array(items.into_iter().map(canonical).collect())
        }
        other => other,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_world_without_vc_answers_from_the_recorded_workspace_or_with_no_git() {
        let fixtures: serde_json::Value = serde_json::from_str(include_str!(
            "../../../../../contract/fixtures/gateway-answers.json"
        ))
        .unwrap();
        let fixture = fixtures
            .as_object()
            .unwrap()
            .values()
            .find_map(|answers| answers.get("GET /v1/sessions/:sid/vc"))
            .expect("contract vc fixture")
            .clone();
        let mut git = fixture.clone();
        git["is_workspace"] = true.into();
        let mut expected = fixture.clone();
        expected["computed_at"] = 1.into();
        assert_eq!(recorded_vc(&serde_json::json!({"git": git})), expected);

        let none = recorded_vc(&serde_json::json!({"git": {"is_workspace": false}}));
        for key in none.as_object().unwrap().keys() {
            assert!(fixture.get(key).is_some(), "{key} is not in the contract");
        }
        assert_eq!(none["kind"], "none");

        let key = |path: &str| Key {
            method: "GET".into(),
            path: path.into(),
            query: Vec::new(),
            body: Bytes::Empty,
            validators: Vec::new(),
        };
        let workspaces =
            HashMap::from([("/v1/sessions/a".to_owned(), serde_json::json!({"git": git}))]);
        let answer = |path: &str| {
            let Body::Http { data } = vc_answer(&key(path), &workspaces)?.reply.body else {
                return None;
            };
            serde_json::from_slice::<serde_json::Value>(data.as_slice()).ok()
        };
        assert_eq!(answer("/v1/sessions/a/vc"), Some(expected));
        assert_eq!(answer("/v1/sessions/b/vc"), Some(none));
        assert_eq!(answer("/v1/sessions/b/vc/branches"), None);
    }

    #[test]
    fn replay_uses_the_live_workspace_for_the_recorded_project_root() {
        let ensure = serde_json::json!({"name":"project","root":"/private/tmp/w/project"});
        let world = serde_json::json!({
            "format": FORMAT,
            "exchanges": [{
                "request": {"method":"POST","path":"/v1/projects/actions/ensure",
                            "body": ensure.to_string()},
                "response": {"status":200,"headers":[],"type":"http",
                             "data":"{\"root\":\"/private/tmp/w/project/a.png\"}"}
            }]
        })
        .to_string();
        let parsed = World::parse(&world, Some("/tmp/live/project")).unwrap();
        let exchange = &parsed.exchanges[0];
        let body: serde_json::Value =
            serde_json::from_slice(exchange.request.body.as_slice()).unwrap();
        assert_eq!(body["root"], "/tmp/live/project");
        let Body::Http { data } = &exchange.response.body else {
            panic!("http body")
        };
        assert_eq!(data.as_slice(), br#"{"root":"/tmp/live/project/a.png"}"#);
        assert!(World::parse(&world, Some("/tmp/\"quoted")).is_err());
        let same = World::parse(&world, None).unwrap();
        assert_eq!(
            recorded_root(&same).as_deref(),
            Some("/private/tmp/w/project")
        );
    }

    #[test]
    fn reads_change_when_the_scenario_releases_a_step() {
        let gates = tempfile::tempdir().unwrap();
        let answer = |status| Captured {
            reply: Reply {
                status,
                headers: Vec::new(),
                body: Body::Http {
                    data: Bytes::Text("{}".to_owned()),
                },
            },
            trigger: None,
            after_step: None,
            retry_key: None,
        };
        let mut replies = Replies {
            items: vec![answer(202)],
            used: 0,
            stages: BTreeMap::from([(1, answer(200)), (2, answer(204))]),
        };
        let stage = Some(gates.path());
        assert_eq!(replies.next("GET", stage).unwrap().reply.status, 202);
        assert_eq!(replies.next("GET", stage).unwrap().reply.status, 202);
        fs::write(gates.path().join("1"), "").unwrap();
        assert_eq!(replies.next("GET", stage).unwrap().reply.status, 200);
        fs::write(gates.path().join("2"), "").unwrap();
        assert_eq!(replies.next("GET", stage).unwrap().reply.status, 204);
    }

    #[test]
    fn records_a_fixture_stream_id_instead_of_the_capability() {
        let mut capabilities = HashMap::new();
        let stored = fixture_frame(
            br#"data: {"type":"stream.ready","epoch":"example","stream_id":"example-capability"}"#,
            4,
            &mut capabilities,
        );
        let data: serde_json::Value = serde_json::from_slice(&stored[5..]).unwrap();
        assert_eq!(data["stream_id"], "fixture-stream-4");
        assert_eq!(capabilities["example-capability"], "fixture-stream-4");
        assert_eq!(
            fixture_frame(b": ping\r\n", 4, &mut capabilities),
            b": ping\r\n"
        );
        assert!(
            Key::new(
                "POST",
                &Url::parse("http://localhost/v1/attach/fixture-stream-4").unwrap(),
                b"{}",
                &[]
            )
            .triggers_stream()
        );
    }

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
        let workspaces = HashMap::new();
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
        let first = first.for_replay(&workspaces);
        assert_eq!(first, second.for_replay(&workspaces));
        assert_ne!(first, third.for_replay(&workspaces));
    }

    #[test]
    fn replay_keeps_explicit_turn_options_and_workspace_overrides() {
        let url = Url::parse("http://127.0.0.1/v1/sessions/s/turns").unwrap();
        let workspace = serde_json::json!({"root":"/project"});
        let defaults = HashMap::from([("/v1/sessions/s".into(), workspace.clone())]);
        let key = |body: serde_json::Value| {
            Key::new("POST", &url, &serde_json::to_vec(&body).unwrap(), &[]).for_replay(&defaults)
        };
        let expected = key(serde_json::json!({"request":"Hello","idempotency_key":"new"}));
        assert_eq!(
            expected,
            key(serde_json::json!({
                "request":"Hello", "display_request":"Hello", "idempotency_key":"old",
                "cancel_token":{}, "workspace":workspace, "turn_features":{}
            }))
        );
        for options in [
            serde_json::json!({"workspace":{"root":"/other"}}),
            serde_json::json!({"display_request":"Different label"}),
            serde_json::json!({"turn_features":{"voice_segments":true}}),
        ] {
            let mut body = options;
            body["request"] = serde_json::json!("Hello");
            body["idempotency_key"] = serde_json::json!("new");
            assert_ne!(expected, key(body));
        }
    }

    #[test]
    fn sse_replay_waits_for_the_submit_key_and_uses_the_live_value() {
        let timeline = Arc::new(ReplayTimeline::default());
        let mut replay = SseReplay {
            chunks: vec![Chunk {
                at_ms: 0,
                after_request: Some(1),
                after_step: None,
                data: Bytes::Text("data: {\"idempotency_key\":\"recorded\"}\n\n".into()),
            }]
            .into_iter(),
            current: Cursor::default(),
            start: Instant::now(),
            timing: true,
            closed: true,
            timeline: timeline.clone(),
            gates: None,
        };
        let (send, receive) = std::sync::mpsc::channel();
        let worker = thread::spawn(move || {
            let mut output = String::new();
            replay.read_to_string(&mut output).unwrap();
            send.send(output).unwrap();
        });
        assert!(receive.recv_timeout(Duration::from_millis(20)).is_err());
        timeline.trigger(1, Some("recorded".into()), Some("live".into()));
        assert_eq!(
            receive.recv_timeout(Duration::from_secs(2)).unwrap(),
            "data: {\"idempotency_key\":\"live\"}\n\n"
        );
        worker.join().unwrap();
    }

    #[test]
    fn sse_replay_waits_for_the_scenario_step_and_maps_escaped_retry_keys() {
        let gates = tempfile::tempdir().unwrap();
        let timeline = Arc::new(ReplayTimeline::default());
        timeline.trigger(1, Some("tab/recorded".into()), Some("tab/live".into()));
        let mut replay = SseReplay {
            chunks: vec![Chunk {
                at_ms: 100_000,
                after_request: Some(1),
                after_step: Some(3),
                data: Bytes::Text(r#"data: {"idempotency_key":"tab\/recorded"}"#.into()),
            }]
            .into_iter(),
            current: Cursor::default(),
            start: Instant::now(),
            timing: false,
            closed: true,
            timeline,
            gates: Some(Arc::from(gates.path())),
        };
        let (send, receive) = std::sync::mpsc::channel();
        let worker = thread::spawn(move || {
            let mut output = String::new();
            replay.read_to_string(&mut output).unwrap();
            send.send(output).unwrap();
        });
        assert!(receive.recv_timeout(Duration::from_millis(20)).is_err());
        std::fs::write(gates.path().join("3"), []).unwrap();
        assert_eq!(
            receive.recv_timeout(Duration::from_secs(2)).unwrap(),
            r#"data: {"idempotency_key":"tab/live"}"#
        );
        worker.join().unwrap();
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
                    after_request: None,
                    after_step: None,
                    data: data.to_vec().into(),
                })
                .collect::<Vec<_>>()
                .into_iter(),
            current: Cursor::default(),
            start: Instant::now(),
            timing: false,
            closed: true,
            timeline: Arc::new(ReplayTimeline::default()),
            gates: None,
        };
        let mut output = Vec::new();
        replay.read_to_end(&mut output).unwrap();
        assert_eq!(output, input.concat());
    }
}
