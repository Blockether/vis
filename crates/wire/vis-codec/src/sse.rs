//! Gateway SSE frames and an incremental EventSource parser.

use crate::wire::write_canonical;
use serde_json::{Map, Value};
use std::fmt::{self, Write};
use std::sync::Arc;

pub use vis_contract::MAX_SSE_FRAME_BYTES as MAX_FRAME_BYTES;
pub const HEARTBEAT_MS: u64 = 15_000;
pub const HEARTBEAT: &str = ": ping\n\n";
pub const HEADERS: [(&str, &str); 3] = [
    ("Content-Type", "text/event-stream"),
    ("Cache-Control", "no-cache, no-transform"),
    ("X-Accel-Buffering", "no"),
];

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Error {
    InvalidField,
    FrameTooLarge,
    InvalidRepairMarker,
    Wire(crate::wire::Error),
}

impl fmt::Display for Error {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::InvalidField => out.write_str("Invalid SSE field"),
            Self::FrameTooLarge => out.write_str("SSE frame exceeds its byte limit"),
            Self::InvalidRepairMarker => {
                out.write_str("SSE repair marker has invalid routing fields")
            }
            Self::Wire(e) => e.fmt(out),
        }
    }
}
impl std::error::Error for Error {}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Frame {
    pub bytes: Vec<u8>,
    pub elided: bool,
}

#[derive(Default)]
struct Bounded(String);

impl Write for Bounded {
    fn write_str(&mut self, text: &str) -> fmt::Result {
        if text.len() > MAX_FRAME_BYTES - self.0.len() {
            return Err(fmt::Error);
        }
        self.0.push_str(text);
        Ok(())
    }
}

fn prefix(out: &mut Bounded, event: Option<&str>, id: Option<&str>) -> Result<(), Error> {
    if event.is_some_and(|s| s.contains(['\n', '\r']))
        || id.is_some_and(|s| s.contains(['\n', '\r', '\0']))
    {
        return Err(Error::InvalidField);
    }
    (|| {
        if let Some(id) = id {
            writeln!(out, "id: {id}")?;
        }
        if let Some(event) = event {
            writeln!(out, "event: {event}")?;
        }
        Ok(())
    })()
    .map_err(|_: fmt::Error| Error::FrameTooLarge)
}

fn bounded_json(event: &str, id: Option<&str>, body: &Value) -> Result<Vec<u8>, Error> {
    let mut out = Bounded::default();
    prefix(&mut out, Some(event), id)?;
    out.write_str("data: ")
        .and_then(|_| write_canonical(&mut out, body))
        .and_then(|_| out.write_str("\n\n"))
        .map_err(|_| Error::FrameTooLarge)?;
    Ok(out.0.into_bytes())
}

/// Encode generic SSE fields. Split each data/comment value at line endings.
/// `None` data is not an event; `Some("")` dispatches an empty event.
pub fn encode(
    event: Option<&str>,
    id: Option<&str>,
    data: Option<&str>,
    retry: Option<u64>,
    comments: &[&str],
) -> Result<Vec<u8>, Error> {
    let mut out = Bounded::default();
    prefix(&mut out, event, id)?;
    (|| {
        if let Some(retry) = retry {
            writeln!(out, "retry: {retry}")?;
        }
        for (marker, text) in comments
            .iter()
            .copied()
            .map(|s| (": ", s))
            .chain(data.map(|s| ("data: ", s)))
        {
            let mut rest = text;
            while let Some((line, tail)) = rest.split_once(['\n', '\r']) {
                writeln!(out, "{marker}{line}")?;
                rest = if rest.as_bytes().get(line.len()) == Some(&b'\r') {
                    tail.strip_prefix('\n').unwrap_or(tail)
                } else {
                    tail
                };
            }
            writeln!(out, "{marker}{rest}")?;
        }
        out.write_char('\n')
    })()
    .map_err(|_| Error::FrameTooLarge)?;
    Ok(out.0.into_bytes())
}

fn truthy(value: &Value) -> bool {
    !matches!(value, Value::Null | Value::Bool(false))
}

fn cursor(event: &Value) -> Option<&Value> {
    event
        .get("seq")
        .filter(|v| truthy(v))
        .or_else(|| event.get("cursor").filter(|v| truthy(v)))
}

fn session_frame(event: &Value) -> Result<Vec<u8>, Error> {
    let scalar_text = |value: &Value| match value {
        Value::Number(n) => Some(n.to_string()),
        Value::Bool(b) => Some(b.to_string()),
        _ => None,
    };
    let id = (event.get("scope").and_then(Value::as_str) != Some("fleet"))
        .then(|| cursor(event))
        .flatten();
    let id_scalar = id.and_then(scalar_text);
    let id = id.and_then(Value::as_str).or(id_scalar.as_deref());
    bounded_json(
        event
            .get("type")
            .and_then(Value::as_str)
            .ok_or(Error::InvalidField)?,
        id,
        event,
    )
}

fn repair_marker(event: &Value) -> Value {
    const ROUTING: [&str; 5] = ["session_id", "turn_id", "step_id", "view_id", "scope"];
    // The stored map switches to hash order above eight keys. There
    // are no hash collisions among these fixed field names.
    const HASH_ORDER: [&str; 11] = [
        "seq",
        "ts",
        "schema",
        "event_type",
        "view_id",
        "scope",
        "type",
        "reason",
        "session_id",
        "turn_id",
        "step_id",
    ];
    let mut marker: Map<_, _> = ROUTING
        .into_iter()
        .filter_map(|key| event.get(key).map(|v| (key.into(), v.clone())))
        .collect();
    // `step.updated` has the step id inside its step.
    if let Some(id) = event.get("step").and_then(|step| step.get("id")) {
        marker.insert("step_id".into(), id.clone());
    }
    marker.insert(
        "schema".into(),
        event.get("schema").cloned().unwrap_or(Value::from(1)),
    );
    marker.insert("seq".into(), cursor(event).cloned().unwrap_or(Value::Null));
    marker.insert(
        "ts".into(),
        event
            .get("ts")
            .filter(|v| truthy(v))
            .or_else(|| event.get("server_time_ms").filter(|v| truthy(v)))
            .cloned()
            .unwrap_or(Value::from(0)),
    );
    marker.insert("type".into(), Value::from("event.elided"));
    marker.insert(
        "event_type".into(),
        event.get("type").cloned().unwrap_or_default(),
    );
    marker.insert("reason".into(), Value::from("frame_size"));
    if marker.len() > 8 {
        marker = HASH_ORDER
            .into_iter()
            .filter_map(|key| marker.shift_remove(key).map(|v| (key.into(), v)))
            .collect();
    }
    Value::Object(marker)
}

/// Encode a canonical session or fleet event. The limit includes the id,
/// header, escaping, and final empty line, before compression.
pub fn encode_frame(event: &Value) -> Result<Frame, Error> {
    let elided = event.get("type").and_then(Value::as_str) == Some("event.elided");
    match session_frame(event) {
        Ok(bytes) => return Ok(Frame { bytes, elided }),
        Err(Error::FrameTooLarge) => (),
        Err(e) => return Err(e),
    }
    let mut marker = if elided {
        event.clone()
    } else {
        repair_marker(event)
    };
    let bytes = match session_frame(&marker) {
        Ok(bytes) => bytes,
        Err(Error::FrameTooLarge) => {
            let map = marker.as_object_mut().ok_or(Error::InvalidRepairMarker)?;
            map.shift_remove("view_id");
            map.shift_remove("turn_id");
            map.shift_remove("step_id");
            session_frame(&marker).map_err(|_| Error::InvalidRepairMarker)?
        }
        Err(_) => return Err(Error::InvalidRepairMarker),
    };
    Ok(Frame {
        bytes,
        elided: true,
    })
}

/// Frame a bounded, already encoded signal without a replay cursor.
pub fn encode_signal_frame(json: &str) -> Result<Vec<u8>, Error> {
    encode(Some("signal"), None, Some(json), None, &[])
}

/// Render current job state. If it does not fit, emit its id and repair flag,
/// or only the repair flag if the id is also too large.
pub fn encode_job_frame(event: &str, job: &Value) -> Result<Vec<u8>, Error> {
    match bounded_json(event, None, job) {
        Err(Error::FrameTooLarge) => {
            let mut marker = Map::new();
            if let Some(id) = job.get("id") {
                marker.insert("id".into(), id.clone());
            }
            marker.insert("is_elided".into(), Value::Bool(true));
            match bounded_json(event, None, &Value::Object(marker)) {
                Err(Error::FrameTooLarge) => {
                    bounded_json(event, None, &serde_json::json!({"is_elided": true}))
                }
                result => result,
            }
        }
        result => result,
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Event {
    pub event: String,
    pub id: Arc<str>,
    pub data: String,
}

/// Retry and comment controls do not dispatch an EventSource message.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Item {
    Event(Event),
    Retry(u64),
    Comment(String),
}

#[derive(Debug)]
pub struct Decoder {
    limit: usize,
    bytes: usize,
    line: Vec<u8>,
    first_line: bool,
    after_cr: bool,
    after_boundary_cr: bool,
    event: String,
    id: Arc<str>,
    pending_id: Option<Arc<str>>,
    data: String,
    failed: bool,
}

impl Default for Decoder {
    fn default() -> Self {
        Self::new(MAX_FRAME_BYTES)
    }
}

impl Decoder {
    pub fn new(limit: usize) -> Self {
        Self {
            limit,
            bytes: 0,
            line: Vec::new(),
            first_line: true,
            after_cr: false,
            after_boundary_cr: false,
            event: String::new(),
            id: Arc::default(),
            pending_id: None,
            data: String::new(),
            failed: false,
        }
    }

    /// Set the cursor of the stream this response continues.
    pub fn resume_from(&mut self, id: &str) {
        self.id = id.into();
    }

    /// Return the last ID committed by a complete frame.
    pub fn last_id(&self) -> &str {
        &self.id
    }

    /// Accept an arbitrary byte chunk. CR, LF and CRLF are line endings. A
    /// final event without an empty line is never dispatched. Oversized input
    /// stops the decoder; reconnect and construct a new decoder to resume.
    pub fn push(&mut self, bytes: &[u8]) -> Result<Vec<Item>, Error> {
        let mut items = Vec::new();
        for &byte in bytes {
            let trailing_lf = std::mem::take(&mut self.after_cr) && byte == b'\n';
            let boundary = std::mem::take(&mut self.after_boundary_cr);
            if boundary && !trailing_lf {
                self.bytes = 0;
            }
            self.bytes += 1;
            if self.failed || self.bytes > self.limit {
                self.failed = true;
                return Err(Error::FrameTooLarge);
            }
            if trailing_lf {
                if boundary {
                    self.bytes = 0;
                }
                continue;
            }
            if matches!(byte, b'\r' | b'\n') {
                self.after_cr = byte == b'\r';
                if self.end_line(&mut items) {
                    if self.after_cr {
                        self.after_boundary_cr = true;
                    } else {
                        self.bytes = 0;
                    }
                }
            } else {
                self.line.push(byte);
            }
        }
        Ok(items)
    }

    fn end_line(&mut self, items: &mut Vec<Item>) -> bool {
        let line = if std::mem::take(&mut self.first_line) {
            self.line
                .strip_prefix(b"\xef\xbb\xbf")
                .unwrap_or(&self.line)
        } else {
            &self.line
        };
        let boundary = line.is_empty();
        if boundary {
            if let Some(id) = self.pending_id.take() {
                self.id = id;
            }
            let event = std::mem::take(&mut self.event);
            if !self.data.is_empty() {
                self.data.pop(); // The last field's implicit newline is not sent to the client.
                items.push(Item::Event(Event {
                    event: if event.is_empty() {
                        "message".into()
                    } else {
                        event
                    },
                    id: Arc::clone(&self.id),
                    data: std::mem::take(&mut self.data),
                }));
            }
        } else {
            let text = String::from_utf8_lossy(line);
            let (field, value) = text
                .split_once(':')
                .map_or((text.as_ref(), ""), |(field, value)| {
                    (field, value.strip_prefix(' ').unwrap_or(value))
                });
            match field {
                "" => items.push(Item::Comment(value.into())),
                "event" => self.event = value.into(),
                "data" => {
                    self.data.push_str(value);
                    self.data.push('\n');
                }
                "id" if !value.contains('\0') => self.pending_id = Some(value.into()),
                "retry" if value.bytes().all(|b| b.is_ascii_digit()) => {
                    if let Ok(retry) = value.parse() {
                        items.push(Item::Retry(retry));
                    }
                }
                _ => (),
            }
        }
        self.line.clear();
        boundary
    }
}
