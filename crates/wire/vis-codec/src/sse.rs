//! Gateway SSE frames and an incremental EventSource parser.

use serde::Serialize;
use std::{
    fmt,
    io::{self, Write},
    sync::Arc,
};

mod limits_gen;

pub use limits_gen::MAX_FRAME_BYTES;
pub const HEARTBEAT_MS: u64 = 15_000;
pub const HEARTBEAT: &str = ": ping\n\n";
pub const HEADERS: [(&str, &str); 3] = [
    ("Content-Type", "text/event-stream"),
    ("Cache-Control", "no-cache, no-transform"),
    ("X-Accel-Buffering", "no"),
];

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Error {
    FrameTooLarge,
}

impl fmt::Display for Error {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::FrameTooLarge => out.write_str("SSE frame exceeds its byte limit"),
        }
    }
}
impl std::error::Error for Error {}

#[derive(Default)]
struct Bounded(Vec<u8>);

impl Write for Bounded {
    fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
        if self.0.len().saturating_add(bytes.len()) > MAX_FRAME_BYTES {
            return Err(io::ErrorKind::FileTooLarge.into());
        }
        self.0.extend_from_slice(bytes);
        Ok(bytes.len())
    }
    fn flush(&mut self) -> io::Result<()> {
        Ok(())
    }
}

/// Encode one event with `body` as its JSON. The limit includes the id, the name and the final
/// empty line, before compression.
pub fn encode_json(
    event: &str,
    id: Option<u64>,
    body: &(impl Serialize + ?Sized),
) -> Result<Vec<u8>, Error> {
    let write = || -> io::Result<Vec<u8>> {
        let mut out = Bounded::default();
        if let Some(id) = id {
            writeln!(out, "id: {id}")?;
        }
        write!(out, "event: {event}\ndata: ")?;
        serde_json::to_writer(&mut out, body)?;
        out.write_all(b"\n\n")?;
        Ok(out.0)
    };
    write().map_err(|_| Error::FrameTooLarge)
}

/// Render current job state. If it does not fit, emit its id and repair flag,
/// or only the repair flag if the id is also too large.
pub fn encode_job_frame(
    event: &str,
    id: Option<&str>,
    job: &(impl Serialize + ?Sized),
) -> Result<Vec<u8>, Error> {
    #[derive(Serialize)]
    struct Marker<'a> {
        #[serde(skip_serializing_if = "Option::is_none")]
        id: Option<&'a str>,
        is_elided: bool,
    }
    let marker = |id| {
        let is_elided = true;
        encode_json(event, None, &Marker { id, is_elided })
    };
    encode_json(event, None, job)
        .or_else(|_| marker(id))
        .or_else(|_| marker(None))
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
