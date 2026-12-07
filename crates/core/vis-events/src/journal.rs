use crate::{Event, Fields};
use serde_json::{Value, json};
use std::{fmt, future::Future, pin::Pin};
use vis_codec::wire::canonical_json_str;

pub const RESERVATION_COUNT: u64 = 100_000;
pub const MAX_JOURNAL_BYTES: u64 = 16 * 1024 * 1024;
pub const WRITER_CAPACITY: usize = 4096;
pub const WRITE_TIMEOUT_MS: u64 = 5000;

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct JournalError(pub String);

impl fmt::Display for JournalError {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.write_str(&self.0)
    }
}

impl std::error::Error for JournalError {}

pub type JournalFuture<'a, T> = Pin<Box<dyn Future<Output = Result<T, JournalError>> + 'a>>;

pub type JournalReceipt = JournalFuture<'static, bool>;

/// The host serializes reserve, fan-out and queue admission for a session.
/// Wait for a write receipt after releasing the session lock.
pub trait Journal {
    fn high_water<'a>(&'a self, sid: &'a str) -> JournalFuture<'a, u64>;
    fn reserve<'a>(&'a self, sid: &'a str, previous: u64) -> JournalFuture<'a, u64>;
    /// A transient write can drop on a full queue. The receipt confirms close, not fsync.
    fn submit(&self, event: Event, stored: bool) -> JournalFuture<'_, Option<JournalReceipt>>;
    fn append(&self, event: Event, stored: bool) -> JournalFuture<'_, bool> {
        let admitted = self.submit(event, stored);
        Box::pin(async move {
            match admitted.await? {
                Some(receipt) => receipt.await,
                None => Ok(false),
            }
        })
    }
    /// Read complete rows as one generation. See `JournalSnapshot::after`.
    fn read<'a>(&'a self, sid: &'a str) -> JournalFuture<'a, JournalSnapshot>;
}

#[derive(Clone, Debug, PartialEq)]
pub struct JournalRecord {
    pub event: Event,
    pub producer: Option<String>,
    pub pid: Option<i64>,
    pub stored: bool,
}

impl JournalRecord {
    pub fn from_line(line: &[u8]) -> Option<Self> {
        let mut wire = serde_json::from_slice::<Fields>(line).ok()?;
        let producer = wire
            .shift_remove("_producer")
            .and_then(|v| v.as_str().map(str::to_owned));
        let pid = wire.shift_remove("_pid").and_then(|v| v.as_i64());
        let stored = !matches!(
            wire.shift_remove("_store"),
            None | Some(Value::Bool(false) | Value::Null)
        );
        // A crash-recovery terminal has no sequence or time until delivery.
        if wire.get("type").and_then(Value::as_str) == Some("turn.failed")
            && wire.get("status").and_then(Value::as_str) == Some("interrupted")
        {
            wire.entry("seq").or_insert(json!(0));
            wire.entry("ts").or_insert(json!(0));
        }
        Some(Self {
            event: Event::from_wire(Value::Object(wire))?,
            producer,
            pid,
            stored,
        })
    }

    pub fn encode(event: &Event, producer: &str, pid: i64, stored: bool) -> Vec<u8> {
        let mut wire = event.as_wire().as_object().cloned().unwrap_or_default();
        wire.insert("_producer".into(), json!(producer));
        wire.insert("_pid".into(), json!(pid));
        wire.insert("_store".into(), json!(stored));
        crate::event::hash_map_order(&mut wire);
        let mut row = canonical_json_str(&Value::Object(wire)).into_bytes();
        row.push(b'\n');
        row
    }
}

#[derive(Clone, Debug, Default)]
pub struct JournalCursor {
    identity: Option<(u64, u64)>,
    head: Vec<u8>,
    complete: usize,
}

#[derive(Debug, Default)]
pub struct JournalSnapshot {
    identity: Option<(u64, u64)>,
    bytes: Vec<u8>,
}

impl JournalSnapshot {
    /// `identity` is an opaque pair for file replacement detection.
    pub fn new(identity: Option<(u64, u64)>, mut bytes: Vec<u8>) -> Self {
        bytes.truncate(bytes.iter().rposition(|b| *b == b'\n').map_or(0, |i| i + 1));
        Self { identity, bytes }
    }

    pub fn high_water(&self) -> u64 {
        self.bytes
            .split(|b| *b == b'\n')
            .filter_map(|row| serde_json::from_slice::<Value>(row).ok())
            .filter_map(|row| row["seq"].as_u64())
            .max()
            .unwrap_or(0)
    }

    /// Return records after the last complete line, or from the new generation
    /// if the journal rotated. Bad lines, self-originated records and rows with
    /// the wrong session ID cannot reach the local event hub.
    pub fn after(
        &self,
        cursor: &mut JournalCursor,
        sid: &str,
        producer: &str,
    ) -> Vec<JournalRecord> {
        self.scan(cursor, sid, Some(producer))
    }

    /// Include local rows when deciding whether a turn already has a terminal.
    pub fn after_all(&self, cursor: &mut JournalCursor, sid: &str) -> Vec<JournalRecord> {
        self.scan(cursor, sid, None)
    }

    fn scan(
        &self,
        cursor: &mut JournalCursor,
        sid: &str,
        skip: Option<&str>,
    ) -> Vec<JournalRecord> {
        let head = self.bytes.split(|b| *b == b'\n').next().unwrap_or_default();
        let same_head = !cursor.head.is_empty() && cursor.head == head;
        let start = if cursor.identity == self.identity
            && cursor.head == head
            && cursor.complete <= self.bytes.len()
        {
            cursor.complete
        } else if same_head && cursor.complete > 0 {
            head.len() + 1
        } else {
            0
        };
        let records = self
            .bytes
            .get(start..)
            .unwrap_or_default()
            .split(|b| *b == b'\n')
            .filter_map(JournalRecord::from_line)
            .filter(|row| {
                row.event.sid() == sid
                    && skip.is_none_or(|producer| row.producer.as_deref() != Some(producer))
            })
            .collect();
        cursor.identity = self.identity;
        cursor.head.clear();
        cursor.head.extend_from_slice(head);
        cursor.complete = self.bytes.len();
        records
    }
}
