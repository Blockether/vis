//! Pull bytes from one session feed in gateway tasks.

use crate::host::extensions::package::gateway_call::{SdkHeaders, given, shaped};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::{
    future::poll_fn,
    sync::Arc,
    task::{Context, Poll, Waker},
    time::Duration,
};
use tokio::time::{Instant, sleep_until, timeout};
use vis_codec::lock::Lock;
use vis_contract::{base64::base64_encode, open::fields_of, worker::CallId};
use vis_gateway_core::{
    events::{ByteStream, ExtensionSession},
    ports::BoxFuture,
};
use vis_tools::worker::HostResult;

const MAX_STREAMS: usize = 4;
const MAX_CHUNK: usize = 8192;
const MAX_ID: u64 = (1 << 53) - 1;
const READ: Duration = Duration::from_millis(250);
const OPEN: Duration = Duration::from_secs(10);
const IDLE: Duration = Duration::from_secs(60);

#[derive(Clone, Copy)]
pub(super) enum Door {
    Open,
    Read,
    Close,
}

impl Door {
    pub(super) fn named(name: &str) -> Option<Self> {
        Some(match name {
            "gateway-stream-open" => Self::Open,
            "gateway-stream-read" => Self::Read,
            "gateway-stream-close" => Self::Close,
            _ => return None,
        })
    }

    fn invalid(self) -> HostResult {
        fault(
            "service-error",
            match self {
                Self::Open => "Invalid payload for Vis extension service gateway-stream-open.",
                Self::Read => "Invalid payload for Vis extension service gateway-stream-read.",
                Self::Close => "Invalid payload for Vis extension service gateway-stream-close.",
            },
        )
    }
}

/// The payload of `gateway-stream-open_service` in `extension-host.json`.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Opening {
    #[serde(default)]
    cursor: u64,
    #[serde(default, rename = "replay", deserialize_with = "given")]
    _replay: Option<Replay>,
}

#[derive(Deserialize)]
#[serde(rename_all = "snake_case")]
enum Replay {
    Full,
}

/// The payload of the services that read and close a stream.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct StreamRef {
    stream: u64,
}

/// `gateway_stream_open_result` in `runtime-protocol.json`.
#[derive(Serialize)]
struct Opened {
    stream: u64,
    status: u16,
    headers: SdkHeaders,
}

/// `gateway_stream_read_result` in `runtime-protocol.json`.
#[derive(Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
enum Read {
    /// The next bytes in base64.
    Chunk {
        data: String,
    },
    Pending,
    End,
    Error {
        error: Fault,
    },
}

#[derive(Serialize)]
struct Fault {
    code: &'static str,
    message: &'static str,
}

/// The error data of a refused stream call. The worker reads its code.
#[derive(Serialize)]
struct Refusal<'a> {
    #[serde(rename = "type")]
    kind: &'a str,
}

fn fault(code: &str, message: &str) -> HostResult {
    HostResult::Error {
        error: message.into(),
        error_data: Some(fields_of(Refusal { kind: code })),
    }
}

fn unavailable() -> HostResult {
    fault(
        "stream-unavailable",
        "The stream is not available in this call.",
    )
}

fn terminal(code: &'static str, message: &'static str) -> Read {
    let error = Fault { code, message };
    Read::Error { error }
}

#[cfg(test)]
type ScriptRead = Poll<Option<Result<Vec<u8>, ()>>>;

enum Source {
    Events(ByteStream),
    ErrorBody(Option<Vec<u8>>),
    #[cfg(test)]
    Script(std::collections::VecDeque<ScriptRead>),
}

impl Source {
    fn poll(&mut self, cx: &mut Context<'_>) -> Poll<Option<Result<Vec<u8>, ()>>> {
        match self {
            Self::Events(stream) => stream.as_mut().poll_next(cx).map(|item| item.map(Ok)),
            Self::ErrorBody(bytes) => Poll::Ready(bytes.take().map(Ok)),
            #[cfg(test)]
            Self::Script(items) => items.pop_front().unwrap_or(Poll::Pending),
        }
    }
}

struct Row {
    id: u64,
    owner: CallId,
    source: Option<Source>,
    waiter: Option<Waker>,
    idle_timer: Option<tokio::task::AbortHandle>,
    reading: bool,
    last_demand: Instant,
    silent_since: Option<Instant>,
    frame: Vec<u8>,
    offset: usize,
}

impl Drop for Row {
    fn drop(&mut self) {
        if let Some(timer) = self.idle_timer.take() {
            timer.abort();
        }
        if let Some(waiter) = self.waiter.take() {
            waiter.wake();
        }
    }
}

impl Row {
    fn poll_chunk(&mut self, cx: &mut Context<'_>) -> Poll<Option<Result<Read, ()>>> {
        if self.offset == self.frame.len() {
            // read() admits a row only after its source is set.
            let Some(source) = self.source.as_mut() else {
                return Poll::Ready(None);
            };
            loop {
                match source.poll(cx) {
                    Poll::Ready(Some(Ok(bytes))) if bytes.is_empty() => continue,
                    Poll::Ready(Some(Ok(bytes))) => {
                        self.frame = bytes;
                        self.offset = 0;
                        break;
                    }
                    Poll::Ready(Some(Err(()))) => return Poll::Ready(Some(Err(()))),
                    Poll::Ready(None) => return Poll::Ready(None),
                    Poll::Pending => {
                        self.waiter = Some(cx.waker().clone());
                        return Poll::Pending;
                    }
                }
            }
        }
        // Keep only the unread part of the one source frame already handed to us.
        let end = (self.offset + MAX_CHUNK).min(self.frame.len());
        let data = base64_encode(self.frame.get(self.offset..end).unwrap_or_default());
        self.offset = end;
        if end == self.frame.len() {
            self.frame = Vec::new();
            self.offset = 0;
        }
        Poll::Ready(Some(Ok(Read::Chunk { data })))
    }
}

#[derive(Default)]
struct Table {
    next: u64,
    rows: Vec<Row>,
}

impl Table {
    fn row(&mut self, id: u64) -> Option<&mut Row> {
        self.rows.iter_mut().find(|row| row.id == id)
    }

    fn remove(&mut self, id: u64) {
        if let Some(index) = self.rows.iter().position(|row| row.id == id) {
            self.rows.swap_remove(index);
        }
    }
}

#[derive(Clone, Default)]
pub(super) struct Streams(Arc<Lock<Table>>);

/// Release a reservation if an open is interrupted before it can reply.
struct Reservation<'a> {
    table: &'a Streams,
    id: u64,
    keep: bool,
}

impl Drop for Reservation<'_> {
    fn drop(&mut self) {
        if !self.keep {
            self.table.0.lock().remove(self.id);
        }
    }
}

impl Streams {
    pub(super) async fn call(
        &self,
        scope: ExtensionSession<'_>,
        call: CallId,
        door: Door,
        payload: Value,
        current: &(dyn Fn() -> bool + Send + Sync),
    ) -> HostResult {
        self.command(call, door, payload, current, |cursor| async move {
            match scope.stream(cursor).await {
                Ok(stream) => (200, "text/event-stream", Source::Events(stream)),
                Err(error) => (
                    error.status,
                    "application/json",
                    Source::ErrorBody(Some(error.envelope().to_string().into_bytes())),
                ),
            }
        })
        .await
    }

    async fn command<F: Future<Output = (u16, &'static str, Source)>>(
        &self,
        call: CallId,
        door: Door,
        payload: Value,
        current: &(dyn Fn() -> bool + Send + Sync),
        source: impl FnOnce(i64) -> F,
    ) -> HostResult {
        if matches!(door, Door::Open) {
            let opening = shaped(payload).filter(|row: &Opening| row.cursor <= MAX_ID);
            let Some(opening) = opening else {
                return door.invalid();
            };
            return self
                .open(call, current, source(opening.cursor as i64))
                .await;
        }
        let row = shaped(payload).filter(|row: &StreamRef| (1..=MAX_ID).contains(&row.stream));
        let Some(StreamRef { stream: id }) = row else {
            return door.invalid();
        };
        if matches!(door, Door::Read) {
            return self.read(call, id).await;
        }
        let mut table = self.0.lock();
        if table.row(id).is_some_and(|row| row.owner == call) {
            table.remove(id);
        }
        HostResult::value(())
    }

    async fn open(
        &self,
        owner: CallId,
        current: &(dyn Fn() -> bool + Send + Sync),
        source: impl Future<Output = (u16, &'static str, Source)>,
    ) -> HostResult {
        let id = {
            let mut table = self.0.lock();
            // A call ends before its rows are closed. A row added after that would stay.
            if !current() {
                return unavailable();
            }
            if table.rows.len() >= MAX_STREAMS || table.next == MAX_ID {
                return fault(
                    "stream-limit",
                    "Open no more than four streams on this connection.",
                );
            }
            table.next += 1;
            let id = table.next;
            table.rows.push(Row {
                id,
                owner,
                source: None,
                waiter: None,
                idle_timer: None,
                reading: false,
                last_demand: Instant::now(),
                silent_since: None,
                frame: Vec::new(),
                offset: 0,
            });
            id
        };
        let mut reservation = Reservation {
            table: self,
            id,
            keep: false,
        };
        let Ok((status, mime, source)) = timeout(OPEN, source).await else {
            return fault("service-error", "The source stream did not open in time.");
        };
        {
            let weak = Arc::downgrade(&self.0);
            let mut table = self.0.lock();
            let Some(row) = table.row(id) else {
                return unavailable();
            };
            row.source = Some(source);
            row.last_demand = Instant::now();
            let mut until = row.last_demand + IDLE;
            let work: BoxFuture<'static, ()> = Box::pin(async move {
                loop {
                    sleep_until(until).await;
                    let Some(table) = weak.upgrade() else { break };
                    let mut table = table.lock();
                    let Some(row) = table.row(id) else { break };
                    until = row.last_demand + IDLE;
                    if until <= Instant::now() {
                        row.idle_timer.take();
                        table.remove(id);
                        break;
                    }
                }
            });
            row.idle_timer = Some(tokio::spawn(work).abort_handle());
        }
        reservation.keep = true;
        HostResult::value(Opened {
            stream: id,
            status,
            headers: SdkHeaders {
                content_type: mime,
                cache_control: Some("no-cache"),
            },
        })
    }

    async fn read(&self, call: CallId, id: u64) -> HostResult {
        let deadline = {
            let mut table = self.0.lock();
            let Some(row) = table
                .row(id)
                .filter(|row| row.owner == call && !row.reading && row.source.is_some())
            else {
                return unavailable();
            };
            row.reading = true;
            row.last_demand = Instant::now();
            *row.silent_since.get_or_insert(row.last_demand) + IDLE
        };
        let result = tokio::time::timeout_at(
            deadline.min(Instant::now() + READ),
            poll_fn(|cx| {
                let mut table = self.0.lock();
                match table.row(id) {
                    Some(row) => row.poll_chunk(cx).map(Some),
                    None => Poll::Ready(None),
                }
            }),
        )
        .await;
        let mut table = self.0.lock();
        let Some(row) = table.row(id) else {
            return unavailable();
        };
        row.reading = false;
        row.waiter = None;
        let response = match result {
            Ok(Some(Some(Ok(chunk)))) => {
                row.silent_since = None;
                return HostResult::value(chunk);
            }
            Ok(Some(Some(Err(())))) => terminal("stream-io", "The source stream failed."),
            Ok(Some(None)) => Read::End,
            Ok(None) => return unavailable(),
            Err(_) if Instant::now() < deadline => return HostResult::value(Read::Pending),
            Err(_) => terminal("stream-idle", "The stream stopped sending bytes."),
        };
        table.remove(id);
        HostResult::value(response)
    }

    pub(super) fn close_call(&self, owner: Option<&CallId>) {
        self.0
            .lock()
            .rows
            .retain(|row| owner.is_some_and(|call| *call != row.owner));
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    use std::collections::VecDeque;
    use vis_contract::{
        base64::base64_decode,
        worker::{Capabilities, GATEWAY_STREAM, Operation, Reply, Request},
    };

    fn bytes(data: &Value) -> Vec<u8> {
        base64_decode(data.as_str().unwrap()).unwrap()
    }

    async fn dispatch(streams: &Streams, request: &Value) -> Value {
        let Request {
            id,
            op:
                Operation::HostCall {
                    call,
                    service,
                    payload,
                    ..
                },
        } = serde_json::from_value(request.clone()).unwrap()
        else {
            panic!("expected a host call");
        };
        let expected_cursor = payload["cursor"].as_i64().unwrap_or_default();
        let result = streams
            .command(
                call,
                Door::named(&service).unwrap(),
                payload,
                &|| true,
                |cursor| async move {
                    assert_eq!(cursor, expected_cursor);
                    (200, "text/event-stream", Source::Script(VecDeque::new()))
                },
            )
            .await;
        match result {
            HostResult::Value { value } => json!({"id":id,"value":value.json()}),
            HostResult::Error {
                error, error_data, ..
            } => json!({"id":id,"error":{"code":error_data.unwrap()["type"],"message":error}}),
        }
    }

    fn supply(streams: &Streams, item: Option<Result<Vec<u8>, ()>>) {
        let mut table = streams.0.lock();
        let Source::Script(items) = table.row(1).unwrap().source.as_mut().unwrap() else {
            panic!("expected script")
        };
        items.push_back(Poll::Ready(item));
    }

    #[tokio::test]
    async fn gateway_stream_fixture() {
        replay_fixture().await;
    }

    async fn replay_fixture() {
        let fixture: Value = serde_json::from_str(include_str!(concat!(
            env!("CARGO_MANIFEST_DIR"),
            "/../../../contract/fixtures/gateway-stream.json"
        )))
        .unwrap();
        let hello: Request = serde_json::from_value(fixture["hello"]["host"].clone()).unwrap();
        let Operation::Hello(hello) = hello.op else {
            panic!("expected hello")
        };
        let Reply::Value { value, .. } =
            serde_json::from_value(fixture["hello"]["guest"].clone()).unwrap()
        else {
            panic!("expected capabilities")
        };
        let capacities: Capabilities = serde_json::from_value(value).unwrap();
        assert_eq!(hello.limits["gateway_stream"], true);
        assert!(capacities.supports(GATEWAY_STREAM));
        for (case, rows) in fixture["exchanges"].as_object().unwrap() {
            let streams = Streams::default();
            let mut rows = rows.as_array().unwrap().iter();
            while let Some(row) = rows.next() {
                let expected = &row["host"];
                match expected["value"]["kind"].as_str() {
                    Some("chunk") => supply(&streams, Some(Ok(bytes(&expected["value"]["data"])))),
                    Some("end") => supply(&streams, None),
                    Some("error") => supply(&streams, Some(Err(()))),
                    _ => (),
                }
                if expected["op"] == "cancel" {
                    let Request {
                        id,
                        op: Operation::Cancel { call, .. },
                    } = serde_json::from_value(expected.clone()).unwrap()
                    else {
                        panic!("expected cancel")
                    };
                    let mut read = std::pin::pin!(dispatch(&streams, &row["guest"]));
                    poll_fn(|cx| {
                        assert!(read.as_mut().poll(cx).is_pending());
                        Poll::Ready(())
                    })
                    .await;
                    streams.close_call(Some(&call));
                    assert!(streams.0.lock().rows.is_empty());
                    // The pump suppresses the reverse reply when it cancels this call.
                    assert_eq!(
                        &rows.next().unwrap()["guest"],
                        &json!({"id":id,"value":null})
                    );
                } else {
                    let reply: Reply = serde_json::from_value(expected.clone()).unwrap();
                    assert_eq!(
                        dispatch(&streams, &row["guest"]).await,
                        serde_json::to_value(reply).unwrap(),
                        "{case}"
                    );
                }
            }
        }
        let invalid = &fixture["invalid_chunk"];
        chunk_bound(
            invalid["repeat_byte"].as_u64().unwrap() as u8,
            invalid["decoded_size"].as_u64().unwrap() as usize,
        )
        .await;
    }

    #[tokio::test]
    async fn an_ended_call_leaves_no_stream() {
        let streams = Streams::default();
        let call = CallId("ended".into());
        let reply = streams.open(call, &|| false, std::future::pending()).await;
        assert!(matches!(reply, HostResult::Error { .. }));
        assert!(streams.0.lock().rows.is_empty());
    }

    async fn chunk_bound(byte: u8, len: usize) {
        let owner = CallId("owner".into());
        let streams = Streams::default();
        let bytes = vec![byte; len];
        let opened = streams
            .open(owner.clone(), &|| true, async {
                let script = [Poll::Ready(Some(Ok(bytes)))].into();
                (200, "text/event-stream", Source::Script(script))
            })
            .await;
        let HostResult::Value { value } = opened else {
            panic!("expected an open")
        };
        assert_eq!(
            value.json(),
            json!({"stream":1,"status":200,"headers":{"content-type":"text/event-stream","cache-control":"no-cache"}})
        );
        for length in [MAX_CHUNK, len - MAX_CHUNK] {
            let HostResult::Value { value } = streams.read(owner.clone(), 1).await else {
                panic!("expected chunk")
            };
            let value = value.json();
            assert_eq!(value["kind"], "chunk");
            assert_eq!(self::bytes(&value["data"]), vec![byte; length]);
        }
        streams.close_call(Some(&owner));
        let HostResult::Error { error, .. } = streams.read(owner, 1).await else {
            panic!("expected a refusal")
        };
        let HostResult::Error {
            error: expected, ..
        } = unavailable()
        else {
            unreachable!()
        };
        assert_eq!(error, expected);
    }

    #[tokio::test]
    async fn gateway_stream_limits_and_reserved_slots() {
        check_limits().await;
    }

    async fn check_limits() {
        chunk_bound(b'a', MAX_CHUNK + 1).await;
        let streams = Streams::default();
        let call = CallId("first".into());
        let mut pending =
            std::pin::pin!(streams.open(call.clone(), &|| true, std::future::pending()));
        poll_fn(|cx| {
            assert!(pending.as_mut().poll(cx).is_pending());
            Poll::Ready(())
        })
        .await;
        for _ in 1..MAX_STREAMS {
            assert!(matches!(
                streams
                    .open(call.clone(), &|| true, async {
                        (200, "text/event-stream", Source::Script(VecDeque::new()))
                    })
                    .await,
                HostResult::Value { .. }
            ));
        }
        assert!(matches!(
            streams
                .open(call.clone(), &|| true, std::future::pending())
                .await,
            HostResult::Error { .. }
        ));
        streams.close_call(Some(&call));
        assert!(streams.0.lock().rows.is_empty());
        let HostResult::Value { value } = streams
            .open(call, &|| true, async {
                (200, "text/event-stream", Source::Script(VecDeque::new()))
            })
            .await
        else {
            panic!("expected an open")
        };
        assert_eq!(value.json()["stream"], MAX_STREAMS + 1);
    }
}
