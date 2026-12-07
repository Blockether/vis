use crate::{
    ports::BrowserClock,
    sqlite::{SqliteStore, statement},
};
use futures_util::lock::Mutex;
use serde_json::{Value, json};
use std::{
    cell::RefCell,
    collections::HashMap,
    rc::{Rc, Weak},
};
use vis_core::{
    ApiError,
    ports::{Clock, LocalBoxFuture},
    services::{ApiFuture, Events},
    store::{SessionFacts, Store},
};
use vis_events::{
    Event, Fields, FleetStatus, Hub, Kind, ReadyMetadata,
    journal::{
        Journal, JournalCursor, JournalError, JournalFuture, JournalReceipt, JournalRecord,
        JournalSnapshot,
    },
};

// Keep the encoded rows below the RPC reply limit, including JSON escaping.
const WINDOW_BYTES: u64 = 2 * 1024 * 1024;
const CURSOR: &str = "SELECT head, floor FROM event_cursor WHERE sid=?1";
const ROWS: &str = "SELECT row FROM event_row WHERE sid=?1 ORDER BY seq";

#[derive(Clone, Debug)]
struct SqliteJournal(SqliteStore);

impl SqliteJournal {
    async fn call(&self, sid: &str, statements: &[Value]) -> Result<Value, JournalError> {
        self.0
            .session_sidecar(sid, statements)
            .await
            .map_err(|error| JournalError(format!("Event journal: {error:?}")))
    }

    fn rows(event: &Event, stored: bool) -> Result<[Value; 3], JournalError> {
        let row = String::from_utf8(JournalRecord::encode(event, "browser", 0, stored))
            .map_err(|error| JournalError(error.to_string()))?;
        let sid = event.sid();
        Ok([
            statement(
                "INSERT INTO event_row VALUES (?1,?2,?3)",
                json!([sid, event.seq(), row]),
            ),
            statement(
                "UPDATE event_cursor SET floor = max(floor, coalesce((SELECT max(seq) FROM (
                SELECT seq, sum(length(CAST(row AS BLOB))) OVER (ORDER BY seq DESC) AS bytes
                FROM event_row WHERE sid=?1) WHERE bytes > ?2), 0)) WHERE sid=?1",
                json!([sid, WINDOW_BYTES]),
            ),
            statement(
                "DELETE FROM event_row WHERE sid=?1 AND seq <= (SELECT floor FROM event_cursor WHERE sid=?1)",
                json!([sid]),
            ),
        ])
    }

    async fn snapshot(&self, sid: &str) -> Result<(u64, JournalSnapshot), JournalError> {
        let result = self
            .call(
                sid,
                &[
                    statement(CURSOR, json!([sid])),
                    statement(ROWS, json!([sid])),
                ],
            )
            .await?;
        let floor = result[0][0]["floor"].as_u64().unwrap_or(0);
        let mut bytes = Vec::new();
        for row in result[1].as_array().into_iter().flatten() {
            if let Some(line) = row["row"].as_str() {
                bytes.extend_from_slice(line.as_bytes());
            }
        }
        Ok((floor, JournalSnapshot::new(None, bytes)))
    }
}

impl Journal for SqliteJournal {
    fn high_water<'a>(&'a self, sid: &'a str) -> JournalFuture<'a, u64> {
        Box::pin(async move {
            let result = self.call(sid, &[statement(CURSOR, json!([sid]))]).await?;
            Ok(result[0][0]["head"].as_u64().unwrap_or(0))
        })
    }

    fn reserve<'a>(&'a self, sid: &'a str, previous: u64) -> JournalFuture<'a, u64> {
        Box::pin(async move {
            if previous >= (1 << 53) - 1 {
                return Err(JournalError("Event sequence exhausted".into()));
            }
            let result = self
                .call(
                    sid,
                    &[statement(
                        "INSERT INTO event_cursor VALUES (?1, ?2 + 1, 0) ON CONFLICT(sid) DO UPDATE
                 SET head = max(head, ?2) + 1 WHERE head < 9007199254740991 RETURNING head",
                        json!([sid, previous]),
                    )],
                )
                .await?;
            result[0][0]["head"]
                .as_u64()
                .ok_or_else(|| JournalError("Event sequence exhausted".into()))
        })
    }

    fn submit(&self, event: Event, stored: bool) -> JournalFuture<'_, Option<JournalReceipt>> {
        Box::pin(async move {
            self.call(event.sid(), &Self::rows(&event, stored)?).await?;
            Ok(Some(Box::pin(async { Ok(true) }) as JournalReceipt))
        })
    }

    fn read<'a>(&'a self, sid: &'a str) -> JournalFuture<'a, JournalSnapshot> {
        Box::pin(async move { self.snapshot(sid).await.map(|(_, snapshot)| snapshot) })
    }
}

/// The browser Hub and its durable journal, shared by routes and turn producers.
#[derive(Debug)]
pub struct BrowserEvents {
    hub: Hub,
    journal: SqliteJournal,
    locks: RefCell<HashMap<String, Weak<Mutex<()>>>>,
    #[cfg(feature = "browser-turns")]
    turns: RefCell<TurnMetrics>,
    #[cfg(feature = "browser-turns")]
    turn_host: RefCell<Weak<crate::turns::BrowserTurnHost>>,
}

#[cfg(feature = "browser-turns")]
#[derive(Debug, Default)]
struct TurnUsage {
    turns: u64,
    tokens_input: i64,
    tokens_output: i64,
    cost_total: f64,
}

#[cfg(feature = "browser-turns")]
impl TurnUsage {
    fn add(&mut self, row: &Value) {
        self.turns += 1;
        self.tokens_input += row["input_tokens"].as_i64().unwrap_or_default();
        self.tokens_output += row["output_tokens"].as_i64().unwrap_or_default();
        self.cost_total += row["total_cost_usd"].as_f64().unwrap_or_default();
    }
}

#[cfg(feature = "browser-turns")]
#[derive(Debug, Default)]
struct TurnMetrics {
    total: TurnUsage,
    per_session: HashMap<String, TurnUsage>,
    failed: u64,
    duration_ms: i64,
}

impl BrowserEvents {
    pub fn new(store: SqliteStore) -> Self {
        Self {
            hub: Hub::default(),
            journal: SqliteJournal(store),
            locks: RefCell::default(),
            #[cfg(feature = "browser-turns")]
            turns: RefCell::default(),
            #[cfg(feature = "browser-turns")]
            turn_host: RefCell::default(),
        }
    }

    #[cfg(feature = "browser-turns")]
    pub(crate) fn attach_turns(&self, host: &Rc<crate::turns::BrowserTurnHost>) {
        self.turn_host.replace(Rc::downgrade(host));
    }

    #[cfg(feature = "browser-turns")]
    pub(crate) fn record_turn(&self, sid: &str, row: &Value) {
        let mut turns = self.turns.borrow_mut();
        turns.total.add(row);
        turns.per_session.entry(sid.into()).or_default().add(row);
        turns.failed += u64::from(matches!(
            row["status"].as_str(),
            Some("error" | "interrupted")
        ));
        turns.duration_ms += row["duration_ms"].as_i64().unwrap_or_default();
    }

    fn lock(&self, sid: &str) -> Rc<Mutex<()>> {
        let mut locks = self.locks.borrow_mut();
        locks.retain(|_, lock| lock.strong_count() != 0);
        if let Some(lock) = locks.get(sid).and_then(Weak::upgrade) {
            return lock;
        }
        let lock = Rc::new(Mutex::new(()));
        locks.insert(sid.into(), Rc::downgrade(&lock));
        lock
    }

    async fn clear_parked_step(&self, sid: &str) -> Result<(), ApiError> {
        let Some(turn) = self.hub.current_turn(sid) else {
            return Ok(());
        };
        let Some(start) = self.hub.turn_start_seq(sid, &turn) else {
            return Ok(());
        };
        // Browser bookmarks have no process owner. Native checkpoints also
        // mark the publisher that has stopped, without clearing a live owner.
        let rows = self.journal.0.queries(&[statement(
            "WITH bookmark AS (
                SELECT owner_pid, json_extract(vis_doc(payload), '$.value') AS doc
                FROM gateway_pending_turn WHERE session_id=?1 AND turn_id=?2 AND kind='parked'
            ) SELECT 1 AS parked FROM bookmark WHERE
                (owner_pid IS NULL AND json_valid(doc) AND json_extract(doc, '$.format')='browser-text-park-1')
                OR (CASE WHEN json_valid(doc) THEN
                    json_extract(doc, '$.publisher_parked')=1 OR
                    json_extract(doc, '$.value.object.\"publisher-parked?\"')=1 ELSE 0 END)",
            json!([sid, turn]),
        )]).await?;
        if rows[0][0]["parked"] == 1 {
            self.hub.park_attach_turn(sid, &turn, start);
        }
        Ok(())
    }

    async fn hydrate(&self, sid: &str) -> Result<(), JournalError> {
        if self.hub.head(sid).is_some() {
            return Ok(());
        }
        let (floor, snapshot) = self.journal.snapshot(sid).await?;
        self.hub.ensure_session(sid, floor);
        for record in snapshot.after_all(&mut JournalCursor::default(), sid) {
            let seq = record.event.seq();
            self.hub
                .ingest(record.event, record.stored, Some(seq))
                .map_err(sequence)?;
        }
        Ok(())
    }

    pub async fn publish(
        &self,
        sid: &str,
        kind: Kind,
        fields: Fields,
        stored: bool,
    ) -> Result<(), JournalError> {
        self.publish_with(sid, stored, |seq, ts| {
            Event::new(kind, sid, seq, ts, fields)
        })
        .await
    }

    // Boot has not opened the routes. Keep the reservation and row in one commit.
    #[cfg(feature = "browser-turns")]
    pub(crate) async fn interrupt_orphan(&self, sid: &str, tid: &str) -> Result<(), JournalError> {
        let lock = self.lock(sid);
        let _guard = lock.lock().await;
        let rows = self.journal.call(sid, &[
            statement(CURSOR, json!([sid])),
            statement("SELECT 1 FROM event_row WHERE sid=?1 AND json_extract(row,'$.turn_id')=?2
                AND json_extract(row,'$.type') IN ('turn.failed','turn.completed','turn.cancelled') LIMIT 1", json!([sid, tid])),
        ]).await?;
        if !rows[1][0].is_null() {
            return Ok(());
        }
        let head = rows[0][0]["head"].as_u64().unwrap_or(0);
        if head >= (1 << 53) - 1 {
            return Err(JournalError("Event sequence exhausted".into()));
        }
        let seq = head + 1;
        let event = Event::new(
            Kind::TurnFailed,
            sid,
            seq,
            BrowserClock.wall_ms(),
            serde_json::Map::from_iter([
                ("turn_id".into(), json!(tid)),
                ("status".into(), json!("interrupted")),
                (
                    "error".into(),
                    json!("gateway producer exited before the turn finished"),
                ),
            ]),
        );
        let mut writes = vec![statement(
            "INSERT INTO event_cursor VALUES (?1, ?2, 0)
            ON CONFLICT(sid) DO UPDATE SET head=excluded.head",
            json!([sid, seq]),
        )];
        writes.extend(SqliteJournal::rows(&event, true)?);
        self.journal.call(sid, &writes).await?;
        Ok(())
    }

    #[cfg(feature = "browser-turns")]
    pub(crate) async fn publish_parse(
        &self,
        sid: &str,
        fields: Fields,
    ) -> Result<(), JournalError> {
        self.publish_with(sid, true, |seq, ts| {
            Event::response_parse(sid, seq, ts, fields)
        })
        .await
    }

    async fn publish_with(
        &self,
        sid: &str,
        stored: bool,
        make: impl FnOnce(u64, u64) -> Event,
    ) -> Result<(), JournalError> {
        let lock = self.lock(sid);
        let _guard = lock.lock().await;
        self.hydrate(sid).await?;
        let seq = self
            .journal
            .reserve(sid, self.hub.head(sid).unwrap_or_default())
            .await?;
        let event = make(seq, BrowserClock.wall_ms());
        self.journal.append(event.clone(), stored).await?;
        let before = self.hub.current_turn(sid);
        self.hub.publish_reserved(event, stored).map_err(sequence)?;
        if self.hub.has_fleet_subscriber() {
            let current_turn_id = self.hub.current_turn(sid);
            if before != current_turn_id {
                let status = FleetStatus {
                    is_live: current_turn_id.is_some(),
                    current_turn_id,
                    ..FleetStatus::default()
                };
                let _ = self.hub.publish_fleet(
                    Kind::SessionStatus,
                    Some(sid),
                    BrowserClock.wall_ms(),
                    status.fields(),
                );
            }
        }
        Ok(())
    }
}

fn sequence(error: vis_events::SequenceError) -> JournalError {
    JournalError(format!("Event sequence: {error:?}"))
}

impl Events for BrowserEvents {
    fn metrics(&self) -> Fields {
        let (sessions, replay) = self.hub.retention_counts();
        let rows = Fields::from_iter([
            ("sessions_tracked".into(), json!(sessions)),
            ("replay_events_retained".into(), json!(replay)),
            ("cost_total".into(), json!(0.0)),
        ]);
        #[cfg(feature = "browser-turns")]
        let rows = {
            let mut rows = rows;
            let turns = self.turns.borrow();
            let per_session = turns
                .per_session
                .iter()
                .map(|(sid, usage)| {
                    (
                        sid.clone(),
                        json!({"turns":usage.turns,"tokens_input":usage.tokens_input,
                    "tokens_output":usage.tokens_output,"cost_total":usage.cost_total}),
                    )
                })
                .collect();
            rows.extend([
                ("turns_total".into(), json!(turns.total.turns)),
                ("turns_failed".into(), json!(turns.failed)),
                ("tokens_input".into(), json!(turns.total.tokens_input)),
                ("tokens_output".into(), json!(turns.total.tokens_output)),
                ("cost_total".into(), json!(turns.total.cost_total)),
                ("duration_ms_total".into(), json!(turns.duration_ms)),
                ("per_session".into(), Value::Object(per_session)),
            ]);
            rows
        };
        rows
    }

    #[cfg(feature = "browser-turns")]
    fn queue_view<'a>(&'a self, session: &'a str) -> ApiFuture<'a, Value> {
        Box::pin(async move { Ok(crate::turns::queued(&self.journal.0, session).await?) })
    }
    fn hub(&self) -> &Hub {
        &self.hub
    }

    fn publish_view<'a>(
        &'a self,
        sid: Option<&'a str>,
        kind: Kind,
        ts: u64,
        fields: Fields,
        durable: bool,
    ) -> ApiFuture<'a, ()> {
        Box::pin(async move {
            match sid {
                // Views and Council updates cannot advance the session head
                // while a turn event holds a reserved sequence number.
                Some(sid) => {
                    self.publish_with(sid, durable, |seq, _| {
                        Event::new(kind, sid, seq, ts, fields)
                    })
                    .await
                }
                None => self
                    .hub
                    .publish_fleet(kind, None, ts, fields)
                    .map_err(sequence),
            }
            .map_err(|_| ApiError::new(500, "internal-error", "The event sequence is unavailable."))
        })
    }

    fn load_attach<'a>(&'a self, sid: &'a str) -> ApiFuture<'a, bool> {
        Box::pin(async move {
            if self.hub.attach_fenced(sid) || !self.load_session(sid).await? {
                return Ok(false);
            }
            self.clear_parked_step(sid).await?;
            if self.journal.0.session_get(sid.into()).await?.is_none() {
                self.hub.forget(sid);
                return Ok(false);
            }
            Ok(!self.hub.attach_fenced(sid))
        })
    }

    fn attach_reader(&self) -> Option<vis_events::AttachReader> {
        let journal = self.journal.clone();
        Some(Rc::new(move |read, permit| {
            // The ring already holds complete snapshot rows, not disk descriptors.
            let vis_events::AttachRead::Reference { sid, seq } = read else {
                return None;
            };
            let journal = journal.clone();
            let slot = Rc::new(RefCell::new((None, None::<std::task::Waker>)));
            let result = slot.clone();
            // Dropping the wait does not stop an OPFS call. Keep the permit
            // here until the worker replies, even if the client detaches.
            wasm_bindgen_futures::spawn_local(async move {
                let rows = if permit.cancelled() {
                    None
                } else {
                    journal.call(&sid, &[statement(
                        "SELECT row FROM event_row WHERE sid=?1 AND seq=?2 AND length(CAST(row AS BLOB))<=?3",
                        json!([sid,seq,WINDOW_BYTES]),
                    )]).await.ok()
                };
                let event = rows
                    .filter(|_| !permit.cancelled())
                    .and_then(|rows| {
                        JournalRecord::from_line(rows[0][0]["row"].as_str()?.as_bytes())
                    })
                    .map(|record| vec![record.event]);
                let waker = {
                    let mut done = result.borrow_mut();
                    done.0 = Some(event);
                    done.1.take()
                };
                if let Some(waker) = waker {
                    waker.wake();
                }
            });
            Some(Box::pin(std::future::poll_fn(move |cx| {
                let mut state = slot.borrow_mut();
                if let Some(rows) = state.0.take() {
                    std::task::Poll::Ready(rows)
                } else {
                    state.1 = Some(cx.waker().clone());
                    std::task::Poll::Pending
                }
            })))
        }))
    }

    fn load_session<'a>(&'a self, sid: &'a str) -> ApiFuture<'a, bool> {
        Box::pin(async move {
            let lock = self.lock(sid);
            let _guard = lock.lock().await;
            let Some(facts) = self.journal.0.session_get(sid.into()).await? else {
                return Ok(false);
            };
            self.hydrate(sid)
                .await
                .map_err(|_| ApiError::new(500, "internal-error", "Event journal unavailable"))?;
            self.hub.set_metadata(
                sid,
                ReadyMetadata {
                    goal: facts.session.goal.unwrap_or(Value::Null),
                    agent_name: Some("Vis".into()),
                    ..ReadyMetadata::default()
                },
            );
            Ok(true)
        })
    }

    fn created(&self, facts: &SessionFacts) {
        let mut fields = Fields::new();
        if let Some(workspace) = &facts.workspace {
            fields.insert("root".into(), json!(workspace.root));
        }
        if let Some(id) = &facts.session.project_id {
            fields.insert("project_id".into(), json!(id));
        }
        if let Some(id) = &facts.session.group_id {
            fields.insert("group_id".into(), json!(id));
        }
        let _ = self.hub.publish_fleet(
            Kind::SessionCreated,
            Some(&facts.session.id),
            BrowserClock.wall_ms(),
            fields,
        );
    }

    fn deleted<'a>(&'a self, sessions: &'a [String]) -> LocalBoxFuture<'a, ()> {
        Box::pin(async move {
            for sid in sessions {
                #[cfg(feature = "browser-turns")]
                if let Some(host) = self.turn_host.borrow().upgrade() {
                    host.forget(sid);
                }
                let lock = self.lock(sid);
                let _guard = lock.lock().await;
                let ts = BrowserClock.wall_ms();
                // The session is gone. Notify existing streams without a new row.
                let _ = self
                    .hub
                    .publish(Kind::SessionDeleted, sid, ts, Fields::new(), false);
                let _ = self
                    .hub
                    .publish_fleet(Kind::SessionDeleted, Some(sid), ts, Fields::new());
                self.hub.forget(sid);
                let _ = self
                    .journal
                    .0
                    .rpc(json!({"op":"forget-session", "sid":sid}))
                    .await;
            }
        })
    }

    fn renamed<'a>(&'a self, sid: &'a str, title: &'a str) -> LocalBoxFuture<'a, ()> {
        Box::pin(async move {
            let _ = self
                .publish(
                    sid,
                    Kind::SessionTitleUpdated,
                    [("title".into(), json!(title))].into_iter().collect(),
                    true,
                )
                .await;
        })
    }
}
