//! Native event publication, journal recovery, and fleet state.

use crate::{
    discovery::pid_alive,
    store::{NativeStore, error_text, turn_status},
};
use serde_json::{Value, json};
use std::{
    collections::{BTreeSet, HashMap},
    path::{Path, PathBuf},
    sync::{
        Arc, Weak,
        atomic::{AtomicUsize, Ordering},
    },
    time::Duration,
};
use tokio::{
    sync::{Mutex, MutexGuard, Semaphore, SemaphorePermit},
    time,
};
use vis_codec::lock::Lock;
use vis_contract::gateway::StepRevision;
use vis_engine::queue::Status;
use vis_events::{
    Event, Fields, FleetSnapshot, Hub, Kind, Limits, ReadyMetadata,
    journal::{JournalCursor, JournalError, JournalReceipt, JournalRecord},
    native::{FileJournal, FileStamp},
};
use vis_gateway_core::{
    ApiError,
    ports::{BoxFuture, Clock},
    services::{ApiFuture, BlockActivity, Events, LoadedSession, WorkCall},
    store::{SessionFacts, Store, StoreFuture},
};

#[derive(Default)]
struct UsageTotals {
    turns: u64,
    tokens_input: i64,
    tokens_output: i64,
    cost_total: f64,
}

impl UsageTotals {
    fn wire(&self) -> Value {
        json!({"turns":self.turns,"tokens_input":self.tokens_input,"tokens_output":self.tokens_output,"cost_total":self.cost_total})
    }

    fn add(&mut self, input: i64, output: i64, cost: f64) {
        self.turns += 1;
        self.tokens_input += input;
        self.tokens_output += output;
        self.cost_total += cost;
    }
}

#[derive(Default)]
struct TurnMetrics {
    totals: UsageTotals,
    turns_failed: u64,
    duration_ms_total: i64,
    per_session: HashMap<String, UsageTotals>,
}

type QueueSnapshot = (Vec<Value>, Option<vis_engine::queue::Hold>);

pub(crate) struct TurnSlots {
    permits: Semaphore,
    limit: usize,
    waiting: AtomicUsize,
}

impl TurnSlots {
    fn new(raw: Option<&str>) -> Self {
        let limit = raw
            .and_then(|s| s.trim().parse::<i32>().ok())
            .filter(|n| *n > 0)
            .map_or(vis_gateway_core::turns::DEFAULT_CONCURRENCY_LIMIT, |n| {
                n as usize
            });
        Self {
            permits: Semaphore::new(limit),
            limit,
            waiting: AtomicUsize::new(0),
        }
    }

    pub(crate) fn try_enter(&self) -> Option<SemaphorePermit<'_>> {
        self.permits.try_acquire().ok()
    }

    pub(crate) async fn enter(
        &self,
        cancel: &vis_engine::driver::Cancel,
    ) -> Option<SemaphorePermit<'_>> {
        struct Wait<'a>(&'a AtomicUsize);
        impl Drop for Wait<'_> {
            fn drop(&mut self) {
                self.0.fetch_sub(1, Ordering::SeqCst);
            }
        }
        self.waiting.fetch_add(1, Ordering::SeqCst);
        let _wait = Wait(&self.waiting);
        cancel.race(self.permits.acquire()).await?.ok()
    }
}

pub(crate) trait EventStore: Store {
    fn publisher_parked(&self, sid: String, tid: String) -> StoreFuture<'_, bool>;
    /// Close the running turns, steps and blocks of gateways that are gone.
    fn close_dead_turns(&self) -> StoreFuture<'_, Vec<i64>>;
    /// The sessions of `ids` that the store has. It reads nothing else of them.
    fn sessions_known(&self, ids: Vec<String>) -> StoreFuture<'_, BTreeSet<String>>;
    /// The row of the turn `id`.
    fn saved_turn(&self, sid: String, id: String) -> StoreFuture<'_, Option<vis_store::Turn>>;
}

impl EventStore for NativeStore {
    fn publisher_parked(&self, sid: String, tid: String) -> StoreFuture<'_, bool> {
        NativeStore::publisher_parked(self, sid, tid)
    }
    fn close_dead_turns(&self) -> StoreFuture<'_, Vec<i64>> {
        self.recover_turns(false)
    }
    fn sessions_known(&self, ids: Vec<String>) -> StoreFuture<'_, BTreeSet<String>> {
        NativeStore::sessions_known(self, ids)
    }
    fn saved_turn(&self, sid: String, id: String) -> StoreFuture<'_, Option<vis_store::Turn>> {
        NativeStore::saved_turn(self, sid, id)
    }
}

pub(crate) struct NativeEvents {
    hub: Hub,
    journal: FileJournal,
    store: Arc<dyn EventStore>,
    clock: Arc<dyn Clock>,
    producer: String,
    push: Lock<Weak<vis_gateway_core::Gateway>>,
    home: PathBuf,
    locks: Lock<HashMap<String, Weak<Mutex<()>>>>,
    tails: Lock<HashMap<String, (JournalCursor, FileStamp)>>,
    fleet: Lock<FleetSnapshot>,
    /// The fleet that subscribers saw last. One refresh holds it at a time.
    delivered_fleet: Mutex<FleetSnapshot>,
    queues: Lock<HashMap<String, QueueSnapshot>>,
    resumed: Lock<HashMap<String, String>>,
    running_turns: Lock<HashMap<String, Value>>,
    /// The step builder of each running turn, by session.
    steps: Lock<HashMap<String, vis_engine::step_view::Steps>>,
    metrics: Lock<TurnMetrics>,
    idle: Lock<HashMap<String, (Option<u64>, u64)>>,
    pub(crate) turn_slots: TurnSlots,
}

impl NativeEvents {
    pub(crate) fn new(
        home: &Path,
        producer: String,
        store: Arc<dyn EventStore>,
        clock: Arc<dyn Clock>,
    ) -> Self {
        Self {
            hub: Hub::new(Limits {
                total_ring_bytes: std::env::var("VIS_EVENT_REPLAY_BUDGET_BYTES")
                    .ok()
                    .and_then(|value| value.trim().parse().ok())
                    .unwrap_or_else(|| Limits::default().total_ring_bytes),
                ..Limits::default()
            }),
            journal: FileJournal::with_host(
                home,
                producer.clone(),
                i64::from(std::process::id()),
                pid_alive,
                |event, error| {
                    glog!(session = event.sid(); "Cannot write {} to the event journal: {error}", event.name());
                },
            ),
            store,
            clock,
            producer,
            push: Lock::default(),
            home: home.to_owned(),
            locks: Lock::default(),
            tails: Lock::default(),
            fleet: Lock::default(),
            delivered_fleet: Mutex::default(),
            queues: Lock::default(),
            resumed: Lock::default(),
            running_turns: Lock::default(),
            steps: Lock::default(),
            metrics: Lock::default(),
            idle: Lock::default(),
            turn_slots: TurnSlots::new(
                std::env::var("VIS_GATEWAY_MAX_CONCURRENT_TURNS")
                    .ok()
                    .as_deref(),
            ),
        }
    }

    pub(crate) fn attach_push(&self, gateway: &Arc<vis_gateway_core::Gateway>) {
        self.push.replace(Arc::downgrade(gateway));
    }

    pub(crate) fn record_turn(&self, sid: &str, finish: &vis_store::FinishTurn) {
        use vis_store::TurnStatus;
        let tokens = finish.tokens.as_ref();
        let input = tokens.and_then(|t| t.input).unwrap_or_default();
        let output = tokens.and_then(|t| t.output).unwrap_or_default();
        let cost = finish
            .cost
            .as_ref()
            .and_then(|c| c.total_cost)
            .unwrap_or_default();
        let mut metrics = self.metrics.lock();
        metrics.totals.add(input, output, cost);
        metrics
            .per_session
            .entry(sid.to_owned())
            .or_default()
            .add(input, output, cost);
        metrics.turns_failed += u64::from(matches!(
            finish.status,
            Some(TurnStatus::Error | TurnStatus::Interrupted)
        ));
        metrics.duration_ms_total += finish.duration_ms.unwrap_or_default();
    }

    pub(crate) fn clear_resumed(&self, sid: &str) {
        self.resumed.lock().remove(sid);
    }

    pub(crate) fn touch_session(&self, sid: &str) {
        self.idle.lock().remove(sid);
    }

    fn has_turn(&self, sid: &str) -> bool {
        self.hub.current_turn(sid).is_some()
            || self.resumed.lock().contains_key(sid)
            || self
                .fleet
                .lock()
                .get(sid)
                .is_some_and(|status| status.is_live)
    }

    pub(crate) fn session_busy(&self, sid: &str) -> bool {
        self.has_turn(sid)
            || self
                .locks
                .lock()
                .get(sid)
                .is_some_and(|lock| lock.strong_count() != 0)
    }

    /// Start the idle clock only after the session is unwatched and no turn is active.
    pub(crate) fn idle_for(&self, sid: &str, now: u64) -> u64 {
        if self.session_busy(sid) || self.hub.is_watched(sid) {
            self.touch_session(sid);
            return 0;
        }
        let head = self.hub.head(sid);
        let mut idle = self.idle.lock();
        let entry = idle.entry(sid.to_owned()).or_insert((head, now));
        if entry.0 != head {
            *entry = (head, now);
        }
        now.saturating_sub(entry.1)
    }

    pub(crate) fn clear_session_metrics(&self, sid: &str) {
        self.metrics.lock().per_session.remove(sid);
        self.touch_session(sid);
    }

    /// Throw away caches, not the transcript or pending queue snapshot.
    pub(crate) fn release_session(&self, sid: &str) -> bool {
        // The session lock keeps every publisher and reader out until the end.
        let lock = self.lock(sid);
        let Ok(_order) = lock.try_lock() else {
            return false;
        };
        // Another owner waits for the lock or for the journal.
        if Arc::strong_count(&lock) > 1 || self.has_turn(sid) {
            return false;
        }
        self.clear_session_metrics(sid);
        if !self.hub.is_watched(sid)
            && self.journal.release_reservation(sid)
            && self.hub.forget_idle(sid)
        {
            self.tails.lock().remove(sid);
        } else {
            self.hub.discard_replay(sid);
        }
        true
    }

    pub(crate) fn resuming(&self, sid: &str, tid: &str) {
        self.resumed.lock().insert(sid.to_owned(), tid.to_owned());
    }

    pub(crate) fn set_queue(
        &self,
        sid: &str,
        turns: Vec<Value>,
        held: Option<vis_engine::queue::Hold>,
    ) {
        let mut queues = self.queues.lock();
        if turns.is_empty() && held.is_none() {
            queues.remove(sid);
        } else {
            queues.insert(sid.to_owned(), (turns, held));
        }
    }

    pub(crate) fn set_running_turn(&self, sid: &str, turn: Value) {
        self.running_turns.lock().insert(sid.to_owned(), turn);
    }

    pub(crate) fn set_steps(&self, sid: &str, steps: vis_engine::step_view::Steps) {
        self.steps.lock().insert(sid.to_owned(), steps);
    }

    pub(crate) fn clear_running_turn(&self, sid: &str) {
        self.running_turns.lock().remove(sid);
        self.steps.lock().remove(sid);
    }

    fn lock(&self, sid: &str) -> Arc<Mutex<()>> {
        let mut locks = self.locks.lock();
        locks.retain(|_, lock| lock.strong_count() != 0);
        if let Some(lock) = locks.get(sid).and_then(Weak::upgrade) {
            return lock;
        }
        let lock = Arc::new(Mutex::new(()));
        locks.insert(sid.to_owned(), Arc::downgrade(&lock));
        lock
    }

    /// Make sure that the hub knows the session. Return its last sequence number.
    async fn seed(&self, sid: &str) -> Result<u64, JournalError> {
        if let Some(head) = self.hub.head(sid) {
            return Ok(head);
        }
        let high_water = self.journal.high_water(sid).await?;
        self.hub.ensure_session(sid, high_water);
        Ok(self.hub.head(sid).unwrap_or_default())
    }

    /// Publish under the session lock, then wait for the journal outside it.
    /// A failed receipt does not retract the event that subscribers saw.
    pub(crate) async fn publish(
        &self,
        sid: &str,
        kind: Kind,
        fields: Fields,
        stored: bool,
        mirror: bool,
    ) -> Result<bool, JournalError> {
        let lock = self.lock(sid);
        let order = lock.lock().await;
        let receipt = self
            .publish_locked(order, sid, kind, fields, stored, mirror)
            .await?;
        written(receipt).await
    }

    /// Publish an event of a running turn. Only the start and the end wait for the journal.
    /// After a crash the row of the start is what finds the dead turn. The journal keeps the
    /// order, so at the end it is also done with the events between them.
    pub(crate) async fn publish_turn(
        &self,
        sid: &str,
        kind: Kind,
        fields: Fields,
        stored: bool,
    ) -> Result<(), JournalError> {
        let lock = self.lock(sid);
        let order = lock.lock().await;
        let receipt = self
            .publish_locked(order, sid, kind, fields, stored, true)
            .await?;
        if kind == Kind::TurnStarted || kind.is_terminal() {
            written(receipt).await?;
        }
        Ok(())
    }

    /// Wait until the journal is done with the events that were published before this call.
    pub(crate) async fn flush(&self) {
        if !self.journal.flush().await {
            glog!("The event journal did not finish in time.");
        }
    }

    /// `order` is the lock of the session. A caller that changes state and publishes the
    /// change holds it for both, so that the events keep the order of the changes.
    async fn publish_locked(
        &self,
        order: MutexGuard<'_, ()>,
        sid: &str,
        kind: Kind,
        mut fields: Fields,
        stored: bool,
        mirror: bool,
    ) -> Result<Option<JournalReceipt>, JournalError> {
        if kind == Kind::TurnStarted
            && fields.get("request_kind").and_then(Value::as_str) == Some("council")
            && let Some(id) = fields.get("turn_id").and_then(Value::as_str)
            && let Some(mut turn) = self.running_turn(sid, id)
            && let Some(council) = turn.get_mut("council").filter(|value| value.is_object())
        {
            fields.insert("council".into(), council.take());
        }
        let gateway = self.push.lock().upgrade();
        let progress = gateway
            .as_ref()
            .filter(|gw| gw.team().tracks_progress(sid))
            .and_then(|_| vis_gateway_core::agents::progress_field(kind, &fields));
        let receipt = self.admit(sid, kind, fields, stored, mirror).await?;
        drop(order);
        if let (Some(gw), Some((key, text))) = (gateway, progress)
            && let Err(error) = vis_gateway_core::agents::child_progress(&gw, sid, key, text).await
        {
            glog!(session = sid; "Cannot publish child progress: {error:?}");
        }
        Ok(receipt)
    }

    pub(crate) async fn publish_parse(
        &self,
        sid: &str,
        fields: Fields,
    ) -> Result<(), JournalError> {
        let lock = self.lock(sid);
        let _order = lock.lock().await;
        self.admit_with(sid, true, true, |seq| {
            Event::response_parse(sid, seq, self.clock.wall_ms(), fields)
        })
        .await
        .map(drop)
    }

    /// The caller holds the session lock until admission to the writer queue.
    async fn admit(
        &self,
        sid: &str,
        kind: Kind,
        fields: Fields,
        stored: bool,
        mirror: bool,
    ) -> Result<Option<JournalReceipt>, JournalError> {
        self.admit_with(sid, stored, mirror, |seq| {
            Event::new(kind, sid, seq, self.clock.wall_ms(), fields)
        })
        .await
    }

    async fn admit_with(
        &self,
        sid: &str,
        stored: bool,
        mirror: bool,
        make: impl FnOnce(u64) -> Event,
    ) -> Result<Option<JournalReceipt>, JournalError> {
        let head = self.seed(sid).await?;
        if !self.tails.lock().contains_key(sid) {
            let (mut cursor, mut stamp) = (JournalCursor::default(), FileStamp::default());
            if let Some((new_stamp, snapshot)) =
                self.journal.read_changed(sid, stamp.clone()).await?
            {
                snapshot.after(&mut cursor, sid, &self.producer);
                stamp = new_stamp;
            }
            self.tails.lock().insert(sid.to_owned(), (cursor, stamp));
        }
        let seq = self.journal.reserve(sid, head).await?;
        let event = self
            .hub
            .publish_reserved(make(seq), stored)
            .map_err(|error| JournalError(format!("Event sequence: {error:?}")))?;
        if let Some(gateway) = self.push.lock().upgrade() {
            crate::push::on_event(gateway, &event);
        }
        if stored || mirror {
            let receipt = self.journal.submit(event.clone(), stored).await?;
            if stored && receipt.is_none() {
                glog!(session = sid; "The event journal is full or closed. It lost {}.", event.name());
            }
            Ok(receipt)
        } else {
            Ok(None)
        }
    }

    async fn ingest(&self, sid: &str, records: Vec<JournalRecord>) -> Result<(), JournalError> {
        for row in records {
            let seq = self
                .journal
                .reserve(sid, self.hub.head(sid).unwrap_or_default())
                .await?;
            self.hub
                .ingest(row.event, row.stored, Some(seq))
                .map_err(|error| JournalError(format!("Event sequence: {error:?}")))?;
        }
        Ok(())
    }

    /// The terminal event of a turn whose gateway is gone. The store has the end when the
    /// gateway saved it before it stopped. Any other turn is interrupted.
    async fn dead_turn_end(&self, sid: &str, tid: &str) -> (Kind, Fields) {
        let read = || self.store.saved_turn(sid.to_owned(), tid.to_owned());
        let mut row = read().await.ok().flatten();
        if row
            .as_ref()
            .is_some_and(|row| turn_status(row) == Status::Streaming)
        {
            if let Err(error) = self.store.close_dead_turns().await {
                glog!(session = sid; "Cannot close turn {tid} of a stopped gateway: {error:?}");
            }
            row = read().await.ok().flatten();
        }
        let kind = match row.as_ref().map(turn_status) {
            Some(Status::Completed) => Kind::TurnCompleted,
            Some(Status::Failed) => Kind::TurnFailed,
            Some(Status::Cancelled) => Kind::TurnCancelled,
            _ => Kind::TurnInterrupted,
        };
        let mut fields = Fields::new();
        fields.insert("turn_id".into(), json!(tid));
        if let Some(kind) = row.as_ref().map(|row| row.meta.request_kind) {
            fields.insert("request_kind".into(), json!(kind));
        }
        // A push alert leaves out a subagent.
        if matches!(self.store.agent_get(sid.into()).await, Ok(Some(_))) {
            fields.insert("subagent".into(), json!(true));
        }
        match row.filter(|_| kind != Kind::TurnInterrupted) {
            Some(row) => {
                fields.insert("status".into(), json!(turn_status(&row)));
                let content = Some(row.content).filter(Value::is_array);
                fields.insert("content".into(), content.unwrap_or_else(|| json!([])));
                if let Some(error) = row.error.as_ref().and_then(error_text) {
                    fields.insert("error".into(), json!(error));
                }
            }
            None => {
                fields.insert("status".into(), json!(Status::Interrupted));
                fields.insert("error".into(), json!(crate::store::GATEWAY_STOPPED));
            }
        }
        // The end names each step, so a client reads the ones that it missed.
        match self.store.turn_steps(sid.into(), tid.into()).await {
            Ok(Some(steps)) => {
                let steps: Vec<_> = steps.iter().map(StepRevision::from).collect();
                fields.insert("steps".into(), json!(steps));
            }
            Ok(None) => {}
            Err(error) => glog!(session = sid; "Cannot read the steps of turn {tid}: {error:?}"),
        }
        (kind, fields)
    }

    /// Read the current generation under the session lock. A settled turn
    /// comes from the transcript, not the in-flight stream.
    async fn hydrate(&self, sid: &str, startup: bool) -> Result<(), JournalError> {
        let lock = self.lock(sid);
        let guard = lock.lock().await;
        if self.hub.current_turn(sid).is_some() {
            return Ok(());
        }
        let (stamp, snapshot) = self
            .journal
            .read_changed(sid, FileStamp::default())
            .await?
            .unwrap_or_default();
        let mut cursor = JournalCursor::default();
        let records = snapshot.after_all(&mut cursor, sid);
        let recovered = records
            .iter()
            .filter(|row| row.event.kind() == Some(Kind::TaskEnded))
            .map(|row| row.event.clone())
            .collect();
        let anchor = active_anchor(&records, &self.producer);
        let dead_turn = anchor.and_then(|row| {
            let tid = row.event.as_wire()["turn_id"].as_str()?;
            let pid = row.pid?;
            (pid > 0 && !pid_alive(pid)).then_some(tid)
        });
        if dead_turn.is_some_and(|tid| self.resumed.lock().get(sid).is_some_and(|id| id == tid)) {
            // Old input Views and in-flight output belong to the dead process.
            self.seed(sid).await?;
            self.tails.lock().insert(sid.to_owned(), (cursor, stamp));
            return Ok(());
        }
        if startup && dead_turn.is_none() {
            return Ok(());
        }
        self.seed(sid).await?;
        self.hub.set_recovered_task_ends(sid, recovered);
        if let Some(tid) = dead_turn {
            let (kind, fields) = self.dead_turn_end(sid, tid).await;
            let receipt = self.admit(sid, kind, fields, true, true).await?;
            self.tails.lock().insert(sid.to_owned(), (cursor, stamp));
            // Keep the claim until the writer has landed the recovery terminal.
            if let Some(receipt) = receipt {
                receipt.await?;
            }
        } else {
            if anchor.is_some() && !self.tails.lock().contains_key(sid) {
                self.ingest(
                    sid,
                    records
                        .into_iter()
                        .filter(|row| row.producer.as_deref() != Some(&self.producer))
                        .collect(),
                )
                .await?;
            }
            // An existing cursor may still have unseen rows for the tailer.
            self.tails
                .lock()
                .entry(sid.to_owned())
                .or_insert((cursor, stamp));
        }
        drop(guard);
        Ok(())
    }

    pub(crate) async fn recover(&self) {
        if let Ok(sids) = self.journal.sessions().await {
            for sid in sids {
                if matches!(self.store.session_scope(sid.clone()).await, Ok(Some(_))) {
                    let _ = self.hydrate(&sid, true).await;
                }
            }
        }
        self.refresh_fleet().await;
    }

    async fn tail(&self, sid: &str) -> Result<bool, JournalError> {
        let lock = self.lock(sid);
        let _guard = lock.lock().await;
        if self.hub.head(sid).is_none() {
            return Ok(false);
        }
        let (mut cursor, previous) = self.tails.lock().get(sid).cloned().unwrap_or_default();
        let Some((stamp, snapshot)) = self.journal.read_changed(sid, previous).await? else {
            return Ok(false);
        };
        let records = snapshot.after(&mut cursor, sid, &self.producer);
        let busy = !records.is_empty();
        self.ingest(sid, records).await?;
        self.tails.lock().insert(sid.to_owned(), (cursor, stamp));
        Ok(busy)
    }

    pub(crate) async fn tails_loop(&self) {
        let mut quiet = 0u8;
        loop {
            let mut work = false;
            for sid in self.hub.tracked_sessions() {
                work |= self.tail(&sid).await.unwrap_or_default();
            }
            quiet = if work { 0 } else { quiet.saturating_add(1) };
            time::sleep(Duration::from_millis(if quiet < 20 { 100 } else { 500 })).await;
        }
    }

    pub(crate) async fn fleet_loop(&self) {
        let mut ticks = time::interval(Duration::from_secs(1));
        ticks.set_missed_tick_behavior(time::MissedTickBehavior::Skip);
        loop {
            ticks.tick().await;
            self.refresh_fleet().await;
        }
    }

    async fn refresh_fleet(&self) {
        let mut before = self.delivered_fleet.lock().await;
        let home = self.home.clone();
        let Ok(mut after) = tokio::task::spawn_blocking(move || read_fleet(&home)).await else {
            return;
        };
        // Every second, for every session with a status: one read for all of them.
        if !after.is_empty()
            && let Ok(known) = self
                .store
                .sessions_known(after.keys().cloned().collect())
                .await
        {
            after.retain(|sid, _| known.contains(sid));
        }
        // A client that reads after the event must see the new state.
        self.fleet.set(after.clone());
        if self.hub.has_fleet_subscriber() {
            let _ = self
                .hub
                .publish_fleet_changes(&before, &after, self.clock.wall_ms());
            *before = after;
        } else {
            before.clear();
        }
    }
}

/// Wait for the journal. True when it has the event.
async fn written(receipt: Option<JournalReceipt>) -> Result<bool, JournalError> {
    match receipt {
        Some(receipt) => receipt.await,
        None => Ok(false),
    }
}

fn journal_unavailable(_: JournalError) -> ApiError {
    ApiError::new(500, "internal-error", "Event journal unavailable")
}

fn active_anchor<'a>(records: &'a [JournalRecord], producer: &str) -> Option<&'a JournalRecord> {
    let (index, row) = records
        .iter()
        .enumerate()
        .rev()
        .find(|(_, row)| row.event.kind() == Some(Kind::TurnStarted))
        .or_else(|| {
            records.iter().enumerate().rev().find(|(_, row)| {
                !row.event
                    .kind()
                    .is_some_and(|kind| kind.is_terminal() || kind == Kind::TurnAttachmentUpdated)
                    && row.event.as_wire()["turn_id"].is_string()
            })
        })?;
    if row.producer.as_deref() == Some(producer) {
        return None;
    }
    let turn = &row.event.as_wire()["turn_id"];
    (!records.iter().skip(index.saturating_add(1)).any(|later| {
        later.event.kind() == Some(Kind::SessionDeleted)
            || (later.event.kind().is_some_and(Kind::is_terminal)
                && &later.event.as_wire()["turn_id"] == turn)
    }))
    .then_some(row)
}

fn read_fleet(home: &Path) -> FleetSnapshot {
    let mut snapshot = FleetSnapshot::new();
    for (name, live) in [("live", true), ("waiting", false)] {
        let Ok(files) = std::fs::read_dir(home.join("gateway").join(name)) else {
            continue;
        };
        for file in files.flatten() {
            let path = file.path();
            if path.extension().and_then(|ext| ext.to_str()) != Some("json") {
                continue;
            }
            let Some(marker) = std::fs::read(&path)
                .ok()
                .and_then(|bytes| serde_json::from_slice::<Value>(&bytes).ok())
            else {
                continue;
            };
            let (Some(sid), Some(pid)) = (marker["session_id"].as_str(), marker["pid"].as_i64())
            else {
                continue;
            };
            if !pid_alive(pid) || path.file_stem().and_then(|v| v.to_str()) != Some(sid) {
                continue;
            }
            if live {
                if let Some(tid) = marker["turn_id"].as_str() {
                    let status = snapshot.entry(sid.to_owned()).or_default();
                    status.is_live = true;
                    status.current_turn_id = Some(tid.to_owned());
                }
            } else if let Some(requests) = marker["requests"].as_array() {
                snapshot
                    .entry(sid.to_owned())
                    .or_default()
                    .awaiting_input_count = requests.len() as u64;
            }
        }
    }
    snapshot
}

impl Events for NativeEvents {
    fn metrics(&self) -> Fields {
        let m = self.metrics.lock();
        let (sessions, replay) = self.hub.retention_counts();
        let queued: usize = self
            .queues
            .lock()
            .values()
            .map(|(turns, _)| turns.len())
            .sum();
        [
            ("sessions_tracked", json!(sessions)),
            ("replay_events_retained", json!(replay)),
            ("turns_queued", json!(queued)),
            ("turn_concurrency_limit", json!(self.turn_slots.limit)),
            (
                "turns_executing",
                json!(self.turn_slots.limit - self.turn_slots.permits.available_permits()),
            ),
            (
                "turns_waiting",
                json!(self.turn_slots.waiting.load(Ordering::SeqCst)),
            ),
            ("turns_total", json!(m.totals.turns)),
            ("tokens_input", json!(m.totals.tokens_input)),
            ("tokens_output", json!(m.totals.tokens_output)),
            ("cost_total", json!(m.totals.cost_total)),
            ("turns_failed", json!(m.turns_failed)),
            ("duration_ms_total", json!(m.duration_ms_total)),
            (
                "per_session",
                Value::Object(
                    m.per_session
                        .iter()
                        .map(|(sid, usage)| (sid.clone(), usage.wire()))
                        .collect(),
                ),
            ),
        ]
        .into_iter()
        .map(|(key, value)| (key.to_owned(), value))
        .collect()
    }

    fn block_activity<'a>(&'a self, sid: &'a str, new: BlockActivity) -> ApiFuture<'a, ()> {
        Box::pin(async move {
            let Some(steps) = self.steps.lock().get(sid).cloned() else {
                return Ok(());
            };
            let lock = self.lock(sid);
            let order = lock.lock().await;
            let change = steps.lock().activity(new.position, new.index, new.activity);
            let Some(event) = change.map(|change| change.event) else {
                return Ok(());
            };
            let failed =
                || ApiError::new(500, "internal-error", "The event sequence is unavailable.");
            let (Some(kind), Value::Object(payload)) = (Kind::from_name(event.kind), event.payload)
            else {
                return Err(failed());
            };
            self.publish_locked(order, sid, kind, payload, true, true)
                .await
                .map(drop)
                .map_err(|_| failed())
        })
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
            let failed =
                || ApiError::new(500, "internal-error", "The event sequence is unavailable.");
            match sid {
                Some(sid) => {
                    let input_changed = matches!(kind, Kind::ViewOpen | Kind::ViewClose)
                        && fields.get("kind").and_then(Value::as_str) == Some("input");
                    let written = self
                        .publish(sid, kind, fields, durable, false)
                        .await
                        .map_err(|_| failed())?;
                    if written && input_changed {
                        // The journal receipt includes the waiting marker update.
                        self.refresh_fleet().await;
                    }
                    Ok(())
                }
                None => {
                    let reload = kind == Kind::ExtensionsReloaded;
                    let replay = reload.then(|| fields.clone());
                    self.hub
                        .publish_fleet(kind, None, ts, fields)
                        .map_err(|_| failed())?;
                    if let Some(fields) = replay {
                        for sid in self.hub.tracked_sessions() {
                            self.publish(&sid, kind, fields.clone(), true, false)
                                .await
                                .map_err(|_| failed())?;
                        }
                    }
                    Ok(())
                }
            }
        })
    }

    fn hub(&self) -> &Hub {
        &self.hub
    }

    fn current_turn(&self, sid: &str) -> Option<String> {
        if self.hub.head(sid).is_some() {
            self.hub.current_turn(sid)
        } else {
            self.fleet.lock().get(sid)?.current_turn_id.clone()
        }
    }

    fn running_turn(&self, sid: &str, turn: &str) -> Option<Value> {
        let rows = self.running_turns.lock();
        let row = rows.get(sid)?;
        (row["turn_id"] == turn).then(|| row.clone())
    }

    fn running_client(&self, sid: &str) -> Option<String> {
        let turn = self.current_turn(sid)?;
        self.running_turn(sid, &turn)?["idempotency_key"]
            .as_str()
            .map(str::to_owned)
    }

    fn queued(&self, sid: &str) -> Value {
        self.queues
            .lock()
            .get(sid)
            .map_or_else(|| json!([]), |(turns, _)| json!(turns))
    }

    fn queue_paused(&self, sid: &str) -> Value {
        self.queues
            .lock()
            .get(sid)
            .and_then(|(turns, hold)| hold.map(|hold| hold.marker(turns.len())))
            .unwrap_or(Value::Null)
    }

    fn awaiting_count(&self, sid: &str) -> usize {
        self.fleet
            .lock()
            .get(sid)
            .map_or(0, |status| status.awaiting_input_count as usize)
    }

    fn session_exists<'a>(&'a self, sid: &'a str) -> ApiFuture<'a, bool> {
        Box::pin(async move {
            Ok(!self
                .store
                .sessions_known(vec![sid.into()])
                .await?
                .is_empty())
        })
    }

    fn load_attach<'a>(&'a self, sid: &'a str) -> ApiFuture<'a, Option<LoadedSession>> {
        Box::pin(async move {
            if self.hub.attach_fenced(sid) || !self.session_exists(sid).await? {
                return Ok(None);
            }
            self.touch_session(sid);
            let lease = self.lock(sid);
            self.hydrate(sid, false)
                .await
                .map_err(journal_unavailable)?;
            self.tail(sid).await.map_err(journal_unavailable)?;
            if let Some(turn) = self.hub.current_turn(sid)
                && let Some(start) = self.hub.turn_start_seq(sid, &turn)
                && self
                    .store
                    .publisher_parked(sid.into(), turn.clone())
                    .await?
            {
                self.hub.park_attach_turn(sid, &turn, start);
            }
            if !self.session_exists(sid).await? {
                self.hub.forget(sid);
                return Ok(None);
            }
            Ok((!self.hub.attach_fenced(sid)).then(|| LoadedSession::new(lease)))
        })
    }

    fn attach_reader(&self) -> Option<vis_events::AttachReader> {
        Some(self.journal.attach_reader())
    }

    fn load_attach_detail<'a>(&'a self, sid: &'a str) -> ApiFuture<'a, ()> {
        Box::pin(async move {
            self.load_session(sid).await?;
            Ok(())
        })
    }

    fn snapshot_cursor<'a>(&'a self, sid: &'a str) -> ApiFuture<'a, i64> {
        Box::pin(async move {
            if self.hub.head(sid).is_some() {
                return Ok(self.cursor(sid));
            }
            let head =
                self.journal.high_water(sid).await.map_err(|_| {
                    ApiError::new(500, "internal-error", "Event journal unavailable")
                })?;
            Ok(i64::try_from(self.hub.head(sid).unwrap_or(head)).unwrap_or(i64::MAX))
        })
    }

    fn load_session<'a>(&'a self, sid: &'a str) -> ApiFuture<'a, Option<LoadedSession>> {
        Box::pin(async move {
            let Some(facts) = self.store.session_scope(sid.to_owned()).await? else {
                return Ok(None);
            };
            self.touch_session(sid);
            let lease = self.lock(sid);
            self.hydrate(sid, false)
                .await
                .map_err(|_| ApiError::new(500, "internal-error", "Event journal unavailable"))?;
            // A client drops the task events up to this head. A task that changes after it
            // sends an event, also when the rows below have the change already.
            let head = self.hub.head(sid).unwrap_or_default();
            let gateway = self.push.lock().upgrade();
            let (mut tasks, (agents, team_clocks)) = match gateway {
                Some(gateway) => (
                    gateway
                        .services()
                        .shell
                        .work(sid.to_owned(), WorkCall::Tasks)
                        .await?,
                    // The attach detail gives the whole team, so a client that
                    // comes back from the background sees it again.
                    vis_gateway_core::agents::team_frame(&gateway, sid).await?,
                ),
                None => (Value::Null, Default::default()),
            };
            let rows = match tasks.get_mut("tasks").map(Value::take) {
                Some(Value::Array(rows)) => rows,
                _ => Vec::new(),
            };
            self.hub.set_metadata(
                sid,
                ReadyMetadata {
                    goal: facts.session.goal.unwrap_or(Value::Null),
                    agent_name: Some("Vis".into()),
                    tasks: Some((head, rows)),
                    agents,
                    team_clocks,
                },
            );
            Ok(Some(LoadedSession::new(lease)))
        })
    }

    fn created(&self, facts: &SessionFacts) {
        self.hub.ensure_session(&facts.session.id, 0);
        let mut fields = Fields::new();
        if let Some(root) = &facts.root {
            fields.insert("root".into(), json!(root));
        }
        if let Some(id) = &facts.session.project_id {
            fields.insert("project_id".into(), json!(id));
        }
        if !facts.session.space_ids.is_empty() {
            fields.insert("space_ids".into(), json!(facts.session.space_ids));
        }
        let _ = self.hub.publish_fleet(
            Kind::SessionCreated,
            Some(&facts.session.id),
            self.clock.wall_ms(),
            fields,
        );
    }

    fn renamed<'a>(&'a self, sid: &'a str, title: &'a str) -> BoxFuture<'a, ()> {
        Box::pin(async move {
            let fields = [("title".into(), json!(title))].into_iter().collect();
            let _ = self
                .publish(sid, Kind::SessionTitleUpdated, fields, true, true)
                .await;
        })
    }

    fn deleted<'a>(&'a self, sessions: &'a [String]) -> BoxFuture<'a, ()> {
        Box::pin(async move {
            for sid in sessions {
                let lock = self.lock(sid);
                let _guard = lock.lock().await;
                let _ = self
                    .admit(sid, Kind::SessionDeleted, Fields::new(), false, false)
                    .await;
                let _ = self.hub.publish_fleet(
                    Kind::SessionDeleted,
                    Some(sid),
                    self.clock.wall_ms(),
                    Fields::new(),
                );
                self.hub.forget(sid);
                self.queues.lock().remove(sid);
                self.clear_running_turn(sid);
                self.clear_resumed(sid);
                self.clear_session_metrics(sid);
                self.tails.lock().remove(sid);
                let _ = self.journal.forget(sid).await;
            }
        })
    }
}

#[cfg(test)]
mod tests;
