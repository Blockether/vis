//! Native event publication and fleet state.

use crate::store::NativeStore;
use std::{
    collections::{BTreeMap, BTreeSet, HashMap},
    sync::{
        Arc, Weak,
        atomic::{AtomicUsize, Ordering},
    },
};
use tokio::sync::{Mutex, MutexGuard, Semaphore, SemaphorePermit};
use vis_codec::lock::Lock;
use vis_contract::{
    event::{SessionCreated, SessionDeleted, TitleUpdated, TurnEnded},
    gateway::{GatewayMetrics, SessionMetrics},
    steps::StepRead,
    turns::{QueueHold, QueuePaused, RequestKind, Turn, TurnSettledStatus},
};
use vis_events::{Fleet, Hub, Kind, Limits, Payload, ReadyMetadata, SequenceError};
use vis_gateway_core::{
    ApiError,
    ports::{BoxFuture, Clock},
    services::{ApiFuture, BlockActivity, Events, LoadedSession, WorkCall},
    store::{SessionFacts, Store, StoreFuture},
};

/// Adds one turn to the counts.
fn add_turn(row: &mut SessionMetrics, input: u64, output: u64, cost: f64) {
    row.turns = row.turns.saturating_add(1);
    row.tokens_input = row.tokens_input.saturating_add(input);
    row.tokens_output = row.tokens_output.saturating_add(output);
    row.cost_total += cost;
}

fn positive(count: Option<i64>) -> u64 {
    count.map_or(0, |n| u64::try_from(n).unwrap_or(0))
}

fn count(items: usize) -> u64 {
    u64::try_from(items).unwrap_or(u64::MAX)
}

#[derive(Default)]
struct TurnMetrics {
    totals: SessionMetrics,
    turns_failed: u64,
    duration_ms_total: u64,
    per_session: BTreeMap<String, SessionMetrics>,
}

type QueueSnapshot = (Vec<Turn>, Option<QueueHold>);

pub(crate) struct TurnSlots {
    permits: Semaphore,
    /// All members together get half of the slots. The owner can use each one.
    members: Semaphore,
    limit: usize,
    waiting: AtomicUsize,
}

impl TurnSlots {
    fn new(raw: Option<&str>) -> Self {
        let limit = raw
            .and_then(|s| s.trim().parse::<i32>().ok())
            .filter(|n| *n > 0)
            .map_or(
                vis_gateway_core::turns::DEFAULT_CONCURRENCY_LIMIT,
                i32::unsigned_abs,
            );
        let limit = usize::try_from(limit).unwrap_or(usize::MAX);
        Self {
            permits: Semaphore::new(limit),
            members: Semaphore::new((limit / 2).max(1)),
            limit,
            waiting: AtomicUsize::new(0),
        }
    }

    pub(crate) fn try_enter(&self, is_member: bool) -> Option<TurnSlot<'_>> {
        let member = if is_member {
            Some(self.members.try_acquire().ok()?)
        } else {
            None
        };
        let slot = self.permits.try_acquire().ok()?;
        Some(TurnSlot(slot, member))
    }

    pub(crate) async fn enter(
        &self,
        cancel: &vis_engine::driver::Cancel,
        is_member: bool,
    ) -> Option<TurnSlot<'_>> {
        struct Wait<'a>(&'a AtomicUsize);
        impl Drop for Wait<'_> {
            fn drop(&mut self) {
                self.0.fetch_sub(1, Ordering::SeqCst);
            }
        }
        self.waiting.fetch_add(1, Ordering::SeqCst);
        let _wait = Wait(&self.waiting);
        // A member waits here first, and holds no slot of the owner meanwhile.
        let member = if is_member {
            Some(cancel.race(self.members.acquire()).await?.ok()?)
        } else {
            None
        };
        let slot = cancel.race(self.permits.acquire()).await?.ok()?;
        Some(TurnSlot(slot, member))
    }
}

/// One running turn, and the share of the members that it uses.
pub(crate) struct TurnSlot<'a>(
    #[expect(dead_code, reason = "held until the turn ends")] SemaphorePermit<'a>,
    #[expect(dead_code, reason = "held until the turn ends")] Option<SemaphorePermit<'a>>,
);

pub(crate) trait EventStore: Store {
    /// The sessions of `ids` that the store has. It reads nothing else of them.
    fn sessions_known(&self, ids: Vec<String>) -> StoreFuture<'_, BTreeSet<String>>;
    /// The row of the turn `id`.
    fn saved_turn(&self, sid: String, id: String) -> StoreFuture<'_, Option<vis_store::Turn>>;
}

impl EventStore for NativeStore {
    fn sessions_known(&self, ids: Vec<String>) -> StoreFuture<'_, BTreeSet<String>> {
        NativeStore::sessions_known(self, ids)
    }
    fn saved_turn(&self, sid: String, id: String) -> StoreFuture<'_, Option<vis_store::Turn>> {
        NativeStore::saved_turn(self, sid, id)
    }
}

/// The lock of each session. A lock that nobody holds waits for the next event of its session.
/// A look at all locks for each event would cost more with each open session, so the free ones
/// go away only when their number has doubled.
#[derive(Default)]
struct SessionLocks {
    by_session: HashMap<String, Arc<Mutex<()>>>,
    sweep_at: usize,
}

impl SessionLocks {
    const KEPT: usize = 64;

    fn get(&mut self, sid: &str) -> Arc<Mutex<()>> {
        if let Some(lock) = self.by_session.get(sid) {
            return lock.clone();
        }
        if self.by_session.len() >= self.sweep_at {
            self.by_session
                .retain(|_, lock| Arc::strong_count(lock) > 1);
            self.sweep_at = self.by_session.len().saturating_mul(2).max(Self::KEPT);
        }
        let lock = Arc::<Mutex<()>>::default();
        self.by_session.insert(sid.to_owned(), lock.clone());
        lock
    }

    /// Whether somebody beside the caller, who holds this `lock`, has it or waits for it.
    fn is_shared(lock: &Arc<Mutex<()>>) -> bool {
        // One count is the entry here, one is the caller.
        Arc::strong_count(lock) > 2
    }

    fn is_held(&self, sid: &str) -> bool {
        let lock = self.by_session.get(sid);
        lock.is_some_and(|lock| Arc::strong_count(lock) > 1)
    }
}

pub(crate) struct NativeEvents {
    hub: Hub,
    store: Arc<dyn EventStore>,
    clock: Arc<dyn Clock>,
    push: Lock<Weak<vis_gateway_core::Gateway>>,
    locks: Lock<SessionLocks>,
    fleet: Lock<Fleet>,
    /// Hold it from a change of the fleet until its events are out, so that they keep the order.
    fleet_order: Lock<()>,
    /// Whether a session belongs to a member. The owner row of a session never changes.
    /// An entry stays until the deletion: a release can happen in the middle of one.
    members: Lock<HashMap<String, Option<Arc<str>>>>,
    queues: Lock<HashMap<String, QueueSnapshot>>,
    running_turns: Lock<HashMap<String, Turn>>,
    /// The step builder of each running turn, by session.
    steps: Lock<HashMap<String, vis_engine::step_view::Steps>>,
    metrics: Lock<TurnMetrics>,
    idle: Lock<HashMap<String, (Option<u64>, u64)>>,
    pub(crate) turn_slots: TurnSlots,
}

tokio::task_local! {
    // The source of a team update can change while the leader's publication waits.
    static CHILD: (String, u64);
}

/// Whether the work that sent this team update still runs. True outside a team update.
fn is_source_open() -> bool {
    CHILD
        .try_with(|(source, epoch)| crate::host::project_work::accepts(source, *epoch))
        .unwrap_or(true)
}

// The leader's publication checks its own row again after the asynchronous fanout.
fn forward_progress(owner: Option<&str>, tracks: impl FnOnce() -> bool) -> bool {
    crate::turns::has_access(owner) && tracks()
}

/// What a session without access still says: that a turn ended, without its content.
fn bare_end(payload: &Payload) -> Option<Payload> {
    let end = payload.turn_end()?;
    Some(TurnEnded::new(end.turn_id.clone(), end.status).into())
}

impl NativeEvents {
    pub(crate) fn new(store: Arc<dyn EventStore>, clock: Arc<dyn Clock>) -> Self {
        let limits = Limits {
            total_ring_bytes: std::env::var("VIS_EVENT_REPLAY_BUDGET_BYTES")
                .ok()
                .and_then(|value| value.trim().parse().ok())
                .unwrap_or_else(|| Limits::default().total_ring_bytes),
            ..Limits::default()
        };
        Self {
            hub: Hub::starting_at(clock.wall_ms(), limits),
            store,
            clock,
            push: Lock::default(),
            locks: Lock::default(),
            fleet: Lock::default(),
            fleet_order: Lock::default(),
            members: Lock::default(),
            queues: Lock::default(),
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
        let input = positive(tokens.and_then(|t| t.input));
        let output = positive(tokens.and_then(|t| t.output));
        let cost = finish
            .cost
            .as_ref()
            .and_then(|c| c.total_cost)
            .unwrap_or_default();
        let mut metrics = self.metrics.lock();
        add_turn(&mut metrics.totals, input, output, cost);
        let row = metrics.per_session.entry(sid.to_owned()).or_default();
        add_turn(row, input, output, cost);
        metrics.turns_failed += u64::from(matches!(
            finish.status,
            Some(TurnStatus::Error | TurnStatus::Interrupted)
        ));
        let duration = positive(finish.duration_ms);
        metrics.duration_ms_total = metrics.duration_ms_total.saturating_add(duration);
    }

    pub(crate) fn touch_session(&self, sid: &str) {
        self.idle.lock().remove(sid);
    }

    pub(crate) fn session_busy(&self, sid: &str) -> bool {
        self.hub.current_turn(sid).is_some() || self.locks.lock().is_held(sid)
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
        if SessionLocks::is_shared(&lock) || self.hub.current_turn(sid).is_some() {
            return false;
        }
        self.clear_session_metrics(sid);
        if !self.hub.forget_idle(sid) {
            self.hub.discard_replay(sid);
        }
        true
    }

    pub(crate) fn set_queue(&self, sid: &str, turns: Vec<Turn>, held: Option<QueueHold>) {
        let mut queues = self.queues.lock();
        if turns.is_empty() && held.is_none() {
            queues.remove(sid);
        } else {
            queues.insert(sid.to_owned(), (turns, held));
        }
    }

    pub(crate) fn set_running_turn(&self, sid: &str, turn: Turn) {
        self.running_turns.lock().insert(sid.to_owned(), turn);
    }

    pub(crate) fn set_steps(&self, sid: &str, steps: vis_engine::step_view::Steps) {
        self.steps.lock().insert(sid.to_owned(), steps);
    }

    pub(crate) fn clear_running_turn(&self, sid: &str) {
        self.running_turns.lock().remove(sid);
        self.steps.lock().remove(sid);
    }

    pub(crate) fn lock(&self, sid: &str) -> Arc<Mutex<()>> {
        self.locks.lock().get(sid)
    }

    /// Hold the session in the hub. The lock keeps a release out until the hub has it.
    async fn hold(&self, sid: &str) -> Arc<Mutex<()>> {
        let lock = self.lock(sid);
        let order = lock.lock().await;
        self.hub.ensure_session(sid);
        drop(order);
        lock
    }

    /// A client that comes back later gets the event again when it `is_kept`.
    pub(crate) async fn publish(
        &self,
        sid: &str,
        payload: Payload,
        is_kept: bool,
    ) -> Result<(), SequenceError> {
        self.publish_if(sid, payload, is_kept, |_| true).await
    }

    /// Publish what `keep` leaves of the event, or nothing when it says no. It runs when no
    /// wait is left, so a right that ended during the wait for the session still counts.
    pub(crate) async fn publish_if(
        &self,
        sid: &str,
        payload: Payload,
        is_kept: bool,
        keep: impl FnOnce(&mut Payload) -> bool + Send,
    ) -> Result<(), SequenceError> {
        let epoch = crate::host::project_work::generation(sid);
        let lock = self.lock(sid);
        let order = lock.lock().await;
        self.publish_locked(order, sid, payload, is_kept, epoch, keep)
            .await
    }

    /// `order` is the lock of the session. A caller that changes state and publishes the
    /// change holds it for both, so that the events keep the order of the changes.
    async fn publish_locked(
        &self,
        order: MutexGuard<'_, ()>,
        sid: &str,
        mut payload: Payload,
        is_kept: bool,
        epoch: u64,
        keep: impl FnOnce(&mut Payload) -> bool + Send,
    ) -> Result<(), SequenceError> {
        if let Payload::TurnStarted(start) = &mut payload {
            let running = self.running_turn(sid, start.turn_id.as_str());
            start.author = running.as_ref().and_then(|turn| turn.author.clone());
            if start.request_kind == Some(RequestKind::Council)
                && let Some(turn) = running
                && !turn.council.is_absent()
            {
                start.council = turn.council;
            }
        }
        let owner = self.member_row(sid).await;
        let is_member = !matches!(owner, Ok(None));
        let gateway = self.push.lock().upgrade();
        let tracker = gateway.as_ref().filter(|gw| {
            owner.as_ref().is_ok_and(|row| {
                forward_progress(row.as_deref(), || gw.team().tracks_progress(sid))
            })
        });
        let sent = crate::host::hand_over(|| {
            if !keep(&mut payload) {
                return Ok(None);
            }
            // The hub must retire the old turn even while the project is closed.
            let has_access = |row: &Option<Arc<str>>| crate::turns::has_access(row.as_deref());
            let is_open = crate::host::project_work::accepts(sid, epoch);
            let shown = if is_open && owner.as_ref().is_ok_and(has_access) {
                Some(payload)
            } else {
                bare_end(&payload)
            };
            let Some(payload) = shown else {
                return Ok(None);
            };
            let progress = tracker.and_then(|_| vis_gateway_core::agents::progress(&payload));
            self.admit(sid, payload, is_kept, is_member)?;
            Ok(Some(progress))
        })?;
        let Some(progress) = sent else {
            return Ok(());
        };
        drop(order);
        if let (Some(gw), Some(progress)) = (gateway, progress)
            && let Err(error) = CHILD
                .scope(
                    (sid.to_owned(), epoch),
                    // Only a child needs this part: its box keeps the usual future small.
                    Box::pin(vis_gateway_core::agents::child_progress(&gw, sid, progress)),
                )
                .await
        {
            glog!(session = sid; "Cannot publish child progress: {error:?}");
        }
        Ok(())
    }

    async fn member_row(&self, sid: &str) -> Result<Option<Arc<str>>, ()> {
        if let Some(is_member) = self.members.lock().get(sid) {
            return Ok(is_member.clone());
        }
        match self.store.session_record(sid.into()).await {
            Ok(Some(facts)) => {
                let owner = facts.session.owner_id.filter(|owner| owner != "local");
                let row = owner.map(Arc::from);
                self.members.lock().insert(sid.into(), row.clone());
                Ok(row)
            }
            Ok(None) => Err(()),
            Err(error) => {
                glog!(session = sid; "Cannot read the owner of the session: {error:?}");
                Err(())
            }
        }
    }

    async fn is_member(&self, sid: &str) -> bool {
        !matches!(self.member_row(sid).await, Ok(None))
    }

    /// Publish the end of a session, then drop what the host keeps of it.
    async fn end_session(&self, sid: &str) {
        let lock = self.lock(sid);
        let _guard = lock.lock().await;
        if let Ok(owner) = self.member_row(sid).await {
            crate::host::hand_over(|| self.admit_deletion(sid, owner.as_deref()));
        }
        self.members.lock().remove(sid);
        self.hub.forget(sid);
        self.queues.lock().remove(sid);
        self.clear_running_turn(sid);
        self.clear_session_metrics(sid);
    }

    /// The caller holds the lock of the session and hands over in one step.
    fn admit_deletion(&self, sid: &str, owner: Option<&str>) {
        if !crate::turns::has_access(owner) {
            return;
        }
        let deleted = Arc::new(Payload::SessionDeleted(SessionDeleted {}));
        let _ = self.admit(sid, deleted.clone(), false, owner.is_some());
        if owner.is_none() {
            let now = self.clock.wall_ms();
            let _ = self.hub.publish_fleet(Some(sid), now, deleted);
        }
    }

    /// The caller holds the lock of the session and hands over in one step.
    fn admit_end(
        &self,
        sid: &str,
        end: TurnEnded,
        owner: Option<&str>,
    ) -> Result<(), SequenceError> {
        if !crate::turns::has_access(owner) {
            return Ok(());
        }
        self.admit(sid, Payload::from(end), true, owner.is_some())
    }

    /// The caller holds the lock of the session. The fleet stream and the phones
    /// belong to the owner of the gateway, so they get nothing of a member.
    fn admit(
        &self,
        sid: &str,
        payload: impl Into<Arc<Payload>>,
        is_kept: bool,
        is_member: bool,
    ) -> Result<(), SequenceError> {
        let payload = payload.into();
        let now = self.clock.wall_ms();
        if is_member {
            // News of the whole host is only for its owner.
            let is_host_news = matches!(&*payload, Payload::ExtensionsReloaded(_))
                || matches!(&*payload, Payload::Notification(notice)
                    if notice.scope == vis_contract::sessions::Reach::Global);
            if is_host_news {
                return Ok(());
            }
            self.hub
                .publish_private(sid, now, payload.clone(), is_kept)?;
            self.update_fleet(sid, now, &payload, true);
            return Ok(());
        }
        let event = self.hub.publish(sid, now, payload, is_kept)?;
        self.update_fleet(sid, now, event.payload(), false);
        if let Some(gateway) = self.push.lock().upgrade() {
            crate::push::on_event(gateway, &event);
        }
        Ok(())
    }

    fn update_fleet(&self, sid: &str, now: u64, payload: &Payload, is_member: bool) {
        let _order = self.fleet_order.lock();
        // A client that reads after the event must see the new state.
        let changed = self.fleet.lock().apply(sid, payload);
        if is_member {
            return;
        }
        for (sid, status) in changed {
            let status = Payload::SessionStatus(status);
            let _ = self.hub.publish_fleet(Some(&sid), now, status);
        }
    }

    /// Publish the ends of the turns that the store closed because their gateway is gone.
    pub(crate) async fn end_dead_turns(&self, runs: Vec<vis_store::AbandonedRun>) {
        for run in runs {
            let (sid, tid) = (run.session_id, run.turn_id);
            let lock = self.lock(&sid);
            let _order = lock.lock().await;
            let end = self.dead_turn_end(&sid, &tid).await;
            let Ok(owner) = self.member_row(&sid).await else {
                continue;
            };
            let sent = crate::host::hand_over(|| self.admit_end(&sid, end, owner.as_deref()));
            if let Err(error) = sent {
                glog!(session = sid; "Cannot publish the end of turn {tid}: {error:?}");
            }
        }
    }

    async fn dead_turn_end(&self, sid: &str, tid: &str) -> TurnEnded {
        let mut end = TurnEnded::new(tid.into(), TurnSettledStatus::Interrupted);
        end.error = Some(crate::store::GATEWAY_STOPPED.into());
        let row = self.store.saved_turn(sid.into(), tid.into()).await;
        end.request_kind = row.ok().flatten().map(|row| row.meta.request_kind);
        // A push alert leaves out a subagent.
        let child = self.store.agent_get(sid.into()).await;
        end.subagent = matches!(child, Ok(Some(_))).then_some(true);
        // The end names each step, so a client reads the ones that it missed.
        let read = StepRead::NONE;
        match self.store.turn_steps(sid.into(), tid.into(), read).await {
            Ok(Some(found)) => end.steps = Some(found.revisions),
            Ok(None) => {}
            Err(error) => glog!(session = sid; "Cannot read the steps of turn {tid}: {error:?}"),
        }
        end
    }
}

impl Events for NativeEvents {
    fn metrics(&self) -> GatewayMetrics {
        let m = self.metrics.lock();
        let (sessions, replay) = self.hub.retention_counts();
        let queued = self
            .queues
            .lock()
            .values()
            .map(|(turns, _)| turns.len())
            .sum();
        let slots = &self.turn_slots;
        GatewayMetrics {
            sessions_tracked: count(sessions),
            replay_events_retained: count(replay),
            turns_queued: count(queued),
            turn_concurrency_limit: count(slots.limit),
            turns_executing: count(slots.limit - slots.permits.available_permits()),
            turns_waiting: count(slots.waiting.load(Ordering::SeqCst)),
            turns_total: m.totals.turns,
            tokens_input: m.totals.tokens_input,
            tokens_output: m.totals.tokens_output,
            cost_total: m.totals.cost_total,
            turns_failed: m.turns_failed,
            duration_ms_total: m.duration_ms_total,
            per_session: m.per_session.clone(),
            ..GatewayMetrics::default()
        }
    }

    fn block_activity<'a>(&'a self, sid: &'a str, new: BlockActivity) -> ApiFuture<'a, ()> {
        Box::pin(async move {
            let epoch = crate::host::project_work::generation(sid);
            let Some(steps) = self.steps.lock().get(sid).cloned() else {
                return Ok(());
            };
            let lock = self.lock(sid);
            let order = lock.lock().await;
            let Ok(owner) = self.member_row(sid).await else {
                return Ok(());
            };
            let apply = || steps.lock().activity(new.position, new.index, new.activity);
            let change = crate::host::hand_over(|| {
                let accepts = crate::host::project_work::accepts(sid, epoch)
                    && crate::turns::has_access(owner.as_deref());
                accepts.then(apply).flatten()
            });
            let Some(change) = change else {
                return Ok(());
            };
            let failed =
                || ApiError::new(500, "internal-error", "The event sequence is unavailable.");
            self.publish_locked(order, sid, change.event, true, epoch, |_| true)
                .await
                .map_err(|_| failed())
        })
    }

    fn publish_view<'a>(
        &'a self,
        sid: Option<&'a str>,
        ts: u64,
        payload: Payload,
        durable: bool,
    ) -> ApiFuture<'a, ()> {
        Box::pin(async move {
            let failed =
                || ApiError::new(500, "internal-error", "The event sequence is unavailable.");
            if let Some(sid) = sid {
                let sent = self
                    .publish_if(sid, payload, durable, |_| is_source_open())
                    .await;
                return sent.map_err(|_| failed());
            }
            self.hub
                .publish_fleet(None, ts, payload.clone())
                .map_err(|_| failed())?;
            if payload.kind() == Kind::ExtensionsReloaded {
                for sid in self.hub.tracked_sessions() {
                    self.publish(&sid, payload.clone(), true)
                        .await
                        .map_err(|_| failed())?;
                }
            }
            Ok(())
        })
    }

    fn hub(&self) -> &Hub {
        &self.hub
    }

    fn running_turn(&self, sid: &str, turn: &str) -> Option<Turn> {
        let rows = self.running_turns.lock();
        let row = rows.get(sid)?;
        (row.turn_id.as_str() == turn).then(|| row.clone())
    }

    fn running_client(&self, sid: &str) -> Option<String> {
        let turn = self.current_turn(sid)?;
        self.running_turn(sid, &turn)?.idempotency_key
    }

    fn queued(&self, sid: &str) -> Vec<Turn> {
        let queues = self.queues.lock();
        queues
            .get(sid)
            .map_or_else(Vec::new, |(turns, _)| turns.clone())
    }

    fn queue_paused(&self, sid: &str) -> Option<QueuePaused> {
        let queues = self.queues.lock();
        let (turns, hold) = queues.get(sid)?;
        hold.map(|hold| hold.marker(turns.len()))
    }

    fn awaiting_count(&self, sid: &str) -> usize {
        self.fleet.lock().open_questions(sid)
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
            let lease = self.hold(sid).await;
            if !self.session_exists(sid).await? {
                self.hub.forget(sid);
                return Ok(None);
            }
            Ok((!self.hub.attach_fenced(sid)).then(|| LoadedSession::new(lease)))
        })
    }

    fn load_attach_detail<'a>(&'a self, sid: &'a str) -> ApiFuture<'a, ()> {
        Box::pin(async move {
            self.load_session(sid).await?;
            Ok(())
        })
    }

    fn load_session<'a>(&'a self, sid: &'a str) -> ApiFuture<'a, Option<LoadedSession>> {
        Box::pin(async move {
            let Some(facts) = self.store.session_get(sid.to_owned()).await? else {
                return Ok(None);
            };
            self.touch_session(sid);
            let lease = self.hold(sid).await;
            // A client drops the task events up to this head. A task that changes after it
            // sends an event, also when the rows below have the change already.
            let head = self.hub.head(sid).unwrap_or_default();
            let gateway = self.push.lock().upgrade();
            let (tasks, (agents, team_clocks)) = match gateway {
                Some(gateway) => (
                    gateway
                        .services()
                        .shell
                        .work(sid.to_owned(), WorkCall::Tasks)
                        .await?
                        .into_tasks(),
                    // The attach detail gives the whole team, so a client that
                    // comes back from the background sees it again.
                    vis_gateway_core::agents::team_frame(&gateway, sid).await?,
                ),
                None => Default::default(),
            };
            self.hub.set_metadata(
                sid,
                ReadyMetadata {
                    goal: facts.session.goal,
                    agent_name: Some("Vis".into()),
                    tasks: Some((head, tasks)),
                    agents,
                    team_clocks,
                },
            );
            Ok(Some(LoadedSession::new(lease)))
        })
    }

    fn created(&self, facts: &SessionFacts) {
        self.hub.create_session(&facts.session.id);
        let is_member = facts.is_member();
        let owner = facts.session.owner_id.as_deref().filter(|_| is_member);
        self.members
            .lock()
            .insert(facts.session.id.clone(), owner.map(Arc::from));
        // The fleet stream belongs to the owner of the gateway.
        if is_member {
            return;
        }
        let session = &facts.session;
        let created = Payload::SessionCreated(SessionCreated {
            root: facts.root.clone(),
            project_id: session.project_id.clone(),
            space_ids: (!session.space_ids.is_empty()).then(|| session.space_ids.clone()),
        });
        let _ = self
            .hub
            .publish_fleet(Some(&session.id), self.clock.wall_ms(), created);
    }

    fn renamed<'a>(&'a self, sid: &'a str, title: &'a str) -> BoxFuture<'a, ()> {
        self.renamed_at(sid, title, crate::host::project_work::generation(sid))
    }

    fn renamed_at<'a>(
        &'a self,
        sid: &'a str,
        title: &'a str,
        project_epoch: u64,
    ) -> BoxFuture<'a, ()> {
        Box::pin(async move {
            let updated = Payload::SessionTitleUpdated(TitleUpdated::new(title.to_owned()));
            let lock = self.lock(sid);
            let order = lock.lock().await;
            let _ = self
                .publish_locked(order, sid, updated, true, project_epoch, |_| true)
                .await;
        })
    }

    fn deleting<'a>(&'a self, sessions: &'a [String]) -> BoxFuture<'a, ()> {
        Box::pin(async move {
            for sid in sessions {
                // The row is gone when `deleted` asks for the owner.
                self.is_member(sid).await;
            }
        })
    }

    fn deleted<'a>(&'a self, sessions: &'a [String]) -> BoxFuture<'a, ()> {
        Box::pin(async move {
            for sid in sessions {
                self.end_session(sid).await;
            }
        })
    }
}

#[cfg(test)]
mod tests;
