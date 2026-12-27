use crate::{
    Event, Kind, Limits, Page, Payload, ReadyMetadata,
    replay::{Entry, Plan, Session},
};
use serde_json::Value;
use std::{
    collections::{HashMap, HashSet, VecDeque},
    sync::{Arc, Weak},
    task::{Context, Poll, Waker},
    time::{Duration, Instant},
};
use vis_codec::lock::Lock;
use vis_contract::{
    event::{Notification, SessionDeleted},
    gateway::{Step, StepRevision},
};

pub(crate) mod attach;
pub use attach::{
    AttachControl, AttachDeleteFence, AttachError, AttachGeneration, AttachHandle, AttachOwner,
    Attachment,
};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SequenceError {
    Exhausted,
    NotIncreasing,
}

/// The session owner calls `ensure_session` on read/create and `forget` on delete.
/// The event owner calls `publish` with a canonical payload.
#[derive(Clone)]
pub struct Hub {
    limits: Limits,
    /// The sequence number before the first event of a session that is older than the hub.
    start: u64,
    /// Lock it before the queue of a subscriber or of a connection, never after.
    state: Arc<Lock<State>>,
}

#[derive(Debug, Default)]
struct State {
    sessions: HashMap<String, Session>,
    /// The last sequence numbers of the idle sessions that the hub no longer holds.
    heads: HashMap<String, u64>,
    replay_bytes: usize,
    fleet_seq: u64,
    subscribers: Vec<Weak<Lock<Queue>>>,
    held_notices: HashMap<String, Vec<Notification>>,
    attach: HashMap<String, Weak<Lock<attach::AttachQueue>>>,
    attach_epoch: Option<Arc<str>>,
    fenced: HashMap<String, usize>,
}

impl State {
    /// Hold a session unless a delete runs.
    fn admit(&mut self, sid: &str, start: u64) {
        if !self.fenced.contains_key(sid) {
            self.session(sid, start);
        }
    }

    /// The session, with its old head when the hub had it before.
    fn session(&mut self, sid: &str, start: u64) -> &mut Session {
        self.sessions.entry(sid.into()).or_insert_with(|| {
            let head = self.heads.remove(sid).unwrap_or(start);
            Session::seeded(head)
        })
    }
}

impl std::fmt::Debug for Hub {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.debug_struct("Hub").finish_non_exhaustive()
    }
}

impl Default for Hub {
    fn default() -> Self {
        Self::new(Limits::default())
    }
}

impl Hub {
    pub fn new(limits: Limits) -> Self {
        Self::starting_at(0, limits)
    }

    /// Number the events of an older session from `start`. A process gives its start time. Its
    /// numbers are then above those of the process before it, so a client that comes back
    /// with an old cursor is below the floor and repairs.
    pub fn starting_at(start: u64, mut limits: Limits) -> Self {
        limits.page_count = limits.page_count.max(1);
        Self {
            limits,
            start,
            state: Arc::default(),
        }
    }

    /// Hold a session that nobody had before. Its numbers start at zero, so the cursor
    /// zero gives a client all its events.
    pub fn create_session(&self, sid: &str) {
        self.state.lock().admit(sid, 0);
    }

    pub fn ensure_session(&self, sid: &str) {
        self.state.lock().admit(sid, self.start);
    }

    pub fn set_metadata(&self, sid: &str, metadata: ReadyMetadata) -> bool {
        let mut state = self.state.lock();
        let Some(session) = state.sessions.get_mut(sid) else {
            return false;
        };
        session.metadata = metadata;
        true
    }

    pub fn forget(&self, sid: &str) {
        let mut state = self.state.lock();
        if let Some(session) = state.sessions.remove(sid) {
            state.replay_bytes = state.replay_bytes.saturating_sub(session.ring_bytes());
        }
        state.heads.remove(sid);
        state.held_notices.remove(sid);
        let wakes = Self::forget_attach(&mut state, sid);
        drop(state);
        wake(wakes);
    }

    /// Drop a settled session's replay. Its sequence head remains valid.
    pub fn discard_replay(&self, sid: &str) {
        let mut state = self.state.lock();
        if let Some(session) = state.sessions.get_mut(sid)
            && session.current_turn().is_none()
        {
            let dropped = session.discard_replay(usize::MAX);
            state.replay_bytes = state.replay_bytes.saturating_sub(dropped);
        }
    }

    /// Forget a quiet session, but keep notices intended for its next subscriber.
    /// True when the hub has nothing left of the session.
    pub fn forget_idle(&self, sid: &str) -> bool {
        let mut state = self.state.lock();
        if Self::watched(&state, sid)
            || state
                .sessions
                .get(sid)
                .is_some_and(|session| session.current_turn().is_some())
        {
            return false;
        }
        if let Some(session) = state.sessions.remove(sid) {
            state.replay_bytes = state.replay_bytes.saturating_sub(session.ring_bytes());
            state.heads.insert(sid.into(), session.head);
        }
        true
    }

    /// Drop idle replay buffers without forgetting their sequence heads.
    pub fn expire_replay(&self, now: Instant, idle: Duration) {
        self.trim_replay(Some((now, idle)));
    }

    /// Recheck the budget after a watcher has disconnected.
    pub fn trim_replay_budget(&self) {
        self.trim_replay(None);
    }

    fn trim_replay(&self, expiry: Option<(Instant, Duration)>) {
        let mut state = self.state.lock();
        if expiry.is_none() && state.replay_bytes <= self.limits.total_ring_bytes {
            return;
        }
        let held = Self::held(&state);
        let mut candidates: Vec<_> = state
            .sessions
            .iter()
            .filter_map(|(sid, session)| {
                let used = session.last_publish?;
                if session.ring_bytes() == 0
                    || session.current_turn().is_some()
                    || expiry.is_some_and(|(now, idle)| now.saturating_duration_since(used) < idle)
                    || held.contains(sid)
                {
                    return None;
                }
                Some((used, sid.clone()))
            })
            .collect();
        candidates.sort_unstable();
        for (_, sid) in candidates {
            if expiry.is_none() && state.replay_bytes <= self.limits.total_ring_bytes {
                break;
            }
            if let Some(session) = state.sessions.get_mut(&sid) {
                let dropped = session.discard_replay(usize::MAX);
                state.replay_bytes = state.replay_bytes.saturating_sub(dropped);
            }
        }
    }

    /// Hold a session notice until a live client opens this session.
    /// A live subscriber gets the notice now instead.
    pub fn hold_notice(&self, sid: &str, notice: Notification) -> Option<Notification> {
        let mut state = self.state.lock();
        if Self::watched(&state, sid) {
            return Some(notice);
        }
        let held = state.held_notices.entry(sid.into()).or_default();
        held.retain(|row| row.notice_id != notice.notice_id);
        held.push(notice);
        if held.len() > 20 {
            held.remove(0);
        }
        None
    }

    /// The new live stream is registered before these notices are published.
    pub fn take_notices(&self, sid: &str) -> Vec<Notification> {
        self.state
            .lock()
            .held_notices
            .remove(sid)
            .unwrap_or_default()
    }

    /// Return notices whose flush was interrupted. Newer notices win by ID.
    pub fn restore_notices(&self, sid: &str, mut pending: Vec<Notification>) {
        let mut state = self.state.lock();
        if pending.is_empty() || !state.sessions.contains_key(sid) {
            return;
        }
        let held = state.held_notices.entry(sid.into()).or_default();
        pending.retain(|row| !held.iter().any(|new| new.notice_id == row.notice_id));
        pending.append(held);
        let excess = pending.len().saturating_sub(20);
        pending.drain(..excess);
        *held = pending;
    }

    /// A live client has the session open: an attach watch or a session stream.
    pub fn is_watched(&self, sid: &str) -> bool {
        Self::watched(&self.state.lock(), sid)
    }

    fn watched(state: &State, sid: &str) -> bool {
        Self::has_attach_watcher(state, sid) || Self::has_subscriber(state, sid)
    }

    /// The sessions that `is_watched` names, without the streams of members. One member can watch many
    /// sessions, so such a stream keeps no replay and no idle worker alive.
    pub fn held_sessions(&self) -> HashSet<String> {
        Self::held(&self.state.lock())
    }

    fn held(state: &State) -> HashSet<String> {
        let mut held = Self::owner_watches(state);
        for queue in state.subscribers.iter().filter_map(Weak::upgrade) {
            let queue = queue.lock();
            if !queue.closed {
                held.insert(queue.sid.clone());
            }
        }
        held
    }

    fn has_subscriber(state: &State, sid: &str) -> bool {
        state
            .subscribers
            .iter()
            .filter_map(Weak::upgrade)
            .any(|queue| {
                let queue = queue.lock();
                !queue.closed && queue.sid == sid
            })
    }

    pub fn head(&self, sid: &str) -> Option<u64> {
        Some(self.state.lock().sessions.get(sid)?.head)
    }

    /// The last sequence number of a session, also when the hub does not hold it.
    pub fn cursor(&self, sid: &str) -> u64 {
        let state = self.state.lock();
        let held = state.sessions.get(sid).map(|session| session.head);
        held.unwrap_or_else(|| self.idle_head(&state, sid))
    }

    fn idle_head(&self, state: &State, sid: &str) -> u64 {
        state.heads.get(sid).copied().unwrap_or(self.start)
    }

    /// The open step of the running turn `turn_id`, or its last closed one.
    pub fn live_step(&self, sid: &str, turn_id: &str) -> Option<Step> {
        let state = self.state.lock();
        let turn = state.sessions.get(sid)?.live_turn.as_deref()?;
        (turn.turn_id() == turn_id)
            .then(|| turn.step().cloned())
            .flatten()
    }

    /// Give attach the revisions of the steps that an earlier run of `turn_id` stored.
    pub fn seed_steps(&self, sid: &str, turn_id: &str, revisions: Vec<StepRevision>) {
        let mut state = self.state.lock();
        if let Some(turn) = state
            .sessions
            .get_mut(sid)
            .and_then(|session| session.live_turn.as_mut())
            .filter(|turn| turn.turn_id() == turn_id)
        {
            Arc::make_mut(turn).seed_steps(revisions);
        }
    }

    pub fn current_turn(&self, sid: &str) -> Option<String> {
        self.state
            .lock()
            .sessions
            .get(sid)?
            .current_turn()
            .map(str::to_owned)
    }

    /// Sequence of the active turn's start, not the current publication head.
    pub fn turn_start_seq(&self, sid: &str, id: &str) -> Option<u64> {
        self.state.lock().sessions.get(sid)?.turn_start_seq(id)
    }

    /// Drop the open step only if it still belongs to the captured publisher.
    pub fn park_attach_turn(&self, sid: &str, turn: &str, start_seq: u64) {
        let mut state = self.state.lock();
        if let Some(session) = state.sessions.get_mut(sid) {
            session.park_turn(turn, start_seq);
        }
    }

    /// Park the open step of a turn that has a recorded start.
    pub fn park_started_attach_turn(&self, sid: &str, turn: &str) {
        if let Some(start) = self.turn_start_seq(sid, turn) {
            self.park_attach_turn(sid, turn, start);
        }
    }

    pub fn floor(&self, sid: &str) -> Option<u64> {
        Some(self.state.lock().sessions.get(sid)?.floor)
    }

    /// Read one unfiltered page with a gap at the storage boundary, without a rewind field.
    /// A session that the hub does not hold has no events: its page only tells to repair.
    pub fn raw_since(&self, sid: &str, cursor: i64, ts: u64) -> Page {
        let state = self.state.lock();
        state.sessions.get(sid).map_or_else(
            || Session::seeded(self.idle_head(&state, sid)).since(sid, cursor, ts, self.limits),
            |session| session.since(sid, cursor, ts, self.limits),
        )
    }

    pub fn tasks_since(&self, sid: &str, cursor: i64, ts: u64) -> Option<Page> {
        let state = self.state.lock();
        Some(
            state
                .sessions
                .get(sid)?
                .tasks_since(sid, cursor, ts, self.limits),
        )
    }

    /// Take the next number and publish. Only one publisher of a session can use this: the
    /// number and the event take the lock one after the other.
    pub fn publish(
        &self,
        sid: &str,
        ts: u64,
        payload: &Payload,
        store: bool,
    ) -> Result<Arc<Event>, SequenceError> {
        let event = self.publish_private(sid, ts, payload, store)?;
        if let Payload::SessionTitleUpdated(title) = payload
            && title.titled_session_id.is_none()
        {
            // A fleet error cannot undo a session publication.
            let _ = self.publish_fleet(Some(sid), ts, payload);
        }
        Ok(event)
    }

    /// As `publish`, but the fleet hears nothing of it.
    pub fn publish_private(
        &self,
        sid: &str,
        ts: u64,
        payload: &Payload,
        store: bool,
    ) -> Result<Arc<Event>, SequenceError> {
        let seq = self
            .cursor(sid)
            .checked_add(1)
            .ok_or(SequenceError::Exhausted)?;
        self.deliver(Event::new(sid, seq, ts, payload), store)
    }

    fn deliver(&self, event: Event, store: bool) -> Result<Arc<Event>, SequenceError> {
        // All sessions share the lock, so do the work on the content of the event before it.
        let entry = Entry::new(event, store);
        let event = entry.event.clone();
        let reference =
            (entry.bytes > attach::LIVE_REFERENCE_BYTES).then(|| event.replay_elision());
        let message = Message::Session(event.clone());
        let (wakes, over) = {
            let mut state = self.state.lock();
            let session = state.session(event.sid(), self.start);
            if event.seq() <= session.head {
                return Err(SequenceError::NotIncreasing);
            }
            let previous = session.ring_bytes();
            session.accept(&entry, self.limits);
            let bytes = session.ring_bytes();
            state.replay_bytes = state
                .replay_bytes
                .saturating_sub(previous)
                .saturating_add(bytes);
            let mut wakes = self.offer(&mut state, &event);
            wakes.extend(Self::offer_attach(&mut state, &message, reference.as_ref()));
            if event.kind() == Kind::SessionDeleted {
                state.held_notices.remove(event.sid());
            }
            (wakes, state.replay_bytes > self.limits.total_ring_bytes)
        };
        if over {
            self.trim_replay(None);
        }
        wake(wakes);
        Ok(event)
    }

    /// The fleet owner calls this for changes to its snapshot. Fleet sequence
    /// numbers are independent and are never SSE IDs.
    pub fn publish_fleet(
        &self,
        sid: Option<&str>,
        ts: u64,
        payload: &Payload,
    ) -> Result<(), SequenceError> {
        let wakes = {
            let mut state = self.state.lock();
            let seq = state
                .fleet_seq
                .checked_add(1)
                .ok_or(SequenceError::Exhausted)?;
            state.fleet_seq = seq;
            let frame = crate::event::fleet_frame(sid, seq, ts, payload);
            let message = Message::Fleet(Arc::new(frame));
            Self::offer_attach(&mut state, &message, None)
        };
        wake(wakes);
        Ok(())
    }

    pub fn tracked_sessions(&self) -> Vec<String> {
        self.state.lock().sessions.keys().cloned().collect()
    }

    pub fn has_fleet_subscriber(&self) -> bool {
        Self::has_attach_fleet(&self.state.lock())
    }

    fn offer(&self, state: &mut State, event: &Arc<Event>) -> Vec<Waker> {
        let mut wakes = Vec::new();
        let sid = event.sid();
        state.subscribers.retain(|weak| {
            let Some(queue) = weak.upgrade() else {
                return false;
            };
            let mut queue = queue.lock();
            if queue.sid == sid {
                if queue.pending.len() >= self.limits.queue_count {
                    queue.closed = true;
                    queue.pending.clear();
                } else {
                    queue.pending.push_back(event.clone());
                }
                wakes.extend(queue.waker.take());
            }
            !queue.closed
        });
        wakes
    }

    pub fn subscribe_raw(
        &self,
        (sid, cursor): (String, i64),
        ts: u64,
        client_id: Option<&str>,
    ) -> Subscription {
        let mut state = self.state.lock();
        let open = match state.sessions.get(&sid) {
            Some(session) => Open::Replay(session.plan(&sid, cursor, ts, self.limits)),
            None => Open::Deleted(Event::new(
                &sid,
                u64::try_from(cursor).unwrap_or_default().saturating_add(1),
                ts,
                &Payload::SessionDeleted(SessionDeleted {}),
            )),
        };
        let known = matches!(open, Open::Replay(_));
        let queue = Arc::new(Lock::new(Queue {
            sid,
            client_id: client_id.map(str::to_owned),
            ..Queue::default()
        }));
        state.subscribers.retain(|w| w.strong_count() > 0);
        // Track the lease even for a missing session until its final frame is sent.
        state.subscribers.push(Arc::downgrade(&queue));
        Subscription {
            queue,
            open: Some(open),
            replay: VecDeque::new(),
            last: 0,
            limits: self.limits,
            missing: !known,
        }
    }

    /// Count tracked sessions and retained replay frames, not stored rows.
    pub fn retention_counts(&self) -> (usize, usize) {
        let state = self.state.lock();
        (
            state.sessions.len(),
            state.sessions.values().map(Session::retained_count).sum(),
        )
    }

    /// Count live subscriptions and running turns, not historical weak references.
    pub fn activity_counts(&self) -> (usize, usize) {
        let state = self.state.lock();
        let subscriptions = state
            .subscribers
            .iter()
            .filter_map(Weak::upgrade)
            .filter(|queue| !queue.lock().closed)
            .count();
        let running = state
            .sessions
            .values()
            .filter(|session| session.current_turn().is_some())
            .count();
        (
            subscriptions.saturating_add(Self::attach_count(&state)),
            running,
        )
    }

    /// Wake and close all streams that belong to a released client lease.
    pub fn release_client(&self, id: &str) {
        let mut state = self.state.lock();
        let mut wakes = Self::release_attach(&mut state, id);
        state.subscribers.retain(|weak| {
            let Some(queue) = weak.upgrade() else {
                return false;
            };
            let mut queue = queue.lock();
            if queue.client_id.as_deref() == Some(id) {
                queue.closed = true;
                queue.pending.clear();
                wakes.extend(queue.waker.take());
            }
            !queue.closed
        });
        drop(state);
        wake(wakes);
    }

    pub(crate) fn attach_range(
        &self,
        sid: &str,
        after: u64,
        head: u64,
        limit: usize,
    ) -> Option<Vec<Arc<Event>>> {
        self.state
            .lock()
            .sessions
            .get(sid)?
            .attach_range(after, head, limit)
    }
}

fn wake(wakers: Vec<Waker>) {
    for waker in wakers {
        waker.wake();
    }
}

#[derive(Clone, Debug)]
enum Message {
    Session(Arc<Event>),
    Fleet(Arc<Value>),
}

#[derive(Debug, Default)]
struct Queue {
    pending: VecDeque<Arc<Event>>,
    sid: String,
    client_id: Option<String>,
    closed: bool,
    waker: Option<Waker>,
}

#[derive(Debug)]
enum Open {
    Replay(Plan),
    Continuation(Plan),
    Deleted(Event),
}

#[derive(Debug)]
pub struct Subscription {
    queue: Arc<Lock<Queue>>,
    open: Option<Open>,
    replay: VecDeque<Arc<Event>>,
    last: u64,
    limits: Limits,
    missing: bool,
}

impl Subscription {
    fn dedup(&mut self, event: &Event) -> Option<Value> {
        if event.seq() <= self.last {
            return None;
        }
        self.last = event.seq();
        Some(event.as_wire().clone())
    }

    pub fn poll_event(&mut self, cx: &mut Context<'_>, ts: u64) -> Poll<Option<Value>> {
        loop {
            if self.queue.lock().closed {
                return Poll::Ready(None);
            }
            if let Some(event) = self.replay.pop_front() {
                if let Some(event) = self.dedup(&event) {
                    return Poll::Ready(Some(event));
                }
                continue;
            }
            if let Some(open) = self.open.take() {
                if let Some(event) = self.poll_open(open, ts) {
                    return Poll::Ready(Some(event));
                }
                continue;
            }
            if self.missing {
                return Poll::Ready(None);
            }
            let event = {
                let mut queue = self.queue.lock();
                match queue.pending.pop_front() {
                    Some(event) => event,
                    // A close since the first check found no waker to wake.
                    None if queue.closed => return Poll::Ready(None),
                    None => {
                        if queue
                            .waker
                            .as_ref()
                            .is_none_or(|old| !old.will_wake(cx.waker()))
                        {
                            queue.waker = Some(cx.waker().clone());
                        }
                        return Poll::Pending;
                    }
                }
            };
            if let Some(event) = self.dedup(&event) {
                return Poll::Ready(Some(event));
            }
        }
    }

    fn poll_open(&mut self, open: Open, ts: u64) -> Option<Value> {
        match open {
            Open::Deleted(event) => {
                self.queue.lock().closed = true;
                Some(event.into_wire())
            }
            Open::Replay(mut plan) => {
                self.last = plan.cursor;
                let ready = std::mem::take(&mut plan.ready);
                self.open = Some(Open::Continuation(plan));
                Some(ready)
            }
            Open::Continuation(mut plan) => {
                if let Some(gap) = plan.gap.take() {
                    self.last = gap.seq();
                    return Some(gap.into_wire());
                }
                let page = plan.pages.pop_front()?;
                let Some(frames) = page.read(self.limits) else {
                    return self.dedup(&Event::gap(&plan.sid, plan.through, ts));
                };
                self.replay.extend(frames);
                self.open = Some(Open::Continuation(plan));
                None
            }
        }
    }
}
