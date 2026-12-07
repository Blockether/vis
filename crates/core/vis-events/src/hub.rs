use crate::{
    Event, Fields, Kind, Limits, Page, ReadyMetadata, Replay, fleet_ready,
    replay::{Plan, Session},
};
use serde_json::{Value, json};
use std::{
    cell::RefCell,
    collections::{HashMap, HashSet, VecDeque},
    rc::{Rc, Weak},
    task::{Context, Poll, Waker},
};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SequenceError {
    Exhausted,
    NotIncreasing,
}

/// The session owner calls `ensure_session` on read/create and `forget` on delete.
/// The event owner calls `publish` or `publish_reserved` with a canonical payload.
#[derive(Debug)]
pub struct Hub {
    limits: Limits,
    state: RefCell<State>,
}

#[derive(Debug, Default)]
struct State {
    sessions: HashMap<String, Session>,
    fleet_seq: u64,
    subscribers: Vec<Weak<RefCell<Queue>>>,
    held_notices: HashMap<String, Vec<Fields>>,
}

impl Default for Hub {
    fn default() -> Self {
        Self::new(Limits::default())
    }
}

impl Hub {
    pub fn new(mut limits: Limits) -> Self {
        limits.page_count = limits.page_count.max(1);
        Self {
            limits,
            state: RefCell::default(),
        }
    }

    /// Seed a new session from its journal high-water. After a restart the
    /// ring has no older data, so a client below this floor must repair.
    pub fn ensure_session(&self, sid: &str, high_water: u64) {
        self.state
            .borrow_mut()
            .sessions
            .entry(sid.into())
            .or_insert_with(|| Session::seeded(high_water));
    }

    pub fn set_metadata(&self, sid: &str, metadata: ReadyMetadata) -> bool {
        let mut state = self.state.borrow_mut();
        let Some(session) = state.sessions.get_mut(sid) else {
            return false;
        };
        session.metadata = metadata;
        true
    }

    pub fn set_recovered_task_ends(&self, sid: &str, mut events: Vec<Event>) -> bool {
        let mut state = self.state.borrow_mut();
        let Some(session) = state.sessions.get_mut(sid) else {
            return false;
        };
        events.retain(|e| e.sid() == sid && e.kind() == Some(Kind::TaskEnded));
        events.sort_by_key(Event::seq);
        session.recovered_task_ends = events.into_iter().map(Rc::new).collect();
        true
    }

    pub fn forget(&self, sid: &str) {
        let mut state = self.state.borrow_mut();
        state.sessions.remove(sid);
        state.held_notices.remove(sid);
    }

    /// Hold a session notice until a live client opens this session.
    /// A live subscriber gets the notice now instead.
    pub fn hold_notice(&self, sid: &str, notice: Fields) -> Option<Fields> {
        let mut state = self.state.borrow_mut();
        if state
            .subscribers
            .iter()
            .filter_map(Weak::upgrade)
            .any(|queue| {
                let queue = queue.borrow();
                !queue.closed && queue.sids.contains(sid)
            })
        {
            return Some(notice);
        }
        let held = state.held_notices.entry(sid.into()).or_default();
        held.retain(|row| row.get("notice_id") != notice.get("notice_id"));
        held.push(notice);
        if held.len() > 20 {
            held.remove(0);
        }
        None
    }

    /// The new live stream is registered before these notices are published.
    pub fn take_notices(&self, sid: &str) -> Vec<Fields> {
        self.state
            .borrow_mut()
            .held_notices
            .remove(sid)
            .unwrap_or_default()
    }

    pub fn head(&self, sid: &str) -> Option<u64> {
        Some(self.state.borrow().sessions.get(sid)?.head)
    }

    pub fn current_turn(&self, sid: &str) -> Option<String> {
        self.state
            .borrow()
            .sessions
            .get(sid)?
            .current_turn()
            .map(str::to_owned)
    }

    /// Sequence of the active turn's start, not the current publication head.
    pub fn turn_start_seq(&self, sid: &str, id: &str) -> Option<u64> {
        self.state.borrow().sessions.get(sid)?.turn_start_seq(id)
    }

    pub fn floor(&self, sid: &str) -> Option<u64> {
        Some(self.state.borrow().sessions.get(sid)?.floor)
    }

    pub fn since(&self, sid: &str, cursor: i64, replay: Replay, ts: u64) -> Option<Page> {
        let state = self.state.borrow();
        Some(
            state
                .sessions
                .get(sid)?
                .since(sid, cursor, replay, ts, self.limits),
        )
    }

    pub fn tasks_since(&self, sid: &str, cursor: i64, ts: u64) -> Option<Page> {
        let state = self.state.borrow();
        Some(
            state
                .sessions
                .get(sid)?
                .tasks_since(sid, cursor, ts, self.limits),
        )
    }

    pub fn snapshot(&self, sid: &str, ts: u64) -> Option<Page> {
        let state = self.state.borrow();
        Some(state.sessions.get(sid)?.snapshot(sid, ts))
    }

    pub fn publish(
        &self,
        kind: Kind,
        sid: &str,
        ts: u64,
        fields: Fields,
        store: bool,
    ) -> Result<Rc<Event>, SequenceError> {
        let seq = self
            .head(sid)
            .unwrap_or(0)
            .checked_add(1)
            .ok_or(SequenceError::Exhausted)?;
        self.publish_reserved(Event::new(kind, sid, seq, ts, fields), store)
    }

    /// Apply an externally reserved number. The publisher must serialize
    /// reserve and publish for one session. Forwarded records must not be re-journaled.
    pub fn publish_reserved(&self, event: Event, store: bool) -> Result<Rc<Event>, SequenceError> {
        let local_title = event.kind() == Some(Kind::SessionTitleUpdated)
            && event.as_wire()["titled_session_id"].is_null();
        let event = self.deliver(event, store)?;
        if local_title && self.has_fleet_subscriber() {
            let fields = [("title".into(), event.as_wire()["title"].clone())]
                .into_iter()
                .collect();
            // A fleet error cannot undo a session publication.
            let _ = self.publish_fleet(
                Kind::SessionTitleUpdated,
                Some(event.sid()),
                event.as_wire()["ts"].as_u64().unwrap_or(0),
                fields,
            );
        }
        Ok(event)
    }

    fn deliver(&self, event: Event, store: bool) -> Result<Rc<Event>, SequenceError> {
        let event = Rc::new(event);
        let wakes = {
            let mut state = self.state.borrow_mut();
            let session = state.sessions.entry(event.sid().into()).or_default();
            if event.seq() <= session.head {
                return Err(SequenceError::NotIncreasing);
            }
            session.accept(event.clone(), store, self.limits);
            self.offer(&mut state, &Message::Session(event.clone()))
        };
        wake(wakes);
        Ok(event)
    }

    /// Apply a record of a foreign producer to a known session. Keep its time,
    /// but assign a local sequence. Supply a durable reservation when available.
    pub fn ingest(
        &self,
        mut event: Event,
        store: bool,
        reserved: Option<u64>,
    ) -> Result<Option<Rc<Event>>, SequenceError> {
        let Some(head) = self.head(event.sid()) else {
            return Ok(None);
        };
        let seq = reserved
            .or_else(|| head.checked_add(1))
            .ok_or(SequenceError::Exhausted)?;
        event.resequence(seq);
        self.deliver(event, store).map(Some)
    }

    /// The fleet owner calls this for changes to its snapshot. Fleet sequence
    /// numbers are independent and are never SSE IDs.
    pub fn publish_fleet(
        &self,
        kind: Kind,
        sid: Option<&str>,
        ts: u64,
        mut fields: Fields,
    ) -> Result<(), SequenceError> {
        let wakes = {
            let mut state = self.state.borrow_mut();
            let seq = state
                .fleet_seq
                .checked_add(1)
                .ok_or(SequenceError::Exhausted)?;
            state.fleet_seq = seq;
            fields.insert("schema".into(), json!(1));
            fields.insert("type".into(), json!(kind.name()));
            if let Some(sid) = sid {
                fields.insert("session_id".into(), json!(sid));
            }
            fields.insert("seq".into(), json!(seq));
            fields.insert("ts".into(), json!(ts));
            fields.insert("scope".into(), json!("fleet"));
            crate::event::hash_map_order(&mut fields);
            self.offer(&mut state, &Message::Fleet(Rc::new(Value::Object(fields))))
        };
        wake(wakes);
        Ok(())
    }

    pub fn tracked_sessions(&self) -> Vec<String> {
        self.state.borrow().sessions.keys().cloned().collect()
    }

    pub fn has_fleet_subscriber(&self) -> bool {
        self.state
            .borrow()
            .subscribers
            .iter()
            .filter_map(Weak::upgrade)
            .any(|queue| {
                let queue = queue.borrow();
                queue.fleet && !queue.closed
            })
    }

    fn offer(&self, state: &mut State, message: &Message) -> Vec<Waker> {
        let mut wakes = Vec::new();
        state.subscribers.retain(|weak| {
            let Some(queue) = weak.upgrade() else {
                return false;
            };
            let mut queue = queue.borrow_mut();
            if queue.accepts(message) {
                if queue.pending.len() >= self.limits.queue_count {
                    queue.closed = true;
                    queue.pending.clear();
                } else {
                    queue.pending.push_back(message.clone());
                }
                wakes.extend(queue.waker.take());
            }
            !queue.closed
        });
        wakes
    }

    pub fn subscribe(
        &self,
        pairs: &[(String, i64)],
        fleet: bool,
        replay: Replay,
        ts: u64,
    ) -> Subscription {
        self.subscribe_client(pairs, fleet, replay, ts, None)
    }

    pub fn subscribe_client(
        &self,
        pairs: &[(String, i64)],
        fleet: bool,
        replay: Replay,
        ts: u64,
        client_id: Option<&str>,
    ) -> Subscription {
        let mut state = self.state.borrow_mut();
        let mut sids = HashSet::new();
        let opens = pairs
            .iter()
            .map(|(sid, cursor)| match state.sessions.get(sid) {
                Some(session) => {
                    sids.insert(sid.clone());
                    Open::Replay(session.plan(sid, *cursor, replay, ts, self.limits))
                }
                None => Open::Deleted(Event::new(
                    Kind::SessionDeleted,
                    sid,
                    ((*cursor).max(0) as u64).saturating_add(1),
                    ts,
                    Fields::new(),
                )),
            })
            .collect();
        let queue = Rc::new(RefCell::new(Queue {
            sids,
            fleet,
            client_id: client_id.map(str::to_owned),
            ..Queue::default()
        }));
        state.subscribers.retain(|w| w.strong_count() > 0);
        state.subscribers.push(Rc::downgrade(&queue));
        Subscription {
            queue,
            opens,
            pending: VecDeque::new(),
            last: HashMap::new(),
            limits: self.limits,
            ready_fleet: fleet.then(|| fleet_ready(ts)),
        }
    }

    /// Count tracked sessions and retained replay frames, not journal rows.
    pub fn retention_counts(&self) -> (usize, usize) {
        let state = self.state.borrow();
        (
            state.sessions.len(),
            state.sessions.values().map(Session::retained_count).sum(),
        )
    }

    /// Count live subscriptions and running turns, not historical weak references.
    pub fn activity_counts(&self) -> (usize, usize) {
        let state = self.state.borrow();
        let subscriptions = state
            .subscribers
            .iter()
            .filter_map(Weak::upgrade)
            .filter(|queue| !queue.borrow().closed)
            .count();
        let running = state
            .sessions
            .values()
            .filter(|session| session.current_turn().is_some())
            .count();
        (subscriptions, running)
    }

    /// Wake and close all streams that belong to a released client lease.
    pub fn release_client(&self, id: &str) {
        let mut wakes = Vec::new();
        self.state.borrow_mut().subscribers.retain(|weak| {
            let Some(queue) = weak.upgrade() else {
                return false;
            };
            let mut queue = queue.borrow_mut();
            if queue.client_id.as_deref() == Some(id) {
                queue.closed = true;
                queue.pending.clear();
                wakes.extend(queue.waker.take());
            }
            !queue.closed
        });
        wake(wakes);
    }
}

fn wake(wakers: Vec<Waker>) {
    for waker in wakers {
        waker.wake();
    }
}

#[derive(Clone, Debug)]
enum Message {
    Session(Rc<Event>),
    Fleet(Rc<Value>),
}

#[derive(Debug, Default)]
struct Queue {
    pending: VecDeque<Message>,
    sids: HashSet<String>,
    fleet: bool,
    client_id: Option<String>,
    closed: bool,
    waker: Option<Waker>,
}

impl Queue {
    fn accepts(&self, message: &Message) -> bool {
        match message {
            Message::Session(event) => self.sids.contains(event.sid()),
            Message::Fleet(_) => self.fleet,
        }
    }
}

#[derive(Debug)]
enum Open {
    Replay(Plan),
    Continuation(Plan),
    Deleted(Event),
}

#[derive(Debug)]
pub struct Subscription {
    queue: Rc<RefCell<Queue>>,
    opens: VecDeque<Open>,
    pending: VecDeque<Message>,
    last: HashMap<String, u64>,
    limits: Limits,
    ready_fleet: Option<Value>,
}

impl Subscription {
    fn dedup(&mut self, message: Message) -> Option<Value> {
        match message {
            Message::Fleet(value) => Some((*value).clone()),
            Message::Session(event) => {
                if self
                    .last
                    .get(event.sid())
                    .is_some_and(|seq| *seq >= event.seq())
                {
                    return None;
                }
                self.last.insert(event.sid().into(), event.seq());
                Some(event.as_wire().clone())
            }
        }
    }

    pub fn poll_event(&mut self, cx: &mut Context<'_>, ts: u64) -> Poll<Option<Value>> {
        loop {
            if self.queue.borrow().closed {
                return Poll::Ready(None);
            }
            if let Some(message) = self.pending.pop_front() {
                if let Some(event) = self.dedup(message) {
                    return Poll::Ready(Some(event));
                }
                continue;
            }
            if let Some(open) = self.opens.pop_front() {
                if let Some(event) = self.poll_open(open, ts) {
                    return Poll::Ready(Some(event));
                }
                continue;
            }
            if let Some(ready) = self.ready_fleet.take() {
                return Poll::Ready(Some(ready));
            }
            let message = {
                let mut queue = self.queue.borrow_mut();
                match queue.pending.pop_front() {
                    Some(message) => message,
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
            if let Some(event) = self.dedup(message) {
                return Poll::Ready(Some(event));
            }
        }
    }

    fn poll_open(&mut self, open: Open, ts: u64) -> Option<Value> {
        match open {
            Open::Deleted(event) => self.dedup(Message::Session(Rc::new(event))),
            Open::Replay(mut plan) => {
                self.last.insert(plan.sid.clone(), plan.cursor);
                let ready = std::mem::take(&mut plan.ready);
                self.opens.push_front(Open::Continuation(plan));
                Some(ready)
            }
            Open::Continuation(mut plan) => {
                if let Some(gap) = plan.gap.take() {
                    self.last.insert(plan.sid.clone(), gap.seq());
                    self.opens.push_front(Open::Continuation(plan));
                    return Some(gap.into_wire());
                }
                let page = plan.pages.pop_front()?;
                let Some(frames) = page.read(self.limits) else {
                    return self.dedup(Message::Session(Rc::new(Event::gap(
                        &plan.sid,
                        plan.through,
                        ts,
                        false,
                    ))));
                };
                self.pending
                    .extend(frames.into_iter().map(Message::Session));
                self.opens.push_front(Open::Continuation(plan));
                None
            }
        }
    }
}
