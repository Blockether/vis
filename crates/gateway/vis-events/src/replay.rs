use crate::{Event, Kind, ReadyMetadata, event::raw_ready};
use serde_json::{Value, json};
use std::{
    collections::{HashMap, VecDeque},
    sync::{Arc, Weak},
    time::Instant,
};

#[cfg(test)]
mod properties;

pub const RING_COUNT: usize = 2_000;
pub const RING_BYTES: usize = 16 * 1024 * 1024;
pub const PAGE_COUNT: usize = 128;
pub const PAGE_BYTES: usize = 2 * 1024 * 1024;

#[derive(Clone, Copy, Debug)]
pub struct Limits {
    pub ring_count: usize,
    pub ring_bytes: usize,
    pub total_ring_bytes: usize,
    pub page_count: usize,
    pub page_bytes: usize,
    pub queue_count: usize,
}

impl Default for Limits {
    fn default() -> Self {
        Self {
            ring_count: RING_COUNT,
            ring_bytes: RING_BYTES,
            total_ring_bytes: 64 * 1024 * 1024,
            page_count: PAGE_COUNT,
            page_bytes: PAGE_BYTES,
            queue_count: 1024,
        }
    }
}

#[derive(Debug)]
pub struct Page {
    pub events: Vec<Value>,
    pub cursor: u64,
}

impl Page {
    pub fn into_wire(self) -> Value {
        json!({"events": self.events, "cursor": self.cursor})
    }
}

#[derive(Debug)]
pub(crate) struct Frame {
    pub event: Arc<Event>,
    bytes: usize,
}

impl Frame {
    /// The frame that the ring keeps of `event`, if it keeps one.
    fn retained(event: &Arc<Event>, store: bool) -> Option<Arc<Self>> {
        let event = retained(event.clone(), store)?;
        let bytes = vis_codec::wire::canonical_json_len(event.as_wire());
        Some(Arc::new(Self { event, bytes }))
    }

    fn cost(&self, limits: Limits) -> usize {
        if self.bytes > limits.page_bytes {
            0
        } else {
            self.bytes
        }
    }

    fn original_or_marker(&self, limits: Limits) -> Arc<Event> {
        if self.bytes > limits.page_bytes {
            Arc::new(self.event.replay_elision())
        } else {
            self.event.clone()
        }
    }
}

#[derive(Debug)]
pub(crate) struct ReplayPage {
    // Do not keep retired frames alive. Check the whole page before sending it.
    frames: Vec<Weak<Frame>>,
}

impl ReplayPage {
    pub fn read(&self, limits: Limits) -> Option<Vec<Arc<Event>>> {
        self.frames
            .iter()
            .map(|frame| Some(frame.upgrade()?.original_or_marker(limits)))
            .collect()
    }
}

#[derive(Debug)]
pub(crate) struct Plan {
    pub sid: String,
    pub ready: Value,
    pub gap: Option<Event>,
    pub cursor: u64,
    pub through: u64,
    pub pages: VecDeque<ReplayPage>,
}

/// An event with its size. Make it before the lock of the hub: all sessions share that lock.
#[derive(Debug)]
pub(crate) struct Entry {
    pub event: Arc<Event>,
    pub bytes: usize,
    frame: Option<Arc<Frame>>,
}

impl Entry {
    pub fn new(event: Event, store: bool) -> Self {
        let event = Arc::new(event);
        let frame = Frame::retained(&event, store);
        let bytes = frame.as_ref().map_or_else(
            || vis_codec::wire::canonical_json_len(event.as_wire()),
            |frame| frame.bytes,
        );
        Self {
            event,
            bytes,
            frame,
        }
    }
}

/// The ring keeps only the newest frame of a slot.
#[derive(Clone, Debug, Eq, Hash, PartialEq)]
enum Slot {
    Progress,
    /// A running block. A client that misses a change of the block reads the step.
    Block(Option<String>),
}

impl Slot {
    fn of(event: &Event) -> Option<Self> {
        match event.kind()? {
            Kind::TurnProgress => Some(Self::Progress),
            Kind::BlockUpdated if block_field(event, "status") == "running" => Some(Self::Block(
                block_field(event, "id").as_str().map(str::to_owned),
            )),
            _ => None,
        }
    }
}

#[derive(Debug, Default)]
pub(crate) struct Session {
    pub head: u64,
    pub floor: u64,
    pub metadata: ReadyMetadata,
    pub recovered_task_ends: Vec<Arc<Event>>,
    pub live_turn: Option<Arc<crate::LiveTurn>>,
    pub attach_deleted: bool,
    pub last_publish: Option<Instant>,
    ring: VecDeque<Arc<Frame>>,
    /// The sequence number of the frame that the ring keeps for each slot.
    slots: HashMap<Slot, u64>,
    bytes: usize,
    running: Option<(String, u64)>,
}

fn turn(event: &Event) -> Option<&str> {
    event.as_wire()["turn_id"].as_str()
}

fn block_field<'a>(event: &'a Event, key: &str) -> &'a Value {
    event
        .as_wire()
        .get("block")
        .and_then(|block| block.get(key))
        .unwrap_or(&Value::Null)
}

fn is_terminal(event: &Event) -> bool {
    event.kind().is_some_and(Kind::is_terminal)
}

fn retained(event: Arc<Event>, store: bool) -> Option<Arc<Event>> {
    let body = event.as_wire();
    let materialized = match event.kind() {
        Some(Kind::TurnProgress) => !["silent_ms", "busy_ms", "deadline_in_ms"]
            .iter()
            .any(|k| body.get(*k).is_some()),
        Some(Kind::BlockUpdated) => !block_field(&event, "id").is_null(),
        _ => false,
    };
    if store || materialized {
        Some(event)
    } else if event.name().starts_with("turn.queued") {
        let mut body = body.clone();
        body.as_object_mut()?.shift_remove("attachments");
        Event::from_wire(body).map(Arc::new)
    } else {
        None
    }
}

impl Session {
    pub fn seeded(head: u64) -> Self {
        Self {
            head,
            floor: head,
            ..Self::default()
        }
    }

    pub fn retained_count(&self) -> usize {
        self.ring.len()
    }

    pub(crate) fn ring_bytes(&self) -> usize {
        self.bytes
    }

    pub(crate) fn discard_replay(&mut self, needed: usize) -> usize {
        let before = self.bytes;
        let target = before.saturating_sub(needed);
        while self.bytes > target {
            let Some(frame) = self.ring.pop_front() else {
                break;
            };
            self.bytes = self.bytes.saturating_sub(frame.bytes);
            self.floor = self.floor.max(frame.event.seq());
            if let Some(slot) = Slot::of(&frame.event)
                && self.slots.get(&slot) == Some(&frame.event.seq())
            {
                self.slots.remove(&slot);
            }
        }
        if self.ring.is_empty() {
            self.ring = VecDeque::new();
            self.slots = HashMap::new();
            self.floor = self.head;
        }
        before.saturating_sub(self.bytes)
    }

    pub fn current_turn(&self) -> Option<&str> {
        self.running.as_ref().map(|(id, _)| id.as_str())
    }

    pub fn turn_start_seq(&self, id: &str) -> Option<u64> {
        let (turn, seq) = self.running.as_ref()?;
        (turn == id).then_some(*seq)
    }

    pub(crate) fn park_turn(&mut self, turn: &str, start_seq: u64) {
        if self.turn_start_seq(turn) == Some(start_seq) {
            self.live_turn = None;
            self.running = None;
        }
    }

    pub fn accept(&mut self, entry: &Entry, limits: Limits) {
        let event = &entry.event;
        self.head = event.seq();
        self.last_publish = Some(Instant::now());
        crate::LiveTurn::apply(&mut self.live_turn, event, crate::AttachLimits::default());
        self.attach_deleted |= event.kind() == Some(Kind::SessionDeleted);
        if event.kind() == Some(Kind::TurnStarted) {
            self.running = turn(event).map(|id| (id.into(), event.seq()));
        } else if is_terminal(event)
            && self
                .running
                .as_ref()
                .is_some_and(|(id, _)| turn(event) == Some(id))
        {
            self.running = None;
        }
        if let Some(frame) = &entry.frame {
            self.retain(frame.clone(), limits);
        }
    }

    fn retain(&mut self, frame: Arc<Frame>, limits: Limits) {
        // Sequence numbers only grow, so the ring is sorted by them.
        if let Some(slot) = Slot::of(&frame.event)
            && let Some(old) = self.slots.insert(slot, frame.event.seq())
            && let Ok(index) = self
                .ring
                .binary_search_by_key(&old, |held| held.event.seq())
            && let Some(removed) = self.ring.remove(index)
        {
            self.bytes -= removed.bytes;
        }
        self.bytes += frame.bytes;
        self.ring.push_back(frame);
        // The open step keeps its own frames. Evict the oldest raw log row so
        // that a full ring cannot punch a hole above a recent attach cursor.
        while self.ring.len() > limits.ring_count {
            self.discard_replay(1);
        }
        if self.bytes > limits.ring_bytes {
            self.discard_replay(self.bytes.saturating_sub(limits.ring_bytes));
        }
    }

    pub(crate) fn attach_range(
        &self,
        after: u64,
        head: u64,
        limit: usize,
    ) -> Option<Vec<Arc<Event>>> {
        if self.floor > after {
            return None;
        }
        let mut events = Vec::new();
        let missed = self.ring.iter().map(|frame| &frame.event).filter(|event| {
            event.seq() > after
                && event.seq() <= head
                && !crate::attach::stream_frame(event.as_wire())
        });
        for event in missed {
            if events.len() == limit {
                return None;
            }
            events.push(event.clone());
        }
        Some(events)
    }

    fn window(&self, after: u64) -> Vec<&Arc<Frame>> {
        self.ring.iter().filter(|f| f.event.seq() > after).collect()
    }

    fn select<'a>(frames: &'a [&Arc<Frame>], limits: Limits) -> &'a [&'a Arc<Frame>] {
        let mut bytes = 0;
        let n = frames
            .iter()
            .take(limits.page_count)
            .take_while(|frame| {
                bytes += frame.cost(limits);
                bytes <= limits.page_bytes
            })
            .count();
        frames.get(..n).unwrap_or(frames)
    }

    fn page(&self, frames: &[&Arc<Frame>], limits: Limits) -> Page {
        let selected = Self::select(frames, limits);
        let cursor = if selected.len() < frames.len() {
            selected.last().map_or(self.head, |f| f.event.seq())
        } else {
            self.head
        };
        let events = selected
            .iter()
            .map(|f| f.original_or_marker(limits).as_wire().clone())
            .collect();
        Page { events, cursor }
    }

    pub(crate) fn since(&self, sid: &str, requested: i64, ts: u64, limits: Limits) -> Page {
        let requested = u64::try_from(requested).ok();
        if let Some(cursor) = requested.filter(|cursor| (self.floor..=self.head).contains(cursor)) {
            return self.page(&self.window(cursor), limits);
        }
        let cursor = if requested.is_some_and(|cursor| cursor > self.head) {
            self.head
        } else {
            self.floor
        };
        Page {
            events: vec![Event::gap(sid, cursor, ts).into_wire()],
            cursor,
        }
    }

    pub fn tasks_since(&self, sid: &str, requested: i64, ts: u64, limits: Limits) -> Page {
        if let Ok(cursor) = u64::try_from(requested) {
            if cursor >= self.floor && cursor <= self.head {
                let frames: Vec<_> = self
                    .ring
                    .iter()
                    .filter(|f| f.event.kind() == Some(Kind::TaskEnded) && f.event.seq() > cursor)
                    .collect();
                return self.page(&frames, limits);
            }
            if cursor < self.floor {
                let frames: Vec<_> = self
                    .recovered_task_ends
                    .iter()
                    .filter(|e| e.seq() > cursor)
                    .take(limits.page_count)
                    .collect();
                if let Some(last) = frames.last() {
                    return Page {
                        cursor: last.seq(),
                        events: frames.iter().map(|frame| frame.as_wire().clone()).collect(),
                    };
                }
            }
        }
        let tasks = self
            .metadata
            .tasks
            .clone()
            .unwrap_or((self.head, Vec::new()));
        let cursor = tasks.0;
        let mut frame = raw_ready(sid, cursor, ts, None, &Value::Null);
        if let Some(fields) = frame.as_object_mut() {
            fields.insert("is_live".into(), json!(self.running.is_some()));
            fields.insert("tasks_seq".into(), json!(cursor));
            fields.insert("tasks".into(), json!(tasks.1));
            crate::event::hash_map_order(fields);
        }
        Page {
            events: vec![frame],
            cursor,
        }
    }

    pub(crate) fn plan(&self, sid: &str, requested: i64, ts: u64, limits: Limits) -> Plan {
        let inside = u64::try_from(requested)
            .ok()
            .filter(|n| (self.floor..=self.head).contains(n));
        let cursor = inside.unwrap_or(self.head);
        let window = self.window(cursor);
        let ready = raw_ready(
            sid,
            cursor,
            ts,
            self.live_turn.as_deref().map(crate::LiveTurn::turn_id),
            &self.metadata.goal,
        );
        let gap = inside.is_none().then(|| Event::gap(sid, self.head, ts));
        let mut pages = VecDeque::new();
        let mut remaining = window.as_slice();
        while !remaining.is_empty() {
            let page = Self::select(remaining, limits);
            pages.push_back(ReplayPage {
                frames: page.iter().map(|frame| Arc::downgrade(frame)).collect(),
            });
            let n = page.len();
            remaining = remaining.get(n..).unwrap_or_default();
        }
        Plan {
            sid: sid.into(),
            ready,
            gap,
            through: self.head,
            cursor,
            pages,
        }
    }
}
