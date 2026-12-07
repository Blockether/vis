use crate::{Event, Kind, Ready, ReadyMetadata};
use serde_json::{Value, json};
use std::{
    collections::{HashSet, VecDeque},
    rc::{Rc, Weak},
};

pub const RING_COUNT: usize = 2_000;
pub const RING_BYTES: usize = 16 * 1024 * 1024;
pub const PAGE_COUNT: usize = 128;
pub const PAGE_BYTES: usize = 2 * 1024 * 1024;

#[derive(Clone, Copy, Debug)]
pub struct Limits {
    pub ring_count: usize,
    pub ring_bytes: usize,
    pub page_count: usize,
    pub page_bytes: usize,
    pub queue_count: usize,
}

impl Default for Limits {
    fn default() -> Self {
        Self {
            ring_count: RING_COUNT,
            ring_bytes: RING_BYTES,
            page_count: PAGE_COUNT,
            page_bytes: PAGE_BYTES,
            queue_count: 1024,
        }
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Replay {
    Full,
    #[default]
    Settled,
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
    pub event: Rc<Event>,
    bytes: usize,
}

impl Frame {
    fn new(event: Rc<Event>) -> Self {
        let bytes = vis_codec::wire::canonical_json_str(event.as_wire()).len();
        Self { event, bytes }
    }

    fn cost(&self, limits: Limits) -> usize {
        if self.bytes > limits.page_bytes {
            0
        } else {
            self.bytes
        }
    }

    fn original_or_marker(&self, limits: Limits) -> Rc<Event> {
        if self.bytes > limits.page_bytes {
            Rc::new(self.event.replay_elision())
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
    pub fn read(&self, limits: Limits) -> Option<Vec<Rc<Event>>> {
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

#[derive(Debug, Default)]
pub(crate) struct Session {
    pub head: u64,
    pub floor: u64,
    pub metadata: ReadyMetadata,
    pub recovered_task_ends: Vec<Rc<Event>>,
    ring: VecDeque<Rc<Frame>>,
    bytes: usize,
    running: Option<(String, u64)>,
    newest: u64,
}

fn turn(event: &Event) -> Option<&str> {
    event.as_wire()["turn_id"].as_str()
}

fn iteration(event: &Event) -> u64 {
    event.as_wire()["iteration"].as_u64().unwrap_or(0)
}

fn is_own_stream(tid: &str, event: &Event) -> bool {
    turn(event) == Some(tid) && event.kind().is_some_and(Kind::is_turn_stream)
}

fn is_terminal(event: &Event) -> bool {
    event.kind().is_some_and(Kind::is_terminal)
}

fn same_key(before: &Event, after: &Event) -> bool {
    match (before.kind(), after.kind()) {
        (Some(Kind::TurnProgress), Some(Kind::TurnProgress)) => true,
        (Some(Kind::BlockActivity), Some(Kind::BlockActivity)) => {
            turn(before).is_some()
                && !before.as_wire()["iteration"].is_null()
                && !before.as_wire()["form_index"].is_null()
                && ["turn_id", "iteration", "form_index"]
                    .iter()
                    .all(|k| before.as_wire()[*k] == after.as_wire()[*k])
        }
        _ => false,
    }
}

fn retained(event: Rc<Event>, store: bool) -> Option<Rc<Event>> {
    let body = event.as_wire();
    let materialized = match event.kind() {
        Some(Kind::TurnProgress) => !["silent_ms", "busy_ms", "deadline_in_ms"]
            .iter()
            .any(|k| body.get(*k).is_some()),
        Some(Kind::BlockActivity) => ["turn_id", "iteration", "form_index"]
            .iter()
            .all(|k| !body[*k].is_null()),
        _ => false,
    };
    if store || materialized {
        Some(event)
    } else if event.name().starts_with("turn.queued") {
        let mut body = body.clone();
        body.as_object_mut()?.shift_remove("attachments");
        Event::from_wire(body).map(Rc::new)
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

    pub fn current_turn(&self) -> Option<&str> {
        self.running.as_ref().map(|(id, _)| id.as_str())
    }

    pub fn turn_start_seq(&self, id: &str) -> Option<u64> {
        let (turn, seq) = self.running.as_ref()?;
        (turn == id).then_some(*seq)
    }

    pub fn accept(&mut self, event: Rc<Event>, store: bool, limits: Limits) {
        self.head = event.seq();
        if event.kind() == Some(Kind::TurnStarted) {
            self.running = turn(&event).map(|id| (id.into(), event.seq()));
            self.newest = 0;
        } else if is_terminal(&event)
            && self
                .running
                .as_ref()
                .is_some_and(|(id, _)| turn(&event) == Some(id))
        {
            self.running = None;
            self.newest = 0;
        }
        let Some(event) = retained(event, store) else {
            return;
        };
        self.retain(event, limits);
    }

    fn own_iteration(&self, event: &Event) -> u64 {
        self.running
            .as_ref()
            .filter(|(tid, _)| is_own_stream(tid, event))
            .map_or(0, |_| iteration(event))
    }

    fn retain(&mut self, event: Rc<Event>, limits: Limits) {
        let cached = self.own_iteration(&event);
        if matches!(event.kind(), Some(Kind::BlockActivity | Kind::TurnProgress))
            && let Some(index) = self
                .ring
                .iter()
                .rposition(|old| same_key(&old.event, &event))
            && let Some(removed) = self.ring.remove(index)
        {
            self.bytes -= removed.bytes;
            if cached < self.newest && self.own_iteration(&removed.event) == self.newest {
                self.newest = self
                    .ring
                    .iter()
                    .map(|old| self.own_iteration(&old.event))
                    .max()
                    .unwrap_or(0);
            }
        }
        self.newest = self.newest.max(cached);
        let frame = Rc::new(Frame::new(event));
        self.bytes += frame.bytes;
        self.ring.push_back(frame);
        while self.ring.len() > limits.ring_count || self.bytes > limits.ring_bytes {
            let protected =
                |frame: &Frame| self.newest > 0 && self.own_iteration(&frame.event) == self.newest;
            let index = if self.ring.front().is_some_and(|f| protected(f)) {
                self.ring.iter().position(|f| !protected(f)).unwrap_or(0)
            } else {
                0
            };
            let Some(victim) = self.ring.remove(index) else {
                break;
            };
            self.bytes -= victim.bytes;
            self.floor = self.floor.max(victim.event.seq());
        }
        if self.ring.is_empty() {
            self.newest = 0;
        }
    }

    fn window(&self, after: i64, replay: Replay) -> Vec<&Rc<Frame>> {
        let window: Vec<_> = self
            .ring
            .iter()
            .filter(|f| after < 0 || f.event.seq() > after as u64)
            .collect();
        if replay == Replay::Full {
            return window;
        }
        let settled: HashSet<_> = window
            .iter()
            .filter(|f| is_terminal(&f.event))
            .filter_map(|f| turn(&f.event))
            .collect();
        window
            .into_iter()
            .filter(|f| {
                !(turn(&f.event).is_some_and(|tid| settled.contains(tid))
                    && (f.event.kind().is_some_and(Kind::is_turn_stream)
                        || f.event.name().starts_with("chunk.")))
            })
            .collect()
    }

    fn select<'a>(frames: &'a [&Rc<Frame>], limits: Limits) -> &'a [&'a Rc<Frame>] {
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

    fn page(&self, frames: &[&Rc<Frame>], limits: Limits) -> Page {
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

    pub fn since(
        &self,
        sid: &str,
        requested: i64,
        replay: Replay,
        ts: u64,
        limits: Limits,
    ) -> Page {
        let ahead = requested >= 0 && requested as u64 > self.head;
        if ahead || requested < 0 || (requested as u64) < self.floor {
            let cursor = if ahead { self.head } else { self.floor };
            return Page {
                events: vec![Event::gap(sid, cursor, ts, ahead).into_wire()],
                cursor,
            };
        }
        self.page(&self.window(requested, replay), limits)
    }

    fn ready(&self, sid: &str, cursor: u64, latest: Option<u64>, ts: u64) -> Value {
        let fallback;
        let metadata = if self.metadata.tasks.is_some() {
            &self.metadata
        } else {
            fallback = ReadyMetadata {
                tasks: Some((self.head, Vec::new())),
                ..self.metadata.clone()
            };
            &fallback
        };
        Ready {
            sid,
            cursor,
            ts,
            latest_iteration: latest,
            turn_id: self.running.as_ref().map(|(id, _)| id.as_str()),
            live: self.running.is_some(),
            metadata,
        }
        .into_wire()
    }

    pub fn snapshot(&self, sid: &str, ts: u64) -> Page {
        Page {
            events: vec![self.ready(sid, self.head, None, ts)],
            cursor: self.head,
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
        Page {
            events: vec![
                Ready {
                    sid,
                    cursor,
                    ts,
                    live: self.running.is_some(),
                    turn_id: None,
                    latest_iteration: None,
                    metadata: &ReadyMetadata {
                        tasks: Some(tasks),
                        ..ReadyMetadata::default()
                    },
                }
                .into_wire(),
            ],
            cursor,
        }
    }

    pub fn plan(&self, sid: &str, requested: i64, replay: Replay, ts: u64, limits: Limits) -> Plan {
        let ahead = requested >= 0 && requested as u64 > self.head;
        let below = requested >= 0 && (requested as u64) < self.floor;
        let cursor = if requested < 0 || ahead || below {
            self.running
                .as_ref()
                .map_or(self.head, |(_, start)| start.saturating_sub(1))
        } else {
            requested as u64
        };
        let window = self.window(cursor.min(i64::MAX as u64) as i64, replay);
        let latest = self.running.as_ref().and_then(|(id, _)| {
            window
                .iter()
                .filter(|f| turn(&f.event) == Some(id))
                .map(|f| iteration(&f.event))
                .max()
                .filter(|n| *n > 0)
        });
        let ready = self.ready(sid, cursor, latest, ts);
        let gap = (ahead || below || cursor < self.floor)
            .then(|| Event::gap(sid, cursor.max(self.floor), ts, ahead));
        let mut pages = VecDeque::new();
        let mut remaining = window.as_slice();
        while !remaining.is_empty() {
            let page = Self::select(remaining, limits);
            pages.push_back(ReplayPage {
                frames: page.iter().map(|frame| Rc::downgrade(frame)).collect(),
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
