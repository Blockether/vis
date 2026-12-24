use crate::{
    AttachLimits, AttachRead, AttachReader, Attachment, Event, Kind, LiveTurn, Payload,
    Subscription,
    attach::{attached_frame, bytes},
    attach_read::{ReadSlots, ReadStart, ReadWait},
    event::frame,
    hub::attach::{AttachItem, Capture},
    outbound::{Outbound, strip_live_close_picture},
};
use futures_core::Stream;
use serde_json::Value;
use std::{
    fmt,
    pin::Pin,
    sync::Arc,
    task::{Context, Poll},
};
use vis_codec::{future::BoxFuture, sse};

pub type Sleep = BoxFuture<'static, ()>;

pub trait StreamClock: Send + Sync {
    fn wall_ms(&self) -> u64;
    fn monotonic_ms(&self) -> u64 {
        self.wall_ms()
    }
    fn sleep(&self, ms: u64) -> Sleep;
}

pub type IsApp = Arc<dyn Fn(Option<&str>, &str) -> bool + Send + Sync>;

#[derive(Clone, Copy, Debug, Default)]
pub struct StreamOptions {
    pub elide_app_patches: bool,
    pub summarize_app_opens: bool,
}

pub struct Sse<T = Subscription> {
    source: T,
    clock: Arc<dyn StreamClock>,
    heartbeat: Option<Sleep>,
    initial: Option<Vec<u8>>,
    closed: bool,
}

impl<T> fmt::Debug for Sse<T> {
    fn fmt(&self, fmt: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt.debug_struct("Sse")
            .field("closed", &self.closed)
            .finish_non_exhaustive()
    }
}

impl Sse {
    /// Stream the session log without the repeated live close picture.
    pub fn raw(subscription: Subscription, clock: Arc<dyn StreamClock>) -> Self {
        Self::from_source(subscription, clock)
    }

    pub fn attach(attachment: Attachment, clock: Arc<dyn StreamClock>) -> Sse<AttachSource> {
        Sse::from_source(
            AttachSource {
                attachment,
                reads: ReadSlots::default(),
                active: None,
                outbound: Outbound::default(),
                options: StreamOptions::default(),
                is_app: Arc::new(|_, _| false),
            },
            clock,
        )
    }
}

impl<T> Sse<T> {
    fn from_source(source: T, clock: Arc<dyn StreamClock>) -> Self {
        Self {
            source,
            clock,
            heartbeat: None,
            initial: None,
            closed: false,
        }
    }

    pub fn with_initial(mut self, initial: Vec<u8>) -> Self {
        self.initial = Some(initial);
        self
    }
}

// A source of stream values: a session subscription or an Attach reader.
trait Source: Sized {
    fn poll_value(stream: &mut Sse<Self>, cx: &mut Context<'_>, now: u64) -> Poll<Option<Value>>;
    fn frame_elided(&mut self) {}
}

impl Source for Subscription {
    fn poll_value(stream: &mut Sse<Self>, cx: &mut Context<'_>, now: u64) -> Poll<Option<Value>> {
        stream.source.poll_event(cx, now).map(|event| {
            event.map(|mut event| {
                strip_live_close_picture(&mut event);
                event
            })
        })
    }
}

/// The attach writer has its own read slots and one pending generation.
pub struct AttachSource {
    attachment: Attachment,
    reads: ReadSlots,
    active: Option<ActiveRead>,
    outbound: Outbound,
    options: StreamOptions,
    is_app: IsApp,
}

impl fmt::Debug for AttachSource {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("AttachSource").finish_non_exhaustive()
    }
}

struct ActiveRead {
    generation: u64,
    work: Work,
    wait: ReadWait,
}

enum Work {
    Snapshot(Capture),
    Reference(Event),
}

impl Work {
    fn sid(&self) -> &str {
        match self {
            Self::Snapshot(capture) => &capture.request.session_id,
            Self::Reference(fallback) => fallback.sid(),
        }
    }
}

impl Source for AttachSource {
    fn poll_value(stream: &mut Sse<Self>, cx: &mut Context<'_>, now: u64) -> Poll<Option<Value>> {
        loop {
            if let Some(poll) = stream.poll_active(cx, now) {
                return poll;
            }
            let item = stream.source.attachment.poll_item(cx);
            let Poll::Ready(Some((generation, item))) = item else {
                return item.map(|_| None);
            };
            let next = match item {
                AttachItem::Forget(sid) => {
                    stream.source.outbound.forget_session(&sid);
                    None
                }
                AttachItem::Ready(ready) => Some(frame(Kind::StreamReady, &ready)),
                AttachItem::Detail(detail) => Some(frame(Kind::SessionDetail, &*detail)),
                AttachItem::Snapshot(capture) => stream.capture(generation, capture, now),
                AttachItem::Fleet(frame) => Some(stream.project((*frame).clone())),
                AttachItem::Live(event) => Some(stream.project(event.as_wire().clone())),
                AttachItem::Reference(reference, fallback) => match reference.upgrade() {
                    Some(event) => Some(stream.project(event.as_wire().clone())),
                    None => stream.reference(generation, fallback),
                },
            };
            if let Some(frame) = next {
                return Poll::Ready(Some(frame));
            }
        }
    }
    fn frame_elided(&mut self) {
        self.outbound.reset_forms();
    }
}

impl Sse<AttachSource> {
    /// Poll the read in progress. `None` means that no current read is active.
    fn poll_active(&mut self, cx: &mut Context<'_>, now: u64) -> Option<Poll<Option<Value>>> {
        let mut pending = self.source.active.take()?;
        if !self
            .source
            .attachment
            .current(cx, pending.work.sid(), pending.generation)
        {
            return None;
        }
        let Poll::Ready(rows) = pending.wait.poll(&*self.clock, cx) else {
            self.source.active = Some(pending);
            return Some(Poll::Pending);
        };
        let deadline = pending.wait.deadline;
        Some(Poll::Ready(Some(self.finish_read(
            pending.work,
            rows,
            deadline,
            now,
        ))))
    }

    pub fn with_options(mut self, options: StreamOptions, is_app: IsApp) -> Self {
        self.source.options = options;
        self.source.is_app = is_app;
        self
    }

    fn project(&mut self, event: Value) -> Value {
        let is_app = self.source.is_app.clone();
        self.source.outbound.transform(
            event,
            self.source.options.summarize_app_opens,
            self.source.options.elide_app_patches,
            |sid, id| is_app(sid, id),
        )
    }

    pub fn with_reader(mut self, reader: Option<AttachReader>) -> Self {
        if let Some(reader) = reader {
            self.source.reads.set_reader(reader);
        }
        self
    }

    fn capture(&mut self, generation: u64, capture: Capture, now: u64) -> Option<Value> {
        let deadline = self
            .clock
            .monotonic_ms()
            .saturating_add(crate::ATTACH_MATERIALIZE_MS);
        let epoch = self.source.attachment.epoch();
        let Some(after) = capture.request.after(&epoch, capture.floor, capture.head) else {
            return Some(self.snapshot(&capture, None, deadline, now));
        };
        if after == capture.head {
            return Some(self.snapshot(&capture, Some(Vec::new()), deadline, now));
        }
        let sid = capture.request.session_id.clone();
        let hub = self.source.attachment.hub();
        if !hub.floor(&sid).is_some_and(|floor| floor <= after) {
            return Some(self.snapshot(&capture, None, deadline, now));
        }
        let request = AttachRead::Range {
            sid: sid.clone(),
            after,
            head: capture.head,
        };
        let missed = match self.source.reads.start(&*self.clock, request) {
            ReadStart::Started(wait) => {
                self.source.active = Some(ActiveRead {
                    generation,
                    work: Work::Snapshot(capture),
                    wait,
                });
                return None;
            }
            ReadStart::Memory => hub.attach_range(
                &sid,
                after,
                capture.head,
                crate::attach_limits::ATTACH_MAX_MISSED_EVENTS,
            ),
            ReadStart::AtLimit => None,
        };
        Some(self.snapshot(&capture, missed, deadline, now))
    }

    fn reference(&mut self, generation: u64, fallback: Event) -> Option<Value> {
        let request = AttachRead::Reference {
            sid: fallback.sid().into(),
            seq: fallback.seq(),
        };
        match self.source.reads.start(&*self.clock, request) {
            ReadStart::Started(wait) => {
                self.source.active = Some(ActiveRead {
                    generation,
                    work: Work::Reference(fallback),
                    wait,
                });
                None
            }
            ReadStart::Memory | ReadStart::AtLimit => Some(self.project(fallback.into_wire())),
        }
    }

    fn finish_read(
        &mut self,
        work: Work,
        rows: Option<Vec<Event>>,
        deadline: u64,
        now: u64,
    ) -> Value {
        match work {
            Work::Snapshot(capture) => {
                let missed = rows
                    .filter(|rows| self.covers(&capture, rows))
                    .map(|rows| rows.into_iter().map(Arc::new).collect());
                self.snapshot(&capture, missed, deadline, now)
            }
            Work::Reference(fallback) => self.finish_reference(fallback, rows, deadline),
        }
    }

    /// The live ring must still cover the interval; a worker cannot restore an
    /// older, evicted history.
    fn covers(&self, capture: &Capture, rows: &[Event]) -> bool {
        let sid = &capture.request.session_id;
        let Some((after, _)) = capture.request.resume.as_ref() else {
            return false;
        };
        let in_range =
            |row: &Event| row.sid() == sid && row.seq() > *after && row.seq() <= capture.head;
        self.source
            .attachment
            .hub()
            .floor(sid)
            .is_some_and(|floor| floor <= *after)
            && rows.len() <= crate::attach_limits::ATTACH_MAX_MISSED_EVENTS
            && rows.iter().all(in_range)
    }

    fn finish_reference(
        &mut self,
        fallback: Event,
        rows: Option<Vec<Event>>,
        deadline: u64,
    ) -> Value {
        let elided = match fallback.payload() {
            Some(Payload::EventElided(marker)) => Some(marker.event_type),
            _ => None,
        };
        let same = |row: &Event| {
            row.sid() == fallback.sid()
                && row.seq() == fallback.seq()
                && elided.as_deref() == Some(row.name())
                && fallback.ts() == row.ts()
        };
        let Some(event) = rows.and_then(|rows| rows.into_iter().find(same)) else {
            return self.project(fallback.into_wire());
        };
        let projected = self.project(event.into_wire());
        if self.clock.monotonic_ms() >= deadline {
            self.source.outbound.forget_session(fallback.sid());
            self.project(fallback.into_wire())
        } else {
            projected
        }
    }

    /// Project the missed rows, or give `None` past the byte limit or the deadline.
    fn project_missed(
        &mut self,
        rows: Vec<Arc<Event>>,
        limits: AttachLimits,
        deadline: u64,
    ) -> Option<Vec<(u64, Value)>> {
        let mut size = 0_usize;
        let mut projected = Vec::new();
        for row in rows {
            if self.clock.monotonic_ms() >= deadline {
                return None;
            }
            let event = self.project(row.as_wire().clone());
            size = size.saturating_add(bytes(&event));
            if size > limits.max_missed_bytes || self.clock.monotonic_ms() >= deadline {
                return None;
            }
            projected.push((row.seq(), event));
        }
        Some(projected)
    }

    fn snapshot(
        &mut self,
        capture: &Capture,
        rows: Option<Vec<Arc<Event>>>,
        deadline: u64,
        now: u64,
    ) -> Value {
        let sid = &capture.request.session_id;
        let limits = AttachLimits::default();
        let turn = capture.step.as_deref().map(LiveTurn::transcript);
        self.source.outbound.forget_session(sid);
        let missed = rows.and_then(|rows| self.project_missed(rows, limits, deadline));
        let mut attached = attached_frame(
            limits,
            &capture.request,
            &self.source.attachment.epoch(),
            capture.head,
            now,
            turn,
            missed,
        );
        if self.clock.monotonic_ms() >= deadline {
            attached.missed = None;
            attached.reset = true;
        }
        if attached.reset {
            self.source.outbound.forget_session(sid);
        }
        if let Some(turn) = &attached.turn {
            self.source.outbound.prime_session(sid, turn);
        }
        frame(Kind::SessionAttached, &attached)
    }
}

impl<T: Source + Unpin> Stream for Sse<T> {
    type Item = Vec<u8>;

    fn poll_next(mut self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<Option<Self::Item>> {
        if self.closed {
            return Poll::Ready(None);
        }
        if let Some(initial) = self.initial.take() {
            return Poll::Ready(Some(initial));
        }
        let now = self.clock.wall_ms();
        match T::poll_value(&mut self, cx, now) {
            Poll::Ready(Some(event)) => {
                self.heartbeat = None;
                if let Ok(frame) = sse::encode_frame(&event) {
                    if frame.elided {
                        self.source.frame_elided();
                    }
                    return Poll::Ready(Some(frame.bytes));
                }
                self.closed = true;
                return Poll::Ready(None);
            }
            Poll::Ready(None) => {
                self.closed = true;
                return Poll::Ready(None);
            }
            Poll::Pending => (),
        }
        let mut sleep = self
            .heartbeat
            .take()
            .unwrap_or_else(|| self.clock.sleep(sse::HEARTBEAT_MS));
        if sleep.as_mut().poll(cx).is_ready() {
            Poll::Ready(Some(sse::HEARTBEAT.as_bytes().to_vec()))
        } else {
            self.heartbeat = Some(sleep);
            Poll::Pending
        }
    }
}
