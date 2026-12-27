use crate::{
    AttachLimits, Attachment, Event, Kind, LiveTurn, Subscription,
    attach::{attached_frame, bytes},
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
                is_of_member: attachment.is_of_member(),
                attachment,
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

pub struct AttachSource {
    attachment: Attachment,
    is_of_member: bool,
    outbound: Outbound,
    options: StreamOptions,
    is_app: IsApp,
}

impl fmt::Debug for AttachSource {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("AttachSource").finish_non_exhaustive()
    }
}

impl Source for AttachSource {
    fn poll_value(stream: &mut Sse<Self>, cx: &mut Context<'_>, now: u64) -> Poll<Option<Value>> {
        loop {
            let item = stream.source.attachment.poll_item(cx);
            let Poll::Ready(Some(item)) = item else {
                return item.map(|_| None);
            };
            let next = match item {
                AttachItem::Forget(sid) => {
                    stream.source.outbound.forget_session(&sid);
                    None
                }
                AttachItem::Ready(ready) => Some(frame(Kind::StreamReady, &ready)),
                AttachItem::Detail(detail) => Some(frame(Kind::SessionDetail, &*detail)),
                AttachItem::Snapshot(capture) => Some(stream.snapshot(&capture, now)),
                AttachItem::Fleet(frame) => Some(stream.project((*frame).clone())),
                AttachItem::Live(event) => Some(stream.project(event.as_wire().clone())),
                AttachItem::Reference(reference, fallback) => {
                    let event = reference
                        .upgrade()
                        .map_or_else(|| fallback.into_wire(), |event| event.as_wire().clone());
                    Some(stream.project(event))
                }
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
    pub fn with_options(mut self, options: StreamOptions, is_app: IsApp) -> Self {
        self.source.options = options;
        self.source.is_app = is_app;
        self
    }

    fn project(&mut self, mut event: Value) -> Value {
        // An account belongs to the owner of the gateway.
        if self.source.is_of_member
            && event.get("type").and_then(Value::as_str) == Some(Kind::SessionModelUpdated.wire())
            && let Some(model) = event.as_object_mut()
        {
            model.remove("account");
        }
        let is_app = self.source.is_app.clone();
        self.source.outbound.transform(
            event,
            self.source.options.summarize_app_opens,
            self.source.options.elide_app_patches,
            |sid, id| is_app(sid, id),
        )
    }

    /// The events that a client with `after` missed. `None` when the ring no longer has them all.
    fn missed(&self, capture: &Capture, epoch: &str) -> Option<Vec<Arc<Event>>> {
        let after = capture.request.after(epoch, capture.floor, capture.head)?;
        if after == capture.head {
            return Some(Vec::new());
        }
        self.source.attachment.hub().attach_range(
            &capture.request.session_id,
            after,
            capture.head,
            crate::attach_limits::ATTACH_MAX_MISSED_EVENTS,
        )
    }

    /// Project the missed rows, or give `None` past the byte limit.
    fn project_missed(
        &mut self,
        rows: Vec<Arc<Event>>,
        limits: AttachLimits,
    ) -> Option<Vec<(u64, Value)>> {
        let mut size = 0_usize;
        let mut projected = Vec::new();
        for row in rows {
            let event = self.project(row.as_wire().clone());
            size = size.saturating_add(bytes(&event));
            if size > limits.max_missed_bytes {
                return None;
            }
            projected.push((row.seq(), event));
        }
        Some(projected)
    }

    fn snapshot(&mut self, capture: &Capture, now: u64) -> Value {
        let sid = &capture.request.session_id;
        let limits = AttachLimits::default();
        let epoch = self.source.attachment.epoch();
        let rows = self.missed(capture, &epoch);
        let turn = capture.step.as_deref().map(LiveTurn::transcript);
        self.source.outbound.forget_session(sid);
        let missed = rows.and_then(|rows| self.project_missed(rows, limits));
        let attached = attached_frame(
            limits,
            &capture.request,
            &epoch,
            capture.head,
            now,
            turn,
            missed,
        );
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
