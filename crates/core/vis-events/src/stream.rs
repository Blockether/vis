use crate::{Subscription, outbound::Outbound};
use futures_core::Stream;
use std::{
    fmt,
    future::Future,
    pin::Pin,
    rc::Rc,
    task::{Context, Poll},
};
use vis_codec::sse;

pub type Sleep = Pin<Box<dyn Future<Output = ()>>>;

pub trait StreamClock {
    fn wall_ms(&self) -> u64;
    fn sleep(&self, ms: u64) -> Sleep;
}

pub type IsApp = Rc<dyn Fn(Option<&str>, &str) -> bool>;

#[derive(Clone, Copy, Debug, Default)]
pub struct StreamOptions {
    pub elide_app_patches: bool,
    pub summarize_app_opens: bool,
    pub fleet_only: bool,
}

pub struct Sse {
    subscription: Subscription,
    clock: Rc<dyn StreamClock>,
    heartbeat: Option<Sleep>,
    outbound: Outbound,
    options: StreamOptions,
    is_app: IsApp,
    initial: Option<Vec<u8>>,
    closed: bool,
}

impl fmt::Debug for Sse {
    fn fmt(&self, fmt: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt.debug_struct("Sse")
            .field("closed", &self.closed)
            .finish_non_exhaustive()
    }
}

impl Sse {
    pub fn new(subscription: Subscription, clock: Rc<dyn StreamClock>) -> Self {
        Self {
            subscription,
            clock,
            heartbeat: None,
            outbound: Outbound::default(),
            options: StreamOptions::default(),
            is_app: Rc::new(|_, _| false),
            initial: None,
            closed: false,
        }
    }

    pub fn with_options(mut self, options: StreamOptions, is_app: IsApp) -> Self {
        self.options = options;
        self.is_app = is_app;
        self
    }

    pub fn with_initial(mut self, initial: Vec<u8>) -> Self {
        self.initial = Some(initial);
        self
    }
}

impl Stream for Sse {
    type Item = Vec<u8>;

    fn poll_next(mut self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<Option<Self::Item>> {
        if self.closed {
            return Poll::Ready(None);
        }
        if let Some(initial) = self.initial.take() {
            return Poll::Ready(Some(initial));
        }
        let now = self.clock.wall_ms();
        match self.subscription.poll_event(cx, now) {
            Poll::Ready(Some(event)) => {
                self.heartbeat = None;
                let StreamOptions {
                    elide_app_patches,
                    summarize_app_opens,
                    fleet_only,
                } = self.options;
                let is_app = self.is_app.clone();
                let event = if fleet_only
                    && event["type"] != "view.open"
                    && event["type"] != "view.patch"
                {
                    event
                } else {
                    self.outbound.transform(
                        event,
                        summarize_app_opens,
                        elide_app_patches,
                        |sid, id| is_app(sid, id),
                    )
                };
                if let Ok(frame) = sse::encode_frame(&event) {
                    if frame.elided {
                        self.outbound.reset_forms();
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
