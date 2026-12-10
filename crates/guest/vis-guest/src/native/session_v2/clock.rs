//! Monotonic foreground clock with credit for the union of admitted external waits.

use std::{
    collections::BTreeSet,
    time::{Duration, Instant},
};

pub const FOREGROUND: Duration = Duration::from_secs(300);
pub const MAX_CREDIT: Duration = Duration::from_secs(1810);

#[derive(Debug)]
pub struct Clock {
    start: Instant,
    foreground: Duration,
    credit: Duration,
    open: Option<Instant>,
    waiting: BTreeSet<u64>,
}

impl Clock {
    pub fn new(start: Instant, foreground: Duration) -> Self {
        Self {
            start,
            foreground: foreground.min(FOREGROUND),
            credit: Duration::ZERO,
            open: None,
            waiting: BTreeSet::new(),
        }
    }

    pub fn deadline(&self) -> Instant {
        let uncredited = self.start + self.foreground + self.credit;
        self.open.map_or(uncredited, |open| {
            if open >= uncredited {
                uncredited
            } else {
                self.start + self.foreground + MAX_CREDIT
            }
        })
    }

    pub fn expired(&self, now: Instant) -> bool {
        now >= self.deadline()
    }

    pub fn waiting(&mut self, call: u64, parked: bool, now: Instant) -> bool {
        if self.expired(now) {
            return false;
        }
        if parked {
            if self.waiting.is_empty() {
                self.open = Some(now);
            }
            self.waiting.insert(call);
        } else {
            self.waiting.remove(&call);
            if self.waiting.is_empty()
                && let Some(open) = self.open.take()
            {
                self.credit = (self.credit + now.saturating_duration_since(open)).min(MAX_CREDIT);
            }
        }
        true
    }
}
