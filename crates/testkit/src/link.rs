//! One directed link. Poll from the receiver; no host time or background tasks.
//! It stands in for the transport of the future federation in the gateway simulation.
use std::collections::{BTreeMap, VecDeque};

#[derive(Clone, Copy, Debug)]
pub enum Delivery {
    Drop,
    After(u64),
    Twice(u64, u64),
}

/// Delays are in milliseconds. Ties are FIFO. Replay uses the same seed,
/// send order and clock steps. Each direction has its own queue and seed.
#[derive(Debug)]
pub struct Link<T, C> {
    now: C,
    seed: u64,
    jitter: u32,
    partitioned: bool,
    pending: BTreeMap<u64, VecDeque<T>>,
}

impl<T: Clone, C: Fn() -> u64> Link<T, C> {
    /// `now` reads one monotonic clock. Each copy gets 0..=jitter extra ms.
    pub fn new(now: C, seed: u64, jitter: u32) -> Self {
        Self {
            now,
            seed,
            jitter,
            partitioned: false,
            pending: BTreeMap::new(),
        }
    }

    /// Cutting the link loses both queued and newly sent messages.
    pub fn partition(&mut self, cut: bool) {
        self.partitioned = cut;
        if cut {
            self.pending.clear();
        }
    }

    pub fn send(&mut self, message: T, delivery: Delivery) {
        if self.partitioned {
            return;
        }
        let now = (self.now)();
        let mut enqueue = |item, delay| {
            // Fixed LCG for test scheduling only, never for credentials.
            self.seed = self.seed.wrapping_mul(6364136223846793005).wrapping_add(1);
            let extra = (self.seed >> 32)
                .checked_rem(u64::from(self.jitter).saturating_add(1))
                .unwrap_or_default();
            let due = now.saturating_add(delay).saturating_add(extra);
            self.pending.entry(due).or_default().push_back(item);
        };
        match delivery {
            Delivery::Drop => (),
            Delivery::After(delay) => enqueue(message, delay),
            Delivery::Twice(first, second) => {
                enqueue(message.clone(), first);
                enqueue(message, second);
            }
        }
    }

    pub fn receive(&mut self) -> Option<T> {
        let mut entry = self.pending.first_entry()?;
        if *entry.key() > (self.now)() {
            return None;
        }
        let item = entry.get_mut().pop_front();
        if entry.get().is_empty() {
            entry.remove();
        }
        item
    }
}
