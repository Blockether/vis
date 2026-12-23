//! Fakes for deterministic gateway tests.

use crate::ports::{Clock, LocalBoxFuture, Random, Spawner};
use std::{
    future::{Future, poll_fn},
    sync::atomic::{AtomicU64, Ordering},
    task::{Context, Poll, Waker},
};
use vis_codec::lock::Lock;

#[derive(Debug, Default)]
pub struct ManualClock {
    now: AtomicU64,
    wall: AtomicU64,
    waiters: Lock<Vec<(u64, Waker)>>,
}

impl ManualClock {
    pub fn new(epoch: u64) -> Self {
        Self {
            wall: AtomicU64::new(epoch),
            ..Self::default()
        }
    }

    pub fn advance(&self, ms: u64) {
        self.set_wall(self.wall.load(Ordering::SeqCst).saturating_add(ms));
        self.advance_monotonic(ms);
    }

    /// Jump wall time in either direction without changing deadlines.
    pub fn set_wall(&self, ms: u64) {
        self.wall.store(ms, Ordering::SeqCst);
    }

    /// Wake due timers without moving wall time.
    pub fn advance_monotonic(&self, ms: u64) {
        let now = self.now.load(Ordering::SeqCst).saturating_add(ms);
        self.now.store(now, Ordering::SeqCst);
        let pending = self.waiters.take();
        for (deadline, waker) in pending {
            if deadline <= now {
                waker.wake();
            } else {
                self.waiters.lock().push((deadline, waker));
            }
        }
    }
}

impl Clock for ManualClock {
    fn wall_ms(&self) -> u64 {
        self.wall.load(Ordering::SeqCst)
    }
    fn monotonic_ms(&self) -> u64 {
        self.now.load(Ordering::SeqCst)
    }
    fn sleep(&self, ms: u64) -> LocalBoxFuture<'_, ()> {
        let deadline = self.now.load(Ordering::SeqCst).saturating_add(ms);
        Box::pin(poll_fn(move |cx| {
            if self.now.load(Ordering::SeqCst) >= deadline {
                return Poll::Ready(());
            }
            let mut waiters = self.waiters.lock();
            if !waiters
                .iter()
                .any(|(d, w)| *d == deadline && w.will_wake(cx.waker()))
            {
                waiters.push((deadline, cx.waker().clone()));
            }
            Poll::Pending
        }))
    }
}

#[derive(Debug, Default)]
pub struct CountedIds(AtomicU64);

impl Random for CountedIds {
    fn fill(&self, bytes: &mut [u8]) -> bool {
        let next = self.0.load(Ordering::SeqCst) + 1;
        self.0.store(next, Ordering::SeqCst);
        for (byte, value) in bytes
            .iter_mut()
            .rev()
            .zip(next.to_be_bytes().into_iter().rev().cycle())
        {
            *byte = value;
        }
        true
    }
}

#[derive(Debug)]
pub struct InlineSpawner;

impl Spawner for InlineSpawner {
    fn spawn(&self, work: LocalBoxFuture<'static, ()>) {
        ready(work);
    }
}

/// Polls work that must complete inline; never spins or sleeps.
#[expect(
    clippy::panic,
    reason = "test helper: a pending future is a test failure"
)]
pub fn ready<F: Future>(work: F) -> F::Output {
    let mut work = std::pin::pin!(work);
    match work.as_mut().poll(&mut Context::from_waker(Waker::noop())) {
        Poll::Ready(result) => result,
        Poll::Pending => panic!("expected a ready future"),
    }
}
