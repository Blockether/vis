//! Fakes for deterministic gateway tests.

use crate::ports::{Clock, LocalBoxFuture, Random, Spawner};
use std::{
    future::{Future, poll_fn},
    sync::{
        Arc,
        atomic::{AtomicU8, AtomicU64, Ordering},
        mpsc,
    },
    task::{Context, Poll, Wake, Waker},
    thread,
    time::Duration,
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

struct WakeUp(mpsc::SyncSender<()>);

impl Wake for WakeUp {
    fn wake(self: Arc<Self>) {
        let _ = self.0.try_send(());
    }
}

/// Runs work that other threads wake. It polls only after a wakeup, so a lost
/// wakeup fails the test.
#[expect(
    clippy::expect_used,
    reason = "test helper: a lost wakeup is a test failure"
)]
pub fn block_on<F: Future>(work: F) -> F::Output {
    let (wake, woken) = mpsc::sync_channel(1);
    let waker = Waker::from(Arc::new(WakeUp(wake)));
    let mut work = std::pin::pin!(work);
    loop {
        if let Poll::Ready(result) = work.as_mut().poll(&mut Context::from_waker(&waker)) {
            return result;
        }
        woken
            .recv_timeout(Duration::from_secs(10))
            .expect("a wakeup in ten seconds");
    }
}

/// Runs two steps on two threads at the same moment, many times, with a small
/// shift that changes each time. `check` reads the state after both steps.
pub fn race<T: Sync>(
    state: impl Fn() -> T,
    left: impl Fn(&T) + Sync,
    right: impl Fn(&T) + Sync,
    check: impl Fn(T),
) {
    for round in 0..8000_u32 {
        let shared = state();
        let arrived = AtomicU8::new(0);
        // Both spin, because a parked thread starts too late to meet the other.
        let start = |is_late: bool| {
            arrived.fetch_add(1, Ordering::SeqCst);
            while arrived.load(Ordering::SeqCst) < 2 {
                std::hint::spin_loop();
            }
            for _ in 0..if is_late { round / 2 % 64 } else { 0 } {
                std::hint::spin_loop();
            }
        };
        thread::scope(|scope| {
            scope.spawn(|| {
                start(round % 2 == 0);
                left(&shared);
            });
            start(round % 2 == 1);
            right(&shared);
        });
        check(shared);
    }
}
