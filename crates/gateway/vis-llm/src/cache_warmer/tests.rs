use super::*;
use std::{
    future::{Future, poll_fn},
    pin::Pin,
    sync::atomic::{AtomicBool, AtomicI64, Ordering},
    task::{Context, Poll, Waker},
};

#[derive(Default)]
pub(crate) struct ManualTime {
    now: AtomicI64,
}

impl ManualTime {
    pub(crate) fn set(&self, ms: i64) {
        self.now.store(ms, Ordering::SeqCst);
    }
}

impl ClockPort for ManualTime {
    fn wall_ms(&self) -> i64 {
        self.now.load(Ordering::SeqCst)
    }
    fn monotonic_ms(&self) -> u64 {
        self.now.load(Ordering::SeqCst) as u64
    }
}

impl TimerPort for ManualTime {
    fn sleep_ms(&self, duration: u64) -> BoxFuture<'_, ()> {
        let due = self.monotonic_ms() + duration;
        Box::pin(poll_fn(move |_| {
            if self.monotonic_ms() >= due {
                Poll::Ready(())
            } else {
                Poll::Pending
            }
        }))
    }
}

pub(crate) fn poll<T>(future: Pin<&mut impl Future<Output = T>>) -> Poll<T> {
    future.poll(&mut Context::from_waker(Waker::noop()))
}

pub(crate) fn rates() -> Pricing {
    Pricing {
        cache_read: Some(0.3),
        cache_write_5m: Some(3.75),
        ..Pricing::new(3.0, 15.0)
    }
}

fn charged(at: i64) -> WarmCost {
    WarmCost {
        started_at: at,
        route: Route {
            provider: "test".into(),
            model: "test-model".into(),
        },
        usage: Usage::default(),
        cost: None,
    }
}

struct Harness {
    warmer: CacheWarmer,
    time: Arc<ManualTime>,
    task: BoxFuture<'static, ()>,
}

impl Harness {
    fn new(tokens: u64) -> Self {
        Self::answered(tokens, 0)
    }

    /// The request goes out at 0 and the answer comes at `replied_at`.
    fn answered(tokens: u64, replied_at: i64) -> Self {
        let warmer = CacheWarmer::default();
        let time = Arc::new(ManualTime::default());
        time.set(replied_at);
        let task = warmer
            .schedule(
                warmer.request_started(),
                Plan {
                    ttl: CacheTtl::FiveMinutes,
                    savings: Savings::new(&rates(), tokens, tokens, Some(CacheTtl::FiveMinutes))
                        .unwrap(),
                    from: 0,
                },
                time.clone(),
                time.clone(),
                |at| Box::pin(async move { Some(charged(at)) }),
            )
            .unwrap_or_else(|| Box::pin(async {}));
        Self { warmer, time, task }
    }

    fn tick(&mut self, now: i64) -> Poll<()> {
        self.time.set(now);
        poll(Pin::new(&mut self.task))
    }
}

#[test]
fn delay_and_lateness() {
    for (ttl, expected) in [
        (300_000, Some(270_000)),
        (3_600_000, Some(3_240_000)),
        (15_000, Some(5_000)),
        (10_001, Some(1_000)),
        (10_000, None),
    ] {
        assert_eq!(delay(ttl), expected, "{ttl}");
    }
    let mut at_limit = Harness::new(100_000);
    assert_eq!(at_limit.tick(0), Poll::Pending);
    assert_eq!(at_limit.tick(285_000), Poll::Pending);
    assert_eq!(at_limit.warmer.take_costs().len(), 1);
    let mut late = Harness::new(100_000);
    assert_eq!(late.tick(0), Poll::Pending);
    assert_eq!(late.tick(285_001), Poll::Ready(()));
    assert!(late.warmer.take_costs().is_empty());
}

/// The provider counts the 5 minutes from the start of the request, not from the answer.
#[test]
fn the_first_refresh_counts_from_the_start_of_the_request() {
    for replied_at in [0, 60_000, 240_000] {
        let mut h = Harness::answered(100_000, replied_at);
        assert_eq!(h.tick(269_999), Poll::Pending);
        assert!(h.warmer.take_costs().is_empty());
        assert_eq!(h.tick(270_000), Poll::Pending);
        assert_eq!(h.warmer.take_costs().len(), 1, "answer at {replied_at}");
    }
    // The prefix is gone, and a refresh would write all of it.
    let mut h = Harness::answered(100_000, 360_000);
    assert_eq!(h.tick(360_000), Poll::Ready(()));
    assert!(h.warmer.take_costs().is_empty());
}

#[test]
fn savings_use_ttl_price_and_the_measured_prefix() {
    let short = Savings::new(&rates(), 100_000, 100_000, Some(CacheTtl::FiveMinutes)).unwrap();
    let long = Savings::new(&rates(), 100_000, 100_000, Some(CacheTtl::OneHour)).unwrap();
    assert!((short.0 - 0.314985).abs() < 1e-8);
    assert!((long.0 - 0.539985).abs() < 1e-8);
    let short_prefix =
        Savings::new(&rates(), 100_000, 10_000, Some(CacheTtl::FiveMinutes)).unwrap();
    assert!(!short_prefix.worth_warming());
    let mut h = Harness::new(10_000);
    assert_eq!(h.tick(0), Poll::Ready(()));
    assert!(h.warmer.take_costs().is_empty());
}

#[test]
fn running_warms_repeat_from_start_and_stop_at_the_window() {
    let mut h = Harness::new(100_000);
    assert_eq!(h.tick(0), Poll::Pending);
    assert_eq!(h.tick(269_999), Poll::Pending);
    assert!(h.warmer.take_costs().is_empty());
    for n in 1..=13 {
        assert_eq!(h.tick(n * 270_000), Poll::Pending);
        let costs = h.warmer.take_costs();
        assert_eq!(costs.len(), 1);
        assert_eq!(costs[0].started_at, n * 270_000);
        assert!(h.warmer.take_costs().is_empty());
    }
    assert_eq!(h.tick(14 * 270_000), Poll::Ready(()));
    assert!(h.warmer.take_costs().is_empty());
}

#[test]
fn invalidated_generation_cannot_send_or_rearm() {
    let mut h = Harness::new(100_000);
    assert_eq!(h.tick(0), Poll::Pending);
    let old = h.warmer.0.lock().generation;
    h.warmer.disarm();
    assert_eq!(h.tick(270_000), Poll::Ready(()));
    let try_schedule = |generation| {
        h.warmer.schedule(
            generation,
            Plan {
                ttl: CacheTtl::FiveMinutes,
                savings: Savings::new(&rates(), 100_000, 100_000, Some(CacheTtl::FiveMinutes))
                    .unwrap(),
                from: 0,
            },
            h.time.clone(),
            h.time.clone(),
            |_| Box::pin(async { panic!("a stale task must not run") }),
        )
    };
    assert!(try_schedule(old).is_none());
    assert!(h.warmer.take_costs().is_empty());
    h.warmer.close();
    assert!(try_schedule(h.warmer.request_started()).is_none());
}

#[test]
fn starting_a_real_request_drops_an_in_flight_warm() {
    struct NotifyDrop(Arc<AtomicBool>);
    impl Drop for NotifyDrop {
        fn drop(&mut self) {
            self.0.store(true, Ordering::SeqCst);
        }
    }
    let mut h = Harness::new(100_000);
    let dropped = Arc::new(AtomicBool::new(false));
    let watch = dropped.clone();
    h.task = h
        .warmer
        .schedule(
            h.warmer.request_started(),
            Plan {
                ttl: CacheTtl::FiveMinutes,
                savings: Savings::new(&rates(), 100_000, 100_000, Some(CacheTtl::FiveMinutes))
                    .unwrap(),
                from: 0,
            },
            h.time.clone(),
            h.time.clone(),
            move |_| {
                let guard = NotifyDrop(watch.clone());
                Box::pin(async move {
                    let _guard = guard;
                    std::future::pending().await
                })
            },
        )
        .unwrap();
    assert_eq!(h.tick(0), Poll::Pending);
    assert_eq!(h.tick(270_000), Poll::Pending);
    assert!(!dropped.load(Ordering::SeqCst));
    h.warmer.request_started();
    assert_eq!(h.tick(270_000), Poll::Ready(()));
    assert!(dropped.load(Ordering::SeqCst));
    assert!(h.warmer.take_costs().is_empty());
}
