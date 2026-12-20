use super::*;
use std::{sync::Barrier, time::Duration};

fn limits(calls: u64, concurrent: u64) -> Limits {
    let one = std::num::NonZeroU64::MIN;
    Limits {
        input_bytes: one,
        output_bytes: one,
        timeout_ms: one,
        calls: calls.try_into().unwrap(),
        concurrent_calls: concurrent.try_into().unwrap(),
    }
}
fn end() -> Instant {
    Instant::now() + Duration::from_secs(60)
}

#[test]
fn last_slot_is_atomic_and_spent_exactly_once() {
    for bounds in [limits(1, 8), limits(8, 1)] {
        let budget = Arc::new(Budget::default());
        let barrier = Barrier::new(8);
        let mut winners = std::thread::scope(|scope| {
            let runs: Vec<_> = (0..8)
                .map(|_| {
                    scope.spawn(|| {
                        barrier.wait();
                        budget.reserve(bounds, end()).ok()
                    })
                })
                .collect();
            runs.into_iter()
                .filter_map(|run| run.join().unwrap())
                .collect::<Vec<_>>()
        });
        assert_eq!(winners.len(), 1);
        drop(winners.pop());
        assert_eq!(budget.counts(), (0, 0));
        let attempt = budget.reserve(bounds, end()).unwrap();
        attempt.start().unwrap();
        assert!(attempt.start().is_err());
        assert!(budget.reserve(bounds, end()).is_err());
        assert_eq!(budget.counts(), (1, 1));
        drop(attempt);
        assert_eq!(budget.counts(), (1, 0));
        assert_eq!(
            budget.reserve(bounds, end()).is_ok(),
            bounds.calls.get() > 1
        );
    }
}

#[test]
fn concurrent_starts_charge_the_last_call_once() {
    let budget = Arc::new(Budget::default());
    let bounds = limits(u64::MAX, 1);
    {
        let mut state = budget.0.lock().unwrap();
        state.next = u64::MAX - 1;
        state.spent = u64::MAX - 1;
    }
    let ticket = budget.reserve(bounds, end()).unwrap();
    assert_eq!(ticket.id, u64::MAX);
    let barrier = Barrier::new(8);
    let started = std::thread::scope(|scope| {
        let attempts: Vec<_> = (0..8)
            .map(|_| {
                scope.spawn(|| {
                    barrier.wait();
                    ticket.start().is_ok()
                })
            })
            .collect();
        attempts
            .into_iter()
            .map(|t| usize::from(t.join().unwrap()))
            .sum::<usize>()
    });
    assert_eq!(started, 1);
    drop(ticket);
    assert_eq!(budget.counts(), (u64::MAX, 0));
    assert!(budget.reserve(bounds, end()).is_err());
}

#[test]
fn exhausted_ticket_ids_never_wrap_even_if_pending_work_is_dropped() {
    let budget = Arc::new(Budget::default());
    budget.0.lock().unwrap().next = u64::MAX - 1;
    let bounds = limits(1, 1);
    drop(budget.reserve(bounds, end()).unwrap());
    assert!(budget.reserve(bounds, end()).is_err());
    assert_eq!(budget.counts(), (0, 0));
}

#[test]
fn expired_pending_ticket_cannot_consume_its_replacement() {
    let budget = Arc::new(Budget::default());
    let bound = limits(1, 1);
    assert!(budget.reserve(bound, Instant::now()).is_err());
    let old = budget.reserve(bound, end()).unwrap();
    budget
        .0
        .lock()
        .unwrap()
        .active
        .insert(old.id, Slot::Pending(Instant::now()));
    assert!(old.start().is_err());
    let new = budget.reserve(bound, end()).unwrap();
    drop(old);
    new.start().unwrap();
    assert_eq!(budget.counts(), (1, 1));
}
