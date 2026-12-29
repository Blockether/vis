use super::super::clock::{Clock, FOREGROUND};
use std::time::{Duration, Instant};

#[test]
fn credit_is_union_capped_and_cannot_revive_expired_eval() {
    let t = Instant::now();
    let at = |s| t + Duration::from_secs(s);
    let mut clock = Clock::new(t, FOREGROUND);
    assert!(clock.waiting(1, true, at(200)));
    assert!(clock.waiting(2, true, at(400)));
    assert!(clock.waiting(1, false, at(500)));
    assert!(!clock.expired(at(2109)));
    assert!(clock.expired(at(2110)));
    assert!(!clock.waiting(3, true, at(2110)));
}

#[test]
fn ending_one_wait_leaves_sibling_parked() {
    let t = Instant::now();
    let at = |s| t + Duration::from_secs(s);
    let mut clock = Clock::new(t, Duration::from_secs(10));
    assert!(clock.waiting(1, true, at(5)));
    assert!(clock.waiting(2, true, at(6)));
    assert!(clock.waiting(1, false, at(7)));
    assert!(clock.waiting(2, false, at(9)));
    assert!(!clock.expired(at(13)));
    assert!(clock.expired(at(14)));
}
