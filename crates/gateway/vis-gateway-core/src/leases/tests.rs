use super::{Input, LEASE_TOUCH_MS, LEASE_TTL_MS, Leases};

#[test]
fn touch_matches_the_saturating_age_rule() {
    for pid in [None, Some(7)] {
        for last in [0, 1, u64::MAX - LEASE_TTL_MS, u64::MAX] {
            for age in [
                0,
                LEASE_TOUCH_MS,
                LEASE_TOUCH_MS + 1,
                LEASE_TTL_MS,
                LEASE_TTL_MS + 1,
                u64::MAX,
            ] {
                let now = last.wrapping_add(age);
                let mut leases = Leases::default();
                leases.step(Input::Register {
                    id: "client".into(),
                    pid,
                    kind: None,
                    name: None,
                    now: last,
                });
                let effects = leases.step(Input::Touch { id: "client", now });
                assert!(!effects.unknown);
                let elapsed = now.saturating_sub(last);
                let refresh =
                    (pid.is_some() || elapsed <= LEASE_TTL_MS) && elapsed > LEASE_TOUCH_MS;
                assert_eq!(
                    leases.held["client"].last_seen,
                    if refresh { now } else { last }
                );
            }
        }
    }
}

#[test]
fn repeated_touches_do_not_revive_an_expired_client() {
    let mut leases = Leases::default();
    let id = "client";
    leases.step(Input::Register {
        id: id.into(),
        pid: None,
        kind: None,
        name: Some("owner".into()),
        now: 0,
    });
    for now in [LEASE_TTL_MS + 1, u64::MAX] {
        assert!(!leases.step(Input::Touch { id, now }).unknown);
        assert!(!leases.named(id, now));
        assert_eq!(leases.owner(id, now), None);
    }
    leases.step(Input::Reap {
        now: u64::MAX,
        alive: &|_| true,
    });
    assert!(leases.step(Input::Touch { id, now: u64::MAX }).unknown);
    assert!(!leases.contains(id));
}
