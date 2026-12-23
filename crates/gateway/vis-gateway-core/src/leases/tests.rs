use super::{Input, LEASE_TTL_MS, Leases};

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
