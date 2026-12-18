use super::*;
use std::num::NonZeroU64;

pub(super) fn authority() -> Authority<'static> {
    Authority {
        actor: Actor::User {
            audience: "gateway",
            subject: "provider",
        },
        origin: "gateway",
        target: "gateway",
        resource: Resource::Session("one".into()),
        policy: NonZeroU64::new(1),
        grants: NonZeroU64::new(1),
        handle: None,
        expires_at: 100,
    }
}

fn live(change: fn(&mut Permit, &mut Authority<'static>), now_at: u64) -> Review {
    Arc::new(move || {
        let mut permit = permit(
            Context {
                boundary: Boundary::SameUserLocal,
                jail_configured: false,
                jail_available: false,
            },
            true,
            &[],
            [1; 32],
            "tree",
        )?;
        let mut state = authority();
        change(&mut permit, &mut state);
        Current::new(permit, state, now_at)
    })
}

pub(in super::super) fn valid(now_at: u64) -> Review {
    live(|_, _| {}, now_at)
}

#[test]
fn cache_hits_require_the_exact_reviewed_binding() {
    let mut cache = Cache::default();
    let review = valid(10);
    assert!(cache.queue(review.clone()).is_err());
    for swapped in [
        live(|_, a| a.actor = Actor::Unidentified, 11),
        live(|_, a| a.actor = Actor::MachineOperator, 11),
        live(
            |_, a| {
                a.actor = Actor::User {
                    audience: "other",
                    subject: "provider",
                }
            },
            11,
        ),
        live(
            |_, a| {
                a.actor = Actor::User {
                    audience: "gateway",
                    subject: "bob",
                }
            },
            11,
        ),
        live(|_, a| a.target = "other", 11),
        live(|_, a| a.origin = "remote", 11),
        live(
            |p, a| {
                a.origin = "other";
                a.target = "other";
                p.provider.0 = "other".into();
                a.actor = Actor::User {
                    audience: "other",
                    subject: "provider",
                };
            },
            11,
        ),
        live(
            |p, a| {
                p.provider.1 = "bob".into();
                a.actor = Actor::User {
                    audience: "gateway",
                    subject: "bob",
                };
            },
            11,
        ),
        live(|_, a| a.resource = Resource::Session("two".into()), 11),
        live(|_, a| a.resource = Resource::Space("one".into()), 11),
        live(|_, a| a.policy = None, 11),
        live(|_, a| a.policy = NonZeroU64::new(2), 11),
        live(|_, a| a.grants = None, 11),
        live(|_, a| a.grants = NonZeroU64::new(2), 11),
        live(|p, _| p.manifest = [2; 32], 11),
        live(|p, _| p.version = "2.0.0".into(), 11),
        live(|p, _| p.operation = "other".into(), 11),
        live(|p, _| p.export = "other".into(), 11),
        live(
            |p, _| {
                p.host_permissions.insert("read".into());
            },
            11,
        ),
    ] {
        cache.approve(review().unwrap(), 50, &review).unwrap();
        let queued = cache.queue(valid(11)).unwrap();
        queued.check().unwrap();
        assert!(cache.queue(swapped).is_err());
        assert!(queued.check().is_err());
    }
}

#[test]
fn stale_prompt_expiry_and_clock_rollback_fail_closed() {
    let mut cache = Cache::default();
    let changed = live(|p, _| p.manifest = [2; 32], 11);
    assert!(cache.approve(valid(10)().unwrap(), 50, &changed).is_err());
    assert!(cache.queue(changed).is_err());
    for time in [9, 50, 51] {
        cache.approve(valid(10)().unwrap(), 50, &valid(10)).unwrap();
        assert!(cache.queue(valid(time)).is_err());
        assert!(cache.queue(valid(11)).is_err());
    }
    assert!(valid(100)().is_err());
    cache
        .approve(valid(10)().unwrap(), 150, &valid(10))
        .unwrap();
    let queued = cache.queue(valid(11)).unwrap();
    assert!(cache.queue(valid(100)).is_err());
    assert!(queued.check().is_err());
}

#[test]
fn queued_approval_does_not_survive_revocation_reapproval_or_restart() {
    let mut cache = Cache::default();
    cache.approve(valid(10)().unwrap(), 50, &valid(10)).unwrap();
    let old = cache.queue(valid(11)).unwrap();
    cache.revoke();
    assert!(old.check().is_err());
    cache.approve(valid(12)().unwrap(), 50, &valid(12)).unwrap();
    assert!(old.check().is_err());
    let queued = cache.queue(valid(13)).unwrap();
    drop(cache);
    assert!(queued.check().is_err());
    assert!(Cache::default().queue(valid(14)).is_err());
}
