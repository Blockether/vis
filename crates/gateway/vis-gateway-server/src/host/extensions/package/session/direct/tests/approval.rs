use super::*;
use std::num::NonZeroU64;

pub(super) fn authority(
    permit: &Permit,
    origin: &'static str,
    subject: &'static str,
) -> Authority<'static> {
    let resource = Resource::Session("one".into());
    let grants = Layer::ALL
        .into_iter()
        .map(|layer| {
            (
                layer,
                Grant {
                    origin: origin.into(),
                    subject: subject.into(),
                    resource: resource.clone(),
                    provider: permit.provider.clone(),
                    export: permit.export.clone(),
                    package: permit.package.clone(),
                    manifest: permit.manifest,
                    operation: permit.operation.clone(),
                    require_jail: false,
                    revision: NonZeroU64::MIN,
                    expires_at: 120,
                },
            )
        })
        .collect();
    // The fixed fixture represents one unchanged host snapshot across threads.
    static STABLE: std::sync::OnceLock<Epoch> = std::sync::OnceLock::new();
    Authority {
        epoch: STABLE.get_or_init(Epoch::new).clone(),
        actor: Actor::User {
            audience: "gateway",
            subject,
        },
        origin,
        target: "gateway",
        resource,
        grants,
        handle: None,
        expires_at: 100,
    }
}

fn live(
    change: impl Fn(&mut Permit, &mut Authority<'static>) + Send + Sync + 'static,
    now_at: u64,
) -> Review {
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
        let mut state = authority(&permit, "gateway", "provider");
        change(&mut permit, &mut state);
        Current::new(permit, state, now_at)
    })
}

pub(in super::super) fn valid(now_at: u64) -> Review {
    live(|_, _| {}, now_at)
}

#[test]
fn every_layer_must_independently_cover_the_same_call() {
    let layers = [
        Layer::Caller,
        Layer::Council,
        Layer::Provider,
        Layer::Export,
        Layer::Resources,
        Layer::Policy,
    ];
    for mask in 0..64 {
        let check = live(
            move |_, a| {
                for (index, layer) in layers.iter().enumerate() {
                    if mask & (1 << index) == 0 {
                        a.grants.remove(layer);
                    }
                }
            },
            10,
        );
        assert_eq!(check().is_ok(), mask == 63, "mask {mask}");
    }
    let mutations: [fn(&mut Grant); 11] = [
        |g| g.origin = "other".into(),
        |g| g.subject = "other".into(),
        |g| g.resource = Resource::Space("one".into()),
        |g| g.provider.0 = "other".into(),
        |g| g.provider.1 = "other".into(),
        |g| g.export = "other".into(),
        |g| g.package.scope = Scope::Project("other".into()),
        |g| g.operation = "other".into(),
        |g| g.manifest = [9; 32],
        |g| g.expires_at = 10,
        |g| g.require_jail = true,
    ];
    for layer in layers {
        for mutate in mutations {
            assert!(live(move |_, a| mutate(a.grants.get_mut(&layer).unwrap()), 10)().is_err());
        }
        let mut cache = Cache::default();
        cache.approve(valid(10)().unwrap(), 50, &valid(10)).unwrap();
        let pending = cache.queue(valid(11)).unwrap();
        let replaced = live(
            move |_, a| a.grants.get_mut(&layer).unwrap().revision = NonZeroU64::new(2).unwrap(),
            12,
        );
        assert!(cache.queue(replaced).is_err());
        assert!(pending.check().is_err());
    }
}

#[test]
fn approval_history_oracle() {
    // Reverting a change cannot resurrect either an old ticket or its slot.
    // A changed revision remains a valid live grant in its own right.
    for (index, layer) in Layer::ALL.into_iter().enumerate() {
        for length in 1..=4 {
            for history in 0..(1 << length) {
                let mut cache = Cache::isolated();
                cache.approve(valid(10)().unwrap(), 50, &valid(10)).unwrap();
                // Independent slots: a cache miss must not invalidate the ticket under test.
                use std::sync::atomic::{AtomicU64, Ordering};
                let mut tickets = Cache::isolated();
                tickets
                    .approve(valid(10)().unwrap(), 50, &valid(10))
                    .unwrap();
                let revision = Arc::new(AtomicU64::new(1));
                let current = revision.clone();
                let review = live(
                    move |_, authority| {
                        authority.grants.get_mut(&layer).unwrap().revision =
                            NonZeroU64::new(current.load(Ordering::Relaxed)).unwrap();
                    },
                    11,
                );
                let queued = tickets.queue(review.clone()).unwrap();
                for step in 0..length {
                    revision.store(1 + ((history >> step) & 1), Ordering::Relaxed);
                    assert!(review().is_ok());
                    let expected = history & ((1 << (step + 1)) - 1) == 0;
                    let case =
                        format!("tools.queue layer={index} history={history:04b} step={step}");
                    assert_eq!(
                        cache.queue(review.clone()).is_ok(),
                        expected,
                        "cache: {case}"
                    );
                    assert_eq!(queued.check().is_ok(), expected, "ticket: {case}");
                }
            }
        }
    }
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
        live(|_, a| a.grants.clear(), 11),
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
