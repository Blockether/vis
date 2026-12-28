use super::*;
use crate::private::tests::Directory;
use std::sync::{Arc, Mutex};

#[derive(Clone)]
struct Slot(Arc<Mutex<Id>>);
impl Anchor for Slot {
    fn current(&self, expected: Id) -> bool {
        *self.0.lock().unwrap() == expected
    }
    fn advance(&mut self, expected: Id, next: Id) -> bool {
        let mut current = self.0.lock().unwrap();
        if *current != expected {
            return false;
        }
        *current = next;
        true
    }
}

fn pins(d: &Decision) -> Pins {
    let mut components = Vec::new();
    for id in [d.scope.gateway, d.human, d.client] {
        for n in 0..4 {
            let mut key = id;
            key[0] = n;
            components.push((key, id));
        }
    }
    Pins {
        surface: Surface::Browser,
        purpose: Purpose::Interactive,
        gateway_epoch: 2,
        human_epoch: 1,
        client_epoch: 0,
        client_head: [11; 32],
        components,
    }
}

fn sample() -> (Directory, Decision, Slot) {
    let scope = Scope {
        gateway: [1; 32],
        owner: [2; 32],
    };
    let grant = Decision {
        scope,
        invitation: [3; 32],
        request: [4; 32],
        human: [5; 32],
        client: [6; 32],
        outcome: Outcome::Member,
    };
    (
        Directory::new(),
        grant,
        Slot(Arc::new(Mutex::new(scope.empty_seal()))),
    )
}

#[test]
fn rollback_and_scope_substitution_deny() {
    let (dir, grant, slot) = sample();
    let mut store = Ledger::open(&dir.0, grant.scope, slot.clone()).unwrap();
    let wrong = Scope {
        gateway: [9; 32],
        ..grant.scope
    };
    assert!(Ledger::open(&dir.0, wrong, slot.clone()).is_err());
    store
        .decide(&grant, Some(&pins(&grant)), false, || true)
        .unwrap();
    store.db.execute("DELETE FROM admission", []).unwrap();
    assert!(store.available(&grant, false).is_err());
    assert!(
        store
            .decide(&grant, Some(&pins(&grant)), false, || true)
            .is_err()
    );
    drop(store);
    assert!(Ledger::open(&dir.0, grant.scope, slot).is_err());
}

#[test]
fn failure_between_anchor_and_commit_fences_ledger() {
    let (dir, grant, slot) = sample();
    let mut store = Ledger::open(&dir.0, grant.scope, slot.clone()).unwrap();
    let current = || slot.current(grant.scope.empty_seal());
    assert!(
        store
            .decide(&grant, Some(&pins(&grant)), false, current)
            .is_err()
    );
    assert!(!current());
    assert!(
        !store
            .db
            .query_row("SELECT EXISTS(SELECT 1 FROM admission)", [], |r| r
                .get::<_, bool>(0))
            .unwrap()
    );
    drop(store);
    assert!(Ledger::open(&dir.0, grant.scope, slot).is_err());
}

#[test]
fn competing_decisions_consume_one_invitation_even_after_reopen() {
    for first_outcome in [Outcome::Member, Outcome::Declined] {
        let (dir, mut first, slot) = sample();
        first.outcome = first_outcome;
        let second = Decision {
            request: [7; 32],
            human: [8; 32],
            client: [9; 32],
            outcome: Outcome::Guest,
            ..first
        };
        let open = || Ledger::open(&dir.0, first.scope, slot.clone()).unwrap();
        let mut writer = open();
        let rival = open();
        rival.db.busy_timeout(std::time::Duration::ZERO).unwrap();
        assert!(writer.available(&first, false).unwrap());
        assert!(rival.available(&second, false).unwrap());

        // The first eligibility check runs inside BEGIN IMMEDIATE. Force a
        // competing transaction there, before the insert and anchor advance.
        let contender = std::cell::RefCell::new(rival);
        let tried = std::cell::Cell::new(false);
        writer
            .decide(
                &first,
                (first.outcome != Outcome::Declined)
                    .then(|| pins(&first))
                    .as_ref(),
                false,
                || {
                    if !tried.replace(true) {
                        let rival = &mut *contender.borrow_mut();
                        let result = std::thread::scope(|s| {
                            s.spawn(|| rival.decide(&second, Some(&pins(&second)), false, || true))
                                .join()
                                .unwrap()
                        });
                        assert!(matches!(result, Err(Error::Sqlite(e))
                    if e.sqlite_error_code() == Some(rusqlite::ErrorCode::DatabaseBusy)));
                    }
                    true
                },
            )
            .unwrap();
        assert!(tried.get());
        let mut rival = contender.into_inner();
        assert!(matches!(
            rival.decide(&second, Some(&pins(&second)), false, || true),
            Err(Error::Invalid(_))
        ));
        drop(rival);
        drop(writer);

        let mut reopened = open();
        assert!(!reopened.available(&second, false).unwrap());
        assert!(matches!(
            reopened.decide(&second, Some(&pins(&second)), false, || true),
            Err(Error::Invalid(_))
        ));
        let saved = reopened.decision(first.invitation).unwrap();
        assert_eq!(saved.request, first.request);
        assert_eq!(saved.outcome, first.outcome);
        assert_eq!(
            reopened.registration(first.invitation).unwrap().is_some(),
            first.outcome != Outcome::Declined
        );
        assert_eq!(
            reopened.registrations().unwrap().len(),
            usize::from(first.outcome != Outcome::Declined)
        );
    }
}

#[test]
fn legacy_decision_never_becomes_a_registration() {
    let (dir, d, mut slot) = sample();
    let db = crate::private::open(&dir.0, "admission.sqlite").unwrap();
    db.execute_batch(SCHEMA).unwrap();
    db.execute(
        "INSERT INTO admission VALUES(?,?,?,?,?)",
        params![d.invitation, d.request, d.human, d.client, d.outcome.code()],
    )
    .unwrap();
    let old = d
        .scope
        .digest()
        .chain_update(d.invitation)
        .chain_update(d.request)
        .chain_update(d.human)
        .chain_update(d.client)
        .chain_update([d.outcome.code()]);
    assert!(slot.advance(d.scope.empty_seal(), old.finalize()));
    drop(db);
    let mut store = Ledger::open(&dir.0, d.scope, slot).unwrap();
    assert_eq!(store.decision(d.invitation).unwrap(), d);
    assert!(store.registration(d.invitation).is_err());
    let other = Decision {
        invitation: [20; 32],
        request: [21; 32],
        human: [22; 32],
        client: [23; 32],
        ..d
    };
    assert!(
        store
            .decide(&other, Some(&pins(&other)), false, || true)
            .is_err()
    );
}

#[test]
fn stale_eligibility_consumes_nothing() {
    let (dir, grant, slot) = sample();
    let mut store = Ledger::open(&dir.0, grant.scope, slot).unwrap();
    assert!(
        store
            .decide(&grant, Some(&pins(&grant)), false, || false)
            .is_err()
    );
    assert!(store.available(&grant, false).unwrap());
    store
        .decide(&grant, Some(&pins(&grant)), false, || true)
        .unwrap();
    let other = Decision {
        invitation: [7; 32],
        human: [8; 32],
        ..grant
    };
    assert!(
        store
            .decide(&other, Some(&pins(&other)), false, || true)
            .is_err()
    );
}

#[test]
fn registration_is_atomic_and_reserves_components_across_reopen() {
    let (dir, grant, slot) = sample();
    let scope = grant.scope;
    let open = || Ledger::open(&dir.0, scope, slot.clone());
    let mut store = open().unwrap();
    let binding = pins(&grant);
    assert!(store.decide(&grant, None, false, || true).is_err());
    let refusal = Decision {
        outcome: Outcome::Declined,
        ..grant
    };
    assert!(
        store
            .decide(&refusal, Some(&binding), false, || true)
            .is_err()
    );
    assert!(store.registration(grant.invitation).unwrap().is_none());
    store
        .decide(&grant, Some(&binding), false, || true)
        .unwrap();
    drop(store);
    let mut store = open().unwrap();
    assert!(
        store
            .decide(&grant, Some(&binding), false, || true)
            .is_err()
    );
    let other = Decision {
        invitation: [20; 32],
        request: [21; 32],
        human: [22; 32],
        client: [23; 32],
        ..grant
    };
    let replay = Decision {
        request: grant.request,
        ..other
    };
    assert!(
        store
            .decide(&replay, Some(&pins(&replay)), false, || true)
            .is_err()
    );
    let mut conflict = pins(&other);
    conflict.components[6].0 = binding.components[11].0;
    assert!(
        store
            .decide(&other, Some(&conflict), false, || true)
            .is_err()
    );
    assert!(store.decision(other.invitation).is_err());
    assert!(store.registration(other.invitation).unwrap().is_none());
    store
        .decide(&other, Some(&pins(&other)), false, || true)
        .unwrap();
    assert_eq!(
        store.registration(grant.invitation).unwrap(),
        Some((grant, binding))
    );
    store
        .db
        .execute("UPDATE registration SET pins=x'00'", [])
        .unwrap();
    assert!(store.registration(other.invitation).is_err());
    assert!(store.decision(other.invitation).is_err());
    drop(store);
    assert!(open().is_err());
}

#[test]
fn registrations_return_every_approval_from_one_anchored_snapshot() {
    let (dir, grant, slot) = sample();
    let open = || Ledger::open(&dir.0, grant.scope, slot.clone());
    let mut store = open().unwrap();
    assert!(store.registrations().unwrap().is_empty());
    let refusal = Decision {
        invitation: [20; 32],
        request: [21; 32],
        human: [22; 32],
        client: [23; 32],
        outcome: Outcome::Declined,
        ..grant
    };
    let guest = Decision {
        invitation: [30; 32],
        request: [31; 32],
        human: [32; 32],
        client: [33; 32],
        outcome: Outcome::Guest,
        ..grant
    };
    store
        .decide(&grant, Some(&pins(&grant)), false, || true)
        .unwrap();
    store.decide(&refusal, None, false, || true).unwrap();
    store
        .decide(&guest, Some(&pins(&guest)), false, || true)
        .unwrap();
    drop(store);
    let store = open().unwrap();
    let (g, m) = (pins(&guest), pins(&grant));
    assert_eq!(store.registrations().unwrap(), [(grant, m), (guest, g)]);
    store.db.execute("DELETE FROM registration", []).unwrap();
    assert!(store.registrations().is_err());
}

#[test]
fn a_repeat_approval_preserves_exact_pair_pins_and_requires_host_authorization() {
    let (dir, first, slot) = sample();
    let mut store = Ledger::open(&dir.0, first.scope, slot).unwrap();
    store
        .decide(&first, Some(&pins(&first)), false, || true)
        .unwrap();
    let repeat = Decision {
        invitation: [20; 32],
        request: [21; 32],
        outcome: Outcome::Guest,
        ..first
    };
    assert!(!store.available(&repeat, false).unwrap());
    assert!(
        !store
            .available(
                &Decision {
                    client: [30; 32],
                    ..repeat
                },
                true
            )
            .unwrap()
    );
    assert!(
        !store
            .available(
                &Decision {
                    human: [30; 32],
                    ..repeat
                },
                true
            )
            .unwrap()
    );
    assert!(store.available(&repeat, true).unwrap());
    let mut changed = pins(&repeat);
    changed.client_head = [88; 32];
    assert!(
        store
            .decide(&repeat, Some(&changed), true, || true)
            .is_err()
    );
    store
        .decide(&repeat, Some(&pins(&repeat)), true, || true)
        .unwrap();
    assert_eq!(
        store.registration(first.invitation).unwrap().unwrap().0,
        first
    );
    assert_eq!(
        store.registration(repeat.invitation).unwrap().unwrap().0,
        repeat
    );
}

#[test]
fn registrations_reject_an_approval_without_pins() {
    let (dir, d, mut slot) = sample();
    let db = crate::private::open(&dir.0, "admission.sqlite").unwrap();
    db.execute_batch(SCHEMA).unwrap();
    db.execute(
        "INSERT INTO admission VALUES(?,?,?,?,?)",
        params![d.invitation, d.request, d.human, d.client, d.outcome.code()],
    )
    .unwrap();
    db.execute_batch(pins::SCHEMA).unwrap();
    let now = seal(&db, d.scope).unwrap();
    assert!(slot.advance(d.scope.empty_seal(), now));
    drop(db);
    let store = Ledger::open(&dir.0, d.scope, slot).unwrap();
    assert!(store.registrations().is_err());
}
