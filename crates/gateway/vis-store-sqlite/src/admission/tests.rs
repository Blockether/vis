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
    store.decide(&grant, || true).unwrap();
    store.db.execute("DELETE FROM admission", []).unwrap();
    assert!(store.available(&grant).is_err());
    assert!(store.decide(&grant, || true).is_err());
    drop(store);
    assert!(Ledger::open(&dir.0, grant.scope, slot).is_err());
}

#[test]
fn failure_between_anchor_and_commit_fences_ledger() {
    let (dir, grant, slot) = sample();
    let mut store = Ledger::open(&dir.0, grant.scope, slot.clone()).unwrap();
    let current = || slot.current(grant.scope.empty_seal());
    assert!(store.decide(&grant, current).is_err());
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
fn stale_eligibility_consumes_nothing() {
    let (dir, grant, slot) = sample();
    let mut store = Ledger::open(&dir.0, grant.scope, slot).unwrap();
    assert!(store.decide(&grant, || false).is_err());
    assert!(store.available(&grant).unwrap());
    store.decide(&grant, || true).unwrap();
    let other = Decision {
        invitation: [7; 32],
        human: [8; 32],
        ..grant
    };
    assert!(store.decide(&other, || true).is_err());
}
