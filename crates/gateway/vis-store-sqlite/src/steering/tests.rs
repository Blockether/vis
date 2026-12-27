use super::*;
use crate::private::tests::Directory;
use std::{
    cell::Cell,
    sync::{Arc, Mutex},
    time::Duration,
};

const SCOPE: [u8; 32] = [1; 32];

#[derive(Clone)]
struct Slot(Arc<Mutex<SlotState>>);

struct SlotState {
    seal: [u8; 32],
    advances: usize,
    reject: bool,
}

impl Slot {
    fn new(scope: [u8; 32]) -> Self {
        Self(Arc::new(Mutex::new(SlotState {
            seal: empty_seal(scope),
            advances: 0,
            reject: false,
        })))
    }

    fn advances(&self) -> usize {
        self.0.lock().unwrap().advances
    }
}

impl Anchor for Slot {
    fn current(&self, expected: [u8; 32]) -> bool {
        self.0.lock().unwrap().seal == expected
    }

    fn advance(&mut self, expected: [u8; 32], next: [u8; 32]) -> bool {
        let mut state = self.0.lock().unwrap();
        if state.reject || state.seal != expected {
            return false;
        }
        state.seal = next;
        state.advances += 1;
        true
    }
}

fn fixture() -> (Directory, Slot, Ledger) {
    let dir = Directory::new();
    let slot = Slot::new(SCOPE);
    let ledger = Ledger::open(&dir.0, SCOPE, slot.clone()).unwrap();
    (dir, slot, ledger)
}

fn set_revision(state: &mut State) -> Option<()> {
    state.revision = 42;
    Some(())
}

fn read(ledger: &mut Ledger) -> crate::Result<State> {
    ledger.update(|| true, |state| Some(state.clone()))
}

#[test]
fn round_trip_and_read_without_advancing() {
    let (dir, slot, mut ledger) = fixture();
    assert_eq!(ledger.scope(), SCOPE);
    assert_eq!(read(&mut ledger).unwrap(), State::default());
    assert_eq!(slot.advances(), 0);
    let expected = State {
        revision: u64::MAX,
        grants: vec![
            Grant {
                person: [2; 32],
                space: None,
                rights: Right::SHARED.to_vec(),
                epoch: NonZeroU64::MIN,
                revision: 1,
            },
            Grant {
                person: [3; 32],
                space: Some("space-1".into()),
                rights: vec![Right::Interrupt, Right::Approve],
                epoch: NonZeroU64::MAX,
                revision: u64::MAX,
            },
        ],
        receipts: [
            Phase::Pending,
            Phase::Started,
            Phase::Released,
            Phase::Withdrawn,
        ]
        .into_iter()
        .zip([9, 8, 7, 6])
        .map(|(phase, id)| {
            (
                [id; 32],
                Receipt {
                    person: [2; 32],
                    revision: u64::MAX,
                    digest: [3; 32],
                    phase,
                },
            )
        })
        .collect(),
    };
    ledger
        .update(
            || true,
            |state| {
                state.clone_from(&expected);
                Some(())
            },
        )
        .unwrap();
    assert_eq!(slot.advances(), 1);
    drop(ledger);
    let mut reopened = Ledger::open(&dir.0, SCOPE, slot.clone()).unwrap();
    assert_eq!(read(&mut reopened).unwrap(), expected);
    assert_eq!(reopened.db.changes(), 0);
    assert_eq!(slot.advances(), 1);
}

#[test]
fn scope_substitution_and_database_rollback_deny() {
    let (dir, slot, mut ledger) = fixture();
    let wrong = [9; 32];
    assert!(Ledger::open(&dir.0, wrong, Slot::new(wrong)).is_err());
    drop(ledger);
    let path = dir.0.join(FILE);
    let backup = std::fs::read(&path).unwrap();
    ledger = Ledger::open(&dir.0, SCOPE, slot.clone()).unwrap();
    ledger.update(|| true, set_revision).unwrap();
    // Returning to the original logical state must not revive the initial seal.
    ledger
        .update(
            || true,
            |state| {
                *state = State::default();
                Some(())
            },
        )
        .unwrap();
    assert!(!slot.current(empty_seal(SCOPE)));
    drop(ledger);
    std::fs::write(&path, backup).unwrap();
    assert!(Ledger::open(&dir.0, SCOPE, slot.clone()).is_err());
    std::fs::remove_file(path).unwrap();
    assert!(Ledger::open(&dir.0, SCOPE, slot).is_err());
}

#[test]
fn denied_change_and_failed_cas_leave_prior_state() {
    let (_dir, slot, mut ledger) = fixture();
    let stale = ledger.update(|| false, |_| -> Option<()> { panic!("stale change ran") });
    assert!(stale.is_err());
    assert!(
        ledger
            .update(
                || true,
                |state| {
                    state.revision = 7;
                    None::<()>
                }
            )
            .is_err()
    );
    let fresh = Cell::new(true);
    assert!(
        ledger
            .update(
                || fresh.get(),
                |state| {
                    fresh.set(false);
                    set_revision(state)
                }
            )
            .is_err()
    );
    assert_eq!(slot.advances(), 0);
    slot.0.lock().unwrap().reject = true;
    assert!(ledger.update(|| true, set_revision).is_err());
    assert_eq!(read(&mut ledger).unwrap(), State::default());
    assert_eq!(slot.advances(), 0);
    slot.0.lock().unwrap().reject = false;
    ledger.update(|| true, set_revision).unwrap();
    assert_eq!(read(&mut ledger).unwrap().revision, 42);
}

#[test]
fn read_rechecks_freshness_and_anchor() {
    let (_dir, slot, mut ledger) = fixture();
    let fresh = Cell::new(true);
    assert!(
        ledger
            .update(
                || fresh.get(),
                |_| {
                    fresh.set(false);
                    Some(())
                }
            )
            .is_err()
    );
    assert!(
        ledger
            .update(
                || true,
                |_| {
                    slot.0.lock().unwrap().seal = [9; 32];
                    Some(())
                }
            )
            .is_err()
    );
    assert_eq!(slot.advances(), 0);
}

#[test]
fn stale_after_cas_fences_rolled_back_state() {
    let (dir, slot, mut ledger) = fixture();
    assert!(
        ledger
            .update(|| slot.advances() == 0, set_revision)
            .is_err()
    );
    assert_eq!(slot.advances(), 1);
    let bytes: Vec<u8> = ledger
        .db
        .query_row("SELECT snapshot FROM main.steering", [], |r| r.get(0))
        .unwrap();
    assert_eq!(bytes, INITIAL);
    assert!(read(&mut ledger).is_err());
    drop(ledger);
    assert!(Ledger::open(&dir.0, SCOPE, slot).is_err());
}

#[test]
fn failed_sqlite_commit_fences_rolled_back_state() {
    let (dir, slot, mut ledger) = fixture();
    let reader = crate::private::open(&dir.0, FILE).unwrap();
    let tx = reader.unchecked_transaction().unwrap();
    let before: Vec<u8> = tx
        .query_row("SELECT snapshot FROM main.steering", [], |r| r.get(0))
        .unwrap();
    ledger.db.busy_timeout(Duration::ZERO).unwrap();
    let result = ledger.update(|| true, set_revision);
    assert!(
        matches!(result, Err(Error::Sqlite(e)) if e.sqlite_error_code() == Some(rusqlite::ErrorCode::DatabaseBusy))
    );
    assert_eq!(slot.advances(), 1);
    tx.commit().unwrap();
    let after: Vec<u8> = reader
        .query_row("SELECT snapshot FROM main.steering", [], |r| r.get(0))
        .unwrap();
    assert_eq!(after, before);
    assert!(read(&mut ledger).is_err());
    drop(ledger);
    assert!(Ledger::open(&dir.0, SCOPE, slot).is_err());
}

#[test]
fn corrupt_schema_and_state_are_rejected_on_live_handle() {
    let (dir, slot, mut ledger) = fixture();
    let other = crate::private::open(&dir.0, FILE).unwrap();
    other
        .execute_batch("CREATE INDEX unexpected ON steering(scope)")
        .unwrap();
    assert!(read(&mut ledger).is_err());
    assert!(Ledger::open(&dir.0, SCOPE, slot.clone()).is_err());
    other
        .execute_batch("DROP INDEX unexpected; UPDATE steering SET snapshot=X'30'")
        .unwrap();
    assert!(
        ledger
            .update(|| true, |_| -> Option<()> { panic!("corrupt change ran") })
            .is_err()
    );
    // Even a matching seal cannot make malformed typed data usable.
    slot.0.lock().unwrap().seal = seal(SCOPE, ROOT, b"0");
    assert!(read(&mut ledger).is_err());
    assert!(Ledger::open(&dir.0, SCOPE, slot).is_err());
}

#[test]
fn oversized_snapshot_does_not_advance_anchor() {
    let (_dir, slot, mut ledger) = fixture();
    assert!(
        ledger
            .update(
                || true,
                |state| {
                    state.grants.push(Grant {
                        person: [2; 32],
                        space: Some("x".repeat(MAX_SNAPSHOT)),
                        rights: Right::SHARED.to_vec(),
                        epoch: NonZeroU64::MIN,
                        revision: 1,
                    });
                    Some(())
                }
            )
            .is_err()
    );
    assert_eq!(slot.advances(), 0);
    assert_eq!(read(&mut ledger).unwrap(), State::default());
    ledger
        .db
        .execute(
            "UPDATE main.steering SET snapshot=zeroblob(?1)",
            [MAX_SNAPSHOT + 1],
        )
        .unwrap();
    assert!(read(&mut ledger).is_err());
}
