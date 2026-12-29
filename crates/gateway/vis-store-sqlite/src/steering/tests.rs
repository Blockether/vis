use super::*;
use crate::private::tests::Directory;
use std::{
    cell::Cell,
    sync::{Arc, Mutex},
    time::Duration,
};

mod simulation;

const SCOPE: [u8; 32] = [1; 32];

#[test]
fn old_permissions_never_gain_history_or_live_access() {
    #[derive(Deserialize)]
    struct Rights(#[serde(deserialize_with = "read_rights")] Vec<Right>);
    let decode = |s: &str| serde_json::from_str::<Rights>(s).unwrap().0;
    assert_eq!(decode(r#"["Send","Observe"]"#), vec![Right::Send]);
    assert!(decode(r#"["Read"]"#).is_empty());
    assert_eq!(decode(r#"["Observe","Read"]"#), vec![Right::Read]);
    assert_eq!(
        decode(&serde_json::to_string(&Right::SHARED).unwrap()),
        Right::SHARED
    );
}

#[test]
fn space_delete_drains_only_its_own_handoffs() {
    use vis_store::NavigationStore;
    let dir = Directory::new();
    let db = crate::SqliteStore::open(&dir.0).unwrap();
    let other = crate::SqliteStore::open(&dir.0).unwrap();
    let id = db.space_create(None, "Selected", None).unwrap().id;
    let separate = db.space_create(None, "Other", None).unwrap().id;
    let lease = SpaceLease::capture(&db, &id).unwrap();
    let pin = lease.pin().unwrap();
    assert!(other.space_delete(&separate).unwrap());
    let (tx, rx) = std::sync::mpsc::channel();
    let worker = std::thread::spawn(move || {
        tx.send(false).unwrap();
        assert!(other.space_delete(&id).unwrap());
        tx.send(true).unwrap();
    });
    assert!(!rx.recv().unwrap());
    assert_eq!(
        rx.recv_timeout(Duration::from_millis(50)),
        Err(std::sync::mpsc::RecvTimeoutError::Timeout)
    );
    drop(pin);
    assert!(rx.recv_timeout(Duration::from_secs(5)).unwrap());
    worker.join().unwrap();
    assert!(lease.retired());
    assert!(lease.pin().is_err());
}

fn pending() -> Receipt {
    Receipt {
        person: [2; 32],
        revision: 1,
        digest: [3; 32],
        phase: Phase::Pending,
    }
}

#[test]
fn fresh_executor_must_advance_the_ledger() {
    let mut state = State::default();
    let first = NonZeroU64::MIN;
    assert!(state.accepts_fresh_executor(first));
    state.enter_executor(first).unwrap();
    assert!(!state.accepts_fresh_executor(first));
    assert!(state.accepts_fresh_executor(first.checked_add(1).unwrap()));
}

#[test]
fn changing_project_discards_finished_output_but_keeps_the_running_fence() {
    let id = [1; 32];
    let mut state = State::default();
    state.enter_project(NonZeroU64::MIN, [2; 32], 0, 1).unwrap();
    state.receipts.insert(
        id,
        Receipt {
            phase: Phase::Started,
            ..pending()
        },
    );
    let mut ready = state.clone();
    ready.finished(id).unwrap();
    for snapshot in [&mut state, &mut ready] {
        snapshot
            .enter_project(NonZeroU64::MIN, [2; 32], 2, 1)
            .unwrap();
    }
    assert_eq!(state.receipts[&id].phase, Phase::Started);
    assert_eq!(ready.receipts[&id].phase, Phase::PublicationDenied);
}

#[test]
fn revoking_send_retires_only_a_finished_worker() {
    let id = [1; 32];
    let mut state = State::default();
    state.receipts.insert(
        id,
        Receipt {
            phase: Phase::Started,
            ..pending()
        },
    );
    let mut ready = state.clone();
    ready.finished(id).unwrap();
    let revoked = [([2; 32], 1)].into_iter().collect();
    state.withdraw_revoked(&revoked);
    ready.withdraw_revoked(&revoked);
    assert_eq!(state.receipts[&id].phase, Phase::Started);
    assert_eq!(ready.receipts[&id].phase, Phase::PublicationDenied);
    assert!(ready.settle(id, Phase::Released).is_none());
}

#[test]
fn rolling_windows_survive_restart_and_never_reopen_retired_ids() {
    let (dir, slot, mut ledger) = fixture();
    let (first, withdrawn, waiting, running, last, unused) = ledger
        .update(
            || true,
            |state| {
                state.revision = 1;
                state.grants.push(Grant {
                    admissions: Some(SeatPins {
                        participant: [1; 32],
                        bindings: [4; 32],
                    }),
                    person: [2; 32],
                    space: None,
                    rights: vec![Right::Send],
                    epoch: NonZeroU64::MIN,
                    revision: 1,
                });
                let first = state.operation(1u128.to_be_bytes())?;
                let withdrawn = state.operation(2u128.to_be_bytes())?;
                let waiting = state.operation(3u128.to_be_bytes())?;
                let running = state.operation(4u128.to_be_bytes())?;
                let unused = state.operation([9; 16])?;
                let mut last = first;
                for n in 1..=4353u128 {
                    last = state.operation(n.to_be_bytes())?;
                    state.admit(last, pending())?;
                    state.receipts.get_mut(&last)?.phase = match n {
                        2 => Phase::Withdrawn,
                        3 => Phase::Pending,
                        4 => Phase::Started,
                        _ => Phase::Released,
                    };
                    state.prune_queue();
                    assert!(state.receipts.len() <= 2 * WINDOW_SIZE + 2);
                }
                Some((first, withdrawn, waiting, running, last, unused))
            },
        )
        .unwrap();
    drop(ledger);
    let mut reopened = Ledger::open(&dir.0, SCOPE, slot).unwrap();
    reopened
        .update(
            || true,
            |state| {
                for id in [first, withdrawn, unused] {
                    assert!(!state.receipts.contains_key(&id));
                    assert!(state.admit(id, pending()).is_none());
                }
                assert_eq!(state.receipts[&waiting].phase, Phase::Pending);
                assert_eq!(state.receipts[&running].phase, Phase::Started);
                assert_eq!(state.receipts[&last].phase, Phase::Released);
                assert!(state.admit(last, pending()).is_none());
                let fresh = state.operation([7; 16])?;
                state.admit(fresh, pending())
            },
        )
        .unwrap();
}

#[test]
fn failed_rotation_preserves_the_previous_window_until_retry() {
    let (dir, slot, mut ledger) = fixture();
    let (first, next) = ledger
        .update(
            || true,
            |state| {
                let first = state.operation(1u128.to_be_bytes())?;
                for n in 1..(WINDOW_SIZE * 2) {
                    let id = state.operation((n as u128).to_be_bytes())?;
                    state.admit(id, pending())?;
                    state.claim(id)?;
                    state.settle(id, Phase::Released)?;
                }
                Some((first, state.operation([9; 16])?))
            },
        )
        .unwrap();
    slot.0.lock().unwrap().reject = true;
    assert!(
        ledger
            .update(|| true, |s| s.admit(next, pending()))
            .is_err()
    );
    drop(ledger);
    slot.0.lock().unwrap().reject = false;
    let mut reopened = Ledger::open(&dir.0, SCOPE, slot).unwrap();
    reopened
        .update(
            || true,
            |s| {
                assert_eq!(s.receipts[&first].phase, Phase::Released);
                assert!(!s.receipts.contains_key(&next));
                s.admit(next, pending())?;
                assert!(!s.receipts.contains_key(&first));
                assert!(s.admit(first, pending()).is_none());
                Some(())
            },
        )
        .unwrap();
}

#[test]
fn old_opaque_ids_cannot_collide_with_future_windows() {
    let mut state = State::default();
    for namespace in 1..=4u64 {
        let mut id = [8; 32];
        id[..8].copy_from_slice(&namespace.to_be_bytes());
        id[8..16].copy_from_slice(&77u64.to_be_bytes());
        state.receipts.insert(
            id,
            Receipt {
                phase: Phase::Released,
                ..pending()
            },
        );
    }
    let fresh = state.operation([8; 16]).unwrap();
    assert!(fresh.starts_with(&5u64.to_be_bytes()));
    state.admit(fresh, pending()).unwrap();
    assert_eq!(state.receipts.len(), 1);
    assert!(state.operation([0; 16]).is_none());
}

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

#[cfg(unix)]
#[test]
fn reject_moved_sqlite_handle_before_dispatch() {
    let (dir, _, mut ledger) = fixture();
    let file = dir.0.join(FILE);
    let saved = dir.0.join("original");
    std::fs::rename(&file, &saved).unwrap();
    std::fs::copy(&saved, &file).unwrap();
    let mut dispatched = false;
    let result = ledger.update(
        || true,
        |_| {
            dispatched = true;
            Some(())
        },
    );
    assert!(!dispatched);
    assert!(result.is_err());
}

#[cfg(unix)]
#[test]
fn reject_moved_sqlite_handle_after_handoff_wait() {
    let (dir, _, mut ledger) = fixture();
    let mut dispatched = false;
    let result = ledger.update_guarded(
        || true,
        || None,
        |_, live| {
            assert!(live());
            let path = dir.0.join(FILE);
            let saved = dir.0.join("original");
            std::fs::rename(&path, &saved).unwrap();
            std::fs::copy(&saved, &path).unwrap();
            dispatched = live();
            Some(())
        },
    );
    assert!(!dispatched);
    assert!(result.is_err());
}

#[test]
fn reopen_never_bootstraps_a_missing_ledger_or_schema() {
    let dir = Directory::new();
    let open = || Ledger::existing(&dir.0, SCOPE, Slot::new(SCOPE));
    assert!(open().is_err());
    assert!(!dir.0.join(FILE).exists());
    drop(crate::private::open(&dir.0, FILE).unwrap());
    assert!(open().is_err());
    drop(Ledger::open(&dir.0, SCOPE, Slot::new(SCOPE)).unwrap());
    assert!(open().is_ok());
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
fn a_new_gateway_cannot_reuse_project_consent_at_the_same_epoch() {
    let (dir, slot, mut ledger) = fixture();
    let first = NonZeroU64::MIN;
    let next = NonZeroU64::new(2).unwrap();
    let (id, unused) = ledger
        .update(
            || true,
            |s| {
                s.enter_project(first, [1; 32], 0, 1)?;
                s.revision += 1;
                s.grants.push(Grant {
                    admissions: Some(SeatPins {
                        participant: [1; 32],
                        bindings: [4; 32],
                    }),
                    person: [2; 32],
                    space: None,
                    rights: Right::SHARED.to_vec(),
                    epoch: first,
                    revision: s.revision,
                });
                let id = s.operation([1; 16])?;
                s.admit(
                    id,
                    Receipt {
                        revision: s.revision,
                        ..pending()
                    },
                )?;
                Some((id, s.operation([2; 16])?))
            },
        )
        .unwrap();
    drop(ledger);
    let mut db = Ledger::open(&dir.0, SCOPE, slot.clone()).unwrap();
    assert!(
        db.update(|| true, |s| s.enter_project(first, [2; 32], 0, 1))
            .is_err()
    );
    assert!(
        db.update(|| true, |s| s.enter_project(first, [1; 32], 1, 1))
            .is_err()
    );
    slot.0.lock().unwrap().reject = true;
    assert!(
        db.update(|| true, |s| s.enter_project(next, [2; 32], 0, 1))
            .is_err()
    );
    slot.0.lock().unwrap().reject = false;
    assert_eq!(read(&mut db).unwrap().next_pending(), Some(id));
    db.update(|| true, |s| s.enter_project(next, [2; 32], 0, 1))
        .unwrap();
    let mut state = read(&mut db).unwrap();
    assert_eq!(state.receipts[&id].phase, Phase::Withdrawn);
    assert!(state.grants.is_empty() && state.next_pending().is_none());
    assert!(state.admit(unused, pending()).is_none());
    assert!(state.enter_project(first, [1; 32], 0, 1).is_none());
    state.enter_project(next, [2; 32], 2, 1).unwrap();
    assert!(state.enter_project(next, [2; 32], 0, 1).is_none());
}

#[test]
fn frequent_restarts_bound_receipts_and_deny_old_ids() {
    let mut state = State::default();
    state.enter_executor(NonZeroU64::MIN).unwrap();
    let unused = state.operation([1; 16]).unwrap();
    for n in 2..=400 {
        let id = state.operation([2; 16]).unwrap();
        state.admit(id, pending()).unwrap();
        state.claim(id).unwrap();
        state.settle(id, Phase::Released).unwrap();
        state.enter_executor(NonZeroU64::new(n).unwrap()).unwrap();
        assert_eq!(state.receipts.len(), 1);
        assert!(state.admit(unused, pending()).is_none());
    }
}

#[test]
fn executor_fence_is_atomic_and_handles_unmarked_snapshots() {
    let (dir, slot, mut ledger) = fixture();
    let first = NonZeroU64::MIN;
    let next = NonZeroU64::new(2).unwrap();
    ledger
        .update(
            || true,
            |s| {
                s.revision = 1;
                s.grants.push(Grant {
                    admissions: Some(SeatPins {
                        participant: [1; 32],
                        bindings: [4; 32],
                    }),
                    person: [2; 32],
                    space: Some("space-1".into()),
                    rights: vec![Right::Send],
                    epoch: NonZeroU64::MIN,
                    revision: 1,
                });
                s.receipts.insert(
                    [1; 32],
                    Receipt {
                        phase: Phase::Started,
                        ..pending()
                    },
                );
                s.receipts.insert([2; 32], pending());
                Some(())
            },
        )
        .unwrap();
    ledger
        .update(
            || true,
            |s| {
                s.enter_executor(first)?;
                assert_eq!(s.receipts[&[1; 32]].phase, Phase::OutcomeUnknown);
                assert_eq!(s.receipts[&[2; 32]].phase, Phase::Withdrawn);
                Some(())
            },
        )
        .unwrap();
    let before = read(&mut ledger).unwrap();
    slot.0.lock().unwrap().reject = true;
    assert!(ledger.update(|| true, |s| s.enter_executor(next)).is_err());
    drop(ledger);
    slot.0.lock().unwrap().reject = false;
    let mut reopened = Ledger::open(&dir.0, SCOPE, slot).unwrap();
    assert_eq!(read(&mut reopened).unwrap(), before);
    reopened
        .update(|| true, |s| s.enter_executor(next))
        .unwrap();
    assert!(
        reopened
            .update(|| true, |s| s.enter_executor(first))
            .is_err()
    );
}

#[test]
fn round_trip_and_read_without_advancing() {
    let (dir, slot, mut ledger) = fixture();
    assert_eq!(ledger.scope(), SCOPE);
    assert_eq!(read(&mut ledger).unwrap(), State::default());
    assert_eq!(slot.advances(), 0);
    let expected = State {
        attachments: BTreeMap::from([(
            "space:0123456789abcdef0123456789abcdef".into(),
            SpaceBinding {
                generation: 1,
                audience: [7; 32],
            },
        )]),
        finished: None,
        queue: VecDeque::from([Lane {
            person: [2; 32],
            pending: VecDeque::from([[9; 32]]),
        }]),
        window: None,
        executor: None,
        project: None,
        invitations: vec![Invitation {
            issued_at_ms: 1500,
            issued_ticks_ms: 100,
            proposed: Grant {
                admissions: Some(SeatPins {
                    participant: [1; 32],
                    bindings: [4; 32],
                }),
                person: [7; 32],
                space: None,
                rights: Right::SHARED.to_vec(),
                epoch: NonZeroU64::MIN,
                revision: 42,
            },
        }],
        revision: u64::MAX,
        grants: vec![
            Grant {
                admissions: Some(SeatPins {
                    participant: [1; 32],
                    bindings: [4; 32],
                }),
                person: [2; 32],
                space: None,
                rights: Right::SHARED.to_vec(),
                epoch: NonZeroU64::MIN,
                revision: 1,
            },
            Grant {
                admissions: Some(SeatPins {
                    participant: [1; 32],
                    bindings: [4; 32],
                }),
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
fn invitation_deadline_decides_before_anchor_advance_only() {
    let (dir, slot, mut ledger) = fixture();
    let offer = Invitation {
        issued_at_ms: 100,
        issued_ticks_ms: 10,
        proposed: Grant {
            admissions: Some(SeatPins {
                participant: [1; 32],
                bindings: [4; 32],
            }),
            person: [3; 32],
            space: None,
            rights: Right::SHARED.to_vec(),
            epoch: NonZeroU64::MIN,
            revision: 1,
        },
    };
    ledger
        .update(
            || true,
            |s| {
                s.revision = 1;
                s.invitations.push(offer.clone());
                Some(())
            },
        )
        .unwrap();
    let valid = Cell::new(true);
    assert!(
        ledger
            .update_guarded(
                || true,
                || (!valid.get()).then_some(&offer),
                |s, _| {
                    s.grants.push(s.invitations.pop()?.proposed);
                    valid.set(false);
                    Some(())
                }
            )
            .is_err()
    );
    valid.set(true);
    drop(ledger);
    let mut ledger = Ledger::open(&dir.0, SCOPE, slot.clone()).unwrap();
    let state = read(&mut ledger).unwrap();
    assert!(state.invitations.is_empty() && state.grants.is_empty());
    assert_eq!(state.revision, 2);
    assert!(ledger.update(|| true, |s| s.invitations.pop()).is_err());
    // Advancing the anchor crosses the offer deadline, not the login deadline.
    let count = slot.advances();
    ledger
        .update_guarded(
            || true,
            || (slot.advances() != count).then_some(&offer),
            |state, _| set_revision(state),
        )
        .unwrap();
    drop(ledger);
    let mut reopened = Ledger::open(&dir.0, SCOPE, slot).unwrap();
    assert_eq!(read(&mut reopened).unwrap().revision, 42);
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
                        admissions: Some(SeatPins {
                            participant: [1; 32],
                            bindings: [4; 32],
                        }),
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
