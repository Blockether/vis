use super::*;
use std::{sync::Barrier, thread};

type Id = [u8; 32];

fn initialize(ledger: &mut Ledger) {
    ledger
        .update(
            || true,
            |state| {
                state.enter_executor(NonZeroU64::MIN)?;
                for (person, space) in [
                    (2, None),
                    (2, Some("space-a")),
                    (3, Some("space-b")),
                    (4, None),
                ] {
                    state.revision += 1;
                    state.grants.push(Grant {
                        admissions: Some(SeatPins {
                            participant: [1; 32],
                            bindings: [4; 32],
                        }),
                        person: [person; 32],
                        space: space.map(str::to_owned),
                        rights: vec![Right::Send],
                        epoch: NonZeroU64::MIN,
                        revision: state.revision,
                    });
                }
                Some(())
            },
        )
        .unwrap();
}

fn enqueue(ledger: &mut Ledger, nonce: u128, revision: u64) -> Id {
    ledger
        .update(
            || true,
            |state| {
                let grant = state.grants.iter().find(|g| g.revision == revision)?;
                let receipt = Receipt {
                    person: grant.person,
                    revision,
                    ..pending()
                };
                let id = state.operation(nonce.to_be_bytes())?;
                state.admit(id, receipt)?;
                Some(id)
            },
        )
        .unwrap()
}

// A fake worker only claims and records scripted outcomes; it runs no work.
struct Simulator<'a>(&'a mut Ledger);

impl Simulator<'_> {
    fn claim(&mut self, expected: Id) {
        self.0
            .update(
                || true,
                |state| {
                    assert_eq!(state.next_pending(), Some(expected));
                    state.claim(expected)?;
                    assert_eq!(state.receipts[&expected].phase, Phase::Started);
                    assert_eq!(state.next_pending(), None);
                    Some(())
                },
            )
            .unwrap();
    }

    fn finish(&mut self, id: Id, outcome: Phase) {
        self.0
            .update(|| true, |state| state.settle(id, outcome))
            .unwrap();
    }
}

#[test]
fn simulator_uses_arrival_order_and_rotates_people_across_origins() {
    let (dir, slot, mut ledger) = fixture();
    initialize(&mut ledger);
    let a1 = enqueue(&mut ledger, 90, 1);
    let a2 = enqueue(&mut ledger, 10, 2);
    let b1 = enqueue(&mut ledger, 80, 3);
    let b2 = enqueue(&mut ledger, 20, 3);
    let receipt = read(&mut ledger).unwrap().receipts[&a2];
    assert!(
        ledger
            .update(|| true, |state| state.admit(a2, receipt))
            .is_err()
    );
    assert!(ledger.update(|| true, |state| state.claim(a2)).is_err());
    assert!(
        ledger
            .update(|| true, |state| state.settle(a2, Phase::Failed))
            .is_err()
    );

    Simulator(&mut ledger).claim(a1);
    let c1 = enqueue(&mut ledger, 50, 4);
    let a3 = enqueue(&mut ledger, 5, 1);
    drop(ledger);

    let mut ledger = Ledger::open(&dir.0, SCOPE, slot).unwrap();
    let before = read(&mut ledger).unwrap();
    ledger
        .update(|| true, |state| state.enter_executor(NonZeroU64::MIN))
        .unwrap();
    assert_eq!(read(&mut ledger).unwrap(), before);
    assert_eq!(before.receipts[&a1].phase, Phase::Started);
    assert_eq!(before.next_pending(), None);
    assert!(ledger.update(|| true, |state| state.claim(b1)).is_err());
    assert!(ledger.update(|| true, |state| state.withdraw(a1)).is_err());
    assert!(
        ledger
            .update(|| true, |state| state.settle(a1, Phase::Withdrawn))
            .is_err()
    );

    let mut worker = Simulator(&mut ledger);
    worker.finish(a1, Phase::Failed);
    // The first claim left B then A waiting; C joins behind both.
    let script = [
        (b1, Phase::Canceled),
        (a2, Phase::PublicationDenied),
        (c1, Phase::Released),
        (b2, Phase::Released),
        (a3, Phase::Released),
    ];
    for (id, outcome) in script {
        worker.claim(id);
        worker.finish(id, outcome);
    }
    let done = read(&mut ledger).unwrap();
    assert_eq!(done.next_pending(), None);
    for (id, outcome) in [(a1, Phase::Failed)].into_iter().chain(script) {
        assert_eq!(done.receipts[&id].phase, outcome);
    }
    assert!(
        ledger
            .update(|| true, |state| state.admit(a2, receipt))
            .is_err()
    );
    assert!(
        ledger
            .update(|| true, |state| state.settle(a1, Phase::Released))
            .is_err()
    );
    assert_eq!(read(&mut ledger).unwrap(), done);
}

#[test]
fn restart_fences_active_work_and_preserves_surviving_queue_order() {
    let (dir, slot, mut ledger) = fixture();
    initialize(&mut ledger);
    let running = enqueue(&mut ledger, 80, 1);
    let a = enqueue(&mut ledger, 20, 1);
    let b = enqueue(&mut ledger, 60, 3);
    let c = enqueue(&mut ledger, 10, 4);
    Simulator(&mut ledger).claim(running);
    drop(ledger);

    let mut ledger = Ledger::open(&dir.0, SCOPE, slot.clone()).unwrap();
    ledger
        .update(
            || true,
            |state| state.enter_executor(NonZeroU64::new(2).unwrap()),
        )
        .unwrap();
    drop(ledger);

    let mut ledger = Ledger::open(&dir.0, SCOPE, slot).unwrap();
    let state = read(&mut ledger).unwrap();
    assert_eq!(state.receipts[&running].phase, Phase::OutcomeUnknown);
    assert_eq!(state.receipts[&b].phase, Phase::Withdrawn);
    assert!(
        ledger
            .update(|| true, |state| state.settle(running, Phase::Released))
            .is_err()
    );
    let mut worker = Simulator(&mut ledger);
    for id in [c, a] {
        worker.claim(id);
        worker.finish(id, Phase::Released);
    }
    assert_eq!(read(&mut ledger).unwrap().next_pending(), None);
}

fn race(
    dir: &Directory,
    slot: &Slot,
    left: impl FnOnce(&mut State) -> Option<()> + Send,
    right: impl FnOnce(&mut State) -> Option<()> + Send,
) -> (bool, bool) {
    fn compete(
        mut ledger: Ledger,
        start: &Barrier,
        attempt: impl FnOnce(&mut State) -> Option<()>,
    ) -> bool {
        start.wait();
        // A SQLite error must fail the test, not count as a rejected attempt.
        ledger
            .update(|| true, |state| Some(attempt(state)))
            .unwrap()
            .is_some()
    }

    let a = Ledger::open(&dir.0, SCOPE, slot.clone()).unwrap();
    let b = Ledger::open(&dir.0, SCOPE, slot.clone()).unwrap();
    let start = Barrier::new(2);
    thread::scope(|scope| {
        let start = &start;
        let a = scope.spawn(move || compete(a, start, left));
        let b = scope.spawn(move || compete(b, start, right));
        (a.join().unwrap(), b.join().unwrap())
    })
}

#[test]
fn simultaneous_retries_admit_one_operation() {
    let (dir, slot, mut ledger) = fixture();
    initialize(&mut ledger);
    let id = read(&mut ledger).unwrap().operation([7; 16]).unwrap();
    let advances = slot.advances();
    let admit = |state: &mut State| state.admit(id, pending());
    let (a, b) = race(&dir, &slot, admit, admit);
    assert_ne!(a, b);
    assert_eq!(slot.advances(), advances + 1);
    let mut worker = Simulator(&mut ledger);
    worker.claim(id);
    worker.finish(id, Phase::Released);
    let done = read(&mut ledger).unwrap();
    assert_eq!(done.receipts.len(), 1);
    assert_eq!(done.next_pending(), None);
}

#[test]
fn only_one_connection_can_claim_the_head() {
    let (dir, slot, mut ledger) = fixture();
    initialize(&mut ledger);
    let head = enqueue(&mut ledger, 90, 1);
    let follower = enqueue(&mut ledger, 10, 3);
    let advances = slot.advances();
    let claim = |state: &mut State| state.claim(head);
    let (a, b) = race(&dir, &slot, claim, claim);
    assert_ne!(a, b);
    assert_eq!(slot.advances(), advances + 1);
    let state = read(&mut ledger).unwrap();
    assert_eq!(state.receipts[&head].phase, Phase::Started);
    assert_eq!(state.receipts[&follower].phase, Phase::Pending);
    assert_eq!(state.next_pending(), None);
}

#[test]
fn withdrawal_and_competing_completions_have_one_winner_each() {
    let (dir, slot, mut ledger) = fixture();
    initialize(&mut ledger);
    let head = enqueue(&mut ledger, 70, 1);
    let follower = enqueue(&mut ledger, 30, 3);
    let advances = slot.advances();
    let (claimed, withdrawn) = race(&dir, &slot, |s| s.claim(head), |s| s.withdraw(head));
    assert_ne!(claimed, withdrawn);
    assert_eq!(slot.advances(), advances + 1);
    let after_race = read(&mut ledger).unwrap();
    if claimed {
        assert_eq!(after_race.receipts[&head].phase, Phase::Started);
        assert_eq!(after_race.next_pending(), None);
        Simulator(&mut ledger).finish(head, Phase::Released);
    } else {
        assert_eq!(after_race.receipts[&head].phase, Phase::Withdrawn);
        assert_eq!(after_race.next_pending(), Some(follower));
    }
    Simulator(&mut ledger).claim(follower);
    let advances = slot.advances();
    let (released, canceled) = race(
        &dir,
        &slot,
        |s| s.settle(follower, Phase::Released),
        |s| s.settle(follower, Phase::Canceled),
    );
    assert_ne!(released, canceled);
    assert_eq!(slot.advances(), advances + 1);
    let done = read(&mut ledger).unwrap();
    assert_eq!(
        done.receipts[&follower].phase,
        if released {
            Phase::Released
        } else {
            Phase::Canceled
        }
    );
    assert_eq!(done.next_pending(), None);
}

#[test]
fn revocation_racing_claim_never_frees_a_running_slot() {
    let (dir, slot, mut ledger) = fixture();
    initialize(&mut ledger);
    let head = enqueue(&mut ledger, 70, 1);
    let next = enqueue(&mut ledger, 60, 3);
    let (claimed, revoked) = race(
        &dir,
        &slot,
        |s| s.claim(head),
        |s| {
            s.grants.retain(|g| g.revision != 1);
            s.withdraw_revoked(&[([2; 32], 1)].into());
            Some(())
        },
    );
    assert!(revoked);
    let after = read(&mut ledger).unwrap();
    if claimed {
        assert_eq!(after.receipts[&head].phase, Phase::Started);
        assert_eq!(after.next_pending(), None);
        Simulator(&mut ledger).finish(head, Phase::PublicationDenied);
    } else {
        assert_eq!(after.receipts[&head].phase, Phase::Withdrawn);
    }
    Simulator(&mut ledger).claim(next);
}

#[test]
fn restart_racing_an_old_executor_fences_late_claims() {
    let (dir, slot, mut ledger) = fixture();
    initialize(&mut ledger);
    let head = enqueue(&mut ledger, 80, 2);
    let next = enqueue(&mut ledger, 70, 3);
    let second = NonZeroU64::new(2).unwrap();
    let (claimed, restarted) = race(
        &dir,
        &slot,
        |s| {
            s.enter_executor(NonZeroU64::MIN)?;
            s.claim(head)
        },
        |s| s.enter_executor(second),
    );
    assert!(restarted);
    let mut after = read(&mut ledger).unwrap();
    assert_eq!(
        after.receipts[&head].phase,
        if claimed {
            Phase::OutcomeUnknown
        } else {
            Phase::Withdrawn
        }
    );
    assert!(after.enter_executor(NonZeroU64::MIN).is_none());
    assert!(after.settle(head, Phase::Released).is_none());
    assert_eq!(after.receipts[&next].phase, Phase::Withdrawn);
}

#[test]
fn rejected_claim_rolls_back_receipt_and_rotation() {
    let (dir, slot, mut ledger) = fixture();
    initialize(&mut ledger);
    let head = enqueue(&mut ledger, 80, 1);
    let a2 = enqueue(&mut ledger, 20, 2);
    let b = enqueue(&mut ledger, 40, 3);
    let before = read(&mut ledger).unwrap();
    let advances = slot.advances();
    slot.0.lock().unwrap().reject = true;
    assert!(
        ledger
            .update(
                || true,
                |state| {
                    state.claim(head).expect("claim before anchor rejection");
                    Some(())
                },
            )
            .is_err()
    );
    assert_eq!(slot.advances(), advances);
    drop(ledger);
    slot.0.lock().unwrap().reject = false;

    let mut ledger = Ledger::open(&dir.0, SCOPE, slot).unwrap();
    assert_eq!(read(&mut ledger).unwrap(), before);
    let mut worker = Simulator(&mut ledger);
    for id in [head, b, a2] {
        worker.claim(id);
        worker.finish(id, Phase::Released);
    }
    assert_eq!(read(&mut ledger).unwrap().next_pending(), None);
}
