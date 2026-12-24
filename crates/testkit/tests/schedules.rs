//! Bounded, sequentially consistent models, not gateway or storage tests.
//! Each row is a complete schedule with an independent expected trace.
//! The rules are a model for the future federation, not dead code. The gateway tests
//! replay the same schedules against current code.
use vis_testkit::counterexample::{Case, Vocabulary};

use Outcome::*;
use Step::*;
use vis_testkit::schedules::{ADMISSION, Outcome, REVOCATION, Step, Trace};

const SCHEDULE: Vocabulary<Step, Outcome> = Vocabulary {
    invariant: "single-use-invite",
    tool: "ordered-steps",
    version: "1",
    actions: &[
        ("read-a", ReadA),
        ("read-b", ReadB),
        ("commit-a", CommitA),
        ("commit-b", CommitB),
        ("queue", Queue),
        ("dispatch", Dispatch),
        ("revoke", Revoke),
        ("finish", Finish),
    ],
    decisions: &[
        ("allow", Allow),
        ("deny", Deny),
        ("revoked", Revoked),
        ("cancel", Cancel),
        ("withhold", Withhold),
    ],
};

fn replay(
    rules: &Vocabulary<Step, Outcome>,
    trace: Trace,
    execute: impl FnMut(Step) -> Outcome,
) -> Result<(), usize> {
    let case = Case {
        seed: 0,
        trace: trace.to_vec(),
    };
    let saved = rules.encode(&case).unwrap();
    let restored = rules.decode(&saved).unwrap();
    assert_eq!(restored, case);
    restored.check(execute)
}

// Check the step orders separately from the outcomes. A duplicate valid
// trace would pass replay while silently dropping another interleaving.
#[test]
fn shared_schedules_cover_each_legal_order_once() {
    let admission = ADMISSION.map(|trace| trace.map(|(step, _)| step));
    // Choose A's two slots. B takes the remaining slots in order.
    for read in 0..3 {
        for commit in read + 1..4 {
            let mut b = [ReadB, CommitB].into_iter();
            let order = std::array::from_fn(|i| {
                if i == read {
                    ReadA
                } else if i == commit {
                    CommitA
                } else {
                    b.next().unwrap()
                }
            });
            assert_eq!(
                admission.iter().filter(|&&s| s == order).count(),
                1,
                "{order:?}"
            );
        }
    }

    let revocation = REVOCATION.map(|trace| trace.map(|(step, _)| step));
    for slot in 0..4 {
        let mut order = [Queue, Dispatch, Finish, Revoke];
        order[slot..].rotate_right(1);
        assert_eq!(
            revocation.iter().filter(|&&s| s == order).count(),
            1,
            "{order:?}"
        );
    }
}

// A and B each read once then attempt one atomic commit. The mutant trusts
// the earlier read even if another transaction has since spent the invite.
fn redeem(recheck: bool) -> impl FnMut(Step) -> Outcome {
    let (mut available, mut a, mut b) = (true, false, false);
    move |step| {
        let allowed = match step {
            ReadA => {
                a = available;
                a
            }
            ReadB => {
                b = available;
                b
            }
            CommitA | CommitB => {
                let seen = if step == CommitA { a } else { b };
                let accept = seen && (!recheck || available);
                if accept {
                    available = false;
                }
                accept
            }
            _ => panic!("not an invite step"),
        };
        if allowed { Allow } else { Deny }
    }
}

#[test]
fn one_invite_two_redeemers() {
    // All six merges preserving each redeemer's program order.
    for trace in ADMISSION {
        assert_eq!(replay(&SCHEDULE, trace, redeem(true)), Ok(()));
        let stale = matches!(trace[1].0, ReadA | ReadB);
        let expected = if stale { Err(4) } else { Ok(()) };
        assert_eq!(replay(&SCHEDULE, trace, redeem(false)), expected);
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Guard {
    Live,
    TrustQueue,
    TrustDispatch,
}

// Revocation is known immediately. Cancellation is a request: even if the
// operation finishes, its result needs a fresh authorization check.
fn invoke(guard: Guard) -> impl FnMut(Step) -> Outcome {
    let (mut live, mut queued, mut running) = (true, false, false);
    move |step| match step {
        Queue => {
            queued = live;
            if queued { Allow } else { Deny }
        }
        Dispatch => {
            running = queued && (live || guard == Guard::TrustQueue);
            if running { Allow } else { Deny }
        }
        Revoke => {
            live = false;
            if running { Cancel } else { Revoked }
        }
        Finish => {
            let started = std::mem::take(&mut running);
            if started && (live || guard == Guard::TrustDispatch) {
                Allow
            } else {
                Withhold
            }
        }
        _ => panic!("not a call step"),
    }
}

#[test]
fn revoke_at_every_call_boundary() {
    let rules = Vocabulary {
        invariant: "INV-CAP-005",
        ..SCHEDULE
    };
    for trace in REVOCATION {
        assert_eq!(replay(&rules, trace, invoke(Guard::Live)), Ok(()));
        let dispatch = if trace[1].0 == Revoke { Err(3) } else { Ok(()) };
        let result = if trace[2].0 == Revoke { Err(4) } else { Ok(()) };
        assert_eq!(replay(&rules, trace, invoke(Guard::TrustQueue)), dispatch);
        assert_eq!(replay(&rules, trace, invoke(Guard::TrustDispatch)), result);
    }
}
