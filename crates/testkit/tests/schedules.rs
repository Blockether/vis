//! Bounded, sequentially consistent models, not gateway or storage tests.
//! Each row is a complete schedule with an independent expected trace.
use vis_testkit::counterexample::{Case, Vocabulary};

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum Step {
    ReadA,
    ReadB,
    CommitA,
    CommitB,
    Queue,
    Dispatch,
    Revoke,
    Finish,
}
use Step::{CommitA, CommitB, Dispatch, Finish, Queue, ReadA, ReadB, Revoke};

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum Outcome {
    Allow,
    Deny,
    Revoked,
    Cancel,
    Withhold,
}
use Outcome::{Allow, Cancel, Deny, Revoked, Withhold};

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

type Trace = [(Step, Outcome); 4];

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
    let schedules = [
        [
            (ReadA, Allow),
            (CommitA, Allow),
            (ReadB, Deny),
            (CommitB, Deny),
        ],
        [
            (ReadB, Allow),
            (CommitB, Allow),
            (ReadA, Deny),
            (CommitA, Deny),
        ],
        [
            (ReadA, Allow),
            (ReadB, Allow),
            (CommitA, Allow),
            (CommitB, Deny),
        ],
        [
            (ReadA, Allow),
            (ReadB, Allow),
            (CommitB, Allow),
            (CommitA, Deny),
        ],
        [
            (ReadB, Allow),
            (ReadA, Allow),
            (CommitA, Allow),
            (CommitB, Deny),
        ],
        [
            (ReadB, Allow),
            (ReadA, Allow),
            (CommitB, Allow),
            (CommitA, Deny),
        ],
    ];
    for trace in schedules {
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
    let schedules = [
        [
            (Revoke, Revoked),
            (Queue, Deny),
            (Dispatch, Deny),
            (Finish, Withhold),
        ],
        [
            (Queue, Allow),
            (Revoke, Revoked),
            (Dispatch, Deny),
            (Finish, Withhold),
        ],
        [
            (Queue, Allow),
            (Dispatch, Allow),
            (Revoke, Cancel),
            (Finish, Withhold),
        ],
        [
            (Queue, Allow),
            (Dispatch, Allow),
            (Finish, Allow),
            (Revoke, Revoked),
        ],
    ];
    for trace in schedules {
        assert_eq!(replay(&rules, trace, invoke(Guard::Live)), Ok(()));
        let dispatch = if trace[1].0 == Revoke { Err(3) } else { Ok(()) };
        let result = if trace[2].0 == Revoke { Err(4) } else { Ok(()) };
        assert_eq!(replay(&rules, trace, invoke(Guard::TrustQueue)), dispatch);
        assert_eq!(replay(&rules, trace, invoke(Guard::TrustDispatch)), result);
    }
}
