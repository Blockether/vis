//! Model for the future federation, not dead code. The current dispatcher refuses
//! federated calls, so the remote rules (notice, partition, lost ACK) have no
//! production code yet.
//! Keep it until the federation code has its own tests for these rules.
//!
//! INV-CAP-005. One non-idempotent call, one executor and one authority.
//! Explore the finite state graph to closure, merging equal states. Each step
//! is atomic. A live check sees remote revocation before its push notice.
//! A partition prevents live checks. Restart before ACK loses knowledge of
//! the outcome, not the durable dispatch fence. No progress or rollback claim.
//! Local checks belong to grant intersection; remote checks to federated
//! cancellation. These are replay fixtures, not production dispatch tests.
use std::collections::{HashSet, VecDeque};
use vis_testkit::schedules::{Outcome, REVOCATION, Step};

#[derive(Clone, Copy, Debug, Default, Hash, PartialEq, Eq)]
enum Phase {
    #[default]
    New,
    Queued,
    Admitted,
    Running,
    Uncertain,
    Cancelled,
    Complete,
}
use Phase::*;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Event {
    Queue,
    Admit,
    Dispatch,
    LocalRevoke,
    RemoteRevoke,
    Notice,
    Cancel,
    Stopped,
    Finish,
    Deliver,
    Disconnect,
    Repair,
    Restart,
    Retry,
}
use Event::*;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Rule {
    Live,
    TrustAdmission,
    TrustDispatch,
    WaitForNotice,
    RepeatUnknown,
}
use Rule::*;

#[derive(Clone, Copy, Debug, Default, Hash, PartialEq, Eq)]
struct Call {
    phase: Phase,
    local: bool,
    remote: bool,
    noticed: bool,
    offline: bool,
    cancel_requested: bool,
    executions: u8,
    disclosures: u8,
}

impl Call {
    fn cancel(&mut self) {
        match self.phase {
            Queued | Admitted => self.phase = Cancelled,
            Running => self.cancel_requested = true,
            _ => {}
        }
    }

    fn apply(&mut self, event: Event, rule: Rule) {
        let live = !self.offline
            && !self.local
            && !self.noticed
            && (!self.remote || rule == WaitForNotice);
        match event {
            Queue if self.phase == New && live => self.phase = Queued,
            Admit if self.phase == Queued && live => self.phase = Admitted,
            Dispatch if self.phase == Admitted && (live || rule == TrustAdmission) => {
                self.phase = Running;
                self.executions += 1;
            }
            LocalRevoke => {
                self.local = true;
                self.cancel();
            }
            RemoteRevoke => self.remote = true,
            Notice if self.remote && !self.offline => {
                self.noticed = true;
                self.cancel();
            }
            Cancel => self.cancel(),
            Stopped if self.phase == Running && self.cancel_requested => self.phase = Cancelled,
            Finish if matches!(self.phase, Running | Uncertain) => self.phase = Complete,
            Deliver
                if self.phase == Complete
                    && self.disclosures == 0
                    && (live || rule == TrustDispatch) =>
            {
                self.disclosures += 1
            }
            Disconnect | Restart => {
                if event == Disconnect {
                    self.offline = true;
                }
                if matches!(self.phase, Running | Complete) {
                    self.phase = Uncertain;
                }
            }
            Repair => self.offline = false,
            Retry if self.phase == Uncertain && live && rule == RepeatUnknown => {
                self.phase = Running;
                self.executions += 1;
            }
            _ => {}
        }
    }
}

// The first violating prefix is a replayable counterexample. Counters are
// observations, not permission flags. Reject a second effect before enqueue.
fn explore(rule: Rule) -> Result<usize, Vec<Event>> {
    let mut seen = HashSet::from([Call::default()]);
    let mut pending = VecDeque::from([(Call::default(), vec![])]);
    while let Some((before, path)) = pending.pop_front() {
        for event in [
            Queue,
            Admit,
            Dispatch,
            LocalRevoke,
            RemoteRevoke,
            Notice,
            Cancel,
            Stopped,
            Finish,
            Deliver,
            Disconnect,
            Repair,
            Restart,
            Retry,
        ] {
            let mut after = before;
            after.apply(event, rule);
            let unavailable = before.offline || before.local || before.remote;
            let started = after.executions != before.executions;
            let disclosed = after.disclosures != before.disclosures;
            if after.executions > 1
                || after.disclosures > 1
                || (started && (unavailable || before.phase != Admitted))
                || (disclosed && (unavailable || before.phase != Complete))
                || (unavailable
                    && before.phase != after.phase
                    && matches!(after.phase, Queued | Admitted))
                || (after.phase == Running
                    && (after.local || after.noticed)
                    && !after.cancel_requested)
                || (before.phase == Cancelled && after.phase != Cancelled)
            {
                let mut trace = path;
                trace.push(event);
                return Err(trace);
            }
            if seen.insert(after) {
                let mut trace = path.clone();
                trace.push(event);
                pending.push_back((after, trace));
            }
        }
    }
    Ok(seen.len())
}

fn replay(events: &[Event]) -> Call {
    let mut call = Call::default();
    for &event in events {
        call.apply(event, Live);
    }
    call
}

#[test]
fn reachable_states_and_shortest_counterexamples() {
    assert_eq!(explore(Live), Ok(148));
    assert_eq!(
        explore(TrustAdmission),
        Err(vec![Queue, Admit, RemoteRevoke, Dispatch])
    );
    assert_eq!(
        explore(TrustDispatch),
        Err(vec![Queue, Admit, Dispatch, LocalRevoke, Finish, Deliver])
    );
    assert_eq!(explore(WaitForNotice), Err(vec![RemoteRevoke, Queue]));
    assert_eq!(
        explore(RepeatUnknown),
        Err(vec![Queue, Admit, Dispatch, Restart, Retry])
    );
}

#[test]
fn revoke_at_every_call_boundary() {
    use Outcome::{Allow, Cancel as Requested, Deny, Revoked, Withhold};
    for trace in REVOCATION {
        let mut call = Call::default();
        for (step, expected) in trace {
            let actual = match step {
                Step::Queue => {
                    call.apply(Queue, Live);
                    call.apply(Admit, Live);
                    if call.phase == Admitted { Allow } else { Deny }
                }
                Step::Dispatch => {
                    call.apply(Dispatch, Live);
                    if call.executions == 1 { Allow } else { Deny }
                }
                Step::Revoke => {
                    call.apply(LocalRevoke, Live);
                    if call.cancel_requested {
                        Requested
                    } else {
                        Revoked
                    }
                }
                Step::Finish => {
                    call.apply(Finish, Live);
                    call.apply(Deliver, Live);
                    if call.disclosures == 1 {
                        Allow
                    } else {
                        Withhold
                    }
                }
                _ => panic!("not an invocation"),
            };
            assert_eq!(actual, expected, "{trace:?}");
        }
    }
}

#[test]
fn local_cancellation_is_not_rollback() {
    assert_eq!(
        replay(&[Queue, LocalRevoke, Admit, Dispatch]).phase,
        Cancelled
    );
    let stopped = replay(&[Queue, Admit, Dispatch, Cancel, Stopped, Finish, Deliver]);
    assert_eq!(
        (stopped.phase, stopped.executions, stopped.disclosures),
        (Cancelled, 1, 0)
    );
    let late = replay(&[Queue, Admit, Dispatch, LocalRevoke, Finish, Deliver]);
    assert!(late.cancel_requested);
    assert_eq!(
        (late.phase, late.executions, late.disclosures),
        (Complete, 1, 0)
    );
    let withheld = replay(&[Queue, Admit, Dispatch, Finish, LocalRevoke, Deliver]);
    assert_eq!(withheld.disclosures, 0);
}

#[test]
fn remote_notice_lags_live_authorization() {
    let mut call = replay(&[Queue, Admit, Dispatch, RemoteRevoke]);
    assert!(!call.cancel_requested);
    call.apply(Notice, Live);
    assert!(call.cancel_requested);
    let late = replay(&[
        Queue,
        Admit,
        Dispatch,
        RemoteRevoke,
        Finish,
        Deliver,
        Notice,
    ]);
    assert_eq!((late.executions, late.disclosures), (1, 0));
    let queued = replay(&[Queue, RemoteRevoke, Admit, Dispatch]);
    assert_eq!((queued.phase, queued.executions), (Queued, 0));
}

#[test]
fn partition_blocks_dispatch_and_late_results() {
    let blocked = replay(&[Queue, Admit, Disconnect, Dispatch]);
    assert_eq!((blocked.phase, blocked.executions), (Admitted, 0));
    let mut call = replay(&[Queue, Admit, Dispatch, Disconnect, Finish, Deliver]);
    assert_eq!((call.phase, call.disclosures), (Complete, 0));
    call.apply(Repair, Live);
    call.apply(Deliver, Live);
    assert_eq!(call.disclosures, 1);
}

#[test]
fn loss_before_ack_never_repeats_an_effect() {
    for prefix in [
        &[Queue, Admit, Dispatch, Disconnect, Repair][..],
        &[Queue, Admit, Dispatch, Restart],
        &[Queue, Admit, Dispatch, Finish, Restart],
    ] {
        let mut call = replay(prefix);
        call.apply(Retry, Live);
        assert_eq!((call.phase, call.executions), (Uncertain, 1));
        // An authoritative late result resolves uncertainty without re-execution.
        call.apply(Finish, Live);
        call.apply(Deliver, Live);
        assert_eq!((call.phase, call.disclosures), (Complete, 1));
    }
}
