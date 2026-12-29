//! Model for the future federation, not dead code. The identity and pairing states
//! below have no production code yet. Only
//! `replay_one_use_and_expiry_against_web_launches` runs the current gateway.
//! Keep it until the federation code has its own tests for these rules.
//!
//! One identity, two valid siblings of genesis, one device and one invitation slot.
//! Each live head may issue once. Redeem presents the last code; also test replay of a replaced code.
//! Explore the reachable fixed point, including repeated events, not wall time.
//! Proofs are symbolic: a stolen device can exercise its live grant, not sign as
//! the root or the independent recovery pair. Compromise is not revocation.
//! Both successors may be delayed or hidden. Freeze starts on observing both;
//! no rollback, second fork, or compromise of the recovery authority is modeled.
//! Without a complete recovery proof the only exit is a fresh identity and pairing.
use serde_json::{Value, json};
use std::{
    collections::{HashSet, VecDeque},
    sync::Arc,
};
use vis_gateway_core::{
    Body, Config, Gateway, Header, Ports, Request,
    ports::{Clock, Readiness},
    testing::{CountedIds, InlineSpawner, ManualClock, ready},
};

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
enum Head {
    Root,
    Left,
    Right,
    Frozen,
    Recovered,
    Replacement,
}
use Head::*;

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
struct State {
    head: Head,
    issued: Option<Head>,
    consumed: bool,
    expired: bool,
    stolen: bool,
    revoked: bool,
}
const INITIAL: State = State {
    head: Root,
    issued: None,
    consumed: false,
    expired: false,
    stolen: false,
    revoked: false,
};

#[derive(Clone, Copy, Debug, PartialEq)]
enum Event {
    SeeLeft,
    SeeRight,
    RecoverLeft,
    RecoverRight,
    RecoverBoth,
    NewIdentity,
    Issue,
    Expire,
    Redeem,
    Steal,
    Revoke,
    UseDevice,
    ForgeRecovery,
}
use Event::*;
const EVENTS: [Event; 13] = [
    SeeLeft,
    SeeRight,
    RecoverLeft,
    RecoverRight,
    RecoverBoth,
    NewIdentity,
    Issue,
    Expire,
    Redeem,
    Steal,
    Revoke,
    UseDevice,
    ForgeRecovery,
];

#[derive(Clone, Copy, PartialEq)]
enum Policy {
    Strict,
    LatestWins,
    OneHead,
    Reuse,
    Stale,
    DeviceAsRoot,
    IgnoreRevoke,
}
use Policy::*;

impl State {
    // One code per issuing head, so the head uniquely identifies the code.
    fn redeem(&mut self, code: Head, policy: Policy) -> bool {
        if self.issued == Some(code)
            && self.head != Frozen
            && !self.expired
            && (!self.consumed || policy == Reuse)
            && (code == self.head || policy == Stale)
        {
            self.consumed = true;
            return true;
        }
        false
    }

    // Return true for a successful admission, not for administrative events.
    fn step(&mut self, e: Event, policy: Policy) -> bool {
        match e {
            SeeLeft | SeeRight => {
                let next = if e == SeeLeft { Left } else { Right };
                self.head = match self.head {
                    Root => next,
                    Left | Right if self.head != next => {
                        if policy == LatestWins {
                            Right
                        } else {
                            Frozen
                        }
                    }
                    other => other,
                };
            }
            RecoverBoth if self.head == Frozen => self.head = Recovered,
            RecoverLeft | RecoverRight if self.head == Frozen && policy == OneHead => {
                self.head = Recovered
            }
            NewIdentity if self.head == Frozen => self.head = Replacement,
            Issue if self.issued != Some(self.head) && self.head != Frozen => {
                self.issued = Some(self.head);
                self.expired = false;
                self.consumed = false;
            }
            Expire if self.issued.is_some() => self.expired = true,
            Redeem => return self.issued.is_some_and(|code| self.redeem(code, policy)),
            Steal => self.stolen = true,
            Revoke => self.revoked = true,
            // The original device grant targets the original identity only.
            UseDevice => {
                return self.stolen
                    && (!self.revoked || policy == IgnoreRevoke)
                    && matches!(self.head, Root | Left | Right);
            }
            ForgeRecovery if self.stolen && policy == DeviceAsRoot => self.head = Recovered,
            _ => {}
        }
        false
    }
}

fn audit(before: State, event: Event, after: State, accepted: bool) {
    if matches!((before.head, event), (Left, SeeRight) | (Right, SeeLeft)) {
        assert_eq!(after.head, Frozen);
    }
    if before.head == Frozen {
        assert!(!accepted);
        assert_eq!(
            after.head,
            match event {
                RecoverBoth => Recovered,
                NewIdentity => Replacement,
                _ => Frozen,
            }
        );
    }
    if matches!(before.head, Recovered | Replacement) {
        assert_eq!(after.head, before.head);
    }
    if event == ForgeRecovery {
        assert_eq!(after, before);
    }
    if event == Issue {
        if before.head == Frozen || before.issued == Some(before.head) {
            assert_eq!(after, before);
        } else {
            assert_eq!(after.issued, Some(before.head));
            assert!(!after.expired && !after.consumed);
        }
    }
    if event == Redeem {
        assert_eq!(
            accepted,
            before.issued == Some(before.head)
                && !before.expired
                && !before.consumed
                && before.head != Frozen
        );
        assert_eq!(after.consumed, before.consumed || accepted);
    }
    if event == UseDevice {
        assert_eq!(
            accepted,
            before.stolen
                && !before.revoked
                && !matches!(before.head, Frozen | Recovered | Replacement)
        );
    }
}

#[test]
fn explore_all_reachable_states() {
    let mut seen = HashSet::from([INITIAL]);
    let mut queue = VecDeque::from([INITIAL]);
    while let Some(before) = queue.pop_front() {
        for event in EVENTS {
            let mut after = before;
            let accepted = after.step(event, Strict);
            audit(before, event, after, accepted);
            if seen.insert(after) {
                queue.push_back(after);
            }
        }
    }
    for head in [Root, Left, Right, Recovered, Replacement] {
        assert!(
            seen.iter()
                .any(|s| s.head == head && s.issued == Some(head) && s.consumed)
        );
    }
    assert_eq!(seen.len(), 280);
}

fn replay(policy: Policy, events: &[Event]) -> (Head, bool) {
    let mut state = INITIAL;
    let mut accepted = false;
    for &e in events {
        accepted = state.step(e, policy);
    }
    (state.head, accepted)
}

#[test]
fn pair_again_after_a_fork_even_if_an_invitation_already_existed() {
    for exit in [RecoverBoth, NewIdentity] {
        for prior in [&[Issue][..], &[Issue, Redeem], &[Issue, Expire]] {
            let mut state = INITIAL;
            for &event in prior.iter().chain(&[SeeLeft, SeeRight, exit]) {
                state.step(event, Strict);
            }
            assert!(!state.step(Redeem, Strict));
            state.step(Issue, Strict);
            assert!(!state.redeem(Root, Strict));
            assert!(state.step(Redeem, Strict));
            state.step(Issue, Strict);
            assert!(!state.step(Redeem, Strict));
        }
    }
}

#[test]
fn unsafe_policies_diverge_on_saved_traces() {
    for (policy, trace, expected) in [
        (LatestWins, &[SeeRight, SeeLeft][..], (Frozen, false)),
        (OneHead, &[SeeLeft, SeeRight, RecoverLeft], (Frozen, false)),
        (Reuse, &[Issue, Redeem, Redeem], (Root, false)),
        (Stale, &[Issue, SeeRight, Redeem], (Right, false)),
        (
            Stale,
            &[SeeLeft, Issue, SeeRight, RecoverBoth, Redeem],
            (Recovered, false),
        ),
        (
            Stale,
            &[Issue, SeeLeft, SeeRight, NewIdentity, Redeem],
            (Replacement, false),
        ),
        (DeviceAsRoot, &[Steal, ForgeRecovery], (Root, false)),
        (IgnoreRevoke, &[Steal, Revoke, UseDevice], (Root, false)),
    ] {
        assert_eq!(replay(Strict, trace), expected);
        assert_ne!(replay(policy, trace), expected, "{trace:?}");
    }
}

// The current gateway has one-use web launches, not identity enrollment yet.
#[test]
fn replay_one_use_and_expiry_against_web_launches() {
    let clock = Arc::new(ManualClock::new(500));
    let gateway = Gateway::new(
        Config {
            token: "fixture".into(),
            ..Config::default()
        },
        Ports {
            clock: clock.clone(),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
    );
    for trace in [
        &[Issue, Redeem, Redeem][..],
        &[Issue, Expire, Redeem],
        &[Issue, Redeem, Expire, Redeem],
    ] {
        let mut state = INITIAL;
        let mut launch = Value::Null;
        for &event in trace {
            let accepted = state.step(event, Strict);
            match event {
                Issue => {
                    let mut request = Request::new("POST", "/v1/web/launches");
                    request
                        .headers
                        .insert(Header::Protocol, gateway.protocol().protocol.to_string());
                    request.headers.insert(Header::GatewaySecret, "fixture");
                    let response = ready(gateway.handle(request));
                    let Body::Bytes(bytes) = response.body else {
                        panic!("missing code")
                    };
                    launch = serde_json::from_slice(&bytes).unwrap();
                    assert!(launch["code"].is_string());
                }
                Expire => clock.advance(
                    launch["expires_at"]
                        .as_u64()
                        .unwrap()
                        .checked_sub(clock.wall_ms())
                        .unwrap(),
                ),
                Redeem => {
                    let request = Request::new("POST", "/v1/web/launches/redeem")
                        .with_body(json!({"code":launch["code"]}).to_string().into_bytes());
                    assert_eq!(
                        ready(gateway.handle(request)).status,
                        if accepted { 200 } else { 404 }
                    );
                }
                _ => unreachable!(),
            }
        }
    }
}
