//! MODEL OF FUTURE CODE. No test in this file runs production code: gateways
//! cannot pair yet. FED-03 adds the transport.
//! Do not remove this file as dead code. It is the reference for the pairing
//! rules until FED-03 has its own tests for them. The integration tests of
//! FED-03 must refuse each trace in `fixtures/federation_negative.json`.
//! The checks of a stolen key on current code are in `delegation/compromise.rs`.
//!
//! Protocol (ARCH-05): both gateways sign the same terms: initiator, responder,
//! scope, one challenge of each side and a purpose, with a short lifetime. A side
//! commits when it holds the acceptance of its pinned peer for exactly its own
//! terms, and it uses its own challenge once. A commit means that the peer
//! accepted the same terms, not that the peer committed too.
//!
//! Bounds: two honest gateways and one relay with its own valid identity. Five
//! sessions, each with one fresh challenge; East also pairs with the relay on
//! purpose. The relay picks the challenge that each session sees, delivers,
//! replays and drops acceptances, and can get any terms signed for another
//! purpose. One deadline and any number of restarts. At most one signature
//! algorithm is broken. Signatures are symbolic. No claim about encoding,
//! computational security, key rotation, a compromised root key or liveness.

use std::collections::{HashSet, VecDeque};

use serde_json::{Value, json};

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
enum Peer {
    East,
    West,
    Relay,
}
use Peer::{East, Relay, West};

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
enum Scope {
    Narrow,
    Wide,
}
use Scope::{Narrow, Wide};

/// What the owner of one gateway approved. The index is also its challenge.
struct Session {
    own: Peer,
    peer: Peer,
    initiates: bool,
    scope: Scope,
}

const fn session(own: Peer, peer: Peer, initiates: bool, scope: Scope) -> Session {
    Session {
        own,
        peer,
        initiates,
        scope,
    }
}

const SESSIONS: [Session; 5] = [
    session(East, West, true, Narrow),
    session(East, Relay, true, Narrow),
    session(West, East, false, Narrow),
    session(West, East, false, Wide),
    session(West, East, true, Narrow),
];
const RELAY_CHALLENGE: usize = SESSIONS.len();

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
struct Terms {
    initiator: Peer,
    responder: Peer,
    scope: Scope,
    initiator_challenge: usize,
    responder_challenge: usize,
}

impl Terms {
    fn of(index: usize, other: usize) -> Self {
        let own = &SESSIONS[index];
        if own.initiates {
            Self {
                initiator: own.own,
                responder: own.peer,
                scope: own.scope,
                initiator_challenge: index,
                responder_challenge: other,
            }
        } else {
            Self {
                initiator: own.peer,
                responder: own.own,
                scope: own.scope,
                initiator_challenge: other,
                responder_challenge: index,
            }
        }
    }

    fn swapped(self) -> Self {
        Self {
            initiator: self.responder,
            responder: self.initiator,
            initiator_challenge: self.responder_challenge,
            responder_challenge: self.initiator_challenge,
            ..self
        }
    }
}

/// Where the relay got an acceptance. Only `Accepted` comes from a gateway that
/// accepted these terms for pairing.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum Source {
    Accepted,
    RelayKey,
    OtherPurpose,
    BrokenAlgorithm,
}

#[derive(Clone, Copy)]
struct Acceptance {
    signer: Peer,
    terms: Terms,
    source: Source,
}

/// Each field removes one rule. The default keeps them all.
#[derive(Clone, Copy, Debug, Default)]
struct Rules {
    any_signer: bool,
    unsigned_peers: bool,
    unordered_roles: bool,
    unsigned_scope: bool,
    unsigned_challenges: bool,
    any_purpose: bool,
    either_signature: bool,
    no_deadline: bool,
    challenge_in_memory: bool,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum Violation {
    WrongSigner,
    WrongPeer,
    WrongRole,
    WrongScope,
    StaleChallenge,
    WrongPurpose,
    Forged,
    Expired,
    Replayed,
}

#[derive(Clone, Copy, Debug, Default, Eq, Hash, PartialEq)]
struct Progress {
    signed: Option<usize>,
    used: bool,
    committed: bool,
}

#[derive(Clone, Copy, Debug, Default, Eq, Hash, PartialEq)]
struct State {
    sessions: [Progress; SESSIONS.len()],
    expired: bool,
}

fn accepts(
    rules: Rules,
    broken: bool,
    state: State,
    own: Terms,
    peer: Peer,
    a: Acceptance,
) -> bool {
    let same = |mut signed: Terms| {
        if rules.unsigned_peers {
            (signed.initiator, signed.responder) = (own.initiator, own.responder);
        }
        if rules.unsigned_scope {
            signed.scope = own.scope;
        }
        if rules.unsigned_challenges {
            signed.initiator_challenge = own.initiator_challenge;
            signed.responder_challenge = own.responder_challenge;
        }
        signed == own
    };
    (rules.any_signer || a.signer == peer)
        && (same(a.terms) || (rules.unordered_roles && same(a.terms.swapped())))
        && (rules.any_purpose || a.source != Source::OtherPurpose)
        && (a.source != Source::BrokenAlgorithm || (broken && rules.either_signature))
        && (rules.no_deadline || !state.expired)
}

/// Independent of `accepts`: what must be true when a session commits.
fn violation(state: State, index: usize, own: Terms, a: Acceptance) -> Option<Violation> {
    let peer = SESSIONS[index].peer;
    if state.expired {
        return Some(Violation::Expired);
    }
    if state.sessions[index].committed {
        return Some(Violation::Replayed);
    }
    match a.source {
        Source::OtherPurpose => return Some(Violation::WrongPurpose),
        Source::BrokenAlgorithm => return Some(Violation::Forged),
        Source::Accepted | Source::RelayKey => {}
    }
    if a.signer != peer {
        return Some(Violation::WrongSigner);
    }
    if a.terms == own {
        return None;
    }
    let parties = |t: Terms| (t.initiator, t.responder);
    Some(if parties(a.terms) == parties(own.swapped()) {
        Violation::WrongRole
    } else if parties(a.terms) != parties(own) {
        Violation::WrongPeer
    } else if a.terms.scope != own.scope {
        Violation::WrongScope
    } else {
        Violation::StaleChallenge
    })
}

type Trace = Vec<String>;

/// Search breadth first, so the first violation has a shortest trace. Returns the
/// number of states and whether two honest gateways can complete a pairing.
fn explore(rules: Rules, broken: bool) -> Result<(usize, bool), (Violation, Trace)> {
    let mut seen = HashSet::from([State::default()]);
    let mut queue = VecDeque::from([(State::default(), Trace::new())]);
    let mut paired = false;
    while let Some((state, trace)) = queue.pop_front() {
        paired |= state.sessions[0].committed && state.sessions[2].committed;
        let mut push = |next: State, step: String| {
            if seen.insert(next) {
                let mut trace = trace.clone();
                trace.push(step);
                queue.push_back((next, trace));
            }
        };
        let accepted: Vec<_> = (0..SESSIONS.len())
            .filter_map(|i| {
                Some(Acceptance {
                    signer: SESSIONS[i].own,
                    terms: Terms::of(i, state.sessions[i].signed?),
                    source: Source::Accepted,
                })
            })
            .collect();
        for index in 0..SESSIONS.len() {
            let Session { own, peer, .. } = SESSIONS[index];
            let Some(other) = state.sessions[index].signed else {
                if state.expired {
                    continue;
                }
                // The relay can present a challenge of West as its own.
                let source = if peer == Relay { West } else { peer };
                let offered = (0..SESSIONS.len())
                    .filter(|&i| SESSIONS[i].own == source)
                    .chain((peer == Relay).then_some(RELAY_CHALLENGE));
                for other in offered {
                    let mut next = state;
                    next.sessions[index].signed = Some(other);
                    push(
                        next,
                        format!("{own:?} accepts session {index} with challenge {other}"),
                    );
                }
                continue;
            };
            if state.sessions[index].used {
                continue;
            }
            let terms = Terms::of(index, other);
            let made = |signer, source| Acceptance {
                signer,
                terms,
                source,
            };
            let offers = accepted.iter().copied().chain([
                made(Relay, Source::RelayKey),
                made(peer, Source::OtherPurpose),
                made(peer, Source::BrokenAlgorithm),
            ]);
            for offer in offers {
                if !accepts(rules, broken, state, terms, peer, offer) {
                    continue;
                }
                let step = format!(
                    "{own:?} commits session {index} on {:?} signed by {:?} for {:?}",
                    offer.source, offer.signer, offer.terms
                );
                if let Some(found) = violation(state, index, terms, offer) {
                    let mut trace = trace.clone();
                    trace.push(step);
                    return Err((found, trace));
                }
                let mut next = state;
                next.sessions[index].used = true;
                next.sessions[index].committed = true;
                push(next, step);
            }
        }
        push(
            State {
                expired: true,
                ..state
            },
            "deadline passes".into(),
        );
        if rules.challenge_in_memory {
            let mut next = state;
            for progress in &mut next.sessions {
                progress.used = false;
            }
            push(next, "both gateways restart".into());
        }
    }
    Ok((seen.len(), paired))
}

#[test]
fn model_peers_agree_on_role_scope_and_challenge() {
    for broken in [false, true] {
        let (states, paired) = explore(Rules::default(), broken).unwrap();
        assert!(paired, "no honest pairing can complete");
        assert_eq!(states, 2430, "the size of the model changed");
    }
}

#[test]
fn model_each_removed_rule_has_the_recorded_attack() {
    type Case = (&'static str, fn(&mut Rules), bool, Violation);
    let cases: [Case; 9] = [
        (
            "any_signer",
            |r| r.any_signer = true,
            false,
            Violation::WrongSigner,
        ),
        (
            "unsigned_peers",
            |r| r.unsigned_peers = true,
            false,
            Violation::WrongPeer,
        ),
        (
            "unordered_roles",
            |r| r.unordered_roles = true,
            false,
            Violation::WrongRole,
        ),
        (
            "unsigned_scope",
            |r| r.unsigned_scope = true,
            false,
            Violation::WrongScope,
        ),
        (
            "unsigned_challenges",
            |r| r.unsigned_challenges = true,
            false,
            Violation::StaleChallenge,
        ),
        (
            "any_purpose",
            |r| r.any_purpose = true,
            false,
            Violation::WrongPurpose,
        ),
        (
            "either_signature",
            |r| r.either_signature = true,
            true,
            Violation::Forged,
        ),
        (
            "no_deadline",
            |r| r.no_deadline = true,
            false,
            Violation::Expired,
        ),
        (
            "challenge_in_memory",
            |r| r.challenge_in_memory = true,
            false,
            Violation::Replayed,
        ),
    ];
    let actual: Vec<Value> = cases
        .into_iter()
        .map(|(name, weaken, broken, expected)| {
            let mut rules = Rules::default();
            weaken(&mut rules);
            let (found, trace) = explore(rules, broken).unwrap_err();
            assert_eq!(found, expected, "{name}: {trace:#?}");
            json!({"removed_rule": name, "violation": format!("{found:?}"), "steps": trace})
        })
        .collect();
    let recorded: Value =
        serde_json::from_str(include_str!("fixtures/federation_negative.json")).unwrap();
    assert_eq!(
        recorded["pairing_model"],
        Value::Array(actual.clone()),
        "recorded traces differ; the model gives:\n{}",
        serde_json::to_string_pretty(&actual).unwrap()
    );
}
