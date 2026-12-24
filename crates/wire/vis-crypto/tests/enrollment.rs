//! Bounded model of a proposed enrollment exchange, not of production pairing.
//!
//! Model for the future federation, not dead code. The exchange is symbolic and has
//! no production code yet. Only
//! `genesis_keys_only_enter_under_the_pinned_id_and_kind` uses the current `vis-crypto`.
//! Keep it until the federation code has its own tests for these rules.
//!
//! Device hello (d), gateway challenge (d, g), device response, gateway
//! confirmation + sealed grant. Both proofs bind the pinned IDs, d, g and the
//! direction-specific purpose. The device commits on confirmation; the gateway
//! commits on response. Agreement means a prior peer proof, not peer completion.
//!
//! Two device nonces and two gateway challenges; each endpoint uses each local
//! nonce at most once. Enumerate all four assignments of hellos to challenges
//! (including one hello replayed to both slots), and all orders of response and
//! confirmation delivery. Each assignment has at most 100 states: five per
//! device slot (idle, responded or committed for either challenge) and two per
//! gateway slot. Challenges are public up front: issuing them early
//! adds relay knowledge, and issuing alone changes no other state. Omitting a
//! delivery models dropping it; rejected deliveries are stutters. Retaining
//! proof sources models unbounded copying and reordering within this term set.
//!
//! Pins and signing keys are set out of band. The relay can substitute its own
//! valid genesis of either expected kind, sign with its own keys, and obtain
//! alternate-purpose proofs over public terms. At most one signature algorithm
//! fails at a time; honest signing keys are otherwise independent. Signatures
//! are symbolic terms with no collisions or encoding ambiguity. Grants are
//! distinct fresh atoms; the relay learns them only from public release or by
//! opening a seal to its own key. The recipient key is pinned separately.
//! Sealing is ideal and independent of the signing keys. The model makes no
//! claim about production conformance, computational security, key distribution,
//! rotation, persistence across crashes, or liveness.

use std::collections::HashSet;

use vis_crypto::{
    Algorithm, IdentityId, Material, SecretSeed,
    genesis::{Genesis, Kind, body},
    jws::{Context, Purpose, SigningPair},
};

const NONCES: [usize; 2] = [0, 1];

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum Peer {
    Device,
    Gateway,
    RelayDevice,
    RelayGateway,
}

impl Peer {
    fn substitute(self) -> Self {
        match self {
            Self::Device | Self::RelayDevice => Self::RelayDevice,
            Self::Gateway | Self::RelayGateway => Self::RelayGateway,
        }
    }

    fn relay_owns(self) -> bool {
        self == self.substitute()
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum Label {
    Response,
    Confirmation,
    Other,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
struct Run {
    device: Peer,
    gateway: Peer,
    hello: usize,
    challenge: usize,
}

impl Run {
    fn pinned(hello: usize, challenge: usize) -> Self {
        Self {
            device: Peer::Device,
            gateway: Peer::Gateway,
            hello,
            challenge,
        }
    }
}

#[derive(Clone, Copy, Debug, Default)]
struct Rules {
    unpin_peer: bool,
    ignore_purpose: bool,
    unsigned_challenge: bool,
    either_signature: bool,
    reusable_challenge: bool,
    reusable_confirmation: bool,
    clear_grant: bool,
    unbound_recipient: bool,
}

#[derive(Clone, Copy, Debug, Default)]
enum Broken {
    #[default]
    Neither,
    Ed,
    Ml,
}

#[derive(Clone, Copy, Debug, Default, Eq, Hash, PartialEq)]
struct State {
    responses: [Option<usize>; 2],
    gateway_commits: [bool; 2],
    device_commits: [bool; 2],
}

#[derive(Debug, Eq, PartialEq)]
enum Violation {
    Pin,
    Purpose,
    Agreement,
    StaleChallenge,
    Replay,
    Secrecy,
}

fn assert_delivery(
    rules: Rules,
    broken: Broken,
    label: Label,
    expected: Run,
    proofs: &[Run],
    committed: bool,
) -> Result<bool, Violation> {
    let pinned = match label {
        Label::Response => expected.device,
        Label::Confirmation => expected.gateway,
        Label::Other => unreachable!("not an enrollment message"),
    };
    let mut accepted = false;
    for signer in [pinned, pinned.substitute()] {
        let mut incoming = expected;
        match label {
            Label::Response => incoming.device = signer,
            Label::Confirmation => incoming.gateway = signer,
            Label::Other => unreachable!("not an enrollment message"),
        }
        if !rules.unpin_peer && incoming != expected {
            continue;
        }
        for purpose in [label, Label::Other] {
            if !rules.ignore_purpose && purpose != label {
                continue;
            }
            // Symbolic deduction for each (algorithm, signer, purpose, run).
            // The relay can strip or mix components, but verification against
            // one term rejects components on any other term. The maximal mask
            // subsumes all subsets because both acceptance rules are monotone.
            let known = signer.relay_owns()
                || purpose == Label::Other
                || proofs.iter().any(|proof| {
                    *proof == incoming
                        || (rules.unsigned_challenge
                            && Run {
                                challenge: incoming.challenge,
                                ..*proof
                            } == incoming)
                });
            let ed = known || matches!(broken, Broken::Ed);
            let ml = known || matches!(broken, Broken::Ml);
            if !(if rules.either_signature {
                ed || ml
            } else {
                ed && ml
            }) {
                continue;
            }
            if signer != pinned {
                return Err(Violation::Pin);
            }
            if purpose != label {
                return Err(Violation::Purpose);
            }
            if !proofs.contains(&expected) {
                if proofs.iter().any(|proof| {
                    Run {
                        challenge: expected.challenge,
                        ..*proof
                    } == expected
                }) {
                    return Err(Violation::StaleChallenge);
                }
                return Err(Violation::Agreement);
            }
            if committed {
                return Err(Violation::Replay);
            }
            accepted = true;
        }
    }
    Ok(accepted)
}

// The only public occurrences of a fresh grant atom are these envelopes.
// Check both advertised recipients independently of proof verification.
fn check_grant(rules: Rules, device: Peer) -> Result<(), Violation> {
    for advertised in [device, device.substitute()] {
        let recipient = if rules.unbound_recipient {
            advertised
        } else {
            device
        };
        if rules.clear_grant || recipient.relay_owns() {
            return Err(Violation::Secrecy);
        }
    }
    Ok(())
}

fn explore(rules: Rules, broken: Broken) -> Result<bool, Violation> {
    let mut both_completed = false;
    for first in NONCES {
        for second in NONCES {
            let challenges = [Run::pinned(first, 0), Run::pinned(second, 1)];
            let mut work = vec![State::default()];
            let mut seen = HashSet::new();
            while let Some(state) = work.pop() {
                if !seen.insert(state) {
                    continue;
                }
                both_completed |= state.device_commits == [true; 2];
                let responses: Vec<_> = NONCES
                    .into_iter()
                    .filter_map(|d| state.responses[d].map(|g| Run::pinned(d, g)))
                    .collect();
                let confirmations: Vec<_> = NONCES
                    .into_iter()
                    .filter(|&g| state.gateway_commits[g])
                    .map(|g| challenges[g])
                    .collect();

                for d in NONCES {
                    if let Some(g) = state.responses[d] {
                        if (!state.device_commits[d] || rules.reusable_confirmation)
                            && assert_delivery(
                                rules,
                                broken,
                                Label::Confirmation,
                                Run::pinned(d, g),
                                &confirmations,
                                state.device_commits[d],
                            )?
                        {
                            let mut next = state;
                            next.device_commits[d] = true;
                            work.push(next);
                        }
                    } else {
                        // A relay can assemble any pinned challenge from the
                        // public atoms. The device has not authenticated it yet.
                        for g in NONCES {
                            let mut next = state;
                            next.responses[d] = Some(g);
                            work.push(next);
                        }
                    }
                }
                for g in NONCES {
                    if (!state.gateway_commits[g] || rules.reusable_challenge)
                        && assert_delivery(
                            rules,
                            broken,
                            Label::Response,
                            challenges[g],
                            &responses,
                            state.gateway_commits[g],
                        )?
                    {
                        let mut next = state;
                        check_grant(rules, challenges[g].device)?;
                        next.gateway_commits[g] = true;
                        work.push(next);
                    }
                }
            }
        }
    }
    Ok(both_completed)
}

#[test]
fn enrollment_agrees_without_relay_trust_even_if_one_algorithm_fails() {
    for broken in [Broken::Neither, Broken::Ed, Broken::Ml] {
        assert_eq!(explore(Rules::default(), broken), Ok(true), "{broken:?}");
    }
}

#[test]
fn weakened_enrollment_rules_have_counterexamples() {
    use Violation::{Agreement, Pin, Purpose, Replay, Secrecy, StaleChallenge};

    type Control = (fn(&mut Rules), Broken, Violation);
    let cases: [Control; 9] = [
        (|r| r.unpin_peer = true, Broken::Neither, Pin),
        (|r| r.ignore_purpose = true, Broken::Neither, Purpose),
        (
            |r| r.unsigned_challenge = true,
            Broken::Neither,
            StaleChallenge,
        ),
        (|r| r.either_signature = true, Broken::Ed, Agreement),
        (|r| r.either_signature = true, Broken::Ml, Agreement),
        (|r| r.reusable_challenge = true, Broken::Neither, Replay),
        (|r| r.reusable_confirmation = true, Broken::Neither, Replay),
        (|r| r.clear_grant = true, Broken::Neither, Secrecy),
        (|r| r.unbound_recipient = true, Broken::Neither, Secrecy),
    ];
    for (weaken, broken, violation) in cases {
        let mut rules = Rules::default();
        weaken(&mut rules);
        assert_eq!(explore(rules, broken), Err(violation), "{rules:?}");
    }
}

#[test]
fn genesis_keys_only_enter_under_the_pinned_id_and_kind() {
    fn pair(seed: u8) -> SigningPair {
        SigningPair {
            ml: SecretSeed::import(Algorithm::MlDsa65, Material::Seed, vec![seed; 32]).unwrap(),
            ed: SecretSeed::import(Algorithm::Ed25519, Material::Seed, vec![seed + 1; 32]).unwrap(),
        }
    }

    for kind in [Kind::Device, Kind::Gateway] {
        let provision = |root: &SigningPair| {
            let recovery = pair(5);
            let doc = body(
                kind,
                &root.public_keys().unwrap(),
                &recovery.public_keys().unwrap(),
            )
            .unwrap();
            let id = IdentityId::from_genesis(&doc).unwrap();
            let sign = |keys: &SigningPair, purpose| {
                keys.sign(
                    Context {
                        signer: id,
                        purpose,
                        epoch: 0,
                    },
                    &doc,
                )
                .unwrap()
            };
            let identity_proof = sign(root, Purpose::Genesis);
            let recovery_proof = sign(&recovery, Purpose::GenesisRecovery);
            (id, doc, identity_proof, recovery_proof)
        };
        let (pin, ..) = provision(&pair(1));
        let (other, doc, proof, recovery) = provision(&pair(3));
        assert!(Genesis::verify(kind, other, &doc, &proof, &recovery).is_ok());
        assert!(Genesis::verify(kind, pin, &doc, &proof, &recovery).is_err());
        let wrong_kind = if kind == Kind::Gateway {
            Kind::Device
        } else {
            Kind::Gateway
        };
        assert!(Genesis::verify(wrong_kind, other, &doc, &proof, &recovery).is_err());
    }
}
