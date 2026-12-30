//! FUZZ-02 targets: signed identity and pairing inputs. The harness and its
//! budgets come from the FUZZ-01 pilot; this module fuzzes the vis-crypto
//! parsers and verifiers. Every target asserts that an input which verifies
//! is byte-equal to the genuine wire for its pinned keys, and that malformed
//! input never panics.

#![expect(
    clippy::unwrap_used,
    reason = "Invalid fixed fixtures or failed round trips must fail replay, not skip the input"
)]

use base64ct::{Base64UrlUnpadded as Url, Encoding};
use vis_crypto::{
    Algorithm, IdentityId, Material, SecretSeed, canonicalize,
    delegation::{ChainPolicy, Grant, Right},
    genesis::{Genesis, Kind, body},
    jws::{Context, Purpose, SigningPair},
};

fn pair(a: u8, b: u8) -> SigningPair {
    SigningPair {
        ml: SecretSeed::import(Algorithm::MlDsa65, Material::Seed, vec![a; 32]).unwrap(),
        ed: SecretSeed::import(Algorithm::Ed25519, Material::Seed, vec![b; 32]).unwrap(),
    }
}

fn proof(keys: &SigningPair, document: &[u8], purpose: Purpose) -> Vec<u8> {
    let signer = IdentityId::from_genesis(document).unwrap();
    keys.sign(
        Context {
            signer,
            epoch: 0,
            purpose,
        },
        document,
    )
    .unwrap()
}

struct Parties {
    issuer: Genesis,
    subject: Genesis,
    audience: Genesis,
    issuer_keys: SigningPair,
}

fn genesis_pair(kind: Kind, a: u8, b: u8) -> (Genesis, SigningPair) {
    let keys = pair(a, b);
    let recovery = pair(a.saturating_add(10), b.saturating_add(10));
    let document = body(
        kind,
        &keys.public_keys().unwrap(),
        &recovery.public_keys().unwrap(),
    )
    .unwrap();
    let id = IdentityId::from_genesis(&document).unwrap();
    let identity_proof = proof(&keys, &document, Purpose::Genesis);
    let recovery_proof = proof(&recovery, &document, Purpose::GenesisRecovery);
    let genesis = Genesis::verify(kind, id, &document, &identity_proof, &recovery_proof).unwrap();
    (genesis, keys)
}

fn parties() -> Parties {
    let (issuer, issuer_keys) = genesis_pair(Kind::Human, 1, 2);
    let (subject, _) = genesis_pair(Kind::Device, 5, 6);
    let (audience, _) = genesis_pair(Kind::Gateway, 9, 10);
    Parties {
        issuer,
        subject,
        audience,
        issuer_keys,
    }
}

const READ: Right<'static> = Right {
    resource: [1; 32],
    action: "read",
    delegable: true,
};
const WRITE: Right<'static> = Right {
    resource: [1; 32],
    action: "write",
    delegable: false,
};

fn grant<'a>(p: &'a Parties) -> Grant<'a> {
    Grant {
        issuer: &p.issuer,
        subject: &p.subject,
        audience: &p.audience,
        nonce: [1; 32],
        issued_at: 10,
        expires_at: 50,
        depth: 2,
        rights: &[READ, WRITE],
    }
}

/// Decode the first path segment as a length-prefixed grant wire (2-byte BE
/// length), so structure-aware mutations reach `Grant::verify` with a parent
/// and pinned parties instead of dying in the envelope parser.
fn segments(data: &[u8]) -> impl Iterator<Item = &[u8]> {
    let mut rest = data;
    std::iter::from_fn(move || {
        let (len, tail) = rest.split_first_chunk::<2>()?;
        let len = usize::from(u16::from_be_bytes(*len));
        let (wire, tail2) = tail.split_at_checked(len)?;
        rest = tail2;
        Some(wire)
    })
}

/// Signed canonical documents and JWS envelopes.
pub fn crypto_jws(data: &[u8]) {
    // A valid signer derived from a real genesis document, reused for the
    // canonical round-trip and for probing mutated envelopes below.
    let (genesis, keys) = genesis_pair(Kind::Human, 1, 2);
    let context = Context {
        signer: genesis.id(),
        epoch: 7,
        purpose: Purpose::Delegation,
    };

    // Canonicalization of the raw document.
    if let Ok(canonical) = canonicalize(data) {
        assert_eq!(
            canonicalize(&canonical).unwrap(),
            canonical,
            "canonicalization drifts"
        );
        // A canonical document round-trips into a signed envelope that both
        // keys verify.
        if let Ok(wire) = keys.sign(context, &canonical) {
            keys.public_keys()
                .unwrap()
                .verify(context, &canonical, &wire)
                .unwrap();
            let other = Context {
                epoch: 8,
                ..context
            };
            assert!(
                keys.public_keys()
                    .unwrap()
                    .verify(other, &canonical, &wire)
                    .is_err()
            );
        }
    }
    // Arbitrary envelope bytes: never panic, and accept only the genuine wire.
    let document = body(Kind::Human, genesis.identity(), genesis.recovery()).unwrap();
    if let Ok(wire) = keys.sign(context, &document)
        && keys
            .public_keys()
            .unwrap()
            .verify(context, &document, data)
            .is_ok()
    {
        assert_eq!(data, wire.as_slice(), "altered JWS envelope accepted");
    }
}

/// Genesis documents and proofs: pin ID and kind, feed mutated documents and
/// proof envelopes.
pub fn crypto_genesis(data: &[u8]) {
    let (genesis, _) = genesis_pair(Kind::Human, 1, 2);
    let document = body(Kind::Human, genesis.identity(), genesis.recovery()).unwrap();
    let id = IdentityId::from_genesis(&document).unwrap();
    let identity_proof = proof(&pair(1, 2), &document, Purpose::Genesis);
    let recovery_proof = proof(&pair(11, 12), &document, Purpose::GenesisRecovery);

    // Mutated document with the original proofs: must not verify.
    let result = Genesis::verify(Kind::Human, id, data, &identity_proof, &recovery_proof);
    if result.is_ok() {
        assert_eq!(
            data,
            document.as_slice(),
            "altered genesis document accepted"
        );
    }
    // Mutated proofs against the original document: must not verify. A proof
    // that verifies must be byte-equal to the genuine one.
    if Genesis::verify(Kind::Human, id, &document, data, &recovery_proof).is_ok() {
        assert_eq!(
            data,
            identity_proof.as_slice(),
            "altered identity proof accepted"
        );
    }
    if Genesis::verify(Kind::Human, id, &document, &identity_proof, data).is_ok() {
        assert_eq!(
            data,
            recovery_proof.as_slice(),
            "altered recovery proof accepted"
        );
    }
}

/// Delegation grants and chains: length-prefixed wire segments against pinned
/// parties, parent proofs and a clock.
pub fn crypto_delegation(data: &[u8]) {
    let p = parties();
    let root = grant(&p);
    let root_wire = root.issue(&p.issuer_keys, 10, None).unwrap();
    let parent = root.verify(&root_wire, 20, None).unwrap();

    for wire in segments(data) {
        // Single grant against pinned parties. One that verifies must be the
        // genuine root wire: same terms, same key, deterministic signature.
        if root.verify(wire, 20, None).is_ok() {
            assert_eq!(wire, root_wire.as_slice(), "altered grant accepted");
        }
        drop(root.verify(wire, 20, Some(&parent)));
        // A chain rooted in policy: same wire at every hop position.
        let policy = ChainPolicy {
            root: &p.issuer,
            gateway: &p.audience,
            max_depth: 2,
        };
        let path = [(root, wire), (root, wire)];
        drop(policy.verify(&p.subject, 20, &path));
    }

    // Whole-input single wire too, so a lone mutated envelope is exercised.
    if root.verify(data, 20, None).is_ok() {
        assert_eq!(data, root_wire.as_slice(), "altered grant accepted");
    }
}

// --- Profile revisions and history records ----------------------------------

use vis_crypto::genesis::{
    history::{Head, History, Journal, Record},
    profile::View,
};

struct Store {
    id: IdentityId,
    seal: Option<Head>,
}
impl Journal for Store {
    fn current(&self, id: IdentityId, seal: Head) -> bool {
        id == self.id && self.seal == Some(seal)
    }
    fn append(&mut self, _id: IdentityId, _prior: Head, _next: Head, _: &Record) -> bool {
        false
    }
}

fn history_for(kind: Kind, a: u8, b: u8) -> (History, Store) {
    let (genesis, _) = genesis_pair(kind, a, b);
    let id = genesis.id();
    let store = Store {
        id,
        seal: Some(*id.as_bytes()),
    };
    (History::restore(genesis, [], &store).unwrap(), store)
}

/// Profile views: self-signed display data and history rotation records.
pub fn crypto_profile(data: &[u8]) {
    let (history, journal) = history_for(Kind::Human, 1, 2);
    let keys = pair(1, 2);
    let view = View {
        id: [7; 32],
        revision: 1,
        name: Some("A"),
    };
    let Ok(wire) = view.sign(&history, &journal, &keys) else {
        return;
    };

    // A mutated wire must not verify against the pinned view.
    let changed = view.verify(&history, &journal, data);
    if changed.is_ok() {
        assert_eq!(data, wire.as_slice(), "altered profile wire accepted");
    }
    // The valid wire verifies; a renamed or re-revisioned view does not.
    view.verify(&history, &journal, &wire).unwrap();
    let renamed = View {
        revision: 2,
        name: Some("B"),
        ..view
    };
    assert!(renamed.verify(&history, &journal, &wire).is_err());
    // Rejected domains: out-of-range revision, control or blank name.
    for bad in [
        View {
            revision: 0,
            ..view
        },
        View {
            revision: 1 << 53,
            ..view
        },
        View {
            name: Some("  "),
            ..view
        },
        View {
            name: Some("a\u{7}"),
            ..view
        },
    ] {
        assert!(bad.sign(&history, &journal, &keys).is_err());
    }

    // History rotation records decoded from private storage: no panic.
    drop(Record::decode_rotation(data));
}

/// Keep the base64 helper used by envelope fields honest as well.
pub fn crypto_base64url(data: &[u8]) {
    let Ok(text) = std::str::from_utf8(data) else {
        return;
    };
    if let Ok(bytes) = Url::decode_vec(text) {
        assert_eq!(
            Url::encode_string(&bytes),
            text,
            "non-canonical base64url accepted"
        );
    }
}
