pub(crate) mod enrollment;
use super::*;
use vis_crypto::{
    Algorithm, Material, SecretSeed,
    genesis::{
        Genesis, body,
        history::{Head, Record},
    },
    jws::SigningPair,
};

struct Seal(IdentityId, Head);
impl Journal for Seal {
    fn current(&self, id: IdentityId, seal: Head) -> bool {
        self.0 == id && self.1 == seal
    }
    fn append(&mut self, id: IdentityId, prior: Head, next: Head, _: &Record) -> bool {
        assert!(self.current(id, prior));
        self.1 = next;
        true
    }
}

pub(crate) fn pair(seed: u8) -> SigningPair {
    SigningPair {
        ml: SecretSeed::import(Algorithm::MlDsa65, Material::Seed, vec![seed; 32]).unwrap(),
        ed: SecretSeed::import(Algorithm::Ed25519, Material::Seed, vec![!seed; 32]).unwrap(),
    }
}

pub(crate) fn claim_test_owner(
    host: &crate::identity_files::bootstrap::Startup<'_>,
    gateway: IdentityId,
    invitation: &[u8; 32],
) -> IdentityId {
    let (human, seal) = identity(Kind::Human, 34);
    let challenge =
        crate::identity_files::bootstrap::Startup::owner_challenge(gateway, invitation).unwrap();
    let proof = pair(34)
        .sign(
            Context {
                signer: human.id(),
                epoch: 0,
                purpose: Purpose::InstallationOwner,
            },
            &challenge,
        )
        .unwrap();
    host.claim_owner(host.home, invitation, &human, &seal, &proof)
        .unwrap();
    human.id()
}

fn identity(kind: Kind, seed: u8) -> (History, Seal) {
    with_keys(kind, pair(seed), pair(99))
}

fn with_keys(kind: Kind, keys: SigningPair, backup: SigningPair) -> (History, Seal) {
    let genesis = verified_genesis(kind, keys, backup);
    let signer = genesis.id();
    let seal = Seal(signer, *signer.as_bytes());
    (History::restore(genesis, [], &seal).unwrap(), seal)
}

pub(crate) fn verified_genesis(kind: Kind, keys: SigningPair, backup: SigningPair) -> Genesis {
    let doc = body(
        kind,
        &keys.public_keys().unwrap(),
        &backup.public_keys().unwrap(),
    )
    .unwrap();
    let signer = IdentityId::from_genesis(&doc).unwrap();
    let context = |purpose| Context {
        signer,
        epoch: 0,
        purpose,
    };
    Genesis::verify(
        kind,
        signer,
        &doc,
        &keys.sign(context(Purpose::Genesis), &doc).unwrap(),
        &backup
            .sign(context(Purpose::GenesisRecovery), &doc)
            .unwrap(),
    )
    .unwrap()
}

#[cfg(any(target_os = "macos", target_os = "linux"))]
#[test]
fn client_log_restarts_and_fences_interrupted_or_forked_rotation() {
    use crate::identity_files::bootstrap::ClientLog;
    use std::fs;
    let (_, root) = crate::host::runtime::scratch::create("vis-client-log-").unwrap();
    let gateway = audience().gateway;
    let genesis = || verified_genesis(Kind::Client, pair(5), pair(99));
    let open = || ClientLog::open(&root, gateway, genesis());
    let (mut client, mut seal) = with_keys(Kind::Client, pair(5), pair(99));
    let id = client.id();
    assert!(open().is_err());
    ClientLog::provision(&root, gateway, id).unwrap();
    assert!(ClientLog::open(&root, id, genesis()).is_err());
    let mut log = open().unwrap();
    assert!(open().is_err());
    let fork = client.sign(&seal, &pair(5), &pair(8), None).unwrap();
    let initial = seal.1;
    for key in [5, 6] {
        let mut r = client
            .sign(&seal, &pair(key), &pair(key + 1), None)
            .unwrap();
        r.approval[0] ^= 1;
        assert!(log.rotate(|| &r).is_err());
        assert!(log.current(id, seal.1));
        r.approval[0] ^= 1;
        if key == 5 {
            ClientLog::fail_sync_after(2);
            assert!(log.rotate(|| &r).is_err());
            assert!(log.history().is_err());
            drop(log);
            ClientLog::fail_sync_after(0);
            assert!(open().is_err());
            log = open().unwrap();
        } else {
            log.rotate(|| &r).unwrap();
        }
        client.apply(&mut seal, &r).unwrap();
        assert!(log.rotate(|| &r).is_err());
        drop(log);
        log = open().unwrap();
        assert!(log.current(id, seal.1));
        assert!(!log.current(id, initial));
        assert_eq!(log.history().unwrap().heads(), client.heads());
    }
    drop(log);
    let path = root.join("client.log");
    let pending = root.join("client.pending");
    let saved = fs::read(&path).unwrap();
    fs::write(&path, &saved[..96]).unwrap();
    assert!(open().is_err());
    fs::write(&path, saved).unwrap();
    let mut log = open().unwrap();
    ClientLog::fail_sync_after(0);
    assert!(log.rotate(|| panic!("admitted before sync")).is_err());
    assert!(log.history().is_err());
    drop(log);
    assert!(open().is_err());
    assert!(ClientLog::provision(&root, gateway, id).is_err());
    fs::rename(&pending, &path).unwrap();
    let mut log = open().unwrap();
    assert!(log.rotate(|| &fork).is_err());
    assert!(log.history().is_err());
    drop(log);
    assert!(open().is_err());
    fs::remove_dir_all(root).unwrap();
}

fn audience() -> Audience {
    Audience {
        gateway: IdentityId::from_genesis(br#"{"test":1}"#).unwrap(),
        action: Action::Enroll,
    }
}

fn proof(challenge: &Challenge, seed: u8, purpose: Purpose) -> Vec<u8> {
    let p = challenge.0.as_ref().unwrap();
    pair(seed)
        .sign(
            Context {
                signer: p.client,
                epoch: p.epoch,
                purpose,
            },
            challenge.document().unwrap(),
        )
        .unwrap()
}

#[test]
fn signed_document_names_the_exchange() {
    let (client, log) = identity(Kind::Client, 1);
    let a = audience();
    let challenge = Challenge::issue(a, &client, &log).unwrap();
    let doc: serde_json::Value = serde_json::from_slice(challenge.document().unwrap()).unwrap();
    let issued = doc.get("issued_at").unwrap().as_u64().unwrap();
    let nonce = doc.get("nonce").unwrap();
    assert_eq!(nonce.as_array().unwrap().len(), 32);
    assert_eq!(
        doc,
        serde_json::json!({
            "action": "enroll", "client": client.id().as_bytes(), "epoch": 0,
            "expires_at": issued.checked_add(60_000).unwrap(), "gateway": a.gateway.as_bytes(),
            "issued_at": issued, "nonce": nonce,
        })
    );
    assert_eq!(format!("{challenge:?}"), "Challenge(..)");
}

#[test]
fn one_attempt_and_no_replay_after_reissue() {
    let (client, log) = identity(Kind::Client, 1);
    let issue = || Challenge::issue(audience(), &client, &log).unwrap();
    let mut first = issue();
    let mut next = issue();
    let signed = proof(&first, 1, Purpose::ClientProof);
    let retry = proof(&next, 1, Purpose::ClientProof);
    assert_ne!(first.document(), next.document());
    first.verify(audience(), &client, &log, &signed).unwrap();
    assert!(first.document().is_none());
    for (challenge, response) in [(&mut first, &signed), (&mut next, &signed)] {
        assert!(
            challenge
                .verify(audience(), &client, &log, response)
                .is_err()
        );
    }
    assert!(next.verify(audience(), &client, &log, &retry).is_err());
}

#[test]
fn requires_exact_host_intent_client_domain_and_keys() {
    let (client, log) = identity(Kind::Client, 1);
    let (other, second) = identity(Kind::Client, 2);
    let (human, owner) = identity(Kind::Human, 1);
    let a = audience();
    assert!(Challenge::issue(a, &human, &owner).is_err());
    assert!(Challenge::issue(a, &client, &second).is_err());
    let deny = |expected, who: &History, journal: &Seal, seed, purpose| {
        let mut challenge = Challenge::issue(a, &client, &log).unwrap();
        let signed = proof(&challenge, seed, purpose);
        assert!(challenge.verify(expected, who, journal, &signed).is_err());
    };
    let domain = Purpose::ClientProof;
    deny(
        Audience {
            gateway: other.id(),
            ..a
        },
        &client,
        &log,
        1,
        domain,
    );
    deny(
        Audience {
            action: Action::Authenticate,
            ..a
        },
        &client,
        &log,
        1,
        domain,
    );
    deny(a, &other, &second, 1, domain);
    deny(a, &client, &second, 1, domain);
    deny(a, &client, &log, 2, domain);
    deny(a, &client, &log, 1, Purpose::InstallationOwner);
}

#[test]
fn both_clocks_must_stay_inside_the_window() {
    let (client, log) = identity(Kind::Client, 1);
    let mut challenge = Challenge::issue(audience(), &client, &log).unwrap();
    let signed = proof(&challenge, 1, Purpose::ClientProof);
    let p = challenge.0.as_mut().unwrap();
    let (start, wall) = (p.started, p.issued);
    let tick = Duration::from_millis(1);
    p.fresh(start, wall).unwrap();
    assert!(p.fresh(start, wall.checked_sub(tick).unwrap()).is_err());
    assert!(p.fresh(start, wall.checked_add(LIFETIME).unwrap()).is_err());
    assert!(p.fresh(start.checked_add(LIFETIME).unwrap(), wall).is_err());
    p.issued = wall.checked_sub(LIFETIME).unwrap();
    assert!(
        challenge
            .verify(audience(), &client, &log, &signed)
            .is_err()
    );
}

#[test]
fn rotation_cancels_pending_proof_but_allows_a_new_one() {
    let (mut client, mut log) = identity(Kind::Client, 1);
    let a = audience();
    let mut pending = Challenge::issue(a, &client, &log).unwrap();
    let old = proof(&pending, 1, Purpose::ClientProof);
    let rotation = client.sign(&log, &pair(1), &pair(2), None).unwrap();
    client.apply(&mut log, &rotation).unwrap();
    assert!(pending.verify(a, &client, &log, &old).is_err());
    let mut fresh = Challenge::issue(a, &client, &log).unwrap();
    let new = proof(&fresh, 2, Purpose::ClientProof);
    fresh.verify(a, &client, &log, &new).unwrap();
}
