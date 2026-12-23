//! Real files, ledgers and anchors. Every start reads them again.
use super::*;
use crate::client_proof::{
    authority::{Authority, Membership},
    credentials::{Approved, client},
    enrollment::{Enrollment, Registry},
    invitation::admission::Choice,
    roster::{Histories, Roster},
};
use crate::identity_files::bootstrap::{AdmissionAnchor, CredentialAnchor, Evidence};
use std::{fs, os::unix::fs::DirBuilderExt, path::PathBuf};
use vis_store_sqlite::credentials::Credentials;

struct Base(PathBuf);
impl Drop for Base {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

struct Live {
    roster: Roster,
    all: Histories,
    ledger: Ledger,
    db: Credentials,
    evidence: Evidence,
}

fn gateway() -> History {
    history(Kind::Gateway, 1, 2)
}
fn owner() -> History {
    history(Kind::Human, 7, 8)
}

fn raw(kind: Kind, seed: u8, backup: u8) -> Vec<u8> {
    let (keys, spare) = (pair(seed), pair(backup));
    let doc = vis_crypto::genesis::body(
        kind,
        &keys.public_keys().unwrap(),
        &spare.public_keys().unwrap(),
    )
    .unwrap();
    let signer = IdentityId::from_genesis(&doc).unwrap();
    let sign = |keys: &vis_crypto::jws::SigningPair, purpose| {
        let context = Context {
            signer,
            epoch: 0,
            purpose,
        };
        String::from_utf8(keys.sign(context, &doc).unwrap()).unwrap()
    };
    let proofs = [
        sign(&keys, Purpose::Genesis),
        sign(&spare, Purpose::GenesisRecovery),
    ];
    let [first, second] = proofs;
    serde_json::to_vec(&[String::from_utf8(doc.clone()).unwrap(), first, second]).unwrap()
}

impl Base {
    fn new() -> Self {
        let (_, root) = crate::host::runtime::scratch::create("vis-roster-").unwrap();
        for name in [
            "admission",
            "login",
            "admission-anchor",
            "login-anchor",
            "people",
        ] {
            fs::DirBuilder::new()
                .mode(0o700)
                .create(root.join(name))
                .unwrap();
        }
        let id = gateway().id();
        AdmissionAnchor::provision(&root.join("admission-anchor"), id, owner().id()).unwrap();
        CredentialAnchor::provision(&root.join("login-anchor"), id).unwrap();
        Self(root)
    }

    fn try_open(&self) -> Result<Live, Invalid> {
        let (gateway, owner) = (gateway(), owner());
        let scope = Scope {
            gateway: *gateway.id().as_bytes(),
            owner: *owner.id().as_bytes(),
        };
        let anchor = AdmissionAnchor::open(&self.0.join("admission-anchor"), gateway.id()).unwrap();
        let ledger = Ledger::open(&self.0.join("admission"), scope, anchor).unwrap();
        let anchor = CredentialAnchor::open(&self.0.join("login-anchor"), gateway.id()).unwrap();
        let db = Credentials::open(&self.0.join("login"), anchor).unwrap();
        let evidence = Evidence::open(&self.0.join("people")).unwrap();
        let (roster, all) = Roster::restore(gateway, owner, &evidence, &ledger, &db)?;
        Ok(Live {
            roster,
            all,
            ledger,
            db,
            evidence,
        })
    }

    fn open(&self) -> Live {
        self.try_open().unwrap()
    }
}

struct Joining {
    review: Review,
    pair: crate::client_proof::invitation::browser::Candidates,
}

impl Live {
    /// Invite, join and scan with the seeds of one person and one browser.
    fn join(&self, seeds: [u8; 4], role: Role) -> Result<Joining, Invalid> {
        let gateway = gateway();
        let (offer, slot) = Offer::issue(&gateway, &self.roster, None, Surface::Browser, role)?;
        let scan = slot.link()?.to_owned();
        let human = raw(Kind::Human, seeds[0], seeds[1]);
        let device = raw(Kind::Client, seeds[2], seeds[3]);
        let challenge = slot.browser(&gateway, &self.roster, &scan, &human, &device, [8; 32])?;
        let doc = challenge.document()?.to_vec();
        let sign = |seed, kind, purpose| {
            let context = Context {
                signer: history(kind, seed, seed + 1).id(),
                epoch: 0,
                purpose,
            };
            pair(seed).sign(context, &doc).unwrap()
        };
        let h = sign(seeds[0], Kind::Human, Purpose::ClientEnrollment);
        let k = sign(seeds[2], Kind::Client, Purpose::ClientProof);
        let (pair, applicant, _) = challenge.submit(&gateway, &self.roster, &h, &k)?;
        let review = offer.scan(applicant, &return_qr(&doc, &h, &k), &self.roster)?;
        self.evidence.save(Kind::Human, &human).unwrap();
        self.evidence.save(Kind::Client, &device).unwrap();
        Ok(Joining { review, pair })
    }

    fn approve(&mut self, joining: &Joining) -> Result<(), Invalid> {
        let gateway = gateway();
        let p = joining.pair.parties(&gateway);
        let shown = joining.review.preview(&p, &self.roster, &self.ledger)?;
        joining
            .review
            .decide(&p, &self.roster, &mut self.ledger, Choice::Approve(shown))
    }

    fn admit(&mut self, seeds: [u8; 4], role: Role) -> Target {
        let joining = self.join(seeds, role).unwrap();
        self.approve(&joining).unwrap();
        let gateway = gateway();
        let p = joining.pair.parties(&gateway);
        self.roster
            .accept(&joining.review, &p, &self.ledger, &mut self.db)
            .unwrap()
    }
}

const BOB: [u8; 4] = [3, 4, 5, 6];
const EVE: [u8; 4] = [9, 10, 11, 12];

#[test]
fn restart_restores_people_roles_and_devices_from_the_ledgers_only() {
    let base = Base::new();
    let mut live = base.open();
    assert_eq!(live.roster.role(owner().id()).unwrap(), Role::Owner);
    let bob = live.admit(BOB, Role::Member);
    let eve = live.admit(EVE, Role::Guest);
    let before = live.roster.person(bob.human).unwrap();
    drop(live);
    let live = base.open();
    assert_eq!(live.roster.role(bob.human).unwrap(), Role::Member);
    assert_eq!(live.roster.role(eve.human).unwrap(), Role::Guest);
    assert_eq!(live.roster.person(bob.human).unwrap(), before);
    assert_ne!(
        before.admission,
        live.roster.person(eve.human).unwrap().admission
    );
    assert_eq!(live.roster.approved(bob.client).unwrap(), bob);
    let p = live.all.parties(bob).unwrap();
    let mixed = Target {
        client: eve.client,
        ..bob
    };
    let a = Authority::new(live.db, live.roster);
    assert!(a.issue(bob, &p, None).is_ok());
    assert!(
        a.issue(mixed, &live.all.parties(mixed).unwrap(), None)
            .is_err()
    );
}

#[test]
fn an_unapproved_or_declined_person_is_absent_after_restart() {
    let base = Base::new();
    let mut live = base.open();
    let _pending = live.join(BOB, Role::Member).unwrap();
    let declined = live.join(EVE, Role::Member).unwrap();
    let gateway = gateway();
    let p = declined.pair.parties(&gateway);
    let shown = declined
        .review
        .preview(&p, &live.roster, &live.ledger)
        .unwrap();
    declined
        .review
        .decide(&p, &live.roster, &mut live.ledger, Choice::Decline(shown))
        .unwrap();
    assert!(
        live.roster
            .accept(&declined.review, &p, &live.ledger, &mut live.db)
            .is_err()
    );
    drop(live);
    let live = base.open();
    for seeds in [BOB, EVE] {
        let human = history(Kind::Human, seeds[0], seeds[1]).id();
        assert!(!live.roster.active(human).unwrap());
        let client = history(Kind::Client, seeds[2], seeds[3]).id();
        assert!(live.roster.approved(client).is_err());
    }
}

#[test]
fn removal_survives_restart_and_never_releases_keys() {
    let base = Base::new();
    let mut live = base.open();
    let bob = live.admit(BOB, Role::Member);
    let eve = live.admit(EVE, Role::Member);
    live.roster.forget(owner().id());
    assert_eq!(live.roster.role(owner().id()).unwrap(), Role::Owner);
    live.db
        .remove_member(*bob.gateway.as_bytes(), *bob.human.as_bytes(), || true)
        .unwrap();
    live.roster.forget(bob.human);
    assert!(live.roster.approved(bob.client).is_err());
    drop(live);
    let mut live = base.open();
    assert!(live.roster.role(bob.human).is_err());
    assert!(live.roster.approved(bob.client).is_err());
    assert!(live.all.parties(bob).is_err());
    assert_eq!(live.roster.approved(eve.client).unwrap(), eve);
    for key in history(Kind::Human, 3, 4).key_fingerprints() {
        assert_eq!(live.roster.key_owner(key).unwrap(), Some(bob.human));
    }
    // A new device does not bring the removed person back.
    let again = live.join([3, 4, 13, 14], Role::Member).unwrap();
    assert!(live.approve(&again).is_err());
}

#[test]
fn a_revoked_or_unfinished_device_closes_only_itself() {
    let base = Base::new();
    let mut live = base.open();
    let bob = live.admit(BOB, Role::Member);
    let eve = live.join(EVE, Role::Member).unwrap();
    // Stop after the approval, before the login record exists.
    live.approve(&eve).unwrap();
    live.db.revoke(client(bob).unwrap()).unwrap();
    drop(live);
    let live = base.open();
    for seeds in [BOB, EVE] {
        let human = history(Kind::Human, seeds[0], seeds[1]).id();
        assert_eq!(live.roster.role(human).unwrap(), Role::Member);
        let client = history(Kind::Client, seeds[2], seeds[3]).id();
        assert!(live.roster.approved(client).is_err());
    }
}

#[test]
fn a_missing_or_swapped_genesis_closes_the_roster() {
    let base = Base::new();
    let mut live = base.open();
    live.admit(BOB, Role::Member);
    live.admit(EVE, Role::Member);
    drop(live);
    let file = |seeds: [u8; 4]| {
        let id = history(Kind::Human, seeds[0], seeds[1]).id();
        let name = vis_codec::etag::sha256_hex(id.as_bytes());
        base.0.join("people").join(format!("{name}.genesis"))
    };
    let saved = fs::read(file(BOB)).unwrap();
    fs::write(file(BOB), fs::read(file(EVE)).unwrap()).unwrap();
    assert!(base.try_open().is_err());
    fs::remove_file(file(BOB)).unwrap();
    assert!(base.try_open().is_err());
    let people = Evidence::open(&base.0.join("people")).unwrap();
    assert!(people.save(Kind::Client, &saved).is_err());
    people.save(Kind::Human, &saved).unwrap();
    people.save(Kind::Human, &saved).unwrap();
    assert!(base.try_open().is_ok());
}

/// Enroll one browser of `human` through the owner path.
fn enroll(live: &mut Live, human: &History, seed: u8, device: u8) -> Result<Target, Invalid> {
    let gateway = gateway();
    let bytes = raw(Kind::Client, device, device + 1);
    live.evidence.save(Kind::Client, &bytes).unwrap();
    let client = history(Kind::Client, device, device + 1);
    let p = Parties {
        gateway: &gateway,
        human,
        client: &client,
    };
    let t = Target {
        gateway: gateway.id(),
        human: human.id(),
        client: client.id(),
        surface: Surface::Browser,
        client_purpose: ClientPurpose::Interactive,
    };
    let enrollment = Enrollment::issue(t, [9; 32], &p, &live.roster)?;
    let doc = enrollment.document()?.to_vec();
    let sign = |signer, seed, purpose| {
        let context = Context {
            signer,
            epoch: 0,
            purpose,
        };
        pair(seed).sign(context, &doc).unwrap()
    };
    let h = sign(human.id(), seed, Purpose::ClientEnrollment);
    let k = sign(client.id(), device, Purpose::ClientProof);
    live.roster
        .enroll_owner(enrollment, &p, &mut live.db, [&h, &k])
}

#[test]
fn owner_device_survives_restart_until_revoked() {
    let base = Base::new();
    let mut live = base.open();
    let first = enroll(&mut live, &owner(), 7, 40).unwrap();
    let second = enroll(&mut live, &owner(), 7, 44).unwrap();
    assert!(enroll(&mut live, &owner(), 7, 40).is_err());
    drop(live);

    let mut live = base.open();
    for t in [first, second] {
        assert_eq!(live.roster.approved(t.client).unwrap(), t);
        assert!(live.all.parties(t).is_ok());
    }
    live.db.revoke(client(first).unwrap()).unwrap();
    drop(live);

    let live = base.open();
    assert!(live.roster.approved(first.client).is_err());
    assert_eq!(live.roster.approved(second.client).unwrap(), second);
}

#[test]
fn another_person_cannot_enroll_as_owner() {
    let base = Base::new();
    let mut live = base.open();
    let other = history(Kind::Human, 50, 51);
    assert!(enroll(&mut live, &other, 50, 40).is_err());
    assert!(
        live.db
            .clients(*gateway().id().as_bytes())
            .unwrap()
            .is_empty()
    );
    drop(live);
    assert!(base.try_open().is_ok());
}

#[test]
fn missing_owner_device_evidence_closes_the_roster() {
    let base = Base::new();
    let mut live = base.open();
    enroll(&mut live, &owner(), 7, 40).unwrap();
    drop(live);
    for entry in fs::read_dir(base.0.join("people")).unwrap() {
        fs::remove_file(entry.unwrap().path()).unwrap();
    }
    assert!(base.try_open().is_err());
}
