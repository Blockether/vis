mod admission;
use super::*;
use crate::client_proof::invitation::{Claim, Invitation, Mode, PairingRegistry};

impl PairingRegistry for Host {
    fn require_member(&self, human: IdentityId) -> Result<(), Invalid> {
        (self.member == Some(human) && !self.offline)
            .then_some(())
            .ok_or(Invalid)
    }

    fn insert_member_client(&mut self, record: &Registration) -> Result<(), Invalid> {
        self.require_member(record.target.human)?;
        self.insert(record)
    }
}

fn fixture(run: impl FnOnce(&Parties<'_>, &mut Host)) {
    let gateway = history(Kind::Gateway, 1, 2);
    let parties = Parties {
        gateway: &gateway,
        human: &history(Kind::Human, 3, 4),
        client: &history(Kind::Client, 5, 6),
    };
    let mut db = host(&gateway);
    db.member = Some(parties.human.id());
    run(&parties, &mut db);
}

fn claim(p: &Parties<'_>, db: &Host, mode: Mode) -> Claim {
    let mut slot = Invitation::issue(p.gateway, db, mode, Surface::Native).unwrap();
    let scan = slot.link().unwrap().to_owned();
    let result = slot.begin(&scan, mode, p, db, [8; 32]).unwrap();
    assert!(slot.begin(&scan, mode, p, db, [9; 32]).is_err());
    assert!(slot.link().is_err());
    result
}

fn proofs(p: &Parties<'_>, c: &Claim) -> (Vec<u8>, Vec<u8>) {
    let sign = |seed, signer, purpose| {
        pair(seed)
            .sign(
                Context {
                    signer,
                    epoch: 0,
                    purpose,
                },
                c.document().unwrap(),
            )
            .unwrap()
    };
    (
        sign(3, p.human.id(), Purpose::ClientEnrollment),
        sign(5, p.client.id(), Purpose::ClientProof),
    )
}

#[test]
fn person_only_proves_an_application() {
    fixture(|p, db| {
        db.member = None;
        for mode in [Mode::Person(None), Mode::Person(Some(p.human.id()))] {
            let c = claim(p, db, mode);
            let body: serde_json::Value = serde_json::from_slice(c.document().unwrap()).unwrap();
            let (human, client) = proofs(p, &c);
            let pending = c.apply(p, db, &human, &client).unwrap();
            assert_eq!(pending.target(), target(p, Surface::Native));
            assert_eq!(body["client_invitation"]["link"], pending.link());
            assert_eq!(
                body["client_invitation"]["pinned_human"],
                serde_json::json!(match mode {
                    Mode::Person(Some(id)) => Some(*id.as_bytes()),
                    _ => None,
                })
            );
            assert!(pending.link().starts_with("vis://invite/person/"));
            assert!(db.rows.is_empty());
        }
    });
}

#[test]
fn strict_pinned_link_and_mode() {
    fixture(|p, db| {
        let mode = Mode::Device(p.human.id());
        let mut slot = Invitation::issue(p.gateway, db, mode, Surface::Native).unwrap();
        let scan = slot.link().unwrap().to_owned();
        let prefix = format!(
            "vis://invite/device/{}#",
            vis_codec::etag::sha256_hex(p.gateway.id().as_bytes())
        );
        let nonce = scan.strip_prefix(&prefix).unwrap();
        assert_eq!(nonce.len(), 64);
        assert!(nonce.bytes().all(|b| b.is_ascii_hexdigit()));
        for bad in [
            scan.replace("device", "person"),
            format!("{scan}?token=x"),
            String::new(),
        ] {
            assert!(slot.begin(&bad, mode, p, db, [8; 32]).is_err());
        }
        assert!(
            slot.begin(&scan, Mode::Person(None), p, db, [8; 32])
                .is_err()
        );
        assert!(slot.begin(&scan, mode, p, db, [8; 32]).is_err());
        let other = history(Kind::Human, 7, 8);
        db.member = Some(other.id());
        for wrong in [Mode::Device(other.id()), Mode::Person(Some(other.id()))] {
            let mut slot = Invitation::issue(p.gateway, db, wrong, Surface::Native).unwrap();
            let scan = slot.link().unwrap().to_owned();
            assert!(slot.begin(&scan, wrong, p, db, [8; 32]).is_err());
        }
        db.member = Some(p.human.id());
        let mut slot = Invitation::issue(p.gateway, db, mode, Surface::Native).unwrap();
        let scan = slot.link().unwrap().to_owned();
        let other = history(Kind::Gateway, 9, 10);
        assert!(Invitation::issue(&other, db, mode, Surface::Native).is_err());
        assert!(
            slot.begin(
                &scan,
                mode,
                &Parties {
                    gateway: &other,
                    ..*p
                },
                db,
                [8; 32]
            )
            .is_err()
        );
    });
}

#[test]
fn cross_mode_replay_substitution_and_missing_proof_fail() {
    fixture(|p, db| {
        let person = Mode::Person(None);
        let device = Mode::Device(p.human.id());
        let c = claim(p, db, person);
        let (human, client) = proofs(p, &c);
        assert!(c.pair(p, db, &human, &client).is_err());
        let c = claim(p, db, device);
        let (h, k) = proofs(p, &c);
        assert!(c.apply(p, db, &h, &k).is_err());
        for replace_human in [true, false] {
            let c = claim(p, db, device);
            let (mut h, mut k) = proofs(p, &c);
            if replace_human {
                h.clone_from(&human);
            } else {
                k.clone_from(&client);
            }
            assert!(c.pair(p, db, &h, &k).is_err());
        }
        assert!(claim(p, db, person).apply(p, db, &human, &client).is_err());
        assert!(claim(p, db, person).apply(p, db, &[], &[]).is_err());
        let c = claim(p, db, person);
        let (h, k) = proofs(p, &c);
        let other = history(Kind::Human, 7, 8);
        assert!(
            c.apply(
                &Parties {
                    human: &other,
                    ..*p
                },
                db,
                &h,
                &k
            )
            .is_err()
        );
        assert!(db.rows.is_empty());
    });
}

#[test]
fn lost_membership_denies_device_before_issue_and_at_commit() {
    fixture(|p, db| {
        let mode = Mode::Device(p.human.id());
        let c = claim(p, db, mode);
        let (h, k) = proofs(p, &c);
        db.member = None;
        assert!(c.pair(p, db, &h, &k).is_err());
        assert!(db.rows.is_empty());
        assert!(Invitation::issue(p.gateway, db, mode, Surface::Native).is_err());
        assert!(Invitation::issue(p.gateway, db, Mode::Person(None), Surface::Native).is_ok());
        db.member = Some(p.human.id());
        db.offline = true;
        assert!(Invitation::issue(p.gateway, db, mode, Surface::Native).is_err());
    });
}

#[test]
fn original_deadline_and_live_pins_survive_challenge_issuance() {
    fixture(|p, db| {
        let mode = Mode::Device(p.human.id());
        for wall in [false, true] {
            let mut c = claim(p, db, mode);
            let (h, k) = proofs(p, &c);
            c.expire(wall);
            assert!(c.document().is_err());
            assert!(c.pair(p, db, &h, &k).is_err());
        }
        let c = claim(p, db, mode);
        let (h, k) = proofs(p, &c);
        db.frozen = Some(p.gateway.id());
        assert!(c.pair(p, db, &h, &k).is_err());
        db.frozen = None;
        assert!(db.rows.is_empty());
        let c = claim(p, db, mode);
        let (h, k) = proofs(p, &c);
        c.pair(p, db, &h, &k).unwrap();
        assert_eq!(db.rows.len(), 1);
        assert_eq!(db.rows[0].target, target(p, Surface::Native));
    });
}
