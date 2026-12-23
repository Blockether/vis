mod browser;
mod roster;
use super::*;
use crate::client_proof::invitation::{
    Applicant,
    admission::{Choice::*, Offer, Policy, Review, return_qr},
};
use std::sync::{Arc, Barrier, Mutex};
use vis_codec::etag::sha256;
use vis_gateway_core::membership::Role;
use vis_store_sqlite::{
    admission::{Ledger, Outcome, Scope},
    credentials::Anchor,
};
use vis_testkit::schedules::{ADMISSION, Outcome::Allow, Step::*};

impl Policy for Host {
    fn current_owner(&self) -> Result<IdentityId, Invalid> {
        self.member.filter(|_| !self.offline).ok_or(Invalid)
    }
    fn active(&self, id: IdentityId) -> Result<bool, Invalid> {
        Ok(self.current_owner()? == id)
    }
}

#[derive(Clone)]
struct Slot(Arc<Mutex<Head>>);
impl Anchor for Slot {
    fn current(&self, expected: Head) -> bool {
        *self.0.lock().unwrap() == expected
    }
    fn advance(&mut self, expected: Head, next: Head) -> bool {
        let mut slot = self.0.lock().unwrap();
        if *slot != expected {
            return false;
        }
        *slot = next;
        true
    }
}

fn with_store(run: impl FnOnce(&Parties<'_>, &mut Host, &dyn Fn() -> Ledger)) {
    with_store_dir(history(Kind::Human, 7, 8).id(), |p, db, open, _, _| {
        run(p, db, open)
    });
}

fn with_store_dir(
    owner: IdentityId,
    run: impl FnOnce(&Parties<'_>, &mut Host, &dyn Fn() -> Ledger, &std::path::Path, &Slot),
) {
    fixture(|p, db| {
        db.member = Some(owner);
        let scope = Scope {
            gateway: *p.gateway.id().as_bytes(),
            owner: *owner.as_bytes(),
        };
        let slot = Slot(Arc::new(Mutex::new(scope.empty_seal())));
        let (_, dir) = crate::host::runtime::scratch::create("vis-admit-").unwrap();
        run(
            p,
            db,
            &|| Ledger::open(&dir, scope, slot.clone()).unwrap(),
            &dir,
            &slot,
        );
        std::fs::remove_dir_all(dir).unwrap();
    });
}

fn request(
    p: &Parties<'_>,
    db: &Host,
    role: Role,
    pin: Option<IdentityId>,
) -> (Offer, Applicant, String) {
    let (offer, mut slot) = Offer::issue(p.gateway, db, pin, Surface::Native, role).unwrap();
    let scan = slot.link().unwrap().to_owned();
    let c = slot
        .begin(&scan, Mode::Person(pin), p, db, [8; 32])
        .unwrap();
    let (h, k) = proofs(p, &c);
    let doc = c.document().unwrap();
    let qr = return_qr(doc, &h, &k);
    assert_ne!(qr, return_qr(doc, &k, &h));
    let pending = c.apply(p, db, &h, &k).unwrap();
    (offer, pending, qr)
}

fn review(p: &Parties<'_>, db: &Host) -> (Review, Head) {
    let (offer, applicant, qr) = request(p, db, Role::Member, None);
    let id = sha256(applicant.link().as_bytes());
    (offer.scan(applicant, &qr, db).unwrap(), id)
}

// Rust signs the fixture. The browser computes the return payload without
// access to either private key or the expected QR.
#[test]
#[ignore = "requires Companion dependencies and Playwright Chromium and WebKit"]
fn companion_return_qr() {
    use std::{
        io::{BufRead, BufReader, Write},
        process::{Command, Stdio},
    };
    fn modules(payload: &str) -> Vec<bool> {
        qrcode::QrCode::new(payload.as_bytes())
            .unwrap()
            .to_colors()
            .into_iter()
            .map(|color| color == qrcode::Color::Dark)
            .collect()
    }
    let cwd = std::env::current_dir().unwrap();
    let root = cwd
        .ancestors()
        .find(|dir| dir.join("Cargo.toml").is_file() && dir.join("apps/vis-companion").is_dir())
        .unwrap();
    with_store(|p, db, open| {
        let (offer, mut slot) =
            Offer::issue(p.gateway, db, None, Surface::Browser, Role::Member).unwrap();
        let scan = slot.link().unwrap().to_owned();
        let claim = slot
            .begin(&scan, Mode::Person(None), p, db, [8; 32])
            .unwrap();
        let (human, client) = proofs(p, &claim);
        let signed: serde_json::Value = serde_json::from_slice(claim.document().unwrap()).unwrap();
        let fixture = serde_json::json!({
            "gatewayId": p.gateway.id().as_bytes(), "scan": scan, "modules": modules(&scan),
            "document": claim.document().unwrap(), "humanProof": human, "clientProof": client,
            "expiresAt": signed["client_invitation"]["expires_at"],
        });
        let pending = claim.apply(p, db, &human, &client).unwrap();
        let mut child = Command::new("node")
            .current_dir(root)
            .arg("apps/vis-companion/scripts/browser-enrollment.mjs")
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()
            .unwrap();
        let mut input = child.stdin.take().unwrap();
        let mut output = BufReader::new(child.stdout.take().unwrap()).lines();
        writeln!(input, "{fixture}").unwrap();
        // Encode the actual browser result, not a second copy of the expected payload.
        let payload = output.next().unwrap().unwrap();
        writeln!(input, "{}", serde_json::json!(modules(&payload))).unwrap();
        drop(input);
        let decoded = output.next().unwrap().unwrap();
        assert!(child.wait().unwrap().success());
        assert_eq!(sha256(decoded.as_bytes()), sha256(payload.as_bytes()));
        let review = offer.scan(pending, &decoded, db).unwrap();

        review.preview(p, db, &open()).unwrap();
        assert!(db.rows.is_empty());
    });
}

#[test]
fn exact_two_way_scan_and_explicit_choice() {
    with_store(|p, db, open| {
        let mut ledger = open();
        for role in [Role::Owner, Role::Admin] {
            assert!(Offer::issue(p.gateway, db, None, Surface::Native, role).is_err());
        }
        let (first, a, qr) = request(p, db, Role::Member, None);
        let (second, b, other) = request(p, db, Role::Member, None);
        assert!(first.scan(a, &other, db).is_err());
        assert!(second.scan(b, &qr, db).is_err());
        let (offer, applicant, qr) = request(p, db, Role::Member, None);
        let gateway = db.gateway;
        db.gateway = history(Kind::Gateway, 9, 10).id();
        assert!(offer.scan(applicant, &qr, db).is_err());
        db.gateway = gateway;
        let (item, id) = review(p, db);
        let shown = item.preview(p, db, &ledger).unwrap();
        assert!(ledger.decision(id).is_err());
        let (other, _) = review(p, db);
        assert!(other.decide(p, db, &mut ledger, Approve(shown)).is_err());
        let mut changed = shown;
        changed.target.human = db.current_owner().unwrap();
        assert!(item.decide(p, db, &mut ledger, Approve(changed)).is_err());
        let mut changed = shown;
        changed.role = Role::Owner;
        assert!(item.decide(p, db, &mut ledger, Approve(changed)).is_err());
        db.frozen = Some(p.client.id());
        assert!(item.decide(p, db, &mut ledger, Approve(shown)).is_err());
        db.frozen = None;
        let owner = db.member.take();
        assert!(item.decide(p, db, &mut ledger, Approve(shown)).is_err());
        db.member = owner;
        item.decide(p, db, &mut ledger, Decline(shown)).unwrap();
        assert!(item.decide(p, db, &mut ledger, Approve(shown)).is_err());
        assert_eq!(open().decision(id).unwrap().outcome, Outcome::Declined);
        assert!(db.rows.is_empty());
    });
}

#[test]
fn targeted_guest_cannot_be_upgraded_or_replaced() {
    with_store(|p, db, open| {
        let wrong = history(Kind::Human, 9, 10).id();
        let (_, mut slot) =
            Offer::issue(p.gateway, db, Some(wrong), Surface::Native, Role::Guest).unwrap();
        let scan = slot.link().unwrap().to_owned();
        assert!(
            slot.begin(&scan, Mode::Person(Some(wrong)), p, db, [8; 32])
                .is_err()
        );
        let (offer, applicant, qr) = request(p, db, Role::Guest, Some(p.human.id()));
        let id = sha256(applicant.link().as_bytes());
        let item = offer.scan(applicant, &qr, db).unwrap();
        let mut ledger = open();
        let shown = item.preview(p, db, &ledger).unwrap();
        let mut upgrade = shown;
        upgrade.role = Role::Member;
        assert!(item.decide(p, db, &mut ledger, Approve(upgrade)).is_err());
        item.decide(p, db, &mut ledger, Approve(shown)).unwrap();
        assert_eq!(open().decision(id).unwrap().outcome, Outcome::Guest);
        assert!(review(p, db).0.preview(p, db, &ledger).is_err());
    });
}

#[test]
fn expired_pending_cannot_be_scanned_or_approved() {
    with_store(|p, db, open| {
        let (offer, mut applicant, qr) = request(p, db, Role::Member, None);
        applicant.expire();
        assert!(offer.scan(applicant, &qr, db).is_err());
        let (mut item, id) = review(p, db);
        let mut ledger = open();
        let shown = item.preview(p, db, &ledger).unwrap();
        item.expire();
        assert!(item.decide(p, db, &mut ledger, Approve(shown)).is_err());
        assert!(ledger.decision(id).is_err());
    });
}

#[test]
fn one_invite_two_redeemers() {
    // AUTH-05 consumes the first scan. Both workers are eligible to submit
    // the same verified approval, never two different applicants.
    for trace in ADMISSION {
        with_store(|p, db, open| {
            let (item, id) = review(p, db);
            let (mut a, mut b) = (open(), open());
            let shown = item.preview(p, db, &a).unwrap();
            let mut commits = 0;
            for (step, expected) in trace {
                let result = match step {
                    ReadA => item.preview(p, db, &a).map(|_| ()),
                    ReadB => item.preview(p, db, &b).map(|_| ()),
                    CommitA => item.decide(p, db, &mut a, Approve(shown)),
                    CommitB => item.decide(p, db, &mut b, Approve(shown)),
                    _ => panic!("unexpected admission step"),
                };
                if matches!(step, CommitA | CommitB) && result.is_ok() {
                    commits += 1;
                }
                assert_eq!(result.is_ok(), expected == Allow);
            }
            assert_eq!(commits, 1);
            drop((a, b));
            let mut reopened = open();
            let grant = reopened.decision(id).unwrap();
            assert_eq!(grant.outcome, Outcome::Member);
            assert_eq!(grant.request, shown.request);
            assert_eq!(grant.human, *p.human.id().as_bytes());
            assert_eq!(grant.client, *p.client.id().as_bytes());
            assert!(item.decide(p, db, &mut reopened, Approve(shown)).is_err());
            assert!(db.rows.is_empty());
        });
    }
}

#[test]
fn simultaneous_approval_commits_once() {
    with_store(|p, db, open| {
        let (item, id) = review(p, db);
        let gate = Barrier::new(2);
        let worker = |mut ledger: Ledger| {
            let shown = item.preview(p, db, &ledger);
            gate.wait();
            item.decide(p, db, &mut ledger, Approve(shown.unwrap()))
                .is_ok()
        };
        let (a, b) = (open(), open());
        std::thread::scope(|s| {
            let first = s.spawn(|| worker(a));
            let second = worker(b);
            assert_ne!(first.join().unwrap(), second);
        });
        assert_eq!(open().decision(id).unwrap().outcome, Outcome::Member);
    });
}
