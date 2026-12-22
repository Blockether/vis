//! Disposable two-person rehearsal. Only test fixtures cross the child pipes.
use super::*;
use crate::client_proof::invitation::{
    Invitation,
    admission::Prompt,
    browser::{Candidates, Challenge},
};
use serde_json::Value;
use vis_crypto::genesis::profile::View;

#[derive(serde::Deserialize)]
#[serde(rename_all = "lowercase")]
enum Action {
    Invite(Option<String>, Option<String>),
    Read(String, Label, Label),
    Cancel,
    Begin(String, String, String, [u8; 32]),
    Apply(String, String, Option<String>, String),
    Scan(String),
    Approve(Head),
    Decline(Head),
}

// Only the rehearsal uses the fixture seeds from fixture() and with_store().
#[derive(serde::Serialize, serde::Deserialize)]
#[serde(deny_unknown_fields)]
struct Label {
    name: Option<String>,
    proof: String,
}

impl Label {
    fn sign(
        name: Option<String>,
        id: Head,
        subject: &History,
        seed: u8,
        db: &Host,
    ) -> Result<Self, Invalid> {
        if name.as_deref().is_some_and(|s| !display_allowed(s)) {
            return Err(Invalid);
        }
        let view = View {
            id,
            revision: 1,
            name: name.as_deref(),
        };
        let proof = view.sign(subject, db, &pair(seed))?;
        Ok(Self {
            name,
            proof: String::from_utf8(proof).map_err(|_| Invalid)?,
        })
    }

    fn verify(&self, id: Head, subject: &History, db: &Host) -> Result<(), Invalid> {
        if self.proof.len() > 65536 || self.name.as_deref().is_some_and(|s| !display_allowed(s)) {
            return Err(Invalid);
        }
        View {
            id,
            revision: 1,
            name: self.name.as_deref(),
        }
        .verify(subject, db, self.proof.as_bytes())?;
        Ok(())
    }
}

fn owner(db: &Host) -> Result<History, Invalid> {
    let person = history(Kind::Human, 7, 8);
    if db.current_owner()? != person.id() {
        return Err(Invalid);
    }
    Ok(person)
}

enum Phase {
    Idle,
    Offered(Offer, Invitation),
    Checked(Offer, Invitation),
    Issued(Offer, Challenge),
    Submitted(Offer, Candidates, Applicant, Option<String>),
    Shown(Review, Candidates, Prompt),
}

pub(super) fn display_allowed(name: &str) -> bool {
    // Use general categories, not Alphabetic (which includes combining marks).
    let visible = vis_schema::FindRegex::new(r"[\p{L}\p{N}]", true).is_some_and(|pattern| {
        pattern.find_iter(name).iter().any(|range| {
            !matches!(
                &name[range.clone()],
                "\u{115f}" | "\u{1160}" | "\u{3164}" | "\u{ffa0}"
            )
        })
    });
    visible && name.len() <= 256 && name.trim() == name && !name.chars().any(|c| {
        c.is_control() || matches!(c, '\u{061c}' | '\u{200e}'..='\u{200f}' | '\u{2028}'..='\u{202e}' | '\u{2066}'..='\u{2069}')
    })
}

#[test]
fn applicant_name_rejects_direction_overrides() {
    assert!(display_allowed("يوسف"));
    for blank in ["\u{200b}", "\u{2800}", "\u{0301}", "\u{0345}", "\u{3164}"] {
        assert!(!display_allowed(blank));
    }
    for mark in ['\u{061c}', '\u{200f}', '\u{202e}', '\u{2066}'] {
        assert!(!display_allowed(&format!("Bo{mark}b")));
    }
}

// Consume each phase even on failure. Only a fresh invitation can restart it.
fn step(
    phase: Phase,
    action: Action,
    gateway: &History,
    db: &Host,
    ledger: &mut Ledger,
) -> Result<(Phase, Value), Invalid> {
    match (phase, action) {
        (_, Action::Cancel) => Ok((Phase::Idle, json!(true))),
        (_, Action::Invite(person, machine)) => {
            let (offer, slot) = Offer::issue(gateway, db, None, Surface::Browser, Role::Member)?;
            let (epoch, expiry) = slot.browser_window()?;
            let link = slot.link()?;
            let id = sha256(link.as_bytes());
            let inviter = Label::sign(person, id, &owner(db)?, 7, db)?;
            let studio = Label::sign(machine, id, gateway, 1, db)?;
            let modules: Vec<_> = qrcode::QrCode::new(link.as_bytes())
                .map_err(|_| Invalid)?
                .into_colors()
                .into_iter()
                .map(|c| c == qrcode::Color::Dark)
                .collect();
            let reply = json!({"id": gateway.id().as_bytes(), "epoch":epoch, "expiry":expiry,
                "link":link, "modules":modules, "labels":[inviter,studio]});
            Ok((Phase::Offered(offer, slot), reply))
        }
        (Phase::Offered(offer, slot), Action::Read(scan, inviter, studio)) => {
            slot.browser_window()?;
            if scan != slot.link()? || db.gateway() != gateway.id() {
                return Err(Invalid);
            }
            let id = sha256(scan.as_bytes());
            inviter.verify(id, &owner(db)?, db)?;
            studio.verify(id, gateway, db)?;
            // Recheck both clocks after the signatures, before releasing names.
            slot.browser_window()?;
            let reply = json!({"person":inviter.name,"machine":studio.name});
            Ok((Phase::Checked(offer, slot), reply))
        }
        (Phase::Checked(offer, slot), Action::Begin(scan, h, c, nonce)) => {
            let challenge = slot.browser(gateway, db, &scan, h.as_bytes(), c.as_bytes(), nonce)?;
            let document = std::str::from_utf8(challenge.document()?).map_err(|_| Invalid)?;
            let reply = json!(document);
            Ok((Phase::Issued(offer, challenge), reply))
        }
        (Phase::Issued(offer, challenge), Action::Apply(h, c, name, signature)) => {
            if signature.len() > 65536 || name.as_deref().is_some_and(|s| !display_allowed(s)) {
                return Err(Invalid);
            }
            let (pair, applicant, receipt) =
                challenge.submit(gateway, db, h.as_bytes(), c.as_bytes())?;
            // The request hashes the challenge and both proofs. A signed
            // empty view prevents dropping a name in transit.
            View {
                id: receipt,
                revision: 1,
                name: name.as_deref(),
            }
            .verify(pair.parties(gateway).human, db, signature.as_bytes())?;
            Ok((
                Phase::Submitted(offer, pair, applicant, name),
                json!(receipt),
            ))
        }
        (Phase::Submitted(offer, pair, applicant, name), Action::Scan(qr)) => {
            let review = offer.scan(applicant, &qr, db)?;
            let shown = review.preview(&pair.parties(gateway), db, ledger)?;
            let target = shown.target;
            let reply = json!({"name":name,"human":target.human.as_bytes(),"client":target.client.as_bytes(),
                "gateway":target.gateway.as_bytes(),"request":shown.request});
            Ok((Phase::Shown(review, pair, shown), reply))
        }
        (Phase::Shown(review, pair, shown), choice) => {
            let (decision, result) = match choice {
                Action::Approve(request) if request == shown.request => {
                    (Approve(shown), "Approved")
                }
                Action::Decline(request) if request == shown.request => {
                    (Decline(shown), "Declined")
                }
                _ => return Err(Invalid),
            };
            review.decide(&pair.parties(gateway), db, ledger, decision)?;
            Ok((Phase::Idle, json!(result)))
        }
        _ => Err(Invalid),
    }
}

#[test]
#[ignore = "npm run dev:enrollment"]
fn companion_enrollment_preview() -> std::io::Result<()> {
    if std::env::var_os("VIS_ENROLLMENT_PREVIEW").is_none() {
        return Ok(());
    }
    let mut child = Command::new("node")
        .current_dir(workspace())
        .arg("apps/vis-companion/scripts/enrollment-window.mjs")
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()?;
    let mut input = child.stdin.take().unwrap();
    let lines = BufReader::new(child.stdout.take().unwrap()).lines();
    let mut broken = false;
    with_store(|p, db, open| {
        let mut ledger = open();
        let mut phase = Phase::Idle;
        for line in lines {
            let Some(action) = line
                .ok()
                .and_then(|frame| serde_json::from_str(&frame).ok())
            else {
                broken = true;
                let _ = child.kill();
                break;
            };
            let (next, reply) = step(phase, action, p.gateway, db, &mut ledger)
                .unwrap_or((Phase::Idle, Value::Null));
            phase = next;
            assert!(db.rows.is_empty());
            if writeln!(input, "{reply}").is_err() {
                break;
            }
        }
    });
    drop(input);
    if !child.wait()?.success() || broken {
        return Err(std::io::Error::other("Enrollment preview interrupted"));
    }
    Ok(())
}
