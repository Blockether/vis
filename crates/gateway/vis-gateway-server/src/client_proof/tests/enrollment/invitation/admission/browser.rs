//! Test-only framing on inherited pipes. No listener or grant to the renderer.
mod preview;
use super::*;
use serde_json::json;
use std::{
    io::{BufRead, BufReader, Write},
    process::{Command, Stdio},
};

fn workspace() -> std::path::PathBuf {
    std::env::current_dir()
        .unwrap()
        .ancestors()
        .find(|dir| dir.join("Cargo.toml").is_file() && dir.join("apps/vis-companion").is_dir())
        .unwrap()
        .to_owned()
}

#[test]
fn browser_requires_unpinned_person_and_exact_scan() {
    with_store(|p, db, _| {
        for (surface, pin) in [
            (Surface::Native, None),
            (Surface::Browser, Some(p.human.id())),
        ] {
            let (_, slot) = Offer::issue(p.gateway, db, pin, surface, Role::Member).unwrap();
            assert!(slot.browser_window().is_err());
        }
        let (_, slot) = Offer::issue(p.gateway, db, None, Surface::Browser, Role::Member).unwrap();
        assert!(
            slot.browser(p.gateway, db, "wrong", &[], &[], [1; 32])
                .is_err()
        );
    });
}

#[test]
#[ignore = "requires browser_join WASM, Companion dependencies, Chromium and WebKit"]
fn companion_private_gateway() {
    let mut child = Command::new("node")
        .current_dir(workspace())
        .arg("apps/vis-companion/scripts/browser-gateway.mjs")
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()
        .unwrap();
    let mut input = child.stdin.take().unwrap();
    let mut lines = BufReader::new(child.stdout.take().unwrap()).lines();
    let mut receive = || lines.next().unwrap().unwrap();
    for _engine in 0..2 {
        with_store(|p, db, open| {
            let gateway = p.gateway;
            let mut first = None;
            let mut approved = None;
            let mut previous_qr = String::new();
            let mut replacement = None;
            for case in [
                "disconnect",
                "bad-proof",
                "bad-receipt",
                "lost-reply",
                "decline",
                "approve",
                "new-pair",
                "old-approval",
            ] {
                let (offer, slot) =
                    Offer::issue(gateway, db, None, Surface::Browser, Role::Member).unwrap();
                let (epoch, expiry) = slot.browser_window().unwrap();
                let link = slot.link().unwrap();
                let id = sha256(link.as_bytes());
                let modules: Vec<_> = qrcode::QrCode::new(link.as_bytes())
                    .unwrap()
                    .into_colors()
                    .into_iter()
                    .map(|c| c == qrcode::Color::Dark)
                    .collect();
                writeln!(
                    input,
                    "{}",
                    json!([case, gateway.id().as_bytes(), epoch, expiry, link, modules])
                )
                .unwrap();
                let (scan, human, client, nonce): (String, String, String, [u8; 32]) =
                    serde_json::from_str(&receive()).unwrap();
                let keys = [sha256(human.as_bytes()), sha256(client.as_bytes())];
                let original = first.get_or_insert(keys);
                if case == "new-pair" {
                    assert_ne!(original[0], keys[0]);
                    assert_ne!(original[1], keys[1]);
                    replacement = Some(keys);
                } else if case == "old-approval" {
                    assert_eq!(replacement, Some(keys));
                } else {
                    assert_eq!(*original, keys);
                }
                let challenge = slot
                    .browser(
                        gateway,
                        db,
                        &scan,
                        human.as_bytes(),
                        client.as_bytes(),
                        nonce,
                    )
                    .unwrap();
                writeln!(
                    input,
                    "{}",
                    json!(std::str::from_utf8(challenge.document().unwrap()).unwrap())
                )
                .unwrap();
                if case == "disconnect" {
                    assert_eq!(receive(), "null");
                    continue;
                }
                let (h, c): (String, String) = serde_json::from_str(&receive()).unwrap();
                let result = challenge.submit(gateway, db, h.as_bytes(), c.as_bytes());
                if case == "bad-proof" {
                    assert!(result.is_err());
                    writeln!(input, "null").unwrap();
                    assert_eq!(receive(), "null");
                    continue;
                }
                let (pair, applicant, mut receipt) = result.unwrap();
                if case == "bad-receipt" {
                    receipt[0] ^= 1;
                }
                writeln!(input, "{}", json!(receipt)).unwrap();
                let qr = receive();
                assert!(open().decision(id).is_err());
                assert!(db.rows.is_empty());
                if matches!(case, "bad-receipt" | "lost-reply") {
                    assert_eq!(qr, "null");
                    continue;
                }
                let qr: String = serde_json::from_str(&qr).unwrap();
                if case == "new-pair" {
                    assert!(approved.is_some());
                    assert_ne!(qr, previous_qr);
                    assert!(offer.scan(applicant, &previous_qr, db).is_err());
                    assert!(open().decision(id).is_err());
                    continue;
                }
                let review = offer.scan(applicant, &qr, db).unwrap();
                let parties = pair.parties(gateway);
                let mut ledger = open();
                let shown = review.preview(&parties, db, &ledger).unwrap();
                assert_eq!(shown.target.surface, Surface::Browser);
                if case == "old-approval" {
                    let old = approved.unwrap();
                    assert!(
                        review
                            .decide(&parties, db, &mut ledger, Approve(old))
                            .is_err()
                    );
                    assert!(ledger.decision(id).is_err());
                }
                let (choice, expected) = if case == "approve" {
                    approved = Some(shown);
                    previous_qr = qr;
                    (Approve(shown), Outcome::Member)
                } else {
                    (Decline(shown), Outcome::Declined)
                };
                review.decide(&parties, db, &mut ledger, choice).unwrap();
                assert!(
                    review
                        .decide(&parties, db, &mut ledger, Approve(shown))
                        .is_err()
                );
                drop(ledger);
                let saved = open().decision(id).unwrap();
                assert_eq!(saved.outcome, expected);
                assert_eq!(saved.request, receipt);
                assert!(db.rows.is_empty());
            }
        });
    }
    drop(input);
    assert!(child.wait().unwrap().success());
}
