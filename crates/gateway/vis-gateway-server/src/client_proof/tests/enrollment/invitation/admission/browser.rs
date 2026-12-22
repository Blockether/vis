//! Pipes control the QR rehearsal. The ignored browser test joins via loopback.
mod guest;
mod owner;
mod preview;
mod process;
mod reconnect;
mod transport;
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
#[ignore = "requires browser_join WASM, Companion dependencies, Chromium, WebKit, cc and VIS_JAIL_TEST_RESOURCES"]
fn companion_private_gateway() {
    let transport = transport::Transport::bind();
    use std::{
        os::{fd::OwnedFd, unix::net::UnixStream},
        time::Duration,
    };
    let (mut input, stdin) = UnixStream::pair().unwrap();
    let (output, stdout) = UnixStream::pair().unwrap();
    let timeout = Some(Duration::from_secs(60));
    input.set_write_timeout(timeout).unwrap();
    output.set_read_timeout(timeout).unwrap();
    let child = process::Guard(
        Command::new("node")
            .current_dir(workspace())
            .arg("apps/vis-companion/scripts/browser-gateway.mjs")
            .stdin(Stdio::from(OwnedFd::from(stdin)))
            .stdout(Stdio::from(OwnedFd::from(stdout)))
            .spawn()
            .unwrap(),
    );
    writeln!(input, "{}", json!(transport.origin())).unwrap();
    let mut lines = BufReader::new(output).lines();
    let mut receive = || lines.next().unwrap().unwrap();
    for _engine in 0..2 {
        let alice = owner::activate(&transport, &mut input);
        let owner = alice.registration.target.human;
        with_store_dir(owner, |p, db, open, admission_dir, anchor| {
            let gateway = p.gateway;
            let mut first = None;
            let mut approved = None;
            let mut previous_qr = String::new();
            let mut replacement = None;
            for case in [
                "disconnect",
                "bad-proof",
                "bad-profile",
                "bad-receipt",
                "lost-reply",
                "decline",
                "approve",
                "new-pair",
                "old-approval",
                "guest",
            ] {
                let interactive = matches!(case, "approve" | "decline");
                let owner_ticket = transport::ticket();
                let scan_ticket = transport::ticket();
                let decision_ticket = transport::ticket();
                let role = if case == "guest" {
                    Role::Guest
                } else {
                    Role::Member
                };
                let issue = || Offer::issue(gateway, db, None, Surface::Browser, role).unwrap();
                let (offer, slot) = if interactive {
                    writeln!(input, "{}", json!(owner_ticket)).unwrap();
                    transport.post(&owner_ticket, |body| {
                        assert_eq!(body, br#"{"invite":"member"}"#);
                        let (offer, slot) = issue();
                        let (_, expires_at) = slot.browser_window().unwrap();
                        let modules: Vec<_> = qrcode::QrCode::new(slot.link().unwrap().as_bytes())
                            .unwrap().into_colors().into_iter()
                            .map(|c| c == qrcode::Color::Dark).collect();
                        ((offer, slot), Some(json!({"modules":modules,"expiresAt":expires_at,"next":scan_ticket})))
                    })
                } else {
                    issue()
                };
                let (epoch, expiry) = slot.browser_window().unwrap();
                let link = slot.link().unwrap();
                let id = sha256(link.as_bytes());
                let modules: Vec<_> = qrcode::QrCode::new(link.as_bytes())
                    .unwrap()
                    .into_colors()
                    .into_iter()
                    .map(|c| c == qrcode::Color::Dark)
                    .collect();
                let start = transport::ticket();
                let next = transport::ticket();
                writeln!(
                    input,
                    "{}",
                    json!([
                        case,
                        gateway.id().as_bytes(),
                        epoch,
                        expiry,
                        link,
                        if interactive { Vec::new() } else { modules },
                        start
                    ])
                )
                .unwrap();
                let (challenge, keys, evidence) = transport.post(&start, |body| {
                    let (scan, human, client, nonce): (String, String, String, [u8; 32]) =
                        serde_json::from_slice(body).unwrap();
                    let keys = [sha256(human.as_bytes()), sha256(client.as_bytes())];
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
                    let doc = std::str::from_utf8(challenge.document().unwrap()).unwrap();
                    let reply = (case != "disconnect").then(|| json!([doc, next]));
                    ((challenge, keys, [human, client]), reply)
                });
                let original = first.get_or_insert(keys);
                if matches!(case, "new-pair" | "guest") {
                    assert_ne!(original[0], keys[0]);
                    assert_ne!(original[1], keys[1]);
                    replacement = Some(keys);
                } else if case == "old-approval" {
                    assert_eq!(replacement, Some(keys));
                } else {
                    assert_eq!(*original, keys);
                }
                if case == "disconnect" {
                    assert_eq!(receive(), "null");
                    assert!(open().decision(id).is_err());
                    continue;
                }
                let result = transport.post(&next, |body| {
                    let (h, c, name, signature): (String, String, Option<String>, String) =
                        serde_json::from_slice(body).unwrap();
                    let result = challenge
                        .submit(gateway, db, h.as_bytes(), c.as_bytes())
                        .and_then(|(pair, applicant, receipt)| {
                            if signature.len() > 65536
                                || name
                                    .as_deref()
                                    .is_some_and(|s| !preview::display_allowed(s))
                            {
                                return Err(Invalid);
                            }
                            vis_crypto::genesis::profile::View {
                                id: receipt,
                                revision: 1,
                                name: name.as_deref(),
                            }
                            .verify(
                                pair.parties(gateway).human,
                                db,
                                signature.as_bytes(),
                            )?;
                            Ok((pair, applicant, receipt, name, signature))
                        });
                    let reply = match &result {
                        Err(_) => Some(json!(null)),
                        Ok(_) if case == "lost-reply" => None,
                        Ok((_, _, receipt, _, _)) => {
                            let mut sent = *receipt;
                            if case == "bad-receipt" {
                                sent[0] ^= 1;
                            }
                            Some(json!(sent))
                        }
                    };
                    (result, reply)
                });
                if matches!(case, "bad-proof" | "bad-profile") {
                    assert!(result.is_err());
                    assert_eq!(receive(), "null");
                    continue;
                }
                let (pair, applicant, receipt, display_name, signature) = result.unwrap();
                assert_eq!(
                    display_name.as_deref(),
                    (case == "approve").then_some("Bob")
                );
                let qr = if interactive {
                    String::new()
                } else {
                    receive()
                };
                assert!(open().decision(id).is_err());
                assert!(db.rows.is_empty());
                if matches!(case, "bad-receipt" | "lost-reply") {
                    assert_eq!(qr, "null");
                    continue;
                }
                let parties = pair.parties(gateway);
                let mut ledger = open();
                let (qr, review, shown) = if interactive {
                    transport.post(&scan_ticket, |body| {
                        let qr: String = serde_json::from_slice(body).unwrap();
                        let review = offer.scan(applicant, &qr, db).unwrap();
                        let shown = review.preview(&parties, db, &ledger).unwrap();
                        assert_eq!(shown.role, Role::Member);
                        assert_eq!(shown.target.surface, Surface::Browser);
                        let reply = json!({"human":shown.target.human.as_bytes(),"client":shown.target.client.as_bytes(),
                            "name":display_name,"request":shown.request,"role":"Member","surface":"Browser","next":decision_ticket});
                        ((qr, review, shown), Some(reply))
                    })
                } else {
                    let qr: String = serde_json::from_str(&qr).unwrap();
                    if case == "new-pair" {
                        assert!(approved.is_some());
                        assert_ne!(qr, previous_qr);
                        assert!(offer.scan(applicant, &previous_qr, db).is_err());
                        assert!(open().decision(id).is_err());
                        continue;
                    }
                    let review = offer.scan(applicant, &qr, db).unwrap();
                    let shown = review.preview(&parties, db, &ledger).unwrap();
                    (qr, review, shown)
                };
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
                } else if case == "guest" {
                    assert_eq!(shown.role, Role::Guest);
                    (Approve(shown), Outcome::Guest)
                } else {
                    (Decline(shown), Outcome::Declined)
                };
                if interactive {
                    assert!(ledger.decision(id).is_err());
                    transport.post(&decision_ticket, |body| {
                        let (request, allow): (Head, bool) = serde_json::from_slice(body).unwrap();
                        assert_eq!(request, shown.request);
                        assert_eq!(allow, case == "approve");
                        let decision = if allow {
                            Approve(shown)
                        } else {
                            Decline(shown)
                        };
                        review.decide(&parties, db, &mut ledger, decision).unwrap();
                        ((), Some(json!(true)))
                    });
                } else {
                    review.decide(&parties, db, &mut ledger, choice).unwrap();
                }
                assert!(
                    review
                        .decide(&parties, db, &mut ledger, Approve(shown))
                        .is_err()
                );
                drop(ledger);
                let saved = open().decision(id).unwrap();
                assert_eq!(saved.outcome, expected);
                assert_eq!(saved.request, receipt);
                let reopened = open();
                let registration = reopened.registration(saved.client).unwrap();
                if expected == Outcome::Guest {
                    assert_eq!(registration.unwrap().0, saved);
                    guest::exercise(
                        &review,
                        &reopened,
                        evidence,
                        &alice.registration,
                        &transport,
                        &mut input,
                    );
                } else if expected == Outcome::Member {
                    let seal = *anchor.0.lock().unwrap();
                    let input = std::cell::RefCell::new(&mut input);
                    reconnect::exercise(
                        &review,
                        &reopened,
                        &parties,
                        process::Restart {
                            admission: admission_dir.canonicalize().unwrap(),
                            seal,
                            evidence,
                            member: saved.human,
                            display_name,
                            signature,
                            owner: alice.evidence.clone(),
                        },
                        (&transport, &alice.registration),
                        |doc, key, owner| {
                            writeln!(
                                input.borrow_mut(),
                                "{}",
                                json!([std::str::from_utf8(doc).unwrap(), key, owner])
                            )
                            .unwrap();
                            assert_eq!(receive(), "true");
                        },
                        |doc, verify| {
                            let key = transport::ticket();
                            writeln!(
                                input.borrow_mut(),
                                "{}",
                                json!([std::str::from_utf8(doc).unwrap(), key])
                            )
                            .unwrap();
                            transport.post(&key, |body| {
                                verify(body);
                                ((), Some(json!(true)))
                            })
                        },
                    );
                    let (decision, pins) = registration.unwrap();
                    assert_eq!(decision, saved);
                    use vis_store_sqlite::admission::{Purpose, Surface as StoredSurface};
                    let expected = shown.target.check(&parties, db).unwrap();
                    assert_eq!(pins.surface, StoredSurface::Browser);
                    assert_eq!(pins.purpose, Purpose::Interactive);
                    assert_eq!(pins.gateway_epoch, expected.gateway_epoch);
                    assert_eq!(pins.human_epoch, expected.human_epoch);
                    assert_eq!(pins.client_epoch, expected.client_epoch);
                    assert_eq!(pins.client_head, expected.client_head);
                    assert!(
                        pins.components.into_iter().eq(expected
                            .components
                            .into_iter()
                            .map(|(key, owner)| (key, *owner.as_bytes())))
                    );
                    assert!(
                        review
                            .decide(&parties, db, &mut open(), Approve(shown))
                            .is_err()
                    );
                } else {
                    assert!(registration.is_none());
                }
                assert!(db.rows.is_empty());
            }
        });
    }
    drop(input);
    child.finish();
}
