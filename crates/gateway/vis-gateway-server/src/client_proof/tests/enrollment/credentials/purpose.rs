use super::*;
use crate::client_proof::authority::Authority;
use ClientPurpose::{Automation, Interactive, Service};

fn assert_terms(document: &[u8], phase: &str, expected: &str) {
    let body: serde_json::Value = serde_json::from_slice(document).unwrap();
    assert_eq!(body[phase]["client_purpose"], expected);
    assert_eq!(body[phase]["surface"], "native");
}

#[test]
fn neither_signer_can_substitute_another_purpose() {
    let gateway = history(Kind::Gateway, 1, 2);
    let human = history(Kind::Human, 3, 4);
    let keys = history(Kind::Client, 5, 6);
    let p = Parties {
        gateway: &gateway,
        human: &human,
        client: &keys,
    };
    let t = target(&p, Surface::Native);
    let mut registry = host(&gateway);
    for change_human in [true, false] {
        let pending = Enrollment::issue(t, [5; 32], &p, &registry).unwrap();
        let original = pending.document().unwrap();
        let altered = std::str::from_utf8(original).unwrap().replace(
            r#""client_purpose":"interactive""#,
            r#""client_purpose":"automation""#,
        );
        assert_ne!(original, altered.as_bytes());
        let sign_one = |signer, seed, purpose, changed| {
            pair(seed)
                .sign(
                    Context {
                        signer,
                        epoch: 0,
                        purpose,
                    },
                    if changed {
                        altered.as_bytes()
                    } else {
                        original
                    },
                )
                .unwrap()
        };
        let consent = sign_one(t.human, 3, Purpose::ClientEnrollment, change_human);
        let proof = sign_one(t.client, 5, Purpose::ClientProof, !change_human);
        assert!(
            pending
                .finish(t, &p, &mut registry, &consent, &proof)
                .is_err()
        );
        assert!(registry.rows.is_empty());
    }
}

#[test]
fn one_surface_supports_independently_approved_uses() {
    let (_, dir) = crate::host::runtime::scratch::create("vis-purpose-").unwrap();
    std::fs::write(dir.join("host-slot"), empty_seal()).unwrap();
    let mut db = ledger(&dir).unwrap();
    let gateway = history(Kind::Gateway, 1, 2);
    let human = history(Kind::Human, 3, 4);
    let mut registry = host(&gateway);
    let mut clients = Vec::new();
    for (seed, client_purpose, label) in [
        (5, Interactive, "interactive"),
        (7, Automation, "automation"),
        (9, Service, "service"),
    ] {
        let keys = history(Kind::Client, seed, seed + 1);
        let p = Parties {
            gateway: &gateway,
            human: &human,
            client: &keys,
        };
        let t = Target {
            client_purpose,
            ..target(&p, Surface::Native)
        };
        let e = Enrollment::issue(t, [seed; 32], &p, &registry).unwrap();
        assert_terms(e.document().unwrap(), "enrollment", label);
        let consent = sign(&e, t.human, 3, Purpose::ClientEnrollment);
        let proof = sign(&e, t.client, seed, Purpose::ClientProof);
        e.finish(t, &p, &mut registry, &consent, &proof).unwrap();
        provision(&mut db, registry.rows.last().unwrap()).unwrap();
        let other = Target {
            client_purpose: if client_purpose == Interactive {
                Automation
            } else {
                Interactive
            },
            ..t
        };
        assert!(Enrollment::issue(other, [seed; 32], &p, &registry).is_err());
        let mut token = None;
        for refresh in [false, true] {
            let exchange = Exchange::issue(&db, t, &p, &registry, token.as_ref()).unwrap();
            let doc = exchange.document().unwrap();
            assert_terms(doc, "credential", label);
            let body: serde_json::Value = serde_json::from_slice(doc).unwrap();
            assert_eq!(body["credential"]["refresh"], refresh);
            let proof = pair(seed)
                .sign(
                    Context {
                        signer: t.client,
                        epoch: 0,
                        purpose: Purpose::ClientProof,
                    },
                    doc,
                )
                .unwrap();
            let fresh = exchange.finish(&mut db, t, &p, &registry, &proof).unwrap();
            if let Some(old) = token.replace(fresh) {
                assert!(old.validate(&db, t, &p, &registry).is_err());
            }
        }
        let token = token.unwrap();
        assert!(Exchange::issue(&db, other, &p, &registry, Some(&token)).is_err());
        assert!(token.validate(&db, other, &p, &registry).is_err());
        clients.push((keys, t, token));
    }
    let auth = Authority::new(db, registry);
    let revoked = clients
        .iter()
        .find(|(_, t, _)| t.client_purpose == Automation)
        .unwrap()
        .1;
    auth.revoke(revoked).unwrap();
    for (keys, t, token) in clients {
        let p = Parties {
            gateway: &gateway,
            human: &human,
            client: &keys,
        };
        assert_eq!(auth.resume(t, &p, token.ticket()).is_ok(), t != revoked);
    }
    drop(auth);
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn approval_without_purpose_stays_reserved_but_never_authenticates() {
    use vis_store_sqlite::credentials::Approval;
    let (_, dir) = crate::host::runtime::scratch::create("vis-prior-").unwrap();
    std::fs::write(dir.join("host-slot"), empty_seal()).unwrap();
    let mut db = ledger(&dir).unwrap();
    let gateway = history(Kind::Gateway, 1, 2);
    let human = history(Kind::Human, 3, 4);
    let keys = history(Kind::Client, 5, 6);
    let p = Parties {
        gateway: &gateway,
        human: &human,
        client: &keys,
    };
    let mut registry = host(&gateway);
    let t = approve(&mut registry, &p, 5);
    let row = registry.rows.last().unwrap();
    let mut prior = client(t).unwrap();
    prior.approval =
        vis_codec::etag::sha256(&serde_json::to_vec(&(t.human.as_bytes(), t.surface)).unwrap());
    db.provision(
        prior,
        &Approval {
            epochs: [0; 3],
            client_head: row.client_head,
            components: row
                .components
                .iter()
                .map(|(key, id)| (*key, *id.as_bytes()))
                .collect(),
        },
    )
    .unwrap();
    drop(db);
    let mut db = ledger(&dir).unwrap();
    for client_purpose in [Interactive, Automation, Service] {
        let changed = Target {
            client_purpose,
            ..t
        };
        assert!(restore_approval(&db, changed, &p, &host(&gateway)).is_err());
    }
    assert!(Exchange::issue(&db, t, &p, &registry, None).is_err());
    assert!(provision(&mut db, row).is_err());
    assert!(db.approval(prior).is_ok());
    drop(db);
    std::fs::remove_dir_all(dir).unwrap();
}
