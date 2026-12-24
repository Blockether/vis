//! PRODUCTION CODE. A thief holds the key of a delegated device and attacks the
//! current `Grant`, `ChainPolicy` and status checks of `vis-crypto`. Only the
//! caller that connects them to a network is missing.
//! Do not remove these tests as dead code. Federation (FED-03) relies on these
//! limits, and its integration tests must refuse each attack that
//! `fixtures/federation_negative.json` lists under `stolen_key`.
//! The pairing of two gateways is only a model: see `federation_pairing.rs`.
//!
//! The thief signs its own bytes, so a refusal comes from the verifier and not
//! from `Grant::issue`. The root key and the gateway keys are not stolen.
use super::{READ, Right, WRITE, grant, party};
use base64ct::{Base64UrlUnpadded as Url, Encoding};
use ed25519_dalek::Signer as _;
use serde_json::Value;
use vis_crypto::{
    delegation::{ChainPolicy, Checked, Grant, Status},
    genesis::Kind,
    jws::{Context, Purpose, SigningPair},
};

/// Sign any terms as a child of `parent`, without the checks of `Grant::issue`.
fn forge(terms: Grant<'_>, keys: &SigningPair, parent: &Checked<'_>) -> Vec<u8> {
    let loose = terms.issue(keys, 10, None).unwrap();
    let envelope: Value = serde_json::from_slice(&loose).unwrap();
    let body = Url::decode_vec(envelope["payload"].as_str().unwrap()).unwrap();
    let mut body: Value = serde_json::from_slice(&body).unwrap();
    body["parent"] = Url::encode_string(parent.id()).into();
    let context = Context {
        signer: terms.issuer.id(),
        epoch: 0,
        purpose: Purpose::Delegation,
    };
    keys.sign(context, &serde_json::to_vec(&body).unwrap())
        .unwrap()
}

/// Keep the headers of a genuine envelope, with the `kid` of the victim, and sign
/// them with the two seeds of `party(n, _)`. The refusal then comes from the
/// signature check and not from the header check.
fn sign_as_victim(genuine: &[u8], n: u8) -> Vec<u8> {
    let mut envelope: Value = serde_json::from_slice(genuine).unwrap();
    let payload = envelope["payload"].as_str().unwrap().to_owned();
    for entry in envelope["signatures"].as_array_mut().unwrap() {
        let header = entry["protected"].as_str().unwrap();
        let text = format!("{header}.{payload}");
        let names = Url::decode_vec(header).unwrap();
        let names: Value = serde_json::from_slice(&names).unwrap();
        let signature = if names["alg"] == "Ed25519" {
            let key = ed25519_dalek::SigningKey::from_bytes(&[n + 1; 32]);
            let signature: ed25519_dalek::Signature = key.try_sign(text.as_bytes()).unwrap();
            signature.to_bytes().to_vec()
        } else {
            let key = ml_dsa::SigningKey::<ml_dsa::MlDsa65>::from_seed(&[n; 32].into());
            key.try_sign(text.as_bytes()).unwrap().encode().to_vec()
        };
        entry["signature"] = Url::encode_string(&signature).into();
    }
    serde_json::to_vec(&envelope).unwrap()
}

#[test]
fn stolen_key_cannot_exceed_its_grant() {
    let (root, root_keys) = party(1, Kind::Human);
    let (device, stolen) = party(5, Kind::Device);
    let (thief, _) = party(9, Kind::Client);
    let (gateway, _) = party(13, Kind::Gateway);
    let (other, _) = party(17, Kind::Gateway);
    let policy = ChainPolicy {
        root: &root,
        gateway: &gateway,
        max_depth: 2,
    };
    let first = grant(&root, &device, &gateway);
    let first_wire = first.issue(&root_keys, 10, None).unwrap();
    let parent = first.verify(&first_wire, 10, None).unwrap();
    let child = Grant {
        nonce: [2; 32],
        depth: 1,
        rights: &[READ],
        ..grant(&device, &thief, &gateway)
    };

    // Control: the same forged bytes pass while they stay inside the grant.
    // Theft is not revocation, so this is what the thief can really do.
    let wire = forge(child, &stolen, &parent);
    let path = [(first, first_wire.as_slice()), (child, wire.as_slice())];
    let chain = policy.verify(&thief, 49, &path).unwrap();
    let local = [READ, WRITE];
    assert!(chain.covers(49, READ, &local));
    assert!(!chain.covers(49, WRITE, &local));
    assert!(!chain.covers(49, READ, &[WRITE]), "local ceiling ignored");
    assert!(!chain.covers(50, READ, &local));
    assert!(policy.verify(&thief, 50, &path).is_err());

    let attacks = [
        (
            "other_resource",
            Grant {
                rights: &[Right {
                    resource: [2; 32],
                    ..READ
                }],
                ..child
            },
        ),
        (
            "other_action",
            Grant {
                rights: &[Right {
                    action: "delete",
                    ..READ
                }],
                ..child
            },
        ),
        (
            "right_not_delegable",
            Grant {
                depth: 0,
                rights: &[WRITE],
                ..child
            },
        ),
        ("same_depth", Grant { depth: 2, ..child }),
        (
            "longer_life",
            Grant {
                expires_at: 51,
                ..child
            },
        ),
        (
            "earlier_start",
            Grant {
                issued_at: 9,
                ..child
            },
        ),
        (
            "other_gateway",
            Grant {
                audience: &other,
                ..child
            },
        ),
    ];
    let mut names = Vec::new();
    for (name, terms) in attacks {
        let wire = forge(terms, &stolen, &parent);
        let path = [(first, first_wire.as_slice()), (terms, wire.as_slice())];
        assert!(policy.verify(&thief, 10, &path).is_err(), "{name}");
        names.push(name);
    }

    // The stolen key acts as its own root.
    let alone = child.issue(&stolen, 10, None).unwrap();
    child.verify(&alone, 10, None).unwrap();
    assert!(policy.verify(&thief, 10, &[(child, &alone)]).is_err());
    names.push("own_root");

    // The stolen key signs in the name of the real root.
    let direct = grant(&root, &thief, &gateway);
    let genuine = direct.issue(&root_keys, 10, None).unwrap();
    let envelope: Value = serde_json::from_slice(&genuine).unwrap();
    let body = Url::decode_vec(envelope["payload"].as_str().unwrap()).unwrap();
    let context = Context {
        signer: root.id(),
        epoch: 0,
        purpose: Purpose::Delegation,
    };
    policy.verify(&thief, 10, &[(direct, &genuine)]).unwrap();
    let wire = stolen.sign(context, &body).unwrap();
    assert!(policy.verify(&thief, 10, &[(direct, &wire)]).is_err());
    // Control: the key of the root gives a valid envelope in the same way.
    let control = sign_as_victim(&genuine, 1);
    policy.verify(&thief, 10, &[(direct, &control)]).unwrap();
    let wire = sign_as_victim(&genuine, 5);
    assert!(policy.verify(&thief, 10, &[(direct, &wire)]).is_err());
    names.push("root_impersonation");
    assert_recorded("grant", &names);
}

#[test]
fn stolen_key_cannot_answer_for_the_gateway_or_undo_a_revocation() {
    let (root, root_keys) = party(1, Kind::Human);
    let (device, stolen) = party(5, Kind::Device);
    let (gateway, gateway_keys) = party(13, Kind::Gateway);
    let first = grant(&root, &device, &gateway);
    let wire = first.issue(&root_keys, 10, None).unwrap();
    let checked = first.verify(&wire, 10, None).unwrap();
    let live = |challenge, observed_at| Status::Live {
        challenge: [challenge; 32],
        observed_at,
    };
    let (context, body) = checked.live_document([7; 32], 20).unwrap();
    let genuine = gateway_keys.sign(context, &body).unwrap();
    checked.verify_status(live(7, 20), &genuine).unwrap();

    let forged = stolen.sign(context, &body).unwrap();
    assert!(checked.verify_status(live(7, 20), &forged).is_err());
    let control = sign_as_victim(&genuine, 13);
    checked.verify_status(live(7, 20), &control).unwrap();
    let forged = sign_as_victim(&genuine, 5);
    assert!(checked.verify_status(live(7, 20), &forged).is_err());
    assert!(checked.verify_status(live(8, 20), &genuine).is_err());
    assert!(checked.verify_status(live(7, 21), &genuine).is_err());
    assert!(checked.sign_revocation(&stolen).is_err());

    let revoked = checked.sign_revocation(&root_keys).unwrap();
    checked.verify_status(Status::Revoked, &revoked).unwrap();
    let forged = sign_as_victim(&revoked, 5);
    assert!(checked.verify_status(Status::Revoked, &forged).is_err());
    assert!(checked.verify_status(live(7, 20), &revoked).is_err());
    assert!(checked.verify_status(Status::Revoked, &genuine).is_err());
    assert_recorded(
        "status",
        &[
            "forged_live_answer",
            "replayed_challenge",
            "changed_time",
            "forged_revocation",
            "revocation_as_live_answer",
            "live_answer_as_revocation",
        ],
    );

    // A chain does not know about revocation. The caller must check each link;
    // FED-03 needs its own test for this.
    let policy = ChainPolicy {
        root: &root,
        gateway: &gateway,
        max_depth: 2,
    };
    let chain = policy.verify(&device, 20, &[(first, &wire)]).unwrap();
    assert!(chain.covers(20, READ, &[READ]));
    assert_eq!(chain.links()[0].id(), checked.id());
}

/// The list for the integration tests must name exactly the attacks tested here.
fn assert_recorded(layer: &str, names: &[&str]) {
    let recorded: Value =
        serde_json::from_str(include_str!("../fixtures/federation_negative.json")).unwrap();
    let listed: Vec<_> = recorded["stolen_key"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|case| case["layer"] == layer)
        .map(|case| case["attack"].as_str().unwrap())
        .collect();
    assert_eq!(listed, names);
}
