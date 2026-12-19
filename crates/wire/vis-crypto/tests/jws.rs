use base64ct::{Base64UrlUnpadded as Url, Encoding};
use serde_json::{Value, json};
use vis_crypto::{
    Algorithm, IdentityId, Material, SecretSeed,
    jws::{Context, Purpose, SigningPair},
};

const DOC: &[u8] = br#"{"a":1}"#;
fn context() -> Context {
    Context {
        signer: IdentityId::from_genesis(DOC).unwrap(),
        epoch: 4,
        purpose: Purpose::Delegation,
    }
}
fn pair(a: u8, b: u8) -> SigningPair {
    SigningPair {
        ml: SecretSeed::import(Algorithm::MlDsa65, Material::Seed, vec![a; 32]).unwrap(),
        ed: SecretSeed::import(Algorithm::Ed25519, Material::Seed, vec![b; 32]).unwrap(),
    }
}
fn signed(keys: &SigningPair) -> Value {
    serde_json::from_slice(&keys.sign(context(), DOC).unwrap()).unwrap()
}

#[test]
fn only_objects_with_exact_fields_are_jws() {
    let keys = pair(1, 2);
    let trusted = keys.public_keys().unwrap();
    let env = signed(&keys);
    let data = &env["payload"];
    let sigs = &env["signatures"];
    let first = &sigs[0];
    let second = &sigs[1];
    for invalid in [
        json!([data, sigs]),
        json!({"payload":data,"signatures":[[first["protected"],first["signature"]],second]}),
        json!({"payload":data,"signatures":[first]}),
        json!({"payload":data,"signatures":[second]}),
        json!({"payload":data,"signatures":[first,first]}),
        json!({"payload":data,"signatures":[second,second]}),
        json!({"payload":data,"signatures":[first,second,second]}),
        json!({"payload":data,"signatures":sigs,"extra":false}),
        json!({"payload":data,"signatures":[first,{"protected":second["protected"],"signature":second["signature"],"header":{}}]}),
    ] {
        assert!(
            trusted
                .verify(context(), DOC, invalid.to_string().as_bytes())
                .is_err()
        );
    }
    for invalid in [
        format!(r#"{{"payload":{data},"payload":{data},"signatures":{sigs}}}"#),
        env.to_string()
            .replacen(r#""signature":"#, r#""signature":"","signature":"#, 1),
    ] {
        assert!(trusted.verify(context(), DOC, invalid.as_bytes()).is_err());
    }
}

#[test]
fn check_both_signatures_for_the_exact_pair_and_input() {
    let keys = pair(1, 2);
    let trusted = keys.public_keys().unwrap();
    let env = signed(&keys);
    let wire = env.to_string();
    trusted.verify(context(), DOC, wire.as_bytes()).unwrap();
    let mut reversed = env.clone();
    reversed["signatures"].as_array_mut().unwrap().reverse();
    trusted
        .verify(context(), DOC, reversed.to_string().as_bytes())
        .unwrap();
    let changed = br#"{"a":2}"#;
    let mut replaced = env.clone();
    replaced["payload"] = Url::encode_string(changed).into();
    assert!(
        trusted
            .verify(context(), changed, replaced.to_string().as_bytes())
            .is_err()
    );
    assert!(trusted.verify(context(), changed, wire.as_bytes()).is_err());
    for other in [
        Context {
            signer: IdentityId::from_genesis(br#"{"a":2}"#).unwrap(),
            ..context()
        },
        Context {
            epoch: 5,
            ..context()
        },
        Context {
            purpose: Purpose::Revocation,
            ..context()
        },
    ] {
        assert!(trusted.verify(other, DOC, wire.as_bytes()).is_err());
    }
    for (i, other) in [(0, pair(1, 8)), (1, pair(8, 2))] {
        assert!(
            other
                .public_keys()
                .unwrap()
                .verify(context(), DOC, wire.as_bytes())
                .is_err()
        );
        // Same signing key in slot i, but its partner changed.
        let mut mixed = env.clone();
        mixed["signatures"][i] = signed(&other)["signatures"][i].clone();
        assert!(
            trusted
                .verify(context(), DOC, mixed.to_string().as_bytes())
                .is_err()
        );
        let entry = &env["signatures"][i];
        let mut bytes = Url::decode_vec(entry["signature"].as_str().unwrap()).unwrap();
        bytes[0] ^= 1;
        let mut corrupted = env.clone();
        corrupted["signatures"][i]["signature"] = Url::encode_string(&bytes).into();
        assert!(
            trusted
                .verify(context(), DOC, corrupted.to_string().as_bytes())
                .is_err()
        );
        let mut downgraded = env.clone();
        downgraded["signatures"][i]["protected"] = Url::encode_string(br#"{"alg":"none"}"#).into();
        assert!(
            trusted
                .verify(context(), DOC, downgraded.to_string().as_bytes())
                .is_err()
        );
    }
}

fn fixtures() -> Value {
    serde_json::from_str(include_str!(
        "../../../../contract/fixtures/signed-documents.json"
    ))
    .unwrap()
}

#[test]
fn signed_document_bytes_match_the_contract() {
    let keys = pair(1, 2);
    let trusted = keys.public_keys().unwrap();
    let cases = fixtures();
    for row in cases["canonical"].as_array().unwrap() {
        let input = row[0].as_str().unwrap().as_bytes();
        let expected = row[1].as_str().unwrap().as_bytes();
        assert_eq!(vis_crypto::canonicalize(input).unwrap(), expected);
        assert_eq!(vis_crypto::canonicalize(expected).unwrap(), expected);
        let wire = keys.sign(context(), expected).unwrap();
        trusted.verify(context(), expected, &wire).unwrap();
        if input != expected {
            assert!(keys.sign(context(), input).is_err());
            assert!(trusted.verify(context(), input, &wire).is_err());
        }
    }
    for input in cases["invalid"].as_array().unwrap() {
        let bytes = input.as_str().unwrap().as_bytes();
        assert!(vis_crypto::canonicalize(bytes).is_err());
        assert!(keys.sign(context(), bytes).is_err());
    }
    assert!(vis_crypto::canonicalize(b"{\"a\":\"\xff\"}").is_err());
}

#[test]
fn each_signature_binds_the_document_purpose() {
    let keys = pair(1, 2);
    let trusted = keys.public_keys().unwrap();
    let cases = fixtures();
    let purposes = [
        Purpose::Genesis,
        Purpose::GenesisRecovery,
        Purpose::Rotation,
        Purpose::Recovery,
        Purpose::Delegation,
        Purpose::Revocation,
        Purpose::GrantStatus,
        Purpose::NewIdentityKey,
        Purpose::NewRecoveryKey,
        Purpose::Profile,
        Purpose::InstallationOwner,
        Purpose::ClientProof,
        Purpose::ClientEnrollment,
    ];
    assert_eq!(purposes.len(), cases["purposes"].as_array().unwrap().len());
    for (i, purpose) in purposes.into_iter().enumerate() {
        let wire = keys
            .sign(
                Context {
                    purpose,
                    ..context()
                },
                DOC,
            )
            .unwrap();
        let env: Value = serde_json::from_slice(&wire).unwrap();
        for sig in env["signatures"].as_array().unwrap() {
            let raw = Url::decode_vec(sig["protected"].as_str().unwrap()).unwrap();
            let header: Value = serde_json::from_slice(&raw).unwrap();
            assert_eq!(header["typ"], cases["purposes"][i]);
            assert_eq!(vis_crypto::canonicalize(&raw).unwrap(), raw);
        }
        for (j, other) in purposes.into_iter().enumerate() {
            assert_eq!(
                trusted
                    .verify(
                        Context {
                            purpose: other,
                            ..context()
                        },
                        DOC,
                        &wire
                    )
                    .is_ok(),
                i == j
            );
        }
    }
}

#[test]
fn reject_noncanonical_bytes_even_with_two_valid_signatures() {
    let keys = pair(1, 2);
    let trusted = keys.public_keys().unwrap();
    // Bypass the document check on the signing side only.
    for document in [DOC, br#"{"a": 1}"#, br#"{"a":1,"a":1}"#] {
        let mut env = signed(&keys);
        resign(&mut env, document);
        assert_eq!(
            trusted
                .verify(context(), document, env.to_string().as_bytes())
                .is_ok(),
            document == DOC
        );
    }
}

#[test]
fn count_all_values_and_containers() {
    let nested = |n| format!("{{\"a\":{}0{}}}", "[".repeat(n), "]".repeat(n));
    let wide = |n| format!("{{\"a\":[{}0]}}", "0,".repeat(n));
    for (good, bad) in [(nested(31), nested(32)), (wide(4093), wide(4094))] {
        assert_eq!(
            vis_crypto::canonicalize(good.as_bytes()).unwrap(),
            good.as_bytes()
        );
        assert!(vis_crypto::canonicalize(bad.as_bytes()).is_err());
    }
}

#[test]
fn bound_input_before_processing() {
    let keys = pair(1, 2);
    assert!(keys.sign(context(), b"").is_err());
    assert!(keys.sign(context(), &vec![0; 65537]).is_err());
    let doc = format!(r#"{{"a":"{}"}}"#, "a".repeat(65536 - 8)).into_bytes();
    let mut wire = keys.sign(context(), &doc).unwrap();
    let trusted = keys.public_keys().unwrap();
    trusted.verify(context(), &doc, &wire).unwrap();
    wire.resize(96 * 1024 + 1, b' ');
    assert!(trusted.verify(context(), &doc, &wire).is_err());
}

const CASES: &str = include_str!("../../../../contract/fixtures/signed-documents.json");

#[test]
fn reject_ambiguous_documents_before_signing() {
    let keys = pair(1, 2);
    let cases: Value = serde_json::from_str(CASES).unwrap();
    for input in cases["invalid"].as_array().unwrap() {
        assert!(
            keys.sign(context(), input.as_str().unwrap().as_bytes())
                .is_err(),
            "{input}"
        );
    }
    assert!(keys.sign(context(), b"{\"a\":\"\xff\"}").is_err());
}

fn resign(env: &mut Value, document: &[u8]) {
    use ml_dsa::{MlDsa65, Signer, SigningKey};

    let ml = SigningKey::<MlDsa65>::from_seed(&[1; 32].into());
    let ed = ed25519_dalek::SigningKey::from_bytes(&[2; 32]);
    let data = Url::encode_string(document);
    let input = |i: usize| {
        format!(
            "{}.{data}",
            env["signatures"][i]["protected"].as_str().unwrap()
        )
    };
    let pq = ml.sign(input(0).as_bytes());
    let classical: ed25519_dalek::Signature = ed.sign(input(1).as_bytes());
    env["payload"] = data.into();
    env["signatures"][0]["signature"] = Url::encode_string(&pq.encode()).into();
    env["signatures"][1]["signature"] = Url::encode_string(&classical.to_bytes()).into();
}

#[test]
fn genesis_id_is_bound_to_the_body_even_with_valid_signatures() {
    let keys = pair(1, 2);
    let ctx = Context {
        purpose: Purpose::Genesis,
        ..context()
    };
    let other = br#"{"a":2}"#;
    let wire = keys.sign(ctx, DOC).unwrap();
    let trusted = keys.public_keys().unwrap();
    trusted.verify(ctx, DOC, &wire).unwrap();
    // Keep both original protected headers but sign a different canonical body.
    let mut env: Value = serde_json::from_slice(&wire).unwrap();
    resign(&mut env, other);
    assert!(
        trusted
            .verify(ctx, other, env.to_string().as_bytes())
            .is_err()
    );
    assert!(keys.sign(ctx, other).is_err());
}

#[test]
fn identity_survives_new_epochs_and_profile_updates() {
    let signer = IdentityId::from_genesis(DOC).unwrap();
    // Independent SHA-256 reference over the domain, NUL and exact DOC bytes.
    assert_eq!(
        signer.as_bytes(),
        &[
            250, 54, 178, 207, 212, 80, 140, 219, 76, 222, 208, 190, 43, 252, 139, 22, 47, 142,
            112, 101, 220, 189, 90, 120, 91, 179, 199, 233, 191, 80, 243, 127
        ]
    );
    assert!(IdentityId::from_genesis(br#"{"a": 1}"#).is_err());
    assert!(IdentityId::from_genesis(br#"{"a":1,"a":1}"#).is_err());
    let other = IdentityId::from_genesis(br#"{"a":2}"#).unwrap();
    assert_ne!(other, signer);
    // Epoch authorization is supplied by the caller, not inferred from a JWS.
    let old = pair(1, 2);
    let new = pair(3, 4);
    let rotation = Context {
        signer,
        epoch: 1,
        purpose: Purpose::Rotation,
    };
    let change = br#"{"next_epoch":2}"#;
    let proof = old.sign(rotation, change).unwrap();
    old.public_keys()
        .unwrap()
        .verify(rotation, change, &proof)
        .unwrap();
    assert!(
        new.public_keys()
            .unwrap()
            .verify(rotation, change, &proof)
            .is_err()
    );
    for (epoch, keys, change) in [
        (1, &old, br#"{"profile":"A"}"#),
        (2, &new, br#"{"profile":"B"}"#),
    ] {
        let ctx = Context {
            signer,
            epoch,
            purpose: Purpose::Delegation,
        };
        let wire = keys.sign(ctx, change).unwrap();
        let trusted = keys.public_keys().unwrap();
        trusted.verify(ctx, change, &wire).unwrap();
        assert!(
            trusted
                .verify(
                    Context {
                        signer: other,
                        ..ctx
                    },
                    change,
                    &wire
                )
                .is_err()
        );
    }
}
