use base64ct::{Base64UrlUnpadded as Url, Encoding};
use serde_json::{Value, json};
use vis_crypto::{
    Algorithm, Material, SecretSeed,
    jws::{Context, Purpose, SigningPair},
};

const DOC: &[u8] = br#"{"a":1}"#;
const CTX: Context = Context {
    signer: [3; 32],
    epoch: 4,
    purpose: Purpose::Delegation,
};
fn pair(a: u8, b: u8) -> SigningPair {
    SigningPair {
        ml: SecretSeed::import(Algorithm::MlDsa65, Material::Seed, vec![a; 32]).unwrap(),
        ed: SecretSeed::import(Algorithm::Ed25519, Material::Seed, vec![b; 32]).unwrap(),
    }
}
fn signed(keys: &SigningPair) -> Value {
    serde_json::from_slice(&keys.sign(CTX, DOC).unwrap()).unwrap()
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
                .verify(CTX, DOC, invalid.to_string().as_bytes())
                .is_err()
        );
    }
    for invalid in [
        format!(r#"{{"payload":{data},"payload":{data},"signatures":{sigs}}}"#),
        env.to_string()
            .replacen(r#""signature":"#, r#""signature":"","signature":"#, 1),
    ] {
        assert!(trusted.verify(CTX, DOC, invalid.as_bytes()).is_err());
    }
}

#[test]
fn check_both_signatures_for_the_exact_pair_and_input() {
    let keys = pair(1, 2);
    let trusted = keys.public_keys().unwrap();
    let env = signed(&keys);
    let wire = env.to_string();
    trusted.verify(CTX, DOC, wire.as_bytes()).unwrap();
    let mut reversed = env.clone();
    reversed["signatures"].as_array_mut().unwrap().reverse();
    trusted
        .verify(CTX, DOC, reversed.to_string().as_bytes())
        .unwrap();
    let changed = br#"{"a":2}"#;
    let mut replaced = env.clone();
    replaced["payload"] = Url::encode_string(changed).into();
    assert!(
        trusted
            .verify(CTX, changed, replaced.to_string().as_bytes())
            .is_err()
    );
    assert!(trusted.verify(CTX, changed, wire.as_bytes()).is_err());
    for other in [
        Context {
            signer: [9; 32],
            ..CTX
        },
        Context { epoch: 5, ..CTX },
        Context {
            purpose: Purpose::Revocation,
            ..CTX
        },
    ] {
        assert!(trusted.verify(other, DOC, wire.as_bytes()).is_err());
    }
    for (i, other) in [(0, pair(1, 8)), (1, pair(8, 2))] {
        assert!(
            other
                .public_keys()
                .unwrap()
                .verify(CTX, DOC, wire.as_bytes())
                .is_err()
        );
        // Same signing key in slot i, but its partner changed.
        let mut mixed = env.clone();
        mixed["signatures"][i] = signed(&other)["signatures"][i].clone();
        assert!(
            trusted
                .verify(CTX, DOC, mixed.to_string().as_bytes())
                .is_err()
        );
        let entry = &env["signatures"][i];
        let mut bytes = Url::decode_vec(entry["signature"].as_str().unwrap()).unwrap();
        bytes[0] ^= 1;
        let mut corrupted = env.clone();
        corrupted["signatures"][i]["signature"] = Url::encode_string(&bytes).into();
        assert!(
            trusted
                .verify(CTX, DOC, corrupted.to_string().as_bytes())
                .is_err()
        );
        let mut downgraded = env.clone();
        downgraded["signatures"][i]["protected"] = Url::encode_string(br#"{"alg":"none"}"#).into();
        assert!(
            trusted
                .verify(CTX, DOC, downgraded.to_string().as_bytes())
                .is_err()
        );
    }
}

#[test]
fn bound_input_before_processing() {
    let keys = pair(1, 2);
    assert!(keys.sign(CTX, b"").is_err());
    assert!(keys.sign(CTX, &vec![0; 65537]).is_err());
    let doc = vec![0; 65536];
    let mut wire = keys.sign(CTX, &doc).unwrap();
    let trusted = keys.public_keys().unwrap();
    trusted.verify(CTX, &doc, &wire).unwrap();
    wire.resize(96 * 1024 + 1, b' ');
    assert!(trusted.verify(CTX, &doc, &wire).is_err());
}
