use serde_json::{Value, json};
use vis_crypto::{
    Algorithm, IdentityId, Material, PublicKey, SecretSeed, canonicalize,
    genesis::{Genesis, body},
    jws::{Context, Purpose, SigningPair},
};

fn pair(a: u8, b: u8) -> SigningPair {
    SigningPair {
        ml: SecretSeed::import(Algorithm::MlDsa65, Material::Seed, vec![a; 32]).unwrap(),
        ed: SecretSeed::import(Algorithm::Ed25519, Material::Seed, vec![b; 32]).unwrap(),
    }
}
fn proof(keys: &SigningPair, doc: &[u8], purpose: Purpose, epoch: u64) -> Vec<u8> {
    keys.sign(
        Context {
            signer: IdentityId::from_genesis(doc).unwrap(),
            purpose,
            epoch,
        },
        doc,
    )
    .unwrap()
}
fn proofs(doc: &[u8], root: &SigningPair, recovery: &SigningPair) -> (Vec<u8>, Vec<u8>) {
    (
        proof(root, doc, Purpose::Genesis, 0),
        proof(recovery, doc, Purpose::GenesisRecovery, 0),
    )
}

#[test]
fn both_authorities_prove_the_same_pinned_body_at_epoch_zero() {
    let root = pair(1, 2);
    let recovery = pair(3, 4);
    let doc = body(
        &root.public_keys().unwrap(),
        &recovery.public_keys().unwrap(),
    )
    .unwrap();
    let id = IdentityId::from_genesis(&doc).unwrap();
    let (a, b) = proofs(&doc, &root, &recovery);
    let genesis = Genesis::verify(id, &doc, &a, &b).unwrap();
    assert_eq!(genesis.id(), id);
    assert_eq!(body(genesis.identity(), genesis.recovery()).unwrap(), doc);
    let other = IdentityId::from_genesis(b"{}").unwrap();
    assert!(Genesis::verify(other, &doc, &a, &b).is_err());
    assert!(Genesis::verify(id, &doc, &b, &a).is_err());
    for wrong in [
        vec![],
        proof(&root, &doc, Purpose::Genesis, 1),
        proof(&root, &doc, Purpose::Rotation, 0),
        proof(&pair(1, 5), &doc, Purpose::Genesis, 0),
    ] {
        assert!(Genesis::verify(id, &doc, &wrong, &b).is_err());
    }
    for wrong in [
        vec![],
        proof(&recovery, &doc, Purpose::GenesisRecovery, 1),
        proof(&recovery, &doc, Purpose::Recovery, 0),
        proof(&pair(5, 4), &doc, Purpose::GenesisRecovery, 0),
    ] {
        assert!(Genesis::verify(id, &doc, &a, &wrong).is_err());
    }
    for i in 0..2 {
        let strip = |wire: &[u8]| {
            let mut j: Value = serde_json::from_slice(wire).unwrap();
            j["signatures"].as_array_mut().unwrap().remove(i);
            serde_json::to_vec(&j).unwrap()
        };
        assert!(Genesis::verify(id, &doc, &strip(&a), &b).is_err());
        assert!(Genesis::verify(id, &doc, &a, &strip(&b)).is_err());
    }
}

// Even two valid proofs cannot authorize a different recovery policy.
fn reject_signed(value: Value, root: &SigningPair, recovery: &SigningPair) {
    let doc = canonicalize(&serde_json::to_vec(&value).unwrap()).unwrap();
    let id = IdentityId::from_genesis(&doc).unwrap();
    let (a, b) = proofs(&doc, root, recovery);
    assert!(Genesis::verify(id, &doc, &a, &b).is_err());
}

#[test]
fn neither_component_can_be_reused_for_recovery() {
    let root = pair(1, 2);
    let doc = body(
        &root.public_keys().unwrap(),
        &pair(3, 4).public_keys().unwrap(),
    )
    .unwrap();
    let value: Value = serde_json::from_slice(&doc).unwrap();
    for (keys, field) in [(pair(1, 4), "ML-DSA-65"), (pair(3, 2), "Ed25519")] {
        assert!(body(&root.public_keys().unwrap(), &keys.public_keys().unwrap()).is_err());
        let mut mixed = value.clone();
        mixed["recovery"][field] = value["identity"][field].clone();
        reject_signed(mixed, &root, &keys);
    }
    let mut invalid = root.public_keys().unwrap();
    invalid.ed = PublicKey::import(Algorithm::Ed25519, Material::Public, vec![0; 32]).unwrap();
    assert!(body(&invalid, &pair(3, 4).public_keys().unwrap()).is_err());
}

#[test]
fn reject_unsupported_fields_and_malformed_roles() {
    let root = pair(1, 2);
    let recovery = pair(3, 4);
    let doc = body(
        &root.public_keys().unwrap(),
        &recovery.public_keys().unwrap(),
    )
    .unwrap();
    let value: Value = serde_json::from_slice(&doc).unwrap();
    let identity = &value["identity"];
    let keys = &value["recovery"];
    for bad in [
        json!({"identity":identity}),
        json!({"identity":identity,"recovery":keys,"fallback":true}),
        json!({"identity":identity,"recovery":[keys["Ed25519"],keys["ML-DSA-65"]]}),
        json!({"identity":identity,"recovery":{"Ed25519":keys["Ed25519"],"ML-DSA-65":keys["ML-DSA-65"],"extra":null}}),
        json!({"identity":identity,"recovery":{"Ed25519":keys["Ed25519"],"ML-KEM-768":keys["ML-DSA-65"]}}),
        json!({"identity":identity,"recovery":{"Ed25519":"AA==","ML-DSA-65":keys["ML-DSA-65"]}}),
    ] {
        reject_signed(bad, &root, &recovery);
    }
    let duplicate = format!(r#"{{"identity":{identity},"recovery":{keys},"recovery":{keys}}}"#);
    assert!(IdentityId::from_genesis(duplicate.as_bytes()).is_err());
}
