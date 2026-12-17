use ed25519_dalek::{Signature as EdSignature, Signer, SigningKey as EdSigningKey};
use ml_dsa::{
    EncodedVerifyingKey, ExpandedSigningKey, ExpandedSigningKeyBytes, Keypair, MlDsa65, Seed,
    Signature, SigningKey, VerifyingKey,
};
use serde_json::Value;

// NIST ACVP-Server v1.1.0.44; see tests/fixtures/pq/NOTICE for provenance and license.
const NIST_VECTORS: &str = include_str!("../../../../tests/fixtures/pq/vectors.json");

fn decode_hex(hex: &str) -> Vec<u8> {
    let (pairs, rest) = hex.as_bytes().as_chunks::<2>();
    assert!(rest.is_empty());
    pairs
        .iter()
        .map(|pair| u8::from_str_radix(std::str::from_utf8(pair).unwrap(), 16).unwrap())
        .collect()
}

fn bytes(field: &Value) -> Vec<u8> {
    decode_hex(field.as_str().unwrap())
}

fn altered_message(message: &[u8]) -> Vec<u8> {
    let mut altered = message.to_vec();
    altered.push(0);
    altered
}

#[test]
#[expect(
    deprecated,
    reason = "NIST keyGen compares the expanded private key bytes"
)]
fn ml_dsa_65_nist_key_gen() {
    let vectors: Value = serde_json::from_str(NIST_VECTORS).unwrap();
    let case = &vectors["ML-DSA-keyGen"]["2/26"];
    let seed = Seed::try_from(bytes(&case["prompt"]["seed"]).as_slice()).unwrap();
    let key = SigningKey::<MlDsa65>::from_seed(&seed);
    let expected = &case["expectedResults"];

    assert_eq!(
        key.verifying_key().encode().as_slice(),
        bytes(&expected["pk"])
    );
    assert_eq!(
        key.expanded_key().to_expanded().as_slice(),
        bytes(&expected["sk"])
    );
}

#[test]
#[expect(
    deprecated,
    reason = "NIST sigGen supplies expanded private key bytes, not a seed"
)]
fn ml_dsa_65_nist_sig_gen() {
    let vectors: Value = serde_json::from_str(NIST_VECTORS).unwrap();
    let case = &vectors["ML-DSA-sigGen"]["3/32"];
    let prompt = &case["prompt"];
    let encoded =
        ExpandedSigningKeyBytes::<MlDsa65>::try_from(bytes(&prompt["sk"]).as_slice()).unwrap();
    let key = ExpandedSigningKey::<MlDsa65>::from_expanded(&encoded);
    let message = bytes(&prompt["message"]);
    let context = bytes(&prompt["context"]);
    let signature = key.sign_deterministic(&message, &context).unwrap();

    assert_eq!(
        signature.encode().as_slice(),
        bytes(&case["expectedResults"]["signature"])
    );
    let verifying_key = key.verifying_key();
    assert!(verifying_key.verify_with_context(&message, &context, &signature));
    assert!(!verifying_key.verify_with_context(&altered_message(&message), &context, &signature));
}

#[test]
fn ml_dsa_65_nist_sig_ver() {
    let vectors: Value = serde_json::from_str(NIST_VECTORS).unwrap();
    for id in ["3/32", "3/33"] {
        let case = &vectors["ML-DSA-sigVer"][id];
        let prompt = &case["prompt"];
        let encoded =
            EncodedVerifyingKey::<MlDsa65>::try_from(bytes(&prompt["pk"]).as_slice()).unwrap();
        let key = VerifyingKey::<MlDsa65>::decode(&encoded);
        let message = bytes(&prompt["message"]);
        let context = bytes(&prompt["context"]);
        let signature = Signature::<MlDsa65>::try_from(bytes(&prompt["signature"]).as_slice());
        let expected = case["expectedResults"]["testPassed"].as_bool().unwrap();

        let verified = signature
            .as_ref()
            .is_ok_and(|sig| key.verify_with_context(&message, &context, sig));
        assert_eq!(verified, expected, "NIST sigVer case {id}");
        if expected {
            let signature = signature.unwrap();
            assert!(!key.verify_with_context(&altered_message(&message), &context, &signature));
        }
    }
}

#[test]
fn ed25519_rfc8032_test_1() {
    // RFC 8032, section 7.1, test 1: https://www.rfc-editor.org/rfc/rfc8032#section-7.1
    let seed = decode_hex("9d61b19deffd5a60ba844af492ec2cc44449c5697b326919703bac031cae7f60");
    let public = decode_hex("d75a980182b10ab7d54bfed3c964073a0ee172f3daa62325af021a68f707511a");
    let signature = decode_hex(concat!(
        "e5564300c360ac729086e2cc806e828a84877f1eb8e5d974d873e06522490155",
        "5fb8821590a33bacc61e39701cf9b46bd25bf5f0595bbe24655141438e7a100b",
    ));
    let message = b"";
    let key = EdSigningKey::from_bytes(&seed.try_into().unwrap());
    let verifying_key = key.verifying_key();
    let signed: EdSignature = key.sign(message);

    assert_eq!(verifying_key.as_bytes().as_slice(), public);
    assert_eq!(signed.to_bytes().as_slice(), signature);
    assert!(verifying_key.verify_strict(message, &signed).is_ok());
    assert!(
        verifying_key
            .verify_strict(&altered_message(message), &signed)
            .is_err()
    );
}
