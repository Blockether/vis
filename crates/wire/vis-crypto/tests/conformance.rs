//! Synthetic JWS vectors, not enrollment documents. The verifier imports fixed
//! public keys and receives the original bytes, including malformed JSON.
use base64ct::{Base64UrlUnpadded as Url, Encoding};
use serde::Deserialize;
use vis_crypto::{
    Algorithm, IdentityId, Material, PublicKey, SecretSeed, canonicalize,
    jws::{Context, PublicPair, Purpose, SigningPair},
};

#[derive(Deserialize)]
struct Suite {
    document: String,
    genesis: String,
    signer: String,
    bounds: Bounds,
    keys: [Key; 2],
    cases: Vec<Case>,
}
#[derive(Deserialize)]
struct Bounds {
    document_bytes: usize,
    envelope_bytes: usize,
    depth: usize,
    values: usize,
}
#[derive(Deserialize)]
struct Key {
    algorithm: String,
    public_key: String,
    signature_bytes: usize,
}
#[derive(Deserialize)]
struct Case {
    name: String,
    epoch: u64,
    purpose: String,
    valid: bool,
    wire: String,
}
fn suite() -> Suite {
    serde_json::from_str(include_str!(
        "../../../../contract/fixtures/hybrid-jws.json"
    ))
    .unwrap()
}
impl Suite {
    fn context(&self, case: &Case) -> Context {
        let purpose = match case.purpose.as_str() {
            "vis-grant+jws" => Purpose::Delegation,
            "vis-revocation+jws" => Purpose::Revocation,
            other => panic!("unknown fixture purpose: {other}"),
        };
        Context {
            signer: IdentityId::from_genesis(self.genesis.as_bytes()).unwrap(),
            epoch: case.epoch,
            purpose,
        }
    }
    fn trusted(&self) -> PublicPair {
        let [ml, ed] = &self.keys;
        assert_eq!(ml.algorithm, "ML-DSA-65");
        assert_eq!(ed.algorithm, "Ed25519");
        PublicPair {
            ml: PublicKey::import(
                Algorithm::MlDsa65,
                Material::Public,
                Url::decode_vec(&ml.public_key).unwrap(),
            )
            .unwrap(),
            ed: PublicKey::import(
                Algorithm::Ed25519,
                Material::Public,
                Url::decode_vec(&ed.public_key).unwrap(),
            )
            .unwrap(),
        }
    }
}
#[cfg_attr(test, test)]
pub(crate) fn replay_shared_wire_bytes() {
    let suite = suite();
    let keys = suite.trusted();
    assert_eq!(suite.cases.len(), 20);
    assert_eq!(suite.cases.iter().filter(|c| c.valid).count(), 3);
    for case in &suite.cases {
        let result = keys.verify(
            suite.context(case),
            suite.document.as_bytes(),
            case.wire.as_bytes(),
        );
        assert_eq!(result.is_ok(), case.valid, "{}", case.name);
    }
}
#[cfg_attr(test, test)]
pub(crate) fn deterministic_signing_matches_both_epochs() {
    let suite = suite();
    let keys = SigningPair {
        ml: SecretSeed::import(Algorithm::MlDsa65, Material::Seed, vec![1; 32]).unwrap(),
        ed: SecretSeed::import(Algorithm::Ed25519, Material::Seed, vec![2; 32]).unwrap(),
    };
    for name in ["valid", "next epoch"] {
        let case = suite.cases.iter().find(|c| c.name == name).unwrap();
        let context = suite.context(case);
        let id: String = context
            .signer
            .as_bytes()
            .iter()
            .map(|b| format!("{b:02x}"))
            .collect();
        assert_eq!(id, suite.signer);
        let wire = keys.sign(context, suite.document.as_bytes()).unwrap();
        assert!(wire == case.wire.as_bytes(), "{name} signing drift");
        let env: serde_json::Value = serde_json::from_slice(&wire).unwrap();
        for (entry, key) in env["signatures"]
            .as_array()
            .unwrap()
            .iter()
            .zip(&suite.keys)
        {
            assert_eq!(
                Url::decode_vec(entry["signature"].as_str().unwrap())
                    .unwrap()
                    .len(),
                key.signature_bytes
            );
        }
    }
}
#[cfg_attr(test, test)]
pub(crate) fn shared_limits_are_inclusive() {
    let suite = suite();
    let b = &suite.bounds;
    let case = suite.cases.iter().find(|c| c.name == "valid").unwrap();
    let keys = suite.trusted();
    for extra in [0, 1] {
        let mut wire = case.wire.as_bytes().to_vec();
        wire.resize(b.envelope_bytes + extra, b' ');
        assert_eq!(
            keys.verify(suite.context(case), suite.document.as_bytes(), &wire)
                .is_ok(),
            extra == 0
        );
        let arrays = b.depth + extra - 1; // Root object counts as a container.
        let zeros = b.values + extra - 3; // Root, array and final zero.
        for doc in [
            format!(r#"{{"a":"{}"}}"#, "a".repeat(b.document_bytes + extra - 8)),
            format!(r#"{{"a":{}0{}}}"#, "[".repeat(arrays), "]".repeat(arrays)),
            format!(r#"{{"a":[{}0]}}"#, "0,".repeat(zeros)),
        ] {
            assert_eq!(canonicalize(doc.as_bytes()).is_ok(), extra == 0);
        }
    }
}
