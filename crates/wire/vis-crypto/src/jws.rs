//! Restricted General JWS (RFC 7515 §7.2.1). The caller supplies canonical
//! bytes and an authorized pair. Verification checks canonical form, not trust.
use crate::{Ed25519, IdentityId, MlDsa65, PublicKey, SecretSeed};
use base64ct::{Base64UrlUnpadded as Url, Encoding};
use ed25519_dalek as ed;
use ml_dsa::{self as ml, Keypair, Signer, Verifier};
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};
use std::marker::PhantomData;

const MAX_ENVELOPE: usize = 96 * 1024;

#[derive(Clone, Copy, Debug)]
pub enum Purpose {
    Genesis,
    GenesisRecovery,
    Rotation,
    Recovery,
    Delegation,
    Revocation,
    GrantStatus,
    NewIdentityKey,
    NewRecoveryKey,
    Profile,
    InstallationOwner,
    ClientProof,
    ClientEnrollment,
}

impl Purpose {
    fn typ(self) -> &'static str {
        match self {
            Self::Genesis => "vis-genesis+jws",
            Self::GenesisRecovery => "vis-genesis-recovery+jws",
            Self::Rotation => "vis-rotation+jws",
            Self::Recovery => "vis-recovery+jws",
            Self::Delegation => "vis-grant+jws",
            Self::Revocation => "vis-revocation+jws",
            Self::GrantStatus => "vis-grant-status+jws",
            Self::NewIdentityKey => "vis-new-identity-key+jws",
            Self::NewRecoveryKey => "vis-new-recovery-key+jws",
            Self::Profile => "vis-profile+jws",
            Self::InstallationOwner => "vis-installation-owner+jws",
            Self::ClientProof => "vis-client-proof+jws",
            Self::ClientEnrollment => "vis-client-enrollment+jws",
        }
    }
}

/// Supplied by trusted policy, never extracted from the envelope.
#[derive(Clone, Copy, Debug)]
pub struct Context {
    pub signer: IdentityId,
    pub epoch: u64,
    pub purpose: Purpose,
}

#[derive(Debug)]
pub struct PublicPair {
    pub ml: PublicKey<MlDsa65>,
    pub ed: PublicKey<Ed25519>,
}

/// ```compile_fail
/// use vis_crypto::jws::SigningPair;
/// fn export(pair: &SigningPair) { let _ = serde_json::to_vec(pair); }
/// ```
#[derive(Debug)]
pub struct SigningPair {
    pub ml: SecretSeed<MlDsa65>,
    pub ed: SecretSeed<Ed25519>,
}

#[derive(Debug, PartialEq, Eq)]
pub struct Invalid;

#[derive(Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
struct Entry {
    protected: String,
    signature: String,
}

#[derive(Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
struct Envelope {
    payload: String,
    signatures: [Object<Entry>; 2],
}

// Derived struct deserializers also accept positional arrays. General JWS
// requires objects, including for each member of the signatures array.
#[derive(Serialize)]
#[serde(transparent)]
pub(crate) struct Object<T>(pub(crate) T);

impl<'de, T: Deserialize<'de>> Deserialize<'de> for Object<T> {
    fn deserialize<D: serde::Deserializer<'de>>(input: D) -> Result<Self, D::Error> {
        input.deserialize_map(Object(PhantomData::<T>))
    }
}

impl<'de, T: Deserialize<'de>> serde::de::Visitor<'de> for Object<PhantomData<T>> {
    type Value = Object<T>;
    fn expecting(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("a JWS object")
    }
    fn visit_map<M: serde::de::MapAccess<'de>>(self, map: M) -> Result<Self::Value, M::Error> {
        T::deserialize(serde::de::value::MapAccessDeserializer::new(map)).map(Object)
    }
}

fn payload(context: Context, document: &[u8]) -> Result<String, Invalid> {
    if matches!(context.purpose, Purpose::Genesis | Purpose::GenesisRecovery) {
        if IdentityId::from_genesis(document)? != context.signer {
            return Err(Invalid);
        }
    } else if crate::canonicalize(document)? != document {
        return Err(Invalid);
    }
    Ok(Url::encode_string(document))
}

pub(crate) fn decode(text: &str, len: usize) -> Result<Vec<u8>, Invalid> {
    let bytes = Url::decode_vec(text).map_err(|_| Invalid)?;
    if bytes.len() != len || Url::encode_string(&bytes) != text {
        return Err(Invalid);
    }
    Ok(bytes)
}

impl PublicPair {
    fn headers(&self, context: Context) -> [String; 2] {
        // Fixed-width fields. Bind both keys even when one survives a rotation.
        let digest = Sha256::new()
            .chain_update(b"vis:jws:ML-DSA-65+Ed25519\0")
            .chain_update(context.signer.as_bytes())
            .chain_update(context.epoch.to_be_bytes())
            .chain_update(self.ml.0.as_slice())
            .chain_update(self.ed.0.as_slice())
            .finalize();
        let kid = Url::encode_string(&digest);
        let typ = context.purpose.typ();
        ["ML-DSA-65", "Ed25519"].map(|alg| {
            // Fixed ASCII names and unpadded base64url only.
            let json = format!(r#"{{"alg":"{alg}","kid":"{kid}","typ":"{typ}"}}"#);
            Url::encode_string(json.as_bytes())
        })
    }

    /// Check both signatures against the expected bytes, never a subset.
    pub fn verify(&self, context: Context, document: &[u8], wire: &[u8]) -> Result<(), Invalid> {
        if wire.len() > MAX_ENVELOPE {
            return Err(Invalid);
        }
        let Object(envelope): Object<Envelope> =
            serde_json::from_slice(wire).map_err(|_| Invalid)?;
        let data = payload(context, document)?;
        if envelope.payload != data {
            return Err(Invalid);
        }
        let [ml_header, ed_header] = self.headers(context);
        let [Object(a), Object(b)] = envelope.signatures;
        let (pq, classical) = if a.protected == ml_header {
            (a, b)
        } else {
            (b, a)
        };
        if pq.protected != ml_header || classical.protected != ed_header {
            return Err(Invalid);
        }
        let signature =
            ed::Signature::from_slice(&decode(&classical.signature, 64)?).map_err(|_| Invalid)?;
        let key = ed::VerifyingKey::try_from(self.ed.0.as_slice()).map_err(|_| Invalid)?;
        key.verify_strict(format!("{ed_header}.{data}").as_bytes(), &signature)
            .map_err(|_| Invalid)?;
        let raw = decode(&pq.signature, 3309)?;
        let signature =
            ml::Signature::<ml::MlDsa65>::try_from(raw.as_slice()).map_err(|_| Invalid)?;
        let bytes = self.ml.0.as_slice().try_into().map_err(|_| Invalid)?;
        let key = ml::VerifyingKey::<ml::MlDsa65>::decode(bytes);
        key.verify(format!("{ml_header}.{data}").as_bytes(), &signature)
            .map_err(|_| Invalid)
    }
}

type MlKey = ml::SigningKey<ml::MlDsa65>;

fn public(ml: &MlKey, ed: &ed::SigningKey) -> PublicPair {
    PublicPair {
        ml: PublicKey(ml.verifying_key().encode().to_vec().into(), PhantomData),
        ed: PublicKey(ed.verifying_key().to_bytes().to_vec().into(), PhantomData),
    }
}

impl SigningPair {
    fn keys(&self) -> Result<(MlKey, ed::SigningKey), Invalid> {
        let ml = self.ml.bytes.as_slice().try_into().map_err(|_| Invalid)?;
        let ed = self.ed.bytes.as_slice().try_into().map_err(|_| Invalid)?;
        Ok((MlKey::from_seed(ml), ed::SigningKey::from_bytes(ed)))
    }

    pub fn public_keys(&self) -> Result<PublicPair, Invalid> {
        let (ml, ed) = self.keys()?;
        Ok(public(&ml, &ed))
    }

    pub fn sign(&self, context: Context, document: &[u8]) -> Result<Vec<u8>, Invalid> {
        let payload = payload(context, document)?;
        // Keep only public data alive during encoding.
        let (pq, classical, a, b) = {
            let (ml, ed) = self.keys()?;
            let [pq, classical] = public(&ml, &ed).headers(context);
            // Pure ML-DSA with empty context (RFC 9964), deterministic signing.
            let a = ml
                .try_sign(format!("{pq}.{payload}").as_bytes())
                .map_err(|_| Invalid)?;
            let b: ed::Signature = ed
                .try_sign(format!("{classical}.{payload}").as_bytes())
                .map_err(|_| Invalid)?;
            (pq, classical, a, b)
        };
        let signatures = [
            Entry {
                protected: pq,
                signature: Url::encode_string(&a.encode()),
            },
            Entry {
                protected: classical,
                signature: Url::encode_string(&b.to_bytes()),
            },
        ]
        .map(Object);
        serde_json::to_vec(&Envelope {
            payload,
            signatures,
        })
        .map_err(|_| Invalid)
    }
}
