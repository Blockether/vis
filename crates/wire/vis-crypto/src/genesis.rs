//! Genesis binds one signing pair and one independent recovery pair. Both
//! must prove possession at epoch zero. No optional or fallback recovery mode.
pub mod history;
pub mod profile;

use crate::jws::{Context, Invalid, Object, PublicPair, Purpose, decode};
use crate::{Ed25519, IdentityId, Material, MlDsa65, PublicKey, Scheme};
use base64ct::{Base64UrlUnpadded as Url, Encoding};
use serde::{Deserialize, Serialize};

// The field names fix the key purposes and algorithms. Keep fields in JCS order.
#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
struct Body {
    identity: Object<Keys>,
    kind: String,
    recovery: Object<Keys>,
}

#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
struct Keys {
    #[serde(rename = "Ed25519")]
    ed: String,
    #[serde(rename = "ML-DSA-65")]
    ml: String,
}

impl Keys {
    fn encode(keys: &PublicPair) -> Object<Self> {
        Object(Self {
            ed: Url::encode_string(&keys.ed.0),
            ml: Url::encode_string(&keys.ml.0),
        })
    }

    fn import(self) -> Result<PublicPair, Invalid> {
        Ok(PublicPair {
            ed: PublicKey::import(
                Ed25519::ALGORITHM,
                Material::Public,
                decode(&self.ed, Ed25519::PUBLIC_LEN)?,
            )
            .map_err(|_| Invalid)?,
            ml: PublicKey::import(
                MlDsa65::ALGORITHM,
                Material::Public,
                decode(&self.ml, MlDsa65::PUBLIC_LEN)?,
            )
            .map_err(|_| Invalid)?,
        })
    }
}

fn check(identity: &PublicPair, recovery: &PublicPair) -> Result<(), Invalid> {
    if identity.ml.0 == recovery.ml.0 || identity.ed.0 == recovery.ed.0 {
        return Err(Invalid);
    }
    for keys in [identity, recovery] {
        let key =
            ed25519_dalek::VerifyingKey::try_from(keys.ed.0.as_slice()).map_err(|_| Invalid)?;
        let point = key.to_edwards();
        if key.is_weak()
            || !point.is_torsion_free()
            || point.compress().to_bytes() != key.to_bytes()
        {
            return Err(Invalid);
        }
    }
    Ok(())
}

/// A signed principal kind is not a resource role or an access grant.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Kind {
    Human,
    Gateway,
    Device,
    Client,
}

impl Kind {
    fn label(self) -> &'static str {
        match self {
            Self::Human => "human",
            Self::Gateway => "gateway",
            Self::Device => "device",
            Self::Client => "client",
        }
    }
}

/// Construct the immutable body before either party signs it.
pub fn body(kind: Kind, identity: &PublicPair, recovery: &PublicPair) -> Result<Vec<u8>, Invalid> {
    check(identity, recovery)?;
    serde_json::to_vec(&Body {
        identity: Keys::encode(identity),
        kind: kind.label().to_owned(),
        recovery: Keys::encode(recovery),
    })
    .map_err(|_| Invalid)
}

/// Verified initial authorities, not evidence of trust, freshness or current authority.
#[derive(Debug)]
pub struct Genesis {
    id: IdentityId,
    kind: Kind,
    identity: PublicPair,
    recovery: PublicPair,
}

impl Genesis {
    /// Pin the expected ID and kind independently of the received proofs.
    pub fn verify(
        kind: Kind,
        expected: IdentityId,
        document: &[u8],
        identity_proof: &[u8],
        recovery_proof: &[u8],
    ) -> Result<Self, Invalid> {
        let id = IdentityId::from_genesis(document)?;
        if id != expected {
            return Err(Invalid);
        }
        let Object(body): Object<Body> = serde_json::from_slice(document).map_err(|_| Invalid)?;
        if body.kind != kind.label() {
            return Err(Invalid);
        }
        let identity = body.identity.0.import()?;
        let recovery = body.recovery.0.import()?;
        check(&identity, &recovery)?;
        for (pair, purpose, proof) in [
            (&identity, Purpose::Genesis, identity_proof),
            (&recovery, Purpose::GenesisRecovery, recovery_proof),
        ] {
            pair.verify(
                Context {
                    signer: id,
                    epoch: 0,
                    purpose,
                },
                document,
                proof,
            )?;
        }
        Ok(Self {
            id,
            kind,
            identity,
            recovery,
        })
    }

    pub fn kind(&self) -> Kind {
        self.kind
    }

    pub fn human_id(&self) -> Result<HumanId, Invalid> {
        if self.kind != Kind::Human {
            return Err(Invalid);
        }
        Ok(HumanId(self.id))
    }

    /// Scope an opaque local ID. This neither opens a session nor grants access.
    pub fn session<'a>(&self, local: &'a str) -> Result<HostedSession<'a>, Invalid> {
        if self.kind != Kind::Gateway || local.is_empty() {
            return Err(Invalid);
        }
        Ok(HostedSession {
            host: self.id,
            local,
        })
    }

    pub fn id(&self) -> IdentityId {
        self.id
    }
    pub fn identity(&self) -> &PublicPair {
        &self.identity
    }
    pub fn recovery(&self) -> &PublicPair {
        &self.recovery
    }
}

/// A Council address, not proof of membership or current authority.
/// Addressing a person never selects any of their sessions.
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub enum Participant<'a> {
    Person(HumanId),
    Session(HostedSession<'a>),
}

/// Only a verified human genesis can supply this address.
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub struct HumanId(IdentityId);

impl HumanId {
    pub fn id(self) -> IdentityId {
        self.0
    }
}

/// Session identity includes the host, not its mutable endpoint.
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub struct HostedSession<'a> {
    host: IdentityId,
    local: &'a str,
}

impl<'a> HostedSession<'a> {
    pub fn local_id(&self, gateway: &Genesis) -> Result<&'a str, Invalid> {
        if gateway.kind != Kind::Gateway || self.host != gateway.id {
            return Err(Invalid);
        }
        Ok(self.local)
    }
}
