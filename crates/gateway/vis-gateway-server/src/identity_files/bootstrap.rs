//! Host-only startup. Missing files never authorize enrollment.
use super::{Custodian, LocalFiles, protection::Secrets};
use StoreError::{Conflict, Corrupt, Locked};
use vis_crypto::{
    Algorithm, IdentityId, Material, SecretSeed,
    genesis::{Genesis, Kind, body},
    jws::{Context, Purpose, SigningPair},
};
use vis_gateway_core::ports::identity::{IdentityFiles, IdentitySecrets, StoreError};
use zeroize::Zeroizing;

mod registry;
pub use registry::Startup;

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct Installation {
    pub gateway: IdentityId,
    pub owner: Option<IdentityId>,
}

/// Trusted host transaction. Hold the exclusive installation and slot locks
/// through startup. Pin the mode and both slots independently of their files.
/// Only return None for authorized first enrollment or local legacy migration;
/// lost state, existing external ownership and uncertain commits must fail closed.
/// Publish both IDs durably in one compare-and-set. No roles are granted here.
pub trait Enrollment {
    fn current(&self) -> Result<Option<Installation>, StoreError>;
    fn publish(&mut self, installation: Installation) -> Result<(), StoreError>;
}

#[derive(Debug)]
pub struct Slot<'a> {
    pub files: &'a LocalFiles,
    pub secrets: &'a Secrets<'a>,
}

fn pair(bytes: &[u8]) -> Result<SigningPair, StoreError> {
    let (ml, ed) = bytes.split_at_checked(32).ok_or(Corrupt)?;
    Ok(SigningPair {
        ml: SecretSeed::import(Algorithm::MlDsa65, Material::Seed, ml.to_vec())
            .map_err(|_| Corrupt)?,
        ed: SecretSeed::import(Algorithm::Ed25519, Material::Seed, ed.to_vec())
            .map_err(|_| Corrupt)?,
    })
}

// Only the normal signing seeds survive. The recovery proof is public;
// without separate kit enrollment this identity has no usable recovery key.
fn generate(kind: Kind) -> Result<Vec<u8>, StoreError> {
    let mut random = Zeroizing::new([0u8; 128]);
    getrandom::fill(random.as_mut()).map_err(|_| StoreError::EntropyUnavailable)?;
    let (normal, backup) = random.split_at(64);
    let keys = pair(normal)?;
    let recovery = pair(backup)?;
    let public = |k: &SigningPair| k.public_keys().map_err(|_| Corrupt);
    let doc = body(kind, &public(&keys)?, &public(&recovery)?).map_err(|_| Corrupt)?;
    let signer = IdentityId::from_genesis(&doc).map_err(|_| Corrupt)?;
    let proof = recovery
        .sign(
            Context {
                signer,
                epoch: 0,
                purpose: Purpose::GenesisRecovery,
            },
            &doc,
        )
        .map_err(|_| Corrupt)?;
    let public = serde_json::to_vec(&(doc, proof)).map_err(|_| Corrupt)?;
    let mut plain = Vec::with_capacity(public.len().checked_add(64).ok_or(Corrupt)?);
    plain.extend_from_slice(normal);
    plain.extend(public);
    Ok(plain)
}
fn verify(kind: Kind, plain: &[u8]) -> Result<IdentityId, StoreError> {
    let (seed, public) = plain.split_at_checked(64).ok_or(Corrupt)?;
    let (doc, recovery): (Vec<u8>, Vec<u8>) =
        serde_json::from_slice(public).map_err(|_| Corrupt)?;
    let signer = IdentityId::from_genesis(&doc).map_err(|_| Corrupt)?;
    let proof = pair(seed)?
        .sign(
            Context {
                signer,
                epoch: 0,
                purpose: Purpose::Genesis,
            },
            &doc,
        )
        .map_err(|_| Corrupt)?;
    Genesis::verify(kind, signer, &doc, &proof, &recovery).map_err(|_| Corrupt)?;
    Ok(signer)
}
impl Slot<'_> {
    fn check(&self, owner: Custodian) -> Result<(), StoreError> {
        if self.files.owner.tag() != owner.tag() || self.secrets.owner().tag() != owner.tag() {
            return Err(Conflict);
        }
        Ok(())
    }
    fn open(&self, kind: Kind, expected: Option<IdentityId>) -> Result<IdentityId, StoreError> {
        self.open_checked(kind, expected, expected.map(|_| true))
    }

    fn open_checked(
        &self,
        kind: Kind,
        expected: Option<IdentityId>,
        occupied: Option<bool>,
    ) -> Result<IdentityId, StoreError> {
        let existing = self.files.load()?;
        if occupied.is_some_and(|required| required != existing.is_some()) {
            return Err(Corrupt);
        }
        let record = if let Some(record) = existing {
            record
        } else {
            if self.secrets.lookup()?.is_none() {
                self.secrets.provision()?;
            }
            let handle = self.secrets.lookup()?.ok_or(Locked)?;
            let prepared = handle.wrap(generate(kind)?)?;
            self.files.create(&prepared)?;
            self.files.load()?.ok_or(Corrupt)?
        };
        let handle = self.secrets.lookup()?.ok_or(Locked)?;
        let id = verify(kind, handle.unlock(&record)?.expose())?;
        if expected.is_some_and(|pin| pin != id) {
            return Err(Conflict);
        }
        self.files
            .dir
            .sync_all()
            .map_err(|_| StoreError::Unreadable)?;
        Ok(id)
    }
}

/// Pass a human slot only for a trusted local launch. On a partial write,
/// resume from the same authenticated slots before publishing either ID.
pub fn initialize(
    host: &mut impl Enrollment,
    gateway: &Slot<'_>,
    local: Option<Slot<'_>>,
) -> Result<Installation, StoreError> {
    let prior = host.current()?;
    if prior.is_some_and(|p| p.owner.is_some() != local.is_some()) {
        return Err(Conflict);
    }
    gateway.check(Custodian::Gateway)?;
    if let Some(owner) = &local {
        owner.check(Custodian::Human)?;
    }
    let gateway = gateway.open(Kind::Gateway, prior.map(|p| p.gateway))?;
    let owner = local
        .map(|slot| slot.open(Kind::Human, prior.and_then(|p| p.owner)))
        .transpose()?;
    let installation = Installation { gateway, owner };
    if prior.is_none() {
        host.publish(installation)?;
    }
    if host.current()? != Some(installation) {
        return Err(Conflict);
    }
    Ok(installation)
}
