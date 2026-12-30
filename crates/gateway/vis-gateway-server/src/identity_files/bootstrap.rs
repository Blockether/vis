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

pub mod headless;
mod local_device;
mod registry;

pub(super) use local_device::CliKey;
pub(crate) use local_device::LocalOwner;
pub use local_device::{DeviceAction, DeviceReview, LocalDevices};
pub(crate) use registry::OwnerPins;
#[cfg(test)]
pub(crate) use registry::managed;
pub use registry::personal;
pub use registry::{
    Activation, ActivationHost, AdmissionAnchor, ClientLog, CredentialAnchor, Evidence, Invitation,
    Permission, ProtectionChange, ProtectionGrant, ProtectionHost, SessionPins, Startup,
    StoragePlan, verify_genesis,
};

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct Installation {
    pub gateway: IdentityId,
    pub owner: Option<IdentityId>,
    pub protection: ProtectionPins,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct ProtectionPins {
    pub gateway: [u8; 32],
    pub owner: Option<[u8; 32]>,
}

impl ProtectionPins {
    fn select(
        gateway: &Slot<'_>,
        local: Option<&Slot<'_>>,
        request: crate::KeyStore,
    ) -> Result<Self, StoreError> {
        Ok(Self {
            gateway: gateway.secrets.pin(request)?,
            owner: local.map(|s| s.secrets.pin(request)).transpose()?,
        })
    }

    fn open(
        self,
        gateway: &Slot<'_>,
        local: Option<&Slot<'_>>,
        enrolled: bool,
    ) -> Result<Installation, StoreError> {
        let slots = std::iter::once((gateway, &self.gateway)).chain(local.zip(self.owner.as_ref()));
        // Check both provider pins before either provider can prompt. On first
        // use, preflight both slots before asking for input or writing intent.
        for (slot, pin) in slots.clone() {
            if enrolled {
                slot.reserve(pin, true)?;
            } else if !slot.vacant()? {
                return Err(Corrupt);
            }
        }
        for (slot, _) in slots.clone() {
            slot.secrets.probe(enrolled)?;
        }
        if !enrolled {
            for (slot, pin) in slots {
                slot.reserve(pin, false)?;
            }
        }
        let gateway = gateway.open_checked(Kind::Gateway, &self.gateway, enrolled)?;
        let owner = local
            .zip(self.owner.as_ref())
            .map(|(slot, pin)| slot.open_checked(Kind::Human, pin, enrolled))
            .transpose()?;
        Ok(Installation {
            gateway,
            owner,
            protection: self,
        })
    }
}

/// Trusted host transaction. Hold the exclusive installation and slot locks
/// through startup. Pin the mode and both slots independently of their files.
/// Only return two absent records for authorized first use or local upgrade;
/// lost state, existing external ownership and uncertain commits must fail closed.
/// Publish both IDs durably in one compare-and-set. No roles are granted here.
pub trait Enrollment {
    fn current(&self) -> Result<Option<Installation>, StoreError>;
    /// Durable, unpublished IDs and provider pins. Never grant authority from these.
    fn pending(&self) -> Result<Option<Installation>, StoreError>;
    fn stage(&mut self, installation: Installation) -> Result<(), StoreError>;
    /// Atomically promote only the exact staged pair and clear pending.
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
fn generate(kind: Kind, commitment: &[u8]) -> Result<Vec<u8>, StoreError> {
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
    let public = vis_codec::json::to_vec(&(doc, proof)).map_err(|_| Corrupt)?;
    let mut plain = Vec::with_capacity(public.len().checked_add(96).ok_or(Corrupt)?);
    plain.extend_from_slice(commitment);
    plain.extend_from_slice(normal);
    plain.extend(public);
    Ok(plain)
}
fn verify(kind: Kind, plain: &[u8]) -> Result<Genesis, StoreError> {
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
    Genesis::verify(kind, signer, &doc, &proof, &recovery).map_err(|_| Corrupt)
}
impl Slot<'_> {
    fn check(&self, owner: Custodian) -> Result<(), StoreError> {
        if self.files.owner.tag() != owner.tag() || self.secrets.owner().tag() != owner.tag() {
            return Err(Conflict);
        }
        Ok(())
    }
    fn open_checked(
        &self,
        kind: Kind,
        pin: &[u8; 32],
        occupied: bool,
    ) -> Result<IdentityId, StoreError> {
        let existing = self.files.load()?;
        if occupied != existing.is_some() {
            return Err(Corrupt);
        }
        let record = if let Some(record) = existing {
            record
        } else {
            self.secrets.create_key()?;
            let handle = self.secrets.lookup()?.ok_or(Locked)?;
            let prepared = handle.wrap(generate(kind, handle.commitment(pin).as_ref())?)?;
            self.files.create(&prepared)?;
            self.files.load()?.ok_or(Corrupt)?
        };
        let handle = self.secrets.lookup()?.ok_or(Locked)?;
        // Authenticate the provider and key generation inside the envelope too.
        let unlocked = handle.unlock(&record)?;
        let plain = unlocked
            .expose()
            .strip_prefix(handle.commitment(pin).as_ref())
            .ok_or(Conflict)?;
        let id = verify(kind, plain)?.id();
        self.files
            .dir
            .sync_all()
            .map_err(|_| StoreError::Unreadable)?;
        Ok(id)
    }

    /// Public part of an existing identity. Never creates one.
    fn genesis(&self, kind: Kind, pin: &[u8; 32]) -> Result<Genesis, StoreError> {
        let record = self.files.load()?.ok_or(Corrupt)?;
        let handle = self.secrets.lookup()?.ok_or(Locked)?;
        let unlocked = handle.unlock(&record)?;
        let plain = unlocked
            .expose()
            .strip_prefix(handle.commitment(pin).as_ref())
            .ok_or(Conflict)?;
        verify(kind, plain)
    }
}

/// Pass a human slot only for a trusted local launch. On a partial write,
/// resume from the same authenticated slots before publishing either ID.
pub fn initialize(
    host: &mut impl Enrollment,
    gateway: &Slot<'_>,
    local: Option<&Slot<'_>>,
) -> Result<Installation, StoreError> {
    let published = host.current()?;
    let pending = host.pending()?;
    if published.is_some() && pending.is_some() {
        return Err(Conflict);
    }
    let prior = published.or(pending);
    gateway.check(Custodian::Gateway)?;
    if let Some(owner) = local {
        owner.check(Custodian::Human)?;
    }
    let pins = ProtectionPins::select(gateway, local, crate::KeyStore::Auto)?;
    if prior.is_some_and(|p| p.protection != pins || p.owner.is_some() != local.is_some()) {
        return Err(Conflict);
    }
    let installation = pins.open(gateway, local, prior.is_some())?;
    if prior.is_some_and(|p| p != installation) {
        return Err(Conflict);
    }
    if prior.is_none() {
        host.stage(installation)?;
    }
    if published.is_none() {
        if host.pending()? != Some(installation) {
            return Err(Conflict);
        }
        host.publish(installation)?;
    }
    if host.current()? != Some(installation) || host.pending()?.is_some() {
        return Err(Conflict);
    }
    Ok(installation)
}
