//! Host-selected protection for one hybrid identity. Both signing keys live in
//! the same encrypted envelope. A Keychain item is not a hardware signer.
use super::{Custodian, Prepared, Sealed, Unlocked, WrappingKey};
use StoreError::Locked;
use vis_gateway_core::ports::identity::{IdentitySecrets, StoreError};
use zeroize::Zeroizing;

#[cfg(feature = "identity-bootstrap")]
pub(crate) mod host;
#[cfg(feature = "identity-bootstrap")]
pub use host::password::local::{LocalPassphrase, RecoveryError};
#[cfg(target_os = "macos")]
mod keychain;
#[cfg(all(feature = "identity-bootstrap", any(target_os = "linux", test)))]
pub mod linux;
#[cfg(feature = "identity-bootstrap")]
mod passphrase;
#[cfg(feature = "identity-bootstrap")]
pub use passphrase::Passphrase;
#[cfg(test)]
mod tests;

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Protection {
    /// A non-exportable signing key. Neither file backend provides this.
    Hardware,
    /// Device protects the wrapping key, not the signing operation.
    HardwareWrapped,
    /// The OS protects the local key that wraps the signing material.
    Wrapped,
    /// Software wrapping with a supplied or derived key.
    Software,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct Policy {
    pub ml_dsa65: Protection,
    pub ed25519: Protection,
}

#[derive(Clone, Copy, Debug)]
struct Slot {
    owner: Custodian,
    id: [u8; 32],
}

struct Item {
    key: WrappingKey,
    // Stable for this item, distinct after deletion and recreation.
    reference: Zeroizing<Vec<u8>>,
}
trait Vault {
    #[cfg(feature = "identity-bootstrap")]
    fn namespace(&self) -> &str;
    /// Status only, without returning any key or prompting. Fail closed by default.
    #[cfg(feature = "identity-bootstrap")]
    fn require_absent(&self, _: Slot) -> Result<(), StoreError> {
        Err(Locked)
    }
    fn find(&self, slot: Slot) -> Result<Option<Item>, StoreError>;
    fn insert(&self, slot: Slot, key: &[u8]) -> Result<(), StoreError>;
}

/// The signed host must pin its own private application identifier from
/// trusted configuration, not a shared group or a value from the record.
#[derive(Debug)]
pub struct Platform {
    #[cfg(any(target_os = "macos", feature = "identity-bootstrap"))]
    group: String,
}
impl Platform {
    pub fn private_group(group: &str) -> Result<Self, StoreError> {
        #[cfg(all(test, feature = "identity-bootstrap"))]
        super::ordinary::PLATFORM.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        let (prefix, app) = group.split_once('.').ok_or(Locked)?;
        if prefix.len() != 10
            || !prefix
                .bytes()
                .all(|b| b.is_ascii_uppercase() || b.is_ascii_digit())
            || app.split('.').any(|part| {
                part.is_empty() || !part.bytes().all(|b| b.is_ascii_alphanumeric() || b == b'-')
            })
        {
            return Err(Locked);
        }
        Ok(Self {
            #[cfg(any(target_os = "macos", feature = "identity-bootstrap"))]
            group: group.to_owned(),
        })
    }
}

#[cfg(not(target_os = "macos"))]
impl Vault for Platform {
    #[cfg(feature = "identity-bootstrap")]
    fn namespace(&self) -> &str {
        &self.group
    }
    fn find(&self, _: Slot) -> Result<Option<Item>, StoreError> {
        Err(Locked)
    }
    fn insert(&self, _: Slot, _: &[u8]) -> Result<(), StoreError> {
        Err(Locked)
    }
}

/// A trusted adapter resolves a slot to an operation, never to raw key bytes.
/// Pin slot, policy and generation together until completion or fail closed.
/// A hardware adapter keeps the non-exportable key inside the device.
trait Provider {
    #[cfg(feature = "identity-bootstrap")]
    fn store(&self) -> (crate::KeyStore, &str);
    #[cfg(feature = "identity-bootstrap")]
    fn check_disabled(&self, _: Slot) -> Result<(), StoreError> {
        Err(Locked)
    }
    #[cfg(feature = "identity-bootstrap")]
    fn prepare(&self, _enrolled: bool) -> Result<(), StoreError> {
        Ok(())
    }
    fn policy(&self) -> Policy;
    fn resolve(&self, slot: Slot) -> Result<Option<Box<dyn Operation + '_>>, StoreError>;
    fn provision(&self, _: Slot) -> Result<(), StoreError> {
        Err(Locked)
    }
}

// Only trusted operations may certify fresh ciphertext or authenticated plaintext.
pub(super) struct Authenticated(());

/// Authenticate both custodian and slot. Return only fresh ciphertext on seal
/// and only verified plaintext on open. Never resolve a second key here.
trait Operation {
    fn identity(&self) -> Result<(Policy, [u8; 32]), StoreError>;
    fn seal(&self, plain: Zeroizing<Vec<u8>>) -> Result<Vec<u8>, StoreError>;
    fn open(&self, record: &Sealed) -> Result<Zeroizing<Vec<u8>>, StoreError>;
}

struct Envelope<K>(Slot, K, Policy, Zeroizing<Vec<u8>>);
impl<K: std::borrow::Borrow<WrappingKey>> Operation for Envelope<K> {
    fn identity(&self) -> Result<(Policy, [u8; 32]), StoreError> {
        let digest = self.1.borrow().fingerprint(&self.3);
        Ok((self.2, digest.as_ref().try_into().map_err(|_| Locked)?))
    }
    fn seal(&self, plain: Zeroizing<Vec<u8>>) -> Result<Vec<u8>, StoreError> {
        self.1.borrow().seal(self.0.owner, &self.0.id, plain)
    }
    fn open(&self, record: &Sealed) -> Result<Zeroizing<Vec<u8>>, StoreError> {
        self.1.borrow().open(self.0.owner, &self.0.id, record)
    }
}

impl Provider for WrappingKey {
    #[cfg(feature = "identity-bootstrap")]
    fn check_disabled(&self, _: Slot) -> Result<(), StoreError> {
        // Host-supplied material has no persistent provider slot.
        Ok(())
    }
    #[cfg(feature = "identity-bootstrap")]
    fn store(&self) -> (crate::KeyStore, &str) {
        (crate::KeyStore::External, "headless")
    }
    fn policy(&self) -> Policy {
        Policy::both(Protection::Software)
    }
    fn resolve(&self, slot: Slot) -> Result<Option<Box<dyn Operation + '_>>, StoreError> {
        Ok(Some(Box::new(Envelope(
            slot,
            self,
            self.policy(),
            Zeroizing::default(),
        ))))
    }
}

impl<V: Vault> Provider for V {
    #[cfg(feature = "identity-bootstrap")]
    fn check_disabled(&self, slot: Slot) -> Result<(), StoreError> {
        self.require_absent(slot)
    }
    #[cfg(feature = "identity-bootstrap")]
    fn store(&self) -> (crate::KeyStore, &str) {
        (crate::KeyStore::Platform, self.namespace())
    }
    fn policy(&self) -> Policy {
        Policy::both(Protection::Wrapped)
    }
    fn resolve(&self, slot: Slot) -> Result<Option<Box<dyn Operation + '_>>, StoreError> {
        Ok(self.find(slot)?.map(|item| -> Box<dyn Operation> {
            Box::new(Envelope(slot, item.key, self.policy(), item.reference))
        }))
    }
    fn provision(&self, slot: Slot) -> Result<(), StoreError> {
        let mut bytes = Zeroizing::new([0u8; 32]);
        getrandom::fill(bytes.as_mut()).map_err(|_| StoreError::EntropyUnavailable)?;
        self.insert(slot, bytes.as_ref())
    }
}

#[cfg(feature = "identity-bootstrap")]
impl Protection {
    fn tag(self) -> u8 {
        match self {
            Self::Software => 1,
            Self::Wrapped => 2,
            Self::HardwareWrapped => 3,
            Self::Hardware => 4,
        }
    }
}

impl Policy {
    fn both(level: Protection) -> Self {
        Self {
            ml_dsa65: level,
            ed25519: level,
        }
    }
}

/// No implicit environment, disk or interactive fallback. Pin the policy and
/// slot from trusted host state, never from an incoming record.
pub struct Secrets<'a> {
    slot: Slot,
    provider: &'a dyn Provider,
    policy: Policy,
    binding: std::sync::Arc<()>,
}
impl std::fmt::Debug for Secrets<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Secrets(..)")
    }
}

impl<'a> Secrets<'a> {
    #[cfg(feature = "identity-bootstrap")]
    pub(super) fn check_disabled(&self) -> Result<(), StoreError> {
        self.check()?;
        self.provider.check_disabled(self.slot)
    }
    #[cfg(feature = "identity-bootstrap")]
    pub(super) fn owner(&self) -> Custodian {
        self.slot.owner
    }
    #[cfg(feature = "identity-bootstrap")]
    pub(super) fn check_external_pair(&self, human: &Self) -> Result<(), StoreError> {
        // External operations use the key fingerprint without a slot or
        // persistent reference. Different slot pins alone prove nothing here.
        if self.provider.store().0 == crate::KeyStore::External
            && (self.slot.id == human.slot.id
                || self.lookup()?.ok_or(Locked)?.generation
                    == human.lookup()?.ok_or(Locked)?.generation)
        {
            return Err(StoreError::Conflict);
        }
        Ok(())
    }
    /// The host approves one provider per slot. Auto never tries a substitute.
    #[cfg(feature = "identity-bootstrap")]
    pub(super) fn pin(&self, requested: crate::KeyStore) -> Result<[u8; 32], StoreError> {
        use crate::KeyStore;
        use ring::digest::{Context, SHA256};
        self.check()?;
        let (store, namespace) = self.provider.store();
        if requested != KeyStore::Auto && requested != store {
            return Err(Locked);
        }
        let (tag, level) = match store {
            KeyStore::Auto => return Err(Locked),
            KeyStore::External => (b"external".as_slice(), Protection::Software),
            KeyStore::Passphrase => (b"passphrase".as_slice(), Protection::Software),
            KeyStore::Hardware => (b"hardware".as_slice(), Protection::HardwareWrapped),
            KeyStore::Platform => (b"platform".as_slice(), Protection::Wrapped),
        };
        if self.policy != Policy::both(level) || namespace.is_empty() {
            return Err(Locked);
        }
        let mut hash = Context::new(&SHA256);
        hash.update(b"vis:identity:protection\0");
        hash.update(self.slot.owner.tag());
        hash.update(&self.slot.id);
        hash.update(&[self.policy.ml_dsa65.tag(), self.policy.ed25519.tag()]);
        hash.update(tag);
        hash.update(b"\0");
        hash.update(namespace.as_bytes());
        hash.finish().as_ref().try_into().map_err(|_| Locked)
    }

    #[cfg(feature = "identity-bootstrap")]
    pub(super) fn probe(&self, enrolled: bool) -> Result<(), StoreError> {
        self.provider.prepare(enrolled)?;
        let found = self.lookup()?.is_some();
        // External material is supplied by the host. A pre-existing platform
        // item is not authority to adopt it into a new installation.
        if found != (enrolled || self.provider.store().0 == crate::KeyStore::External) {
            return Err(Locked);
        }
        Ok(())
    }

    #[cfg(feature = "identity-bootstrap")]
    pub(super) fn create_key(&self) -> Result<(), StoreError> {
        if self.provider.store().0 != crate::KeyStore::External {
            self.provision()?;
        }
        Ok(())
    }

    pub fn platform(
        platform: &'a Platform,
        owner: Custodian,
        id: [u8; 32],
        policy: Policy,
    ) -> Result<Self, StoreError> {
        Self::bind(Slot { owner, id }, policy, platform)
    }
    pub fn headless(
        owner: Custodian,
        id: [u8; 32],
        policy: Policy,
        key: &'a WrappingKey,
    ) -> Result<Self, StoreError> {
        Self::bind(Slot { owner, id }, policy, key)
    }
    fn bind(slot: Slot, policy: Policy, provider: &'a dyn Provider) -> Result<Self, StoreError> {
        // Both signing seeds share one envelope. Native signing cannot be
        // provided by an operation that decrypts those seeds into memory.
        if policy != provider.policy()
            || policy.ml_dsa65 != policy.ed25519
            || policy.ml_dsa65 == Protection::Hardware
        {
            return Err(Locked);
        }
        Ok(Self {
            slot,
            provider,
            policy,
            binding: std::sync::Arc::new(()),
        })
    }
    /// Only under the exclusive enrollment lock. Never overwrite an item.
    pub fn provision(&self) -> Result<(), StoreError> {
        self.check()?;
        self.provider.provision(self.slot)
    }
    fn check(&self) -> Result<(), StoreError> {
        #[cfg(all(test, feature = "identity-bootstrap"))]
        super::ordinary::PROVIDER.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        if self.policy != self.provider.policy() {
            return Err(Locked);
        }
        Ok(())
    }
}

/// A handle cannot be redirected to another slot or export the wrapping key.
pub struct Handle<'a> {
    provider: &'a dyn Provider,
    slot: Slot,
    policy: Policy,
    generation: Zeroizing<[u8; 32]>,
    binding: std::sync::Arc<()>,
}
impl std::fmt::Debug for Handle<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Handle(..)")
    }
}
impl Handle<'_> {
    fn operation(&self) -> Result<Box<dyn Operation + '_>, StoreError> {
        let op = self.provider.resolve(self.slot)?.ok_or(Locked)?;
        if self.provider.policy() != self.policy
            || op.identity()? != (self.policy, *self.generation)
        {
            return Err(Locked);
        }
        Ok(op)
    }
    #[cfg(feature = "identity-bootstrap")]
    pub(super) fn commitment(&self, pin: &[u8; 32]) -> ring::digest::Digest {
        let mut hash = ring::digest::Context::new(&ring::digest::SHA256);
        hash.update(b"vis:identity:enrollment\0");
        hash.update(pin);
        hash.update(self.generation.as_ref());
        hash.finish()
    }
    pub fn protection(&self) -> Result<Policy, StoreError> {
        self.operation()?;
        Ok(self.policy)
    }
    pub fn wrap(&self, plain: Vec<u8>) -> Result<Prepared, StoreError> {
        let plain = Zeroizing::new(plain);
        super::wrapping::check_plain(&plain)?;
        Prepared::authenticated(
            Authenticated(()),
            self.slot.owner,
            self.operation()?.seal(plain)?,
        )
    }
    pub fn unlock(&self, record: &Sealed) -> Result<Unlocked, StoreError> {
        Unlocked::authenticated(Authenticated(()), self.operation()?.open(record)?)
    }
}
impl<'a> IdentitySecrets<Sealed> for Secrets<'a> {
    type Handle = Handle<'a>;
    fn lookup(&self) -> Result<Option<Self::Handle>, StoreError> {
        self.check()?;
        let op = self.provider.resolve(self.slot)?;
        self.check()?;
        let Some(op) = op else { return Ok(None) };
        let (policy, generation) = op.identity()?;
        if policy != self.policy {
            return Err(Locked);
        }
        Ok(Some(Handle {
            provider: self.provider,
            slot: self.slot,
            policy: self.policy,
            generation: Zeroizing::new(generation),
            binding: self.binding.clone(),
        }))
    }
    fn validate(&self, record: &Sealed, handle: &Self::Handle) -> Result<(), StoreError> {
        if !std::sync::Arc::ptr_eq(&self.binding, &handle.binding) {
            return Err(Locked);
        }
        handle.unlock(record).map(|_| ())
    }
}
