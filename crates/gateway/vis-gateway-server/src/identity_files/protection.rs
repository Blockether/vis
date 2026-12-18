//! Host-selected protection for one hybrid identity. Both signing keys live in
//! the same encrypted envelope. A Keychain item is not a hardware signer.
use super::{Custodian, Prepared, Sealed, Unlocked, WrappingKey};
use StoreError::Locked;
use vis_gateway_core::ports::identity::{IdentitySecrets, StoreError};
use zeroize::Zeroizing;

#[cfg(target_os = "macos")]
mod keychain;
#[cfg(test)]
mod tests;

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Protection {
    /// A non-exportable signing key. Neither file backend provides this.
    Hardware,
    /// The OS protects the local key that wraps the signing material.
    Wrapped,
    /// Operator supplies a high-entropy unlock key, not a password.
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

trait Vault {
    fn find(&self, slot: Slot) -> Result<Option<WrappingKey>, StoreError>;
    fn insert(&self, slot: Slot, key: &[u8]) -> Result<(), StoreError>;
}

/// The signed host must pin its own private application identifier from
/// trusted configuration, not a shared group or a value from the record.
#[derive(Debug)]
pub struct Platform {
    #[cfg(target_os = "macos")]
    group: String,
}
impl Platform {
    pub fn private_group(group: &str) -> Result<Self, StoreError> {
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
            #[cfg(target_os = "macos")]
            group: group.to_owned(),
        })
    }
}

#[cfg(not(target_os = "macos"))]
impl Vault for Platform {
    fn find(&self, _: Slot) -> Result<Option<WrappingKey>, StoreError> {
        Err(Locked)
    }
    fn insert(&self, _: Slot, _: &[u8]) -> Result<(), StoreError> {
        Err(Locked)
    }
}

enum Source<'a> {
    Platform(&'a dyn Vault),
    Headless(&'a WrappingKey),
}

/// No implicit environment, disk or interactive fallback. Pin the policy and
/// slot from trusted host state, never from an incoming record.
pub struct Secrets<'a> {
    slot: Slot,
    source: Source<'a>,
}
impl std::fmt::Debug for Secrets<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Secrets(..)")
    }
}

impl<'a> Secrets<'a> {
    #[cfg(feature = "identity-bootstrap")]
    pub(super) fn owner(&self) -> Custodian {
        self.slot.owner
    }
    pub fn platform(
        platform: &'a Platform,
        owner: Custodian,
        id: [u8; 32],
        policy: Policy,
    ) -> Result<Self, StoreError> {
        Self::bind(Slot { owner, id }, policy, Source::Platform(platform))
    }
    pub fn headless(
        owner: Custodian,
        id: [u8; 32],
        policy: Policy,
        key: &'a WrappingKey,
    ) -> Result<Self, StoreError> {
        Self::bind(Slot { owner, id }, policy, Source::Headless(key))
    }
    fn bind(slot: Slot, policy: Policy, source: Source<'a>) -> Result<Self, StoreError> {
        let actual = match source {
            Source::Platform(_) => Protection::Wrapped,
            Source::Headless(_) => Protection::Software,
        };
        if policy.ml_dsa65 != actual || policy.ed25519 != actual {
            return Err(Locked);
        }
        Ok(Self { slot, source })
    }

    /// Separate from lookup. Only for explicit enrollment under a slot lock.
    /// Never replace an existing item or silently regenerate a missing key.
    pub fn provision(&self) -> Result<(), StoreError> {
        let Source::Platform(vault) = self.source else {
            return Err(Locked);
        };
        let mut bytes = Zeroizing::new([0u8; 32]);
        getrandom::fill(bytes.as_mut()).map_err(|_| StoreError::EntropyUnavailable)?;
        vault.insert(self.slot, bytes.as_ref())
    }
}

/// A handle cannot be redirected to another slot or export the wrapping key.
pub struct Handle<'a> {
    slot: Slot,
    key: Key<'a>,
}
enum Key<'a> {
    Platform(&'a dyn Vault, ring::digest::Digest),
    Borrowed(&'a WrappingKey),
}
impl std::fmt::Debug for Handle<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Handle(..)")
    }
}
impl Handle<'_> {
    // Never cache a platform unlock. Reject a replacement even for writes.
    fn with_key<T>(
        &self,
        use_key: impl FnOnce(&WrappingKey) -> Result<T, StoreError>,
    ) -> Result<T, StoreError> {
        match &self.key {
            Key::Platform(vault, expected) => {
                let key = vault.find(self.slot)?.ok_or(Locked)?;
                if key.fingerprint().as_ref() != expected.as_ref() {
                    return Err(Locked);
                }
                use_key(&key)
            }
            Key::Borrowed(k) => use_key(k),
        }
    }
    pub fn wrap(&self, plain: Vec<u8>) -> Result<Prepared, StoreError> {
        let mut plain = Zeroizing::new(plain);
        self.with_key(|key| key.wrap(self.slot.owner, &self.slot.id, std::mem::take(&mut *plain)))
    }
    pub fn unlock(&self, record: &Sealed) -> Result<Unlocked, StoreError> {
        self.with_key(|key| key.unlock(self.slot.owner, &self.slot.id, record))
    }
}
impl<'a> IdentitySecrets<Sealed> for Secrets<'a> {
    type Handle = Handle<'a>;
    fn lookup(&self) -> Result<Option<Self::Handle>, StoreError> {
        let key = match self.source {
            Source::Platform(v) => v
                .find(self.slot)?
                .map(|key| Key::Platform(v, key.fingerprint())),
            Source::Headless(key) => Some(Key::Borrowed(key)),
        };
        Ok(key.map(|key| Handle {
            slot: self.slot,
            key,
        }))
    }
    fn validate(&self, record: &Sealed, handle: &Self::Handle) -> Result<(), StoreError> {
        if self.slot.id != handle.slot.id || self.slot.owner.tag() != handle.slot.owner.tag() {
            return Err(Locked);
        }
        match (&self.source, &handle.key) {
            (Source::Platform(a), Key::Platform(b, _)) if std::ptr::eq(*a, *b) => (),
            (Source::Headless(a), Key::Borrowed(b)) if std::ptr::eq(*a, *b) => (),
            _ => return Err(Locked),
        }
        handle.unlock(record).map(|_| ())
    }
}
