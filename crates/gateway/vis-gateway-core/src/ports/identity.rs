//! One host-selected custodian and slot. The core never selects a path,
//! receives private key bytes or infers ownership from the local installation.
use super::{Clock, Random};

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum StoreError {
    Locked,
    Corrupt,
    Unreadable,
    Conflict,
    EntropyUnavailable,
}

/// The host bounds and validates the envelope before returning it. Only a
/// confirmed missing slot is None. A zero-length or partial file is corrupt.
pub trait IdentityFiles {
    type Envelope;
    /// A newly protected record, distinct from untrusted input on disk.
    type Prepared;
    fn load(&self) -> Result<Option<Self::Envelope>, StoreError>;

    /// Atomically install without replacement. A concurrent winner is Conflict.
    /// Report success only after durable publication.
    fn create(&self, envelope: &Self::Prepared) -> Result<(), StoreError>;
}

/// Return an opaque handle bound to this custodian, never exported secrets.
/// None means confirmed absence, not an inaccessible or locked keychain.
pub trait IdentitySecrets<E> {
    type Handle;
    fn lookup(&self) -> Result<Option<Self::Handle>, StoreError>;
    /// Authenticate the envelope and its binding to the key and slot.
    fn validate(&self, envelope: &E, key: &Self::Handle) -> Result<(), StoreError>;
}

/// Non-secret metadata for a proposed record, not key material or authority.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct RecordStamp {
    pub created_at: u64,
    pub nonce: [u8; 32],
}

pub struct IdentityStorage<'a, F, S> {
    pub files: &'a F,
    pub secrets: &'a S,
    pub clock: &'a dyn Clock,
    /// Supply a cryptographically secure source in production.
    pub entropy: &'a dyn Random,
}

impl<F, S> std::fmt::Debug for IdentityStorage<'_, F, S> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("IdentityStorage").finish_non_exhaustive()
    }
}

impl<F: IdentityFiles, S: IdentitySecrets<F::Envelope>> IdentityStorage<'_, F, S> {
    /// Inspect under the host's slot lock. Absence is not permission to enroll.
    pub fn inspect(&self) -> Result<Option<F::Envelope>, StoreError> {
        match (self.files.load()?, self.secrets.lookup()?) {
            (None, None) => Ok(None),
            (Some(envelope), Some(key)) => {
                self.secrets.validate(&envelope, &key)?;
                Ok(Some(envelope))
            }
            _ => Err(StoreError::Corrupt),
        }
    }

    pub fn stamp(&self) -> Result<RecordStamp, StoreError> {
        let mut nonce = [0; 32];
        if !self.entropy.fill(&mut nonce) {
            return Err(StoreError::EntropyUnavailable);
        }
        Ok(RecordStamp {
            created_at: self.clock.wall_ms(),
            nonce,
        })
    }
}
