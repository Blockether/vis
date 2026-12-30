//! Explicit host action only. One fresh salt and at most one seal per provider.
//! No password, KDF parameters or slot selection come from startup settings.
use super::{
    Custodian, Locked, Operation, Policy, Protection, Provider, Sealed, Secrets, Slot, StoreError,
    WrappingKey, Zeroizing,
};
use argon2::{Algorithm, Argon2, Block, Params, Version};
use std::sync::Mutex;
use vis_codec::lock::Lock;
use zeroize::Zeroize;

#[cfg(test)]
mod tests;

// A single canonical suite. Never allocate or choose work factors from a file.
const SUITE: &[u8] = b"vis:argon2id:v=19,m=65536,t=3,p=1\0";
const SALT: usize = 16;
const HEADER: usize = SUITE.len() + SALT;
const MEMORY: u32 = 65536;
static DERIVING: Mutex<()> = Mutex::new(());

struct Input<'a>(&'a mut [u8]);
impl Drop for Input<'_> {
    fn drop(&mut self) {
        self.0.zeroize();
    }
}

#[derive(Clone, Copy, PartialEq)]
enum State {
    Vacant,
    Ready,
    ReadOnly,
}

/// Bind to the trusted installation slot, never to an ID from the record.
/// Drop this provider after the operation to clear the derived key.
pub struct Passphrase {
    slot: Slot,
    salt: [u8; SALT],
    key: WrappingKey,
    state: Lock<State>,
}

impl std::fmt::Debug for Passphrase {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Passphrase(..)")
    }
}

impl Passphrase {
    pub(super) const NAMESPACE: &'static str = "argon2id";
    /// Call only after explicit consent to create a new record. Both constructors
    /// wipe the supplied buffer, including on failure. Use 1..=1024 opaque bytes.
    pub fn fresh(owner: Custodian, id: [u8; 32], password: &mut [u8]) -> Result<Self, StoreError> {
        Self::fresh_input(Slot { owner, id }, &Input(password))
    }

    fn fresh_input(slot: Slot, password: &Input<'_>) -> Result<Self, StoreError> {
        let mut salt = [0; SALT];
        getrandom::fill(&mut salt).map_err(|_| StoreError::EntropyUnavailable)?;
        Self::derive(slot, password, salt, State::Vacant)
    }

    /// Save this public salt with the trusted migration approval before staging.
    /// It is not a credential and does not authorize an unlock.
    pub fn change_salt(&self) -> Result<[u8; SALT], StoreError> {
        if self.state.get() != State::Ready {
            return Err(Locked);
        }
        Ok(self.salt)
    }

    /// Only for an approved, not yet staged record. If staging completed, use
    /// `unlock` on that record instead. Never generate a new salt on retry.
    pub fn resume_change(
        owner: Custodian,
        id: [u8; 32],
        password: &mut [u8],
        salt: [u8; SALT],
        approved: &[u8; 32],
    ) -> Result<Self, StoreError> {
        use vis_gateway_core::ports::identity::IdentitySecrets;
        let provider = Self::derive(Slot { owner, id }, &Input(password), salt, State::Ready)?;
        let secrets = provider.secrets(Policy::both(Protection::Software))?;
        let pin = secrets.pin(crate::KeyStore::Passphrase)?;
        if secrets.lookup()?.ok_or(Locked)?.commitment(&pin).as_ref() != approved {
            return Err(Locked);
        }
        Ok(provider)
    }

    /// Authenticate before returning a read-only provider. Never create on error.
    pub fn unlock(
        owner: Custodian,
        id: [u8; 32],
        password: &mut [u8],
        record: &Sealed,
    ) -> Result<Self, StoreError> {
        Self::unlock_input(Slot { owner, id }, &Input(password), record)
    }

    fn unlock_input(slot: Slot, password: &Input<'_>, record: &Sealed) -> Result<Self, StoreError> {
        let (salt, body) = split(record)?;
        let provider = Self::derive(slot, password, salt, State::ReadOnly)?;
        provider.key.open(slot.owner, &slot.id, &body)?;
        Ok(provider)
    }

    pub fn secrets(&self, policy: Policy) -> Result<Secrets<'_>, StoreError> {
        Secrets::bind(self.slot, policy, self)
    }

    fn derive(
        slot: Slot,
        password: &Input<'_>,
        salt: [u8; SALT],
        state: State,
    ) -> Result<Self, StoreError> {
        if !(1..=1024).contains(&password.0.len()) {
            return Err(Locked);
        }
        let params = Params::new(MEMORY, 3, 1, Some(32)).map_err(|_| Locked)?;
        let count = params.block_count();
        let kdf = Argon2::new(Algorithm::Argon2id, Version::V0x13, params);
        let _guard = DERIVING.lock().map_err(|_| Locked)?;
        let mut blocks = Zeroizing::new(Vec::new());
        blocks.try_reserve_exact(count).map_err(|_| Locked)?;
        blocks.resize(count, Block::new());
        let mut out = Zeroizing::new(vec![0; 32]);
        let context = [SUITE, slot.owner.tag(), &slot.id, &salt].concat();
        kdf.hash_password_into_with_memory(password.0, &context, &mut out, blocks.as_mut_slice())
            .map_err(|_| Locked)?;
        let key = WrappingKey::import(std::mem::take(&mut *out))?;
        Ok(Self {
            slot,
            salt,
            key,
            state: Lock::new(state),
        })
    }
}

/// Both providers live only for one host operation. Never release just one.
pub(super) struct LocalKeys {
    pub gateway: Passphrase,
    pub human: Passphrase,
}

impl LocalKeys {
    pub fn derive(
        gateway: Slot,
        human: Slot,
        password: &mut [u8],
        records: Option<(&Sealed, &Sealed)>,
    ) -> Result<Self, StoreError> {
        let input = Input(password);
        if !matches!(gateway.owner, Custodian::Gateway)
            || !matches!(human.owner, Custodian::Human)
            || gateway.id == human.id
        {
            return Err(Locked);
        }
        let (gateway, human) = match records {
            None => (
                Passphrase::fresh_input(gateway, &input)?,
                Passphrase::fresh_input(human, &input)?,
            ),
            Some((first, second)) => (
                Passphrase::unlock_input(gateway, &input, first)?,
                Passphrase::unlock_input(human, &input, second)?,
            ),
        };
        if gateway.salt == human.salt {
            return Err(Locked);
        }
        Ok(Self { gateway, human })
    }
}

fn split(record: &Sealed) -> Result<([u8; SALT], Sealed), StoreError> {
    let (header, bytes) = record
        .ciphertext()
        .split_at_checked(HEADER)
        .ok_or(StoreError::Corrupt)?;
    let salt = header
        .strip_prefix(SUITE)
        .ok_or(StoreError::Corrupt)?
        .try_into()
        .map_err(|_| StoreError::Corrupt)?;
    Ok((salt, Sealed::from_ciphertext(bytes.to_vec())?))
}

impl Provider for Passphrase {
    fn store(&self) -> (crate::KeyStore, &str) {
        (crate::KeyStore::Passphrase, Self::NAMESPACE)
    }
    fn policy(&self) -> Policy {
        Policy::both(Protection::Software)
    }
    fn resolve(&self, slot: Slot) -> Result<Option<Box<dyn Operation + '_>>, StoreError> {
        if slot.owner.tag() != self.slot.owner.tag() || slot.id != self.slot.id {
            return Err(Locked);
        }
        if self.state.get() == State::Vacant {
            return Ok(None);
        }
        Ok(Some(Box::new(self)))
    }
    fn provision(&self, slot: Slot) -> Result<(), StoreError> {
        if self.resolve(slot)?.is_some() {
            return Err(StoreError::Conflict);
        }
        self.state.set(State::Ready);
        Ok(())
    }
}

impl Operation for &Passphrase {
    fn identity(&self) -> Result<(Policy, [u8; 32]), StoreError> {
        let digest = self.key.fingerprint(&self.salt);
        Ok((
            self.policy(),
            digest.as_ref().try_into().map_err(|_| Locked)?,
        ))
    }
    fn seal(&self, plain: Zeroizing<Vec<u8>>) -> Result<Vec<u8>, StoreError> {
        if self.state.get() != State::Ready {
            return Err(Locked);
        }
        self.state.set(State::ReadOnly);
        let body = self.key.seal(self.slot.owner, &self.slot.id, plain)?;
        Ok([SUITE, &self.salt, &body].concat())
    }
    fn open(&self, record: &Sealed) -> Result<Zeroizing<Vec<u8>>, StoreError> {
        let (salt, body) = split(record)?;
        if salt != self.salt {
            return Err(Locked);
        }
        self.key.open(self.slot.owner, &self.slot.id, &body)
    }
}
