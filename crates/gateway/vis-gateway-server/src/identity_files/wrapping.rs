//! ChaCha20-Poly1305, one random nonce per creation. The host supplies an
//! independent random 256-bit key per slot, never a password or a signing key.
use super::{Custodian, MAX, Sealed, protection::Authenticated};
use ring::aead::{Aad, CHACHA20_POLY1305, LessSafeKey, Nonce, UnboundKey};
use vis_gateway_core::ports::identity::StoreError::{self, Corrupt, Locked};
use zeroize::Zeroizing;

#[cfg(test)]
mod tests;

const NONCE: usize = 12;
const OVERHEAD: usize = NONCE + 16;

pub(super) fn check_plain(data: &[u8]) -> Result<(), StoreError> {
    if !(1..=MAX - OVERHEAD).contains(&data.len()) {
        return Err(Corrupt);
    }
    Ok(())
}

/// Created only by authenticated encryption, never by loading a file.
#[derive(Debug)]
pub struct Prepared(Sealed, Custodian);
impl Prepared {
    pub(super) fn authenticated(
        _: Authenticated,
        owner: Custodian,
        bytes: Vec<u8>,
    ) -> Result<Self, StoreError> {
        Ok(Self(Sealed::from_ciphertext(bytes)?, owner))
    }
    pub fn as_sealed(&self) -> &Sealed {
        &self.0
    }
    pub(super) fn for_owner(&self, owner: Custodian) -> Result<&Sealed, StoreError> {
        if self.1.tag() != owner.tag() {
            return Err(Corrupt);
        }
        Ok(&self.0)
    }
}

pub struct WrappingKey(Zeroizing<Vec<u8>>);
pub struct Unlocked(Zeroizing<Vec<u8>>);

impl std::fmt::Debug for WrappingKey {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("WrappingKey(..)")
    }
}
impl std::fmt::Debug for Unlocked {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Unlocked(..)")
    }
}
impl Unlocked {
    pub(super) fn authenticated(
        _: Authenticated,
        data: Zeroizing<Vec<u8>>,
    ) -> Result<Self, StoreError> {
        check_plain(&data)?;
        Ok(Self(data))
    }
    /// Keep use inside the custodian. Do not copy bytes into reports or logs.
    pub fn expose(&self) -> &[u8] {
        &self.0
    }
}

fn binding(owner: Custodian, slot: &[u8; 32]) -> Aad<Vec<u8>> {
    Aad::from(
        [
            b"vis:identity:chacha20-poly1305\0".as_slice(),
            owner.tag(),
            slot,
        ]
        .concat(),
    )
}

impl WrappingKey {
    pub(super) fn fingerprint(&self, reference: &[u8]) -> ring::digest::Digest {
        let mut digest = ring::digest::Context::new(&ring::digest::SHA256);
        digest.update(&self.0);
        digest.update(reference);
        digest.finish()
    }

    pub fn import(bytes: Vec<u8>) -> Result<Self, StoreError> {
        let key = Zeroizing::new(bytes);
        if key.len() != CHACHA20_POLY1305.key_len() {
            return Err(Locked);
        }
        Ok(Self(key))
    }
    fn cipher(&self) -> Result<LessSafeKey, StoreError> {
        UnboundKey::new(&CHACHA20_POLY1305, &self.0)
            .map(LessSafeKey::new)
            .map_err(|_| Locked)
    }
    pub fn wrap(
        &self,
        owner: Custodian,
        slot: &[u8; 32],
        plaintext: Vec<u8>,
    ) -> Result<Prepared, StoreError> {
        let bytes = self.seal(owner, slot, Zeroizing::new(plaintext))?;
        Ok(Prepared(Sealed(bytes), owner))
    }
    pub(super) fn seal(
        &self,
        owner: Custodian,
        slot: &[u8; 32],
        mut data: Zeroizing<Vec<u8>>,
    ) -> Result<Vec<u8>, StoreError> {
        check_plain(&data)?;
        let mut nonce = [0; NONCE];
        getrandom::fill(&mut nonce).map_err(|_| StoreError::EntropyUnavailable)?;
        let tag = self
            .cipher()?
            .seal_in_place_separate_tag(
                Nonce::assume_unique_for_key(nonce),
                binding(owner, slot),
                &mut data,
            )
            .map_err(|_| Corrupt)?;
        Ok([nonce.as_slice(), data.as_slice(), tag.as_ref()].concat())
    }
    pub fn unlock(
        &self,
        owner: Custodian,
        slot: &[u8; 32],
        record: &Sealed,
    ) -> Result<Unlocked, StoreError> {
        self.open(owner, slot, record).map(Unlocked)
    }
    pub(super) fn open(
        &self,
        owner: Custodian,
        slot: &[u8; 32],
        record: &Sealed,
    ) -> Result<Zeroizing<Vec<u8>>, StoreError> {
        let (nonce, ciphertext) = record.0.split_at_checked(NONCE).ok_or(Corrupt)?;
        let nonce = Nonce::try_assume_unique_for_key(nonce).map_err(|_| Corrupt)?;
        let mut data = Zeroizing::new(ciphertext.to_vec());
        let len = self
            .cipher()?
            .open_in_place(nonce, binding(owner, slot), &mut data)
            .map_err(|_| Locked)?
            .len();
        if len == 0 {
            return Err(Corrupt);
        }
        data.truncate(len);
        Ok(data)
    }
}

impl Sealed {
    pub(super) fn from_ciphertext(bytes: Vec<u8>) -> Result<Self, StoreError> {
        if !(OVERHEAD + 1..=MAX).contains(&bytes.len()) {
            return Err(Corrupt);
        }
        Ok(Self(bytes))
    }
}
