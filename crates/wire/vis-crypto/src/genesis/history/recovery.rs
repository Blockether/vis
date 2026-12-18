//! Offline backup of the two recovery seeds only. The host supplies a strong
//! passphrase, independent of login credentials, and fresh OS randomness.
//! Format: 32-byte salt, 12-byte nonce, encrypted ML-DSA and Ed25519 seeds,
//! 16-byte tag. The pinned genesis ID is associated data, not a kit claim.
use super::{History, Invalid, Journal, Record, SigningPair};
use crate::{Algorithm, IdentityId, Material, SecretSeed};
use ring::{aead, pbkdf2, rand::SecureRandom};
use std::num::NonZeroU32;
use zeroize::Zeroizing;

/// The host must stage the new offline kit durably without overwriting the old
/// one. Keep the new identity keys separately. Serialize recovery with revocation
/// changes. `current` must also require synchronized denials; `append` must keep
/// all denials and atomically compare the synchronized state or fail closed.
pub trait RecoveryStore: Journal {
    fn stage(&mut self, id: IdentityId, next: &[u8]) -> bool;
}

/// Consume the passphrase without exposing its contents through diagnostics.
pub struct Passphrase(Zeroizing<Vec<u8>>);
impl std::fmt::Debug for Passphrase {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Passphrase(..)")
    }
}
impl Passphrase {
    pub fn new(bytes: Vec<u8>) -> Result<Self, Invalid> {
        let bytes = Zeroizing::new(bytes);
        if !(16..=1024).contains(&bytes.len()) {
            return Err(Invalid);
        }
        Ok(Self(bytes))
    }
    fn derive(&self, salt: &[u8]) -> Result<aead::LessSafeKey, Invalid> {
        let mut key = Zeroizing::new([0; 32]);
        pbkdf2::derive(
            pbkdf2::PBKDF2_HMAC_SHA256,
            NonZeroU32::new(600_000).ok_or(Invalid)?,
            salt,
            &self.0,
            key.as_mut(),
        );
        let raw =
            aead::UnboundKey::new(&aead::CHACHA20_POLY1305, key.as_ref()).map_err(|_| Invalid)?;
        Ok(aead::LessSafeKey::new(raw))
    }
}
fn aad(id: IdentityId) -> aead::Aad<Vec<u8>> {
    aead::Aad::from([b"vis:offline-recovery\0".as_slice(), id.as_bytes()].concat())
}
fn seal(id: IdentityId, keys: &SigningPair, password: Passphrase) -> Result<Vec<u8>, Invalid> {
    let mut salt = [0; 32];
    let mut nonce = [0; 12];
    let rng = ring::rand::SystemRandom::new();
    rng.fill(&mut salt).map_err(|_| Invalid)?;
    rng.fill(&mut nonce).map_err(|_| Invalid)?;
    let key = password.derive(&salt)?;
    let mut seeds = Zeroizing::new(Vec::with_capacity(64));
    seeds.extend_from_slice(&keys.ml.bytes);
    seeds.extend_from_slice(&keys.ed.bytes);
    let tag = key
        .seal_in_place_separate_tag(
            aead::Nonce::assume_unique_for_key(nonce),
            aad(id),
            &mut seeds,
        )
        .map_err(|_| Invalid)?;
    Ok([salt.as_slice(), &nonce, &seeds, tag.as_ref()].concat())
}
fn open(id: IdentityId, kit: &[u8], password: Passphrase) -> Result<SigningPair, Invalid> {
    if kit.len() != 124 {
        return Err(Invalid);
    }
    let (salt, rest) = kit.split_first_chunk::<32>().ok_or(Invalid)?;
    let (nonce, data) = rest.split_first_chunk::<12>().ok_or(Invalid)?;
    let mut buf = Zeroizing::new(data.to_vec());
    let seeds = password
        .derive(salt)?
        .open_in_place(
            aead::Nonce::assume_unique_for_key(*nonce),
            aad(id),
            &mut buf,
        )
        .map_err(|_| Invalid)?;
    let (ml, ed) = seeds.split_at_checked(32).ok_or(Invalid)?;
    Ok(SigningPair {
        ml: SecretSeed::import(Algorithm::MlDsa65, Material::Seed, ml.to_vec())
            .map_err(|_| Invalid)?,
        ed: SecretSeed::import(Algorithm::Ed25519, Material::Seed, ed.to_vec())
            .map_err(|_| Invalid)?,
    })
}
impl History {
    /// Reject ordinary identity keys, mixed pairs and obsolete recovery keys.
    pub fn export_kit(
        &self,
        journal: &impl Journal,
        keys: &SigningPair,
        password: Passphrase,
    ) -> Result<Vec<u8>, Invalid> {
        let public = keys.public_keys()?;
        if self.blocked || self.heads.is_empty() || !journal.current(self.id, self.seal) {
            return Err(Invalid);
        }
        for head in &self.heads {
            let trusted = &self.nodes.get(head).ok_or(Invalid)?.recovery;
            if public.ml.0 != trusted.ml.0 || public.ed.0 != trusted.ed.0 {
                return Err(Invalid);
            }
        }
        seal(self.id, keys, password)
    }
    /// Recover only after replaying authenticated history on the clean host.
    /// No decrypted recovery key or reusable signing capability is returned.
    pub fn recover(
        &mut self,
        store: &mut impl RecoveryStore,
        kit: &[u8],
        password: Passphrase,
        new: &SigningPair,
        replacement: &SigningPair,
        next_password: Passphrase,
    ) -> Result<Record, Invalid> {
        let change = {
            let old = open(self.id, kit, password)?;
            self.sign(store, &old, new, Some(replacement))?
        };
        let next = seal(self.id, replacement, next_password)?;
        if !store.stage(self.id, &next) {
            return Err(Invalid);
        }
        self.apply(store, &change)?;
        Ok(change)
    }
}
