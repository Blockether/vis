//! Key imports are structural only. The caller chooses the expected algorithm from trusted
//! policy. A matching tag and length do not validate a key or prove ownership.
#![cfg_attr(
    not(test),
    deny(
        clippy::unwrap_used,
        clippy::expect_used,
        clippy::panic,
        clippy::unreachable,
        clippy::string_slice
    )
)]
#![forbid(unsafe_code)]

mod canonical;
pub use canonical::canonicalize;
pub mod delegation;
pub mod genesis;
pub mod jws;

use sha2::{Digest, Sha256};
use std::{fmt, marker::PhantomData};
use zeroize::Zeroizing;

/// Stable digest of a canonical genesis body, not a current key fingerprint.
/// The caller supplies the immutable body only (no ID, envelope or profile).
/// This checks encoding, not the genesis schema, signatures or trust.
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub struct IdentityId([u8; 32]);

impl IdentityId {
    /// Restore a previously pinned digest. This does not verify a genesis or establish trust.
    pub fn from_digest(digest: [u8; 32]) -> Self {
        Self(digest)
    }

    pub fn from_genesis(body: &[u8]) -> Result<Self, jws::Invalid> {
        if canonicalize(body)? != body {
            return Err(jws::Invalid);
        }
        Ok(Self(
            Sha256::new()
                .chain_update(b"vis:identity:genesis\0")
                .chain_update(body)
                .finalize()
                .into(),
        ))
    }

    pub fn as_bytes(&self) -> &[u8; 32] {
        &self.0
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Algorithm {
    Ed25519,
    MlDsa65,
    MlKem768,
}

impl Algorithm {
    fn name(self) -> &'static str {
        match self {
            Self::Ed25519 => "Ed25519",
            Self::MlDsa65 => "ML-DSA-65",
            Self::MlKem768 => "ML-KEM-768",
        }
    }
}

mod private {
    pub trait Sealed {}
}

pub trait Scheme: private::Sealed {
    const ALGORITHM: Algorithm;
    const PUBLIC_LEN: usize;
    const SEED_LEN: usize;
}

pub trait Signing: Scheme {}
pub trait Encapsulation: Scheme {}

#[derive(Debug, PartialEq, Eq)]
pub enum Ed25519 {}
#[derive(Debug, PartialEq, Eq)]
pub enum MlDsa65 {}
#[derive(Debug, PartialEq, Eq)]
pub enum MlKem768 {}

impl private::Sealed for Ed25519 {}
impl private::Sealed for MlDsa65 {}
impl private::Sealed for MlKem768 {}
impl Signing for Ed25519 {}
impl Signing for MlDsa65 {}
impl Encapsulation for MlKem768 {}

impl Scheme for Ed25519 {
    const ALGORITHM: Algorithm = Algorithm::Ed25519;
    const PUBLIC_LEN: usize = 32;
    const SEED_LEN: usize = 32;
}
impl Scheme for MlDsa65 {
    const ALGORITHM: Algorithm = Algorithm::MlDsa65;
    const PUBLIC_LEN: usize = 1952;
    const SEED_LEN: usize = 32;
}
impl Scheme for MlKem768 {
    const ALGORITHM: Algorithm = Algorithm::MlKem768;
    const PUBLIC_LEN: usize = 1184;
    const SEED_LEN: usize = 64;
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Material {
    Public,
    Seed,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ImportError {
    Algorithm,
    Material,
    Length,
}

// Own the buffer before any fallible check. Mismatched tags can hide secret data.
fn import<A: Scheme>(
    algorithm: Algorithm,
    material: Material,
    bytes: Vec<u8>,
    expected: Material,
) -> Result<Zeroizing<Vec<u8>>, ImportError> {
    let bytes = Zeroizing::new(bytes);
    if algorithm != A::ALGORITHM {
        return Err(ImportError::Algorithm);
    }
    if material != expected {
        return Err(ImportError::Material);
    }
    let size = match expected {
        Material::Public => A::PUBLIC_LEN,
        Material::Seed => A::SEED_LEN,
    };
    if bytes.len() != size {
        return Err(ImportError::Length);
    }
    Ok(bytes)
}

/// Encoded public bytes, not yet validated by a provider.
/// ```compile_fail
/// use vis_crypto::{Signing, PublicKey, MlKem768};
/// fn verify<A: Signing>(_: &PublicKey<A>) {}
/// fn wrong(key: &PublicKey<MlKem768>) { verify(key); }
/// ```
pub struct PublicKey<A: Scheme>(Zeroizing<Vec<u8>>, PhantomData<A>);

impl<A: Scheme> PublicKey<A> {
    pub fn import(
        algorithm: Algorithm,
        material: Material,
        bytes: Vec<u8>,
    ) -> Result<Self, ImportError> {
        import::<A>(algorithm, material, bytes, Material::Public)
            .map(|data| Self(data, PhantomData))
    }

    /// Local identifier, not a wire ID or a trust decision.
    pub fn fingerprint(&self) -> Fingerprint<A> {
        let digest = Sha256::new()
            .chain_update(b"vis:key-fingerprint\0")
            .chain_update(A::ALGORITHM.name())
            .chain_update([0])
            .chain_update(self.0.as_slice())
            .finalize();
        Fingerprint(digest.into(), PhantomData)
    }
}

impl<A: Scheme> fmt::Debug for PublicKey<A> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_tuple("PublicKey").field(&A::ALGORITHM).finish()
    }
}

#[derive(Debug, Eq, PartialEq)]
pub struct Fingerprint<A: Scheme>([u8; 32], PhantomData<A>);

impl<A: Scheme> Fingerprint<A> {
    pub fn as_bytes(&self) -> &[u8; 32] {
        &self.0
    }
}

/// Owned seed, never an expanded private key. The caller must handle prior copies.
/// ```compile_fail
/// use vis_crypto::{SecretSeed, Ed25519};
/// fn wrong(seed: &SecretSeed<Ed25519>) { println!("{seed}"); }
/// ```
/// ```compile_fail
/// use vis_crypto::{SecretSeed, Ed25519};
/// fn wrong(seed: &SecretSeed<Ed25519>) { seed.fingerprint(); }
/// ```
/// ```compile_fail
/// use vis_crypto::{SecretSeed, Ed25519};
/// fn export(seed: &SecretSeed<Ed25519>) { let _ = serde_json::to_vec(seed); }
/// ```
pub struct SecretSeed<A: Scheme> {
    bytes: Zeroizing<Vec<u8>>,
    _scheme: PhantomData<A>,
}

impl<A: Scheme> SecretSeed<A> {
    pub fn import(
        algorithm: Algorithm,
        material: Material,
        bytes: Vec<u8>,
    ) -> Result<Self, ImportError> {
        import::<A>(algorithm, material, bytes, Material::Seed).map(|data| Self {
            bytes: data,
            _scheme: PhantomData,
        })
    }
}

impl<A: Scheme> fmt::Debug for SecretSeed<A> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("SecretSeed([REDACTED])")
    }
}
