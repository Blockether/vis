//! Host only. Local pins already commit the human and gateway atomically.
//! Remote: empty -> invited -> owned. Only new remote enrollment creates
//! empty state. Missing state is never permission to issue another invitation.
//! Like pins, this private directory needs trusted same-UID rollback protection.
use super::{KeyStore, Startup, read_record};
use crate::identity_files::LocalFiles;
use ring::{
    digest::{Context as Hash, SHA256},
    hmac,
};
use std::{fs::File, os::fd::AsRawFd, path::Path};
use vis_crypto::{
    IdentityId,
    genesis::{
        Kind,
        history::{History, Journal},
    },
    jws::{Context, Purpose},
};
use vis_gateway_core::ports::identity::StoreError::{self, Conflict, Corrupt, Unreadable};
use zeroize::Zeroizing;

const STATE: &std::ffi::CStr = c"installation.owner";
const NEXT: &std::ffi::CStr = c"installation.owner.next";
const EMPTY: u8 = 0;
const INVITED: u8 = 1;
const OWNED: u8 = 2;

pub(super) fn vacant(dir: &File) -> Result<bool, StoreError> {
    Ok(read_record(dir, STATE)?.is_none() && read_record(dir, NEXT)?.is_none())
}

// Checksum detects damage and cross-installation copies, not a malicious host.
fn encode(gateway: IdentityId, tag: u8, value: &[u8; 32]) -> Vec<u8> {
    let mut hash = Hash::new(&SHA256);
    hash.update(b"vis:installation:owner\0");
    hash.update(gateway.as_bytes());
    hash.update(&[tag]);
    hash.update(value);
    let mut bytes = vec![tag];
    bytes.extend_from_slice(value);
    bytes.extend_from_slice(hash.finish().as_ref());
    bytes
}

pub(super) fn initialize(files: &LocalFiles, gateway: IdentityId) -> Result<(), StoreError> {
    files.install(STATE, &[&encode(gateway, EMPTY, &[0; 32])])
}

pub(super) fn read(dir: &File, gateway: IdentityId) -> Result<(u8, [u8; 32]), StoreError> {
    // An interrupted transition requires host reconciliation, never a retry
    // against the old state while a durable successor exists.
    if read_record(dir, NEXT)?.is_some() {
        return Err(Corrupt);
    }
    let bytes = read_record(dir, STATE)?.ok_or(Corrupt)?;
    let (&tag, rest) = bytes.split_first().ok_or(Corrupt)?;
    let value = rest.first_chunk::<32>().ok_or(Corrupt)?;
    if !matches!(tag, EMPTY | INVITED | OWNED)
        || (tag == EMPTY && *value != [0; 32])
        || encode(gateway, tag, value) != bytes
    {
        return Err(Corrupt);
    }
    Ok((tag, *value))
}

// Only under both startup locks, after validating the exact predecessor.
fn commit(
    files: &LocalFiles,
    gateway: IdentityId,
    tag: u8,
    value: &[u8; 32],
) -> Result<(), StoreError> {
    files.install(NEXT, &[&encode(gateway, tag, value)])?;
    let fd = files.dir.as_raw_fd();
    // SAFETY: both fixed names are NUL terminated and the directory is pinned.
    if unsafe { libc::renameat(fd, NEXT.as_ptr(), fd, STATE.as_ptr()) } != 0 {
        return Err(Unreadable);
    }
    files.dir.sync_all().map_err(|_| Unreadable)
}

fn verifier(secret: &[u8; 32], gateway: IdentityId) -> hmac::Key {
    let key = hmac::Key::new(hmac::HMAC_SHA256, secret);
    let derived = hmac::sign(&key, gateway.as_bytes());
    hmac::Key::new(hmac::HMAC_SHA256, derived.as_ref())
}
const CHECK: &[u8] = b"vis:owner:invitation";

/// Only expose to the administrator's private delivery channel.
pub struct Invitation(Zeroizing<[u8; 32]>);

impl std::fmt::Debug for Invitation {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Invitation(..)")
    }
}

impl Invitation {
    pub fn expose(&self) -> &[u8; 32] {
        &self.0
    }
}

/// Only single-owner installations. A transferable role must use a live roster
/// instead. Never treat a missing membership row as permission to use these pins.
pub(crate) struct OwnerPins {
    gateway: IdentityId,
    human: [u8; 32],
    protection: super::ProtectionPins,
    records: Records,
}

#[derive(PartialEq)]
struct Records {
    pins: Vec<u8>,
    gateway: SlotRecord,
    local: Option<SlotRecord>,
    remote: Option<[u8; 32]>,
}

#[derive(PartialEq)]
struct SlotRecord {
    sealed: [u8; 32],
    generation: [u8; 32],
}

impl Startup<'_> {
    fn owner_records(
        &self,
        dir: &File,
        gateway: IdentityId,
        initial: bool,
    ) -> Result<Records, StoreError> {
        use vis_gateway_core::ports::identity::{IdentityFiles, IdentitySecrets};
        let check = |slot: &super::Slot<'_>| {
            let pin = slot.secrets.pin(KeyStore::Auto)?;
            slot.reserve(&pin, true)?;
            let sealed = slot.files.load()?.ok_or(Corrupt)?;
            let handle = slot.secrets.lookup()?.ok_or(StoreError::Locked)?;
            let generation = handle.commitment(&pin);
            // Authenticate this exact generation against the envelope at bind.
            // A provider can change independently of the installation locks.
            if initial
                && !handle
                    .unlock(&sealed)?
                    .expose()
                    .starts_with(generation.as_ref())
            {
                return Err(Conflict);
            }
            Ok::<_, StoreError>(SlotRecord {
                sealed: vis_codec::etag::sha256(sealed.ciphertext()),
                generation: generation.as_ref().try_into().map_err(|_| Corrupt)?,
            })
        };
        if read_record(dir, super::activation::PENDING)?.is_some() {
            return Err(Conflict);
        }
        let pins = read_record(dir, super::PINS)?.ok_or(Corrupt)?;
        let remote = if self.local.is_some() {
            if !vacant(dir)? {
                return Err(Conflict);
            }
            None
        } else {
            if pins.first() != Some(&super::REMOTE) {
                return Err(Conflict);
            }
            let (OWNED, human) = read(dir, gateway)? else {
                return Err(Conflict);
            };
            Some(human)
        };
        Ok(Records {
            pins,
            gateway: check(&self.gateway)?,
            local: self.local.as_ref().map(check).transpose()?,
            remote,
        })
    }

    pub(crate) fn pin_owner(&self) -> Result<OwnerPins, StoreError> {
        let (dir, _local) = self.lock_slots()?;
        let installation = self.open_locked(&dir, KeyStore::Auto, false)?;
        let records = self.owner_records(&dir, installation.gateway, true)?;
        let human = installation
            .owner
            .map(|id| *id.as_bytes())
            .or(records.remote)
            .ok_or(Conflict)?;
        Ok(OwnerPins {
            gateway: installation.gateway,
            human,
            protection: installation.protection,
            records,
        })
    }

    /// Check the exact records verified at startup. Never decrypt identities on the
    /// request path or wait on an installation lock under the credential gate.
    pub(crate) fn with_pinned_owner<T>(
        &self,
        pins: &OwnerPins,
        gateway: IdentityId,
        human: IdentityId,
        commit: impl FnOnce() -> T,
    ) -> Result<T, StoreError> {
        if gateway != pins.gateway || human.as_bytes() != &pins.human {
            return Err(Conflict);
        }
        let (dir, _local) = self.lock_with(|slot| {
            let dir = super::lock_dir(slot)?;
            dir.try_lock().map_err(|_| Conflict)?;
            Ok(dir)
        })?;
        let protection =
            super::ProtectionPins::select(&self.gateway, self.local.as_ref(), KeyStore::Auto)?;
        if protection != pins.protection
            || self.owner_records(&dir, gateway, false)? != pins.records
        {
            return Err(Conflict);
        }
        Ok(commit())
    }

    /// A binding, not a login. Callers must still authenticate the current human.
    pub fn installation_owner(&self, home: &Path) -> Result<Option<[u8; 32]>, StoreError> {
        if home != self.home || !home.is_absolute() {
            return Err(Conflict);
        }
        let (dir, _local) = self.lock_slots()?;
        let installation = self.open_locked(&dir, KeyStore::Auto, false)?;
        if let Some(human) = installation.owner {
            return Ok(Some(*human.as_bytes()));
        }
        let (tag, value) = read(&dir, installation.gateway)?;
        Ok((tag == OWNED).then_some(value))
    }

    fn remote(
        &self,
        home: &Path,
        expected: u8,
    ) -> Result<(crate::identity_files::Folder, IdentityId, [u8; 32]), StoreError> {
        if self.local.is_some() || home != self.home || !home.is_absolute() {
            return Err(Conflict);
        }
        let (dir, _) = self.lock_slots()?;
        let gateway = self.open_locked(&dir, KeyStore::Auto, false)?.gateway;
        let (tag, value) = read(&dir, gateway)?;
        if tag != expected {
            return Err(Conflict);
        }
        Ok((dir, gateway, value))
    }

    /// Trusted administrator only. Deliver once over a private channel; never log.
    pub fn invite_owner(&self, home: &Path) -> Result<Invitation, StoreError> {
        let (_lock, gateway, _) = self.remote(home, EMPTY)?;
        let mut secret = Zeroizing::new([0; 32]);
        getrandom::fill(secret.as_mut()).map_err(|_| StoreError::EntropyUnavailable)?;
        let tag = hmac::sign(&verifier(&secret, gateway), CHECK);
        commit(
            self.gateway.files,
            gateway,
            INVITED,
            tag.as_ref().try_into().map_err(|_| Corrupt)?,
        )?;
        Ok(Invitation(secret))
    }

    /// Only compares. The claim itself checks again under the same locks.
    pub(crate) fn check_invitation(
        &self,
        home: &Path,
        secret: &[u8; 32],
    ) -> Result<(), StoreError> {
        let (_lock, gateway, tag) = self.remote(home, INVITED)?;
        hmac::verify(&verifier(secret, gateway), CHECK, &tag).map_err(|_| Conflict)
    }

    /// Canonical public challenge. Sign with InstallationOwner and the current
    /// human ID and epoch. The invitation itself is never part of the JWS.
    pub fn owner_challenge(gateway: IdentityId, secret: &[u8; 32]) -> Result<Vec<u8>, StoreError> {
        #[derive(serde::Serialize)]
        struct Challenge<'a> {
            challenge: &'a [u8],
            gateway: &'a [u8; 32],
        }
        let challenge = hmac::sign(&verifier(secret, gateway), b"vis:owner:proof");
        vis_codec::json::to_vec(&Challenge {
            challenge: challenge.as_ref(),
            gateway: gateway.as_bytes(),
        })
        .map_err(|_| Corrupt)
    }

    /// Host must serialize with the trusted identity journal through commit.
    /// Neither a login, a legacy bearer nor a caller-supplied role is evidence.
    pub fn claim_owner(
        &self,
        home: &Path,
        secret: &[u8; 32],
        human: &History,
        journal: &impl Journal,
        proof: &[u8],
    ) -> Result<(), StoreError> {
        let (_lock, gateway, tag) = self.remote(home, INVITED)?;
        hmac::verify(&verifier(secret, gateway), CHECK, &tag).map_err(|_| Conflict)?;
        if human.kind() != Kind::Human {
            return Err(Conflict);
        }
        let (epoch, keys) = human.active(journal).ok_or(Conflict)?;
        let context = Context {
            signer: human.id(),
            epoch,
            purpose: Purpose::InstallationOwner,
        };
        keys.verify(context, &Self::owner_challenge(gateway, secret)?, proof)
            .map_err(|_| Conflict)?;
        commit(self.gateway.files, gateway, OWNED, human.id().as_bytes())
    }
}
