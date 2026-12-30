//! Local opt-in only. Use dedicated, rollback-protected staging slots outside
//! the live home. The host serializes changes to that home through publication.
//! Neither an unfinished slot nor a migration snapshot grants any authority.
use super::{
    Conflict, Corrupt, File, Installation, KeyStore, PINS, Path, ProtectionPins, Startup,
    StoreError, Unreadable, owner, read_record,
};
use ring::digest::{Context, SHA256};
use std::ffi::CStr;

pub(super) const PENDING: &CStr = c"activation.pending";
// Distinct from all bootstrap modes. Ordinary Startup::open cannot consume
// these pins without verifying the exact migration snapshot first.
pub(super) const ACTIVATED: u8 = 3;

/// The host displays this plan before any provider lookup. Each custodian gets
/// a separate ML-DSA-65 + Ed25519 pair. The store protects the wrapping keys.
#[derive(Debug)]
pub struct StoragePlan<'a> {
    pub home: &'a Path,
    pub store: KeyStore,
    pub slots: ProtectionPins,
}

impl StoragePlan<'_> {
    /// Present with the home and exact host-selected provider before consent.
    pub fn notice(&self) -> &'static str {
        match self.store {
            KeyStore::Platform => {
                "Store separate gateway and owner ML-DSA-65 + Ed25519 keys locally, wrapped with keys in the platform keychain."
            }
            KeyStore::External => {
                "Store separate gateway and owner ML-DSA-65 + Ed25519 keys locally, wrapped with separate external keys from the trusted supervisor."
            }
            KeyStore::Passphrase => {
                "Protect separate local gateway and owner ML-DSA-65 + Ed25519 keys with one passphrase and independent Argon2id salts. Losing it can lock you out of both identities."
            }
            _ => "Unsupported activation store.",
        }
    }
}

/// Trusted host boundary, not a remote request or an interactive startup hook.
/// Keep staged data immutable, separate from live data and keyed by installation.
pub trait ActivationHost {
    /// Require local authority and explicit consent to both custodians and the
    /// specified store. Unattended hosts need equivalent explicit provisioning.
    /// Pin the approved home, slots and provider outside these files. Exclude
    /// prior enrollment, rollback and lost commits before permitting first use.
    fn authorize(&mut self, plan: &StoragePlan<'_>) -> Result<(), StoreError>;
    /// Durably stage the migration for this verified owner. Repeating the same
    /// request must reconcile prior work without changing live ownership.
    fn stage(&mut self, installation: Installation) -> Result<[u8; 32], StoreError>;
    /// Reopen the staged snapshot and check its digest, ownership and source.
    /// Do not prompt or write. The same check guards committed restarts.
    fn verify(&self, activation: &Activation) -> Result<(), StoreError>;
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct Activation {
    pub installation: Installation,
    pub migration: [u8; 32],
}

pub(super) fn binding(
    home: &Path,
    pair: Installation,
    migration: Option<&[u8; 32]>,
) -> Result<[u8; 32], StoreError> {
    let mut hash = Context::new(&SHA256);
    hash.update(b"vis:local-activation\0");
    hash.update(home.as_os_str().as_encoded_bytes());
    hash.update(b"\0");
    hash.update(&pair.protection.gateway);
    hash.update(&pair.protection.owner.ok_or(Conflict)?);
    hash.update(pair.gateway.as_bytes());
    hash.update(pair.owner.ok_or(Conflict)?.as_bytes());
    if let Some(digest) = migration {
        hash.update(digest);
    }
    hash.finish().as_ref().try_into().map_err(|_| Corrupt)
}

impl Startup<'_> {
    /// An explicit retry is safe even if publication succeeded but its sync or
    /// acknowledgement failed. Never infer an inactive state from an error.
    pub fn activate(
        &self,
        home: &Path,
        store: KeyStore,
        host: &mut impl ActivationHost,
    ) -> Result<Activation, StoreError> {
        if !self.allow_first_use
            || !matches!(
                store,
                KeyStore::Platform | KeyStore::External | KeyStore::Passphrase
            )
            || !home.is_absolute()
            || home != self.home
        {
            return Err(Conflict);
        }
        let local = self.local.as_ref().ok_or(Conflict)?;
        let slots = ProtectionPins::select(&self.gateway, Some(local), store)?;
        host.authorize(&StoragePlan {
            home: self.home,
            store,
            slots,
        })?;
        let (dir, _human) = self.lock_slots()?;
        if read_record(&dir, PINS)?.is_some() {
            return self.committed(&dir, store, host);
        }
        if !owner::vacant(&dir)?
            || ProtectionPins::select(&self.gateway, Some(local), store)? != slots
        {
            return Err(Conflict);
        }
        self.gateway.secrets.check_external_pair(local.secrets)?;
        let files = self.gateway.files;
        let pending = read_record(&dir, PENDING)?;
        // Missing receipt with partially written slots is ambiguous. The slot
        // preflight rejects it rather than adopting or replacing existing keys.
        let pair = slots.open(&self.gateway, Some(local), pending.is_some())?;
        let expected = binding(self.home, pair, None)?;
        match pending {
            None => files.install(PENDING, &[&expected])?,
            Some(saved) if saved == expected => (),
            Some(_) => return Err(Conflict),
        }
        let activation = Activation {
            installation: pair,
            migration: host.stage(pair)?,
        };
        host.verify(&activation)?;
        // Reauthenticate both sealed records after staging, before publication.
        if self.prepared(&dir, store)? != pair {
            return Err(Conflict);
        }
        let seal = binding(self.home, pair, Some(&activation.migration))?;
        files.install(PINS, &[&[ACTIVATED], &activation.migration, &seal])?;
        Ok(activation)
    }

    /// Read only. The trusted launcher must require this result after commit;
    /// it may not route a failed or missing record to an unconfigured service.
    pub fn activated(
        &self,
        home: &Path,
        host: &impl ActivationHost,
    ) -> Result<Activation, StoreError> {
        if !home.is_absolute() || home != self.home || self.local.is_none() {
            return Err(Conflict);
        }
        let (dir, _human) = self.lock_slots()?;
        self.committed(&dir, KeyStore::Auto, host)
    }

    fn prepared(&self, dir: &File, store: KeyStore) -> Result<Installation, StoreError> {
        if !owner::vacant(dir)? {
            return Err(Conflict);
        }
        let local = self.local.as_ref().ok_or(Conflict)?;
        let saved = read_record(dir, PENDING)?.ok_or(Corrupt)?;
        let slots = ProtectionPins::select(&self.gateway, Some(local), store)?;
        self.gateway.secrets.check_external_pair(local.secrets)?;
        let pair = slots.open(&self.gateway, Some(local), true)?;
        if saved != binding(self.home, pair, None)? {
            return Err(Corrupt);
        }
        Ok(pair)
    }

    pub(super) fn committed(
        &self,
        dir: &File,
        store: KeyStore,
        host: &dyn ActivationHost,
    ) -> Result<Activation, StoreError> {
        let pins = read_record(dir, PINS)?.ok_or(Corrupt)?;
        let (tag, data) = pins.split_first().ok_or(Corrupt)?;
        if *tag != ACTIVATED || data.len() != 64 {
            return Err(Conflict);
        }
        let installation = self.prepared(dir, store)?;
        let (digest, seal) = data.split_at_checked(32).ok_or(Corrupt)?;
        let migration = digest.try_into().map_err(|_| Corrupt)?;
        if seal != binding(self.home, installation, Some(&migration))? {
            return Err(Corrupt);
        }
        let activation = Activation {
            installation,
            migration,
        };
        host.verify(&activation)?;
        dir.sync_all().map_err(|_| Unreadable)?;
        Ok(activation)
    }
}
