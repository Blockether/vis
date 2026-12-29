//! Explicit change for an enrolled registry. The gateway pins are the sole
//! commit point. A cutover receipt disables ordinary opens until completion.
use super::{
    Activation, ActivationHost, Conflict, Corrupt, INTENT, Installation, KeyStore, LOCAL, PINS,
    ProtectionPins, REMOTE, REMOTE_UNMANAGED, Slot, Startup, StoreError, Unreadable,
    activation::{self, ACTIVATED, PENDING},
    owner, read_record,
};
use crate::identity_files::{FILE, LocalFiles, Sealed, Unlocked};
use ring::digest::{Context, SHA256};
use std::{ffi::CStr, fs::File, os::fd::AsRawFd, path::Path};
use vis_gateway_core::ports::identity::{IdentityFiles, IdentitySecrets};

mod grant;
#[cfg(test)]
mod tests;
pub use grant::ProtectionGrant;

const CUTOVER: u8 = 4;
const NEXT: &CStr = c"identity.next";
const TEMP: &CStr = c"protection.next";

/// Supplied from trusted host state, including on restart. Never infer consent
/// from the presence of files. `migration` is the original activation digest.
#[derive(Debug)]
pub struct ProtectionChange<'a> {
    pub home: &'a Path,
    pub previous: Installation,
    pub from: KeyStore,
    pub to: KeyStore,
    pub target: ProtectionPins,
    /// Capture after explicitly provisioning dedicated target credentials.
    /// The host must approve these commitments, not just the provider names.
    pub generations: ProtectionPins,
    pub migration: Option<[u8; 32]>,
}

#[derive(Debug, PartialEq)]
pub enum Permission {
    Change,
    AllowDowngrade,
}

/// Trusted offline host. Quiesce users of both slots, protect the registry
/// against rollback and retain the exact approved plan through completion.
pub trait ProtectionHost {
    /// Check both custodians and the exact source and target. On resume verify
    /// the saved authorization without depending on the retired credentials.
    fn authorize(&mut self, plan: &ProtectionChange<'_>) -> Result<Permission, StoreError>;
    /// Required for activated installations. Never restage ownership.
    fn activation(&self) -> Option<&dyn ActivationHost> {
        None
    }
    /// Idempotently revoke the old key references (including supervisor or
    /// vault access) and durably pin the target. An error keeps opens disabled.
    fn retire(&mut self, plan: &ProtectionChange<'_>) -> Result<(), StoreError>;
}

impl LocalFiles {
    /// Only for explicit cutover recovery, e.g. to unlock a passphrase slot.
    /// The caller still needs to authenticate the receipt under both locks.
    pub fn protection_target(&self) -> Result<Sealed, StoreError> {
        match self.load_named(NEXT)? {
            Some(record) => Ok(record),
            None => self.load()?.ok_or(Corrupt),
        }
    }

    fn promote(&self, from: &CStr, to: &CStr) -> Result<(), StoreError> {
        let fd = self.dir.as_raw_fd();
        // SAFETY: fixed NUL-terminated names under a locked private directory.
        if unsafe { libc::renameat(fd, from.as_ptr(), fd, to.as_ptr()) } != 0 {
            return Err(Unreadable);
        }
        #[cfg(test)]
        tests::interrupt()?;
        self.dir.sync_all().map_err(|_| Unreadable)
    }
    pub(in crate::identity_files) fn discard(&self, name: &CStr) -> Result<(), StoreError> {
        // SAFETY: a single private name relative to the pinned directory.
        if unsafe { libc::unlinkat(self.dir.as_raw_fd(), name.as_ptr(), 0) } != 0
            && std::io::Error::last_os_error().kind() != std::io::ErrorKind::NotFound
        {
            return Err(Unreadable);
        }
        Ok(())
    }
    fn replace(&self, name: &CStr, data: &[u8]) -> Result<(), StoreError> {
        self.discard(TEMP)?;
        self.install(TEMP, &[data])?;
        self.promote(TEMP, name)
    }
}

impl Slot<'_> {
    fn checked(&self, record: &Sealed, pin: &[u8; 32]) -> Result<Unlocked, StoreError> {
        let handle = self.secrets.lookup()?.ok_or(StoreError::Locked)?;
        let plain = handle.unlock(record)?;
        if !plain.expose().starts_with(handle.commitment(pin).as_ref()) {
            return Err(Conflict);
        }
        Ok(plain)
    }
    fn stage_change(
        &self,
        old: &Slot<'_>,
        before: &[u8; 32],
        after: &[u8; 32],
        generation: &[u8; 32],
    ) -> Result<(), StoreError> {
        let source = old.checked(&old.files.load()?.ok_or(Corrupt)?, before)?;
        let payload = &source.expose()[32..];
        let key = self.secrets.lookup()?.ok_or(StoreError::Locked)?;
        if key.commitment(after).as_ref() != generation {
            return Err(Conflict);
        }
        let staged = self.files.load_named(NEXT)?;
        if let Some(record) = &staged
            && let Ok(opened) = self.checked(record, after)
        {
            if &opened.expose()[32..] != payload {
                return Err(Corrupt);
            }
            // A read-only password handle may authenticate but never seal again.
            return self.files.dir.sync_all().map_err(|_| Unreadable);
        }
        let record = key.wrap([key.commitment(after).as_ref(), payload].concat())?;
        if staged.is_some() {
            // Only before cutover, with the live source authenticated under both
            // locks. Replace abandoned staging only after the new seal succeeds.
            self.files.discard(TEMP)?;
            self.files.install_named(TEMP, &record)?;
            self.files.promote(TEMP, NEXT)?;
        } else {
            self.files.install_named(NEXT, &record)?;
        }
        #[cfg(test)]
        tests::interrupt()?;
        let saved = self.files.load_named(NEXT)?.ok_or(Corrupt)?;
        let opened = self.checked(&saved, after)?;
        if &opened.expose()[32..] != payload {
            return Err(Corrupt);
        }
        Ok(())
    }
    fn finish_change(&self, pin: &[u8; 32]) -> Result<(), StoreError> {
        if self.files.load_named(NEXT)?.is_some() {
            self.files.promote(NEXT, FILE)?;
        }
        self.files.replace(INTENT, pin)
    }
}

impl Startup<'_> {
    /// No provider lookup. Use these pins when requesting host approval.
    pub fn protection_pins(&self, store: KeyStore) -> Result<ProtectionPins, StoreError> {
        ProtectionPins::select(&self.gateway, self.local.as_ref(), store)
    }

    /// Only after explicit preparation. Persistent providers must be provisioned
    /// separately by the trusted host, never by retrying the registry transaction.
    pub fn protection_generations(&self, store: KeyStore) -> Result<ProtectionPins, StoreError> {
        let commitment = |slot: &Slot<'_>| {
            let pin = slot.secrets.pin(store)?;
            let key = slot.secrets.lookup()?.ok_or(StoreError::Locked)?;
            key.commitment(&pin)
                .as_ref()
                .try_into()
                .map_err(|_| Corrupt)
        };
        Ok(ProtectionPins {
            gateway: commitment(&self.gateway)?,
            owner: self.local.as_ref().map(commitment).transpose()?,
        })
    }

    fn receipt(&self, plan: &ProtectionChange<'_>, mode: u8) -> Result<Vec<u8>, StoreError> {
        if self.protection_generations(plan.to)? != plan.generations {
            return Err(Conflict);
        }
        let mut hash = Context::new(&SHA256);
        hash.update(b"vis:protection-change\0");
        hash.update(self.home.as_os_str().as_encoded_bytes());
        let tag = |store| match store {
            KeyStore::External => 1,
            KeyStore::Passphrase => 2,
            KeyStore::Platform => 3,
            KeyStore::Hardware => 4,
            KeyStore::Auto => 0,
        };
        hash.update(&[0, tag(plan.from), tag(plan.to)]);
        hash.update(&plan.previous.protection.gateway);
        if let Some(pin) = plan.previous.protection.owner {
            hash.update(&pin);
        }
        hash.update(&plan.pins(mode)?);
        for slot in std::iter::once(&self.gateway).chain(self.local.as_ref()) {
            let record = slot.files.protection_target()?;
            let pin = slot.secrets.pin(plan.to)?;
            let plain = slot.checked(&record, &pin)?;
            let (kind, id) = match slot.files.owner {
                super::Custodian::Gateway => {
                    (vis_crypto::genesis::Kind::Gateway, plan.previous.gateway)
                }
                super::Custodian::Human => (
                    vis_crypto::genesis::Kind::Human,
                    plan.previous.owner.ok_or(Conflict)?,
                ),
            };
            if super::super::verify(kind, &plain.expose()[32..])?.id() != id {
                return Err(Conflict);
            }
            hash.update(ring::digest::digest(&SHA256, record.ciphertext()).as_ref());
        }
        Ok([&[CUTOVER, mode][..], hash.finish().as_ref()].concat())
    }

    fn check_state(
        &self,
        dir: &File,
        plan: &ProtectionChange<'_>,
        mode: u8,
        host: &impl ProtectionHost,
    ) -> Result<(), StoreError> {
        if mode == REMOTE {
            owner::read(dir, plan.previous.gateway)?;
        } else if !owner::vacant(dir)? {
            return Err(Conflict);
        }
        if let Some(migration) = plan.migration {
            host.activation().ok_or(Conflict)?.verify(&Activation {
                installation: plan.installation(),
                migration,
            })?;
        } else if read_record(dir, PENDING)?.is_some() {
            return Err(Conflict);
        }
        Ok(())
    }

    /// Run on the target with the same private directories as the source.
    /// After a durable cutover only the target is needed: resume with `None`.
    /// The host supplies dedicated target credentials. Do not select by probing.
    pub fn change_protection(
        &self,
        plan: &ProtectionChange<'_>,
        source: Option<&Startup<'_>>,
        host: &mut impl ProtectionHost,
    ) -> Result<Installation, StoreError> {
        if !self.home.is_absolute()
            || self.home != plan.home
            || plan.from == plan.to
            || matches!(plan.from, KeyStore::Auto)
            || matches!(plan.to, KeyStore::Auto)
            || self.protection_pins(plan.to)? != plan.target
            || plan.target == plan.previous.protection
        {
            return Err(Conflict);
        }
        let (dir, _human) = self.lock_slots()?;
        let saved = read_record(&dir, PINS)?.ok_or(Corrupt)?;
        let permission = host.authorize(plan)?;
        if matches!(plan.from, KeyStore::Platform | KeyStore::Hardware)
            && permission != Permission::AllowDowngrade
        {
            return Err(Conflict);
        }
        if self.protection_generations(plan.to)? != plan.generations {
            return Err(Conflict);
        }
        let mode = if saved.first() == Some(&CUTOVER) {
            *saved.get(1).ok_or(Corrupt)?
        } else {
            *saved.first().ok_or(Corrupt)?
        };
        let pins = plan.pins(mode)?;
        if let Some(local) = &self.local {
            self.gateway.secrets.check_external_pair(local.secrets)?;
        }
        self.check_state(&dir, plan, mode, host)?;
        let files = self.gateway.files;
        if saved == pins && source.is_none() {
            // The final rename may have succeeded without an acknowledgement.
            // Check the live records, not staging, before reporting success.
            let installed = if let Some(digest) = plan.migration {
                let active = self.committed(&dir, plan.to, host.activation().ok_or(Conflict)?)?;
                if active.migration != digest {
                    return Err(Conflict);
                }
                active.installation
            } else {
                self.open_locked(&dir, plan.to, false)?
            };
            if installed != plan.installation() {
                return Err(Conflict);
            }
            dir.sync_all().map_err(|_| Unreadable)?;
            return Ok(installed);
        }
        let receipt = if saved.first() == Some(&CUTOVER) {
            if self.receipt(plan, mode)? != saved {
                return Err(Corrupt);
            }
            // A previous rename may have succeeded but failed its directory sync.
            dir.sync_all().map_err(|_| Unreadable)?;
            saved
        } else {
            let source = source.ok_or(Conflict)?;
            if source.home != self.home
                || source.protection_pins(plan.from)? != plan.previous.protection
            {
                return Err(Conflict);
            }
            // Rebind the supplied source secrets to the directories we locked.
            let old = Startup {
                home: self.home,
                allow_first_use: false,
                gateway: Slot {
                    files,
                    secrets: source.gateway.secrets,
                },
                local: self
                    .local
                    .as_ref()
                    .zip(source.local.as_ref())
                    .map(|(new, old)| Slot {
                        files: new.files,
                        secrets: old.secrets,
                    }),
            };
            let original = if let Some(digest) = plan.migration {
                let active = old.committed(&dir, plan.from, host.activation().ok_or(Conflict)?)?;
                if active.migration != digest {
                    return Err(Conflict);
                }
                active.installation
            } else {
                old.open_locked(&dir, plan.from, false)?
            };
            if original != plan.previous {
                return Err(Conflict);
            }
            #[cfg(test)]
            tests::interrupt()?;
            self.gateway.stage_change(
                &old.gateway,
                &original.protection.gateway,
                &plan.target.gateway,
                &plan.generations.gateway,
            )?;
            if let Some(local) = &self.local {
                local.stage_change(
                    old.local.as_ref().ok_or(Conflict)?,
                    &original.protection.owner.ok_or(Conflict)?,
                    &plan.target.owner.ok_or(Conflict)?,
                    &plan.generations.owner.ok_or(Conflict)?,
                )?;
            }
            let receipt = self.receipt(plan, mode)?;
            #[cfg(test)]
            tests::interrupt()?;
            files.replace(PINS, &receipt)?;
            receipt
        };
        self.gateway.finish_change(&plan.target.gateway)?;
        if let Some(local) = &self.local {
            local.finish_change(&plan.target.owner.ok_or(Conflict)?)?;
        }
        if mode == ACTIVATED {
            files.replace(
                PENDING,
                &activation::binding(plan.home, plan.installation(), None)?,
            )?;
        }
        self.check_state(&dir, plan, mode, host)?;
        if self.receipt(plan, mode)? != receipt {
            return Err(Corrupt);
        }
        host.retire(plan)?;
        #[cfg(test)]
        tests::interrupt()?;
        files.replace(PINS, &pins)?;
        Ok(plan.installation())
    }
}

impl ProtectionChange<'_> {
    fn installation(&self) -> Installation {
        Installation {
            protection: self.target,
            ..self.previous
        }
    }
    fn pins(&self, mode: u8) -> Result<Vec<u8>, StoreError> {
        let pair = self.installation();
        let mut bytes = vec![mode];
        match (mode, self.migration, pair.owner, self.target.owner) {
            (ACTIVATED, Some(digest), Some(_), Some(_)) => {
                bytes.extend(digest);
                bytes.extend(activation::binding(self.home, pair, Some(&digest))?);
            }
            (LOCAL, None, Some(owner), Some(pin)) => {
                bytes.extend(self.target.gateway);
                bytes.extend(pin);
                bytes.extend(pair.gateway.as_bytes());
                bytes.extend(owner.as_bytes());
            }
            (REMOTE | REMOTE_UNMANAGED, None, None, None) => {
                bytes.extend(self.target.gateway);
                bytes.extend(pair.gateway.as_bytes());
            }
            _ => return Err(Conflict),
        }
        Ok(bytes)
    }
}
