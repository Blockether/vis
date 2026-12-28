//! Offline supervisor grant from a remote external key to a prepared platform slot.
//! Keep this private directory outside the gateway backup/rollback domain.
//! The supervisor owns the sole wrapped source credential, excludes other
//! launchers and never restores a grant from the registry being migrated.
use super::*;
use crate::identity_files::{
    Custodian::Gateway,
    Folder, WrappingKey,
    protection::{Policy, Protection, Secrets},
};
use zeroize::Zeroizing;

const GRANT: &CStr = c"protection.grant";

/// One private, rollback-protected supervisor directory per transition.
#[derive(Debug)]
pub struct ProtectionGrant(LocalFiles);

impl ProtectionGrant {
    pub fn open(root: &Path) -> Result<Self, StoreError> {
        LocalFiles::open(root, Gateway).map(Self)
    }

    fn lock(&self, registry: &LocalFiles) -> Result<Folder, StoreError> {
        use std::os::unix::fs::MetadataExt;
        let a = self.0.dir.metadata().map_err(|_| Unreadable)?;
        let b = registry.dir.metadata().map_err(|_| Unreadable)?;
        if (a.dev(), a.ino()) == (b.dev(), b.ino()) {
            return Err(Conflict);
        }
        let file = super::super::open_at(
            self.0.dir.as_raw_fd(),
            c".",
            super::super::READ | libc::O_DIRECTORY,
        )
        .map_err(|_| Unreadable)?;
        super::super::private(&file, true)?;
        file.try_lock().map_err(|_| Conflict)?;
        Ok(Folder(file))
    }

    /// Only after operator approval. Transfer the sole source credential to the
    /// supervisor. Its wrapping key must be independent of both providers.
    pub fn approve(
        &self,
        plan: &ProtectionChange<'_>,
        supervisor: &WrappingKey,
        source: Vec<u8>,
        registry: &LocalFiles,
    ) -> Result<(), StoreError> {
        let mut source = Zeroizing::new(source);
        let _lock = self.lock(registry)?;
        if source.len() != 32 {
            return Err(Conflict);
        }
        let id = grant_id(plan)?;
        let wrapped = supervisor.wrap(Gateway, &id, std::mem::take(&mut *source))?;
        self.0
            .install(GRANT, &[&id, wrapped.as_sealed().ciphertext()])
    }

    /// Reopen with the same trusted plan on interruption. A retired grant
    /// cannot release the old credential even after a registry rollback.
    pub fn migrate(
        &self,
        plan: &ProtectionChange<'_>,
        target: &Startup<'_>,
        slot: [u8; 32],
        supervisor: &WrappingKey,
    ) -> Result<Installation, StoreError> {
        if target.local.is_some() {
            return Err(Conflict);
        }
        let lock = self.lock(target.gateway.files)?;
        let id = grant_id(plan)?;
        let state = read_record(&lock, GRANT)?.ok_or(Conflict)?;
        let body = state.strip_prefix(id.as_slice()).ok_or(Conflict)?;
        let mut host = Supervisor { files: &self.0, id };
        if body.is_empty() {
            return target.change_protection(plan, None, &mut host);
        }
        let sealed = Sealed::from_ciphertext(body.to_vec())?;
        let key = WrappingKey::import(supervisor.unlock(Gateway, &id, &sealed)?.expose().to_vec())?;
        let secrets = Secrets::headless(
            Gateway,
            slot,
            Policy {
                ml_dsa65: Protection::Software,
                ed25519: Protection::Software,
            },
            &key,
        )?;
        let source = Startup {
            home: plan.home,
            gateway: Slot {
                files: target.gateway.files,
                secrets: &secrets,
            },
            local: None,
            allow_first_use: false,
        };
        target.change_protection(plan, Some(&source), &mut host)
    }

    /// Required supervisor launch gate after migration. Never try the source
    /// if the selected key, pins or grant are missing or stale.
    pub fn current(
        &self,
        plan: &ProtectionChange<'_>,
        target: &Startup<'_>,
    ) -> Result<Installation, StoreError> {
        let lock = self.lock(target.gateway.files)?;
        if read_record(&lock, GRANT)?.as_deref() != Some(&grant_id(plan)?[..])
            || target.home != plan.home
            || target.local.is_some()
        {
            return Err(Conflict);
        }
        let (dir, _human) = target.lock_slots()?;
        if target.protection_generations(plan.to)? != plan.generations {
            return Err(Conflict);
        }
        let current = target.open_locked(&dir, plan.to, false)?;
        if current != plan.installation() {
            return Err(Conflict);
        }
        Ok(current)
    }
}

fn grant_id(plan: &ProtectionChange<'_>) -> Result<[u8; 32], StoreError> {
    if !plan.home.is_absolute()
        || plan.from != KeyStore::External
        || plan.to != KeyStore::Platform
        || plan.previous.protection.owner.is_some()
        || plan.generations.owner.is_some()
    {
        return Err(Conflict);
    }
    let mut hash = Context::new(&SHA256);
    hash.update(b"vis:supervisor:change\0");
    hash.update(plan.home.as_os_str().as_encoded_bytes());
    hash.update(b"\0external:platform\0");
    hash.update(&plan.previous.protection.gateway);
    hash.update(&plan.pins(REMOTE)?);
    hash.update(&plan.generations.gateway);
    hash.finish().as_ref().try_into().map_err(|_| Corrupt)
}

struct Supervisor<'a> {
    files: &'a LocalFiles,
    id: [u8; 32],
}
impl ProtectionHost for Supervisor<'_> {
    fn authorize(&mut self, plan: &ProtectionChange<'_>) -> Result<Permission, StoreError> {
        if grant_id(plan)? != self.id {
            return Err(Conflict);
        }
        Ok(Permission::Change)
    }
    fn retire(&mut self, _: &ProtectionChange<'_>) -> Result<(), StoreError> {
        // Replace the encrypted key with the exact target grant, not a flag in
        // the gateway's data directory. This is safe to repeat after sync errors.
        self.files.replace(GRANT, &self.id)
    }
}
