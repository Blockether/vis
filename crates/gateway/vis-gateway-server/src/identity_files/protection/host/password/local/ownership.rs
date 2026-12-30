//! Bind the main store to the passphrase installation under the host grant.
//! Ownership evidence is not a login, a membership or a grant to serve requests.
use super::{
    Activation, ActivationHost, Conflict, KeyStore, LocalPassphrase, Path, StoreError, with_reader,
};
use crate::identity_files::bootstrap::{Installation, Migration, StoragePlan};
use std::cell::OnceCell;
use vis_store_sqlite::ownership::Snapshot;

type Consent<'a> = dyn FnMut(&StoragePlan<'_>, &Path) -> Result<(), StoreError> + 'a;

struct LocalMigration<'a, 'b> {
    source: &'a Migration<'a>,
    consent: Option<&'b mut Consent<'b>>,
    verified: OnceCell<Snapshot>,
}

impl ActivationHost for LocalMigration<'_, '_> {
    fn authorize(&mut self, plan: &StoragePlan<'_>) -> Result<(), StoreError> {
        if plan.home != self.source.home || plan.store != KeyStore::Passphrase {
            return Err(Conflict);
        }
        self.consent.take().ok_or(Conflict)?(plan, self.source.file())
    }

    fn stage(&mut self, pair: Installation) -> Result<[u8; 32], StoreError> {
        self.source.stage(pair)
    }

    fn verify(&self, activation: &Activation) -> Result<(), StoreError> {
        self.verified
            .set(self.source.verified_snapshot(activation)?)
            .map_err(|_| Conflict)
    }
}

impl LocalPassphrase<'_> {
    /// Explicit approval only. Keep the approved folders and database frozen until return.
    /// The callback must verify host authority, custody, provider and selected file.
    pub fn migrate(
        &self,
        source: &Migration<'_>,
        mut consent: impl FnMut(&StoragePlan<'_>, &Path) -> Result<(), StoreError>,
    ) -> Result<(Activation, Snapshot), StoreError> {
        self.ownership(source, Some(&mut consent))
    }

    /// Unlock only a committed installation. Never stage missing records on restart.
    pub fn reopen_migration(
        &self,
        source: &Migration<'_>,
    ) -> Result<(Activation, Snapshot), StoreError> {
        self.ownership(source, None)
    }

    fn ownership<'b>(
        &self,
        source: &Migration<'_>,
        consent: Option<&'b mut Consent<'b>>,
    ) -> Result<(Activation, Snapshot), StoreError> {
        with_reader(self.root, self.home, self.read, |startup| {
            let bound = source.bind_local(self.root, &startup)?;
            let setup = consent.is_some();
            let mut host = LocalMigration {
                source: &bound,
                consent,
                verified: OnceCell::new(),
            };
            let active = if setup {
                startup.activate(self.home, KeyStore::Passphrase, &mut host)?
            } else {
                startup.activated(self.home, &host)?
            };
            Ok((active, host.verified.into_inner().ok_or(Conflict)?))
        })
    }
}
