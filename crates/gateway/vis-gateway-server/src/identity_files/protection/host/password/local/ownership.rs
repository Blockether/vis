//! Opt-in local installation. Never adopt or upgrade an existing store.
use super::{
    Activation, ActivationHost, Conflict, KeyStore, LocalPassphrase, Path, Startup, StoreError,
    recovery::Access, with_access,
};
use crate::{
    client_proof::session::{Members, label},
    identity_files::{
        Custodian, LocalFiles,
        bootstrap::{Installation, LocalDevices, SessionPins, StoragePlan},
    },
};
use StoreError::Unreadable;
use std::{
    fs,
    os::unix::fs::{DirBuilderExt, MetadataExt},
};
use vis_store_sqlite::{SqliteStore, ownership::session};

// Fail closed on separate mounts, including bind mounts that preserve device
// and inode. The launcher must freeze its mount namespace during activation.
#[cfg(any(target_os = "linux", test))]
fn check_mounts(table: &str, roots: &[&Path]) -> Result<(), StoreError> {
    let mut system = false;
    for line in table.lines() {
        let point = line.split(' ').nth(4).ok_or(Conflict)?;
        if point == "/" {
            system = true;
            continue;
        }
        // Do not guess at kernel octal escapes in a security boundary.
        let path = Path::new(point);
        if !path.is_absolute()
            || point.contains('\\')
            || roots
                .iter()
                .any(|root| root.starts_with(path) || path.starts_with(root))
        {
            return Err(Conflict);
        }
    }
    system.then_some(()).ok_or(Conflict)
}

type Binding = (u64, u64);
fn binding(path: &Path) -> Result<Binding, StoreError> {
    let meta = path.metadata().map_err(|_| Unreadable)?;
    if !meta.is_dir()
        || path.canonicalize().map_err(|_| Unreadable)?.as_os_str() != path.as_os_str()
    {
        return Err(Conflict);
    }
    Ok((meta.dev(), meta.ino()))
}
fn source_binding(source: &Path) -> Result<Binding, StoreError> {
    let meta = source.symlink_metadata().map_err(|_| Unreadable)?;
    if !meta.is_file()
        || meta.nlink() != 1
        || source.canonicalize().map_err(|_| Unreadable)?.as_os_str() != source.as_os_str()
    {
        return Err(Conflict);
    }
    Ok((meta.dev(), meta.ino()))
}

type Consent<'a> = dyn FnMut(&StoragePlan<'_>, &Path) -> Result<(), StoreError> + 'a;
struct Fresh<'a, 'b> {
    startup: &'a Startup<'a>,
    cli: &'a super::cli::Vault,
    projects: Option<&'a Path>,
    home: &'a Path,
    root: &'a Path,
    human: &'a Path,
    database: &'a Path,
    directories: [Binding; 3],
    consent: Option<&'b mut Consent<'b>>,
}

struct Receipt {
    digest: [u8; 32],
    binding: session::Binding,
    file: Binding,
}

impl Fresh<'_, '_> {
    fn check(&self) -> Result<(), StoreError> {
        #[cfg(target_os = "linux")]
        check_mounts(
            &fs::read_to_string("/proc/self/mountinfo").map_err(|_| Unreadable)?,
            &[self.home, self.root, self.human],
        )?;
        if [
            binding(self.home)?,
            binding(self.root)?,
            binding(self.human)?,
        ] != self.directories
        {
            return Err(Conflict);
        }
        Ok(())
    }

    fn empty(&self) -> Result<(), StoreError> {
        self.check()?;
        if fs::read_dir(self.home)
            .map_err(|_| Unreadable)?
            .next()
            .is_some()
        {
            return Err(Conflict);
        }
        Ok(())
    }

    fn receipt(
        &self,
        pair: Installation,
        expected: Option<[u8; 32]>,
    ) -> Result<Receipt, StoreError> {
        self.check()?;
        let owner = pair.owner.ok_or(Conflict)?;
        let pins =
            SessionPins::open(self.home, pair.gateway, |id| id == owner).map_err(|_| Conflict)?;
        let row = pins.owner(pair.gateway, owner).map_err(|_| Conflict)?;
        let file = self.database.join("store.db");
        let identity = source_binding(&file)?;
        let bytes = vis_codec::json::to_vec(&(
            "vis:local-store",
            self.directories,
            binding(self.database)?,
            identity,
            &row,
            pair.gateway.as_bytes(),
            owner.as_bytes(),
        ))
        .map_err(|_| Conflict)?;
        let receipt = vis_codec::etag::sha256(&bytes);
        // Even a read-only SQLite connection may create an SHM file for WAL.
        if expected.is_some_and(|pin| pin != receipt) {
            return Err(Conflict);
        }
        let binding = session::Binding {
            row,
            subject: label(pair.gateway, owner),
        };
        binding.verify_file(&file).map_err(|_| Conflict)?;
        if source_binding(&file)? != identity {
            return Err(Conflict);
        }
        Ok(Receipt {
            digest: receipt,
            binding,
            file: identity,
        })
    }
}

impl ActivationHost for Fresh<'_, '_> {
    fn authorize(&mut self, plan: &StoragePlan<'_>) -> Result<(), StoreError> {
        self.empty()?;
        if plan.home != self.home || plan.store != KeyStore::Passphrase {
            return Err(Conflict);
        }
        self.consent.take().ok_or(Conflict)?(plan, self.database)?;
        self.empty()
    }

    fn stage(&mut self, pair: Installation) -> Result<[u8; 32], StoreError> {
        self.empty()?;
        let owner = pair.owner.ok_or(Conflict)?;
        let refuse_ordinary = |path: &Path| {
            fs::File::create_new(path.join(crate::store::backend::LOCAL_ONLY))
                .and_then(|file| file.sync_all())
                .and_then(|()| fs::File::open(path)?.sync_all())
                .map_err(|_| Conflict)
        };
        // Mark the home before the database directory exists. An ordinary start
        // creates that directory first and then reads the marker, so one of the two
        // always stops. An incomplete installation is never open to a legacy launch.
        refuse_ordinary(self.home)?;
        // An ordinary start with another database leaves its own entry here.
        for entry in fs::read_dir(self.home).map_err(|_| Unreadable)? {
            if entry.map_err(|_| Unreadable)?.file_name() != crate::store::backend::LOCAL_ONLY {
                return Err(Conflict);
            }
        }
        fs::DirBuilder::new()
            .mode(0o700)
            .create(self.database)
            .map_err(|_| Conflict)?;
        refuse_ordinary(self.database)?;
        let file = self.database.join("store.db");
        let created = fs::File::create_new(&file).map_err(|_| Conflict)?;
        let meta = created.metadata().map_err(|_| Unreadable)?;
        let expected = (meta.dev(), meta.ino());
        if source_binding(&file)? != expected {
            return Err(Conflict);
        }
        let store = SqliteStore::open(self.database).map_err(|_| Unreadable)?;
        SessionPins::open(self.home, pair.gateway, |id| id == owner)
            .and_then(|pins| pins.provision(&store, owner))
            .map_err(|_| Conflict)?;
        drop(store);
        let cli = self.cli.create(self.startup.gateway.files, pair)?;
        self.startup.prepare_local_devices(self.root, pair, cli)?;
        for path in [self.database, self.home] {
            fs::File::open(path)
                .and_then(|dir| dir.sync_all())
                .map_err(|_| Unreadable)?;
        }
        if source_binding(&file)? != expected {
            return Err(Conflict);
        }
        self.receipt(pair, None).map(|r| r.digest)
    }

    fn verify(&self, activation: &Activation) -> Result<(), StoreError> {
        self.receipt(activation.installation, Some(activation.migration))
            .map(|_| ())
    }
}

impl LocalPassphrase<'_> {
    /// Explicit first use only. The operator must keep all directories private and frozen.
    pub fn initialize_store(
        &self,
        database: &Path,
        mut consent: impl FnMut(&StoragePlan<'_>, &Path) -> Result<(), StoreError>,
    ) -> Result<Activation, StoreError> {
        self.local_store(
            database,
            Some(&mut consent),
            Access::Initialize(self.display),
            |mut store| {
                store
                    .startup
                    .activate(self.home, KeyStore::Passphrase, &mut store)
            },
        )
    }

    /// Check committed ownership only. Never creates a missing database or pin.
    pub fn reopen_store(&self, database: &Path) -> Result<Activation, StoreError> {
        self.local_store(database, None, Access::Normal, |store| {
            store.startup.activated(self.home, &store)
        })
    }

    /// Explicit offline recovery. Prompt for the replacement password only after verification.
    pub fn recover_store(&self, database: &Path) -> Result<Activation, super::RecoveryError> {
        let published = std::cell::Cell::new(false);
        self.local_store(
            database,
            None,
            Access::Recover {
                saved: Default::default(),
                published: &published,
            },
            |store| store.startup.activated(self.home, &store),
        )
        .map_err(|error| {
            if published.get() {
                super::RecoveryError::PublicationUnconfirmed
            } else {
                super::RecoveryError::Unchanged(error)
            }
        })
    }

    /// Trusted local host only. No login, network listener or implicit device approval.
    pub fn with_devices<T>(
        &self,
        database: &Path,
        run: impl FnOnce(&mut LocalDevices<'_>) -> Result<T, StoreError>,
    ) -> Result<T, StoreError> {
        self.local_store(database, None, Access::Normal, |store| {
            store.startup.with_local_devices(self.root, &store, run)
        })
    }

    /// Keep the grant and exclusive home lease until the site is dropped.
    pub(crate) fn with_site<T>(
        &self,
        database: &Path,
        run: impl FnOnce(
            &mut crate::client_proof::site::Site<crate::identity_files::bootstrap::LocalOwner<'_>>,
        ) -> Result<T, StoreError>,
    ) -> Result<T, StoreError> {
        self.local_store(database, None, Access::Normal, |store| {
            store
                .startup
                .with_local_site(self.root, &store, |mut site, _| run(&mut site))
        })
    }

    /// Only the trusted host owns the lease. Never pass the agent to HTTP handlers.
    pub(super) fn with_runtime<T>(
        &self,
        database: &Path,
        run: impl FnOnce(&mut super::cli::Runtime<'_, '_>) -> Result<T, StoreError>,
    ) -> Result<T, StoreError> {
        self.local_store(database, None, Access::Cli, |store| {
            store
                .startup
                .with_local_site(self.root, &store, |mut site, pair| {
                    // The optional CLI device is not authority to unlock or repair the site.
                    let device = store
                        .cli
                        .unlock(store.startup.gateway.files, pair.installation, &site)
                        .ok();
                    run(&mut super::cli::Runtime {
                        site: &mut site,
                        device,
                    })
                })
        })
    }

    pub(crate) fn start_local(
        &self,
        options: crate::Options,
        pair_browser: bool,
    ) -> Result<Result<(), &'static str>, StoreError> {
        let db = options.db.clone();
        let agent = crate::local_agent::enabled(self.root);
        let access = if agent { Access::Cli } else { Access::Normal };
        self.local_store(Path::new(&db), None, access, |store| {
            store
                .startup
                .with_local_site(self.root, &store, |site, active| {
                    let pin = store.receipt(active.installation, Some(active.migration))?;
                    let verified = crate::server::identity::local::Verified {
                        home: store.home.into(),
                        database: store.database.into(),
                        human: store.human.into(),
                        projects: store.projects.map(Path::to_owned),
                        binding: pin.binding,
                        file: pin.file,
                    };
                    let device = if agent {
                        store
                            .cli
                            .unlock_agent(store.startup.gateway.files, active.installation, &site)
                            .ok()
                            .map(|(key, remotes)| crate::local_agent::Device {
                                target: key.target,
                                keys: key.keys,
                                remotes,
                            })
                    } else {
                        None
                    };
                    Ok(crate::server::identity::local::run(
                        site,
                        device,
                        verified,
                        options,
                        pair_browser,
                    ))
                })
        })
    }

    /// One authenticated status call without publishing an IPC endpoint.
    pub fn cli_status(&self, database: &Path) -> Result<vis_cli::Output, StoreError> {
        self.with_runtime(database, |runtime| runtime.status())
    }

    fn local_store<'b, T>(
        &self,
        database: &Path,
        consent: Option<&'b mut Consent<'b>>,
        access: Access<'_>,
        action: impl FnOnce(Fresh<'_, 'b>) -> Result<T, StoreError>,
    ) -> Result<T, StoreError> {
        let name = database.file_name().ok_or(Conflict)?;
        if name == crate::store::backend::LOCAL_ONLY
            || self.home.join(name).as_os_str() != database.as_os_str()
        {
            return Err(Conflict);
        }
        with_access(
            self.root,
            self.home,
            self.read,
            access,
            |startup, human, cli, projects| {
                let home = LocalFiles::open(self.home, Custodian::Gateway)?;
                home.dir.try_lock().map_err(|_| Conflict)?;
                let id = |dir: &fs::File| -> Result<Binding, StoreError> {
                    let m = dir.metadata().map_err(|_| Unreadable)?;
                    Ok((m.dev(), m.ino()))
                };
                let store = Fresh {
                    startup: &startup,
                    cli,
                    projects,
                    home: self.home,
                    root: self.root,
                    human,
                    database,
                    directories: [
                        id(&home.dir)?,
                        id(&startup.gateway.files.dir)?,
                        id(&startup.local.as_ref().ok_or(Conflict)?.files.dir)?,
                    ],
                    consent,
                };
                store.check()?;
                // Keep the exclusive home lease until any password publication finishes.
                action(store).map(|result| (result, home))
            },
        )
        .map(|(result, _lease)| result)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn deny_bind_mounts_even_on_the_same_device() {
        let base = "1 0 8:1 / / rw - ext4 /dev/root rw\n";
        let check = |row: &str| {
            check_mounts(
                &format!("{base}{row}"),
                &[Path::new("/work/repo"), Path::new("/keys")],
            )
        };
        assert!(check("2 1 8:1 /keys/private /work rw - ext4 /dev/root rw").is_err());
        assert!(check("2 1 8:1 /keys/private /work/repo/sub rw - ext4 /dev/root rw").is_err());
        assert!(check("2 1 8:1 /tmp /keys rw - ext4 /dev/root rw").is_err());
        assert!(check("2 1 8:1 /tmp /work/other rw - ext4 /dev/root rw").is_ok());
        assert!(check_mounts("", &[]).is_err());
    }
}
