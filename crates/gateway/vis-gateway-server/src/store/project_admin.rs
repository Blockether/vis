//! Host startup owns the sole administration handle. Never pass it to a
//! request handler or infer authority from a user role or a local connection.
pub(crate) use super::backend::project::{Pin, Right};
use super::{
    NativeStore, StoreError, StoreResult, Worker,
    backend::{Backend, artifacts::Archive, council::identity},
};
use std::{
    fs::File,
    path::PathBuf,
    sync::{Arc, Weak},
    thread::JoinHandle,
};
use vis_crypto::genesis::HumanId;

pub(crate) struct ProjectAdmin {
    store: NativeStore,
    _live: Arc<()>,
}

pub(super) struct Hosted {
    archive: Archive,
    live: Weak<()>,
    _lock: File,
}

impl Worker {
    /// A surviving store clone cannot keep the host's grants alive.
    pub(in crate::store) fn project_archive(&mut self) -> vis_store::Result<&mut Archive> {
        self.hosted
            .as_mut()
            .filter(|h| h.live.strong_count() != 0)
            .map(|h| &mut h.archive)
            .ok_or(vis_store::Error::Closed)
    }
}

impl ProjectAdmin {
    /// A running store cannot be upgraded to an administrator. The installer
    /// prepares the private Council directory under the pinned gateway home.
    #[cfg(any(target_os = "macos", target_os = "linux"))]
    pub(crate) async fn open(
        backend: Backend,
        home: PathBuf,
    ) -> StoreResult<(NativeStore, Self, JoinHandle<()>)> {
        Self::start(backend, home, |home| {
            crate::identity_files::protection::host::project_gateway(home)
                .map_err(|_| StoreError::Failed)
        })
        .await
    }

    async fn start(
        backend: Backend,
        home: PathBuf,
        bind: impl FnOnce(&std::path::Path) -> StoreResult<vis_crypto::IdentityId>,
    ) -> StoreResult<(NativeStore, Self, JoinHandle<()>)> {
        use std::os::unix::fs::{MetadataExt, OpenOptionsExt};
        let private = home.join("council");
        let lock = File::options()
            .read(true)
            .custom_flags(libc::O_DIRECTORY | libc::O_NOFOLLOW)
            .open(&private)
            .map_err(|_| StoreError::Unavailable)?;
        #[cfg(any(target_os = "macos", target_os = "linux"))]
        crate::identity_files::private(&lock, true).map_err(|_| StoreError::Failed)?;
        lock.try_lock().map_err(|_| StoreError::Conflict)?;
        let gateway = identity(bind(&home)?);
        let (store, opened, worker) =
            NativeStore::open(backend, home).map_err(|_| StoreError::Unavailable)?;
        opened
            .await
            .map_err(|_| StoreError::Unavailable)?
            .map_err(|_| StoreError::Failed)?;
        let owner = Arc::new(());
        let live = Arc::downgrade(&owner);
        store
            .call(move |w| {
                let pinned = lock.metadata()?;
                let same_directory = || -> vis_store::Result<()> {
                    let current = private.symlink_metadata()?;
                    if (current.dev(), current.ino()) != (pinned.dev(), pinned.ino()) {
                        return Err(vis_store::Error::Closed);
                    }
                    Ok(())
                };
                same_directory()?;
                let archive = Archive::open(&private, &gateway)?;
                same_directory()?;
                w.hosted = Some(Hosted {
                    archive,
                    live,
                    _lock: lock,
                });
                Ok(())
            })
            .await?;
        let admin = ProjectAdmin {
            store: store.clone(),
            _live: owner,
        };
        Ok((store, admin, worker))
    }

    #[cfg(test)]
    pub(crate) async fn fixture(
        backend: Backend,
        home: PathBuf,
        gateway: vis_crypto::IdentityId,
    ) -> StoreResult<(NativeStore, Self, JoinHandle<()>)> {
        Self::start(backend, home, |_| Ok(gateway)).await
    }

    /// The resulting offer is inert until the named human accepts. Replacing
    /// a mandate also withdraws grants issued under its previous generation.
    pub(crate) async fn appoint(
        &mut self,
        human: HumanId,
        project: &str,
        manage_until: u64,
        mut rights: Vec<(Right, u64)>,
    ) -> StoreResult<Pin> {
        let project = project.to_owned();
        rights.push((Right::Manage, manage_until));
        self.store
            .call(move |w| {
                w.project_archive()?
                    .replace_project(human, &project, &rights)
            })
            .await
    }

    /// Revocation requires neither client availability nor acceptance.
    pub(crate) async fn withdraw(&mut self, human: HumanId, project: &str) -> StoreResult<()> {
        let project = project.to_owned();
        self.store
            .call(move |w| {
                w.project_archive()?.replace_project(human, &project, &[])?;
                Ok(())
            })
            .await
    }
}
