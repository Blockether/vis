use super::{
    Conflict, Custodian, IdentityId, Lease, LocalFiles, SteeringStorage, StoreError, Unreadable,
    member, same_directory, separate,
};
use crate::identity_files::{Folder, READ, open_at, private};
use std::{
    ffi::{CStr, CString, OsStr},
    fs::File,
    io,
    os::{fd::AsRawFd, unix::ffi::OsStrExt},
    path::{Path, PathBuf},
    sync::Arc,
};

struct Root {
    path: PathBuf,
    files: LocalFiles,
}

impl Root {
    fn pin(path: &Path) -> Result<Self, StoreError> {
        Ok(Self {
            path: path.into(),
            files: LocalFiles::open(path, Custodian::Gateway)?,
        })
    }

    fn valid(&self) -> bool {
        same_directory(&self.path, &self.files.dir)
            && member::outside_private(&[], Some(&self.files.dir))
    }

    fn open_dir(&self, name: &CStr) -> io::Result<File> {
        open_at(self.files.dir.as_raw_fd(), name, READ | libc::O_DIRECTORY)
    }

    fn require_absent(&self, name: &CStr) -> Result<(), StoreError> {
        match self.open_dir(name) {
            Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(()),
            _ => Err(Conflict),
        }
    }

    fn create(&self, name: &CStr) -> Result<(), StoreError> {
        // SAFETY: the live directory descriptor and a single, NUL-terminated
        // basename are borrowed for the call.
        if unsafe { libc::mkdirat(self.files.dir.as_raw_fd(), name.as_ptr(), 0o700) } != 0 {
            return Err(Unreadable);
        }
        self.files.sync_dir()
    }

    fn child(&self, name: &CStr) -> Result<(PathBuf, LocalFiles), StoreError> {
        let dir = self.open_dir(name).map_err(|_| Unreadable)?;
        private(&dir, true)?;
        Ok((
            self.path.join(OsStr::from_bytes(name.to_bytes())),
            LocalFiles {
                dir: Folder(dir),
                owner: Custodian::Gateway,
            },
        ))
    }
}

struct PinnedRoots {
    database: Root,
    anchor: Root,
}

/// The host supplies two already existing directories in separate backup
/// domains. The anchor must be protected from rollback by the host. Neither
/// configured paths nor assignment data can supply these directory pins.
#[derive(Clone)]
pub(crate) struct AssignmentRoots(Arc<PinnedRoots>);

impl AssignmentRoots {
    pub(crate) fn pin(database_root: &Path, anchor_root: &Path) -> Result<Self, StoreError> {
        let roots = Self(Arc::new(PinnedRoots {
            database: Root::pin(database_root)?,
            anchor: Root::pin(anchor_root)?,
        }));
        if !roots.valid() {
            return Err(Conflict);
        }
        Ok(roots)
    }

    pub(super) fn valid(&self) -> bool {
        self.0.database.valid()
            && self.0.anchor.valid()
            && separate(&self.0.database.files.dir, &self.0.anchor.files.dir).is_ok()
    }

    pub(super) fn separate(&self, root: &File) -> bool {
        separate(&self.0.database.files.dir, root).is_ok()
            && separate(&self.0.anchor.files.dir, root).is_ok()
    }

    fn name(scope: [u8; 32]) -> Result<CString, StoreError> {
        CString::new(vis_codec::etag::hex(&scope)).map_err(|_| Conflict)
    }

    fn lease(&self, name: &CStr, gateway: IdentityId) -> Result<Lease, StoreError> {
        let (db, files) = self.0.database.child(name)?;
        let (anchor, anchor_files) = self.0.anchor.child(name)?;
        Lease::take(db, files, anchor, anchor_files, gateway, Some(self.clone()))
    }

    /// First provisioning only, explicitly authorized by the host. Never
    /// use after any open failure. Any partial creation is left in place.
    pub(crate) fn provision(&self, gateway: IdentityId, scope: [u8; 32]) -> Result<(), StoreError> {
        let PinnedRoots { database, anchor } = self.0.as_ref();
        let db_lock = database.open_dir(c".").map_err(|_| Unreadable)?;
        db_lock.try_lock().map_err(|_| Conflict)?;
        let anchor_lock = anchor.open_dir(c".").map_err(|_| Unreadable)?;
        anchor_lock.try_lock().map_err(|_| Conflict)?;
        if !self.valid() {
            return Err(Conflict);
        }
        let name = Self::name(scope)?;
        database.require_absent(&name)?;
        anchor.require_absent(&name)?;
        // Persist the anchor directory first. If interrupted after this point,
        // a future provision still sees an occupied assignment and refuses.
        anchor.create(&name)?;
        database.create(&name)?;
        SteeringStorage::initialize(self.lease(&name, gateway)?, scope)
    }

    /// No recovery or first-use side effects. Keep both root pins alive in
    /// the lease, and refuse work if either root's live name is replaced.
    pub(crate) fn open(
        &self,
        gateway: IdentityId,
        scope: [u8; 32],
    ) -> Result<SteeringStorage, StoreError> {
        SteeringStorage::attach(self.lease(&Self::name(scope)?, gateway)?, scope)
    }
}
