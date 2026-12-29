//! One host-selected pair of private directories per assignment. Keep the
//! anchor outside the SQLite backup domain. The launcher must protect it from
//! rollback and must never call provision as recovery from an open failure.
use super::{
    Anchor, Conflict, Corrupt, Custodian, Domain, IdentityId, LocalFiles, Pinned, StoreError,
    Unreadable,
};
use crate::{host::runtime::member, identity_files::open_at, store::project_admin::separate};
use std::{
    fs::{self, File},
    num::NonZeroU64,
    os::{fd::AsRawFd, unix::fs::MetadataExt},
    path::{Path, PathBuf},
};
use vis_store_sqlite::steering::{self, Ledger};

mod assignment;
pub(crate) use assignment::AssignmentRoots;

const STEERING: Domain = Domain {
    tag: b"vis:steering-anchor\0",
    intent: c"steering.intent",
    head: c"steering.head",
    next: c"steering.next",
};

fn same_directory(path: &Path, dir: &File) -> bool {
    let same = || {
        let files = LocalFiles::open(path, Custodian::Gateway).ok()?;
        let a = files.dir.metadata().ok()?;
        let b = dir.metadata().ok()?;
        Some(a.dev() == b.dev() && a.ino() == b.ino() && b.nlink() > 0)
    };
    same() == Some(true)
}

/// The two locks live as long as the SQLite connection. Never issue a second
/// lease for a restored copy while a gateway still holds the first one.
struct Lease {
    db: PathBuf,
    files: LocalFiles,
    anchor: PathBuf,
    slot: Pinned,
    roots: Option<AssignmentRoots>,
}
impl Lease {
    fn lock(db: &Path, anchor: &Path, gateway: IdentityId) -> Result<Self, StoreError> {
        let files = LocalFiles::open(db, Custodian::Gateway)?;
        let anchor_files = LocalFiles::open(anchor, Custodian::Gateway)?;
        Self::take(db.into(), files, anchor.into(), anchor_files, gateway, None)
    }

    fn take(
        db: PathBuf,
        files: LocalFiles,
        anchor: PathBuf,
        anchor_files: LocalFiles,
        gateway: IdentityId,
        roots: Option<AssignmentRoots>,
    ) -> Result<Self, StoreError> {
        files.dir.try_lock().map_err(|_| Conflict)?;
        anchor_files.dir.try_lock().map_err(|_| Conflict)?;
        let lease = Self {
            db,
            files,
            anchor,
            slot: Pinned {
                files: anchor_files,
                gateway,
                domain: &STEERING,
            },
            roots,
        };
        if !lease.valid() {
            return Err(Conflict);
        }
        Ok(lease)
    }
    fn valid(&self) -> bool {
        let db = &self.files.dir;
        let anchor = &self.slot.files.dir;
        self.roots.as_ref().is_none_or(AssignmentRoots::valid)
            && same_directory(&self.db, db)
            && same_directory(&self.anchor, anchor)
            && separate(db, anchor).is_ok()
            && member::outside_private(&[], Some(db))
            && member::outside_private(&[], Some(anchor))
    }
}
// Do not open and close a second descriptor for SQLite: on Unix that can
// release the connection's advisory locks. Check the directory entry instead.
fn private_file(dir: &Path) -> Result<(), StoreError> {
    let meta = dir
        .join(steering::FILE)
        .symlink_metadata()
        .map_err(|_| Unreadable)?;
    if !meta.is_file()
        || meta.nlink() != 1
        || meta.mode() & 0o7777 != 0o600
        || meta.uid() != dir.metadata().map_err(|_| Unreadable)?.uid()
    {
        return Err(Corrupt);
    }
    Ok(())
}
// SQLite owns the only file lease. Its VFS checks the open descriptor against
// the live name. The host pins directories, file policy and the sealed content,
// never a second file identity sampled before the connection was opened.
impl Anchor for Lease {
    fn current(&self, expected: [u8; 32]) -> bool {
        self.valid() && private_file(&self.db).is_ok() && self.slot.current(expected)
    }
    fn advance(&mut self, expected: [u8; 32], next: [u8; 32]) -> bool {
        self.current(expected) && self.slot.advance(expected, next) && self.current(next)
    }
}

pub(crate) struct Protected {
    db: File,
    anchor: File,
    roots: Option<AssignmentRoots>,
}
impl Protected {
    pub(crate) fn separate(&self, root: &File) -> bool {
        separate(&self.db, root).is_ok()
            && separate(&self.anchor, root).is_ok()
            && self.roots.as_ref().is_none_or(|roots| roots.separate(root))
    }
}

/// Only the trusted host supplies these paths, not a member or a session row.
pub(crate) struct SteeringStorage {
    ledger: Ledger,
    protected: Option<Protected>,
}
impl SteeringStorage {
    /// Both directory leases stay exclusive until the desk is dropped.
    pub(crate) fn require_fresh(&mut self, executor: NonZeroU64) -> Result<(), StoreError> {
        if self.protected.is_none() {
            return Err(Conflict);
        }
        self.ledger
            .update(
                || true,
                |state| state.accepts_fresh_executor(executor).then_some(()),
            )
            .map_err(|_| Conflict)
    }
    /// Only a candidate until Desk::open commits it with the boot and project.
    /// Both directory locks stay held throughout that transition.
    pub(crate) fn next_executor(&mut self) -> Result<NonZeroU64, StoreError> {
        if self.protected.is_none() {
            return Err(Conflict);
        }
        self.ledger
            .update(|| true, |state| state.next_executor())
            .map_err(|_| Conflict)
    }

    pub(crate) fn provision(
        db: &Path,
        anchor: &Path,
        gateway: IdentityId,
        scope: [u8; 32],
    ) -> Result<(), StoreError> {
        Self::initialize(Lease::lock(db, anchor, gateway)?, scope)
    }

    fn initialize(lease: Lease, scope: [u8; 32]) -> Result<(), StoreError> {
        for path in [&lease.db, &lease.anchor] {
            if fs::read_dir(path).map_err(|_| Unreadable)?.next().is_some() {
                return Err(Conflict);
            }
        }
        let slot = &lease.slot;
        slot.files
            .install(STEERING.intent, &[slot.gateway.as_bytes()])?;
        slot.files
            .install(STEERING.head, &[&slot.head(steering::empty_seal(scope))])?;
        let name = std::ffi::CString::new(steering::FILE).map_err(|_| Corrupt)?;
        open_at(
            lease.files.dir.as_raw_fd(),
            &name,
            libc::O_WRONLY | libc::O_CREAT | libc::O_EXCL,
        )
        .map_err(|_| Unreadable)?;
        let dir = lease.files.dir.try_clone().map_err(|_| Unreadable)?;
        let db = lease.db.clone();
        let _ledger = Ledger::open(&db, scope, lease).map_err(|_| Corrupt)?;
        dir.sync_all().map_err(|_| Unreadable)
    }
    pub(crate) fn open(
        db: &Path,
        anchor: &Path,
        gateway: IdentityId,
        scope: [u8; 32],
    ) -> Result<Self, StoreError> {
        Self::attach(Lease::lock(db, anchor, gateway)?, scope)
    }

    fn attach(lease: Lease, scope: [u8; 32]) -> Result<Self, StoreError> {
        lease.slot.read()?;
        private_file(&lease.db)?;

        let protected = Protected {
            db: lease.files.dir.try_clone().map_err(|_| Unreadable)?,
            anchor: lease.slot.files.dir.try_clone().map_err(|_| Unreadable)?,
            roots: lease.roots.clone(),
        };
        let db = lease.db.clone();
        let ledger = Ledger::existing(&db, scope, lease).map_err(|_| Corrupt)?;
        Ok(Self {
            ledger,
            protected: Some(protected),
        })
    }
    pub(crate) fn into_parts(self) -> (Ledger, Option<Protected>) {
        (self.ledger, self.protected)
    }
    #[cfg(test)]
    pub(crate) fn fixture(ledger: Ledger) -> Self {
        Self {
            ledger,
            protected: None,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::os::unix::fs::{DirBuilderExt, OpenOptionsExt, symlink};

    /// Reservations are process-wide. Use a clean test process, not a bypass.
    fn in_child() -> bool {
        const CHILD: &str = "VIS_TEST_STEERING_ANCHOR";
        if std::env::var_os(CHILD).is_none() {
            let thread = std::thread::current();
            let name = thread.name().unwrap();
            let output = std::process::Command::new(std::env::current_exe().unwrap())
                .args(["--exact", name])
                .env(CHILD, "1")
                .output()
                .unwrap();
            let log = String::from_utf8_lossy(&output.stdout);
            assert!(
                output.status.success() && log.contains("1 passed"),
                "{log}{}",
                String::from_utf8_lossy(&output.stderr)
            );
            return false;
        }
        true
    }

    #[test]
    fn steering_rejects_replaced_files_and_interrupted_heads() {
        if !in_child() {
            return;
        }
        let (_, home) = crate::host::runtime::scratch::create("vis-steering-anchor-").unwrap();
        let home = home.canonicalize().unwrap();
        let db = home.join("ledger");
        let anchor = home.join("trust");
        let private = |path: &Path| fs::DirBuilder::new().mode(0o700).create(path).unwrap();
        private(&db);
        private(&anchor);
        let gateway = IdentityId::from_genesis(b"{}").unwrap();
        let other = IdentityId::from_genesis(br#"{"test":true}"#).unwrap();
        let scope = [7; 32];
        let open = || SteeringStorage::open(&db, &anchor, gateway, scope);
        let provision = || SteeringStorage::provision(&db, &anchor, gateway, scope);
        assert!(SteeringStorage::provision(&db, &db, gateway, scope).is_err());
        assert!(SteeringStorage::provision(&home, &db, gateway, scope).is_err());
        provision().unwrap();
        assert!(SteeringStorage::open(&db, &anchor, other, scope).is_err());
        assert!(SteeringStorage::open(&db, &anchor, gateway, [8; 32]).is_err());
        let path = db.join(steering::FILE);
        let old = home.join("old");
        let mut storage = open().unwrap();
        assert!(open().is_err());
        fs::rename(&path, &old).unwrap();
        fs::copy(&old, &path).unwrap();
        assert!(storage.ledger.update(|| true, |_| Some(())).is_err());
        drop(storage);
        fs::remove_file(&path).unwrap();
        assert!(open().is_err());
        assert!(!path.exists());
        fs::rename(&old, &path).unwrap();
        let mut storage = open().unwrap();
        fs::rename(&anchor, &old).unwrap();
        private(&anchor);
        assert!(storage.ledger.update(|| true, |_| Some(())).is_err());
        drop(storage);
        fs::remove_dir(&anchor).unwrap();
        fs::rename(&old, &anchor).unwrap();
        let staged = anchor.join("steering.next");
        File::options()
            .create_new(true)
            .write(true)
            .mode(0o600)
            .open(&staged)
            .unwrap();
        assert!(open().is_err());
        fs::remove_file(staged).unwrap();
        let head = anchor.join("steering.head");
        fs::rename(&head, &old).unwrap();
        assert!(open().is_err());
        assert!(provision().is_err());
        symlink(&old, &head).unwrap();
        assert!(open().is_err());
        fs::remove_file(&head).unwrap();
        fs::hard_link(&old, &head).unwrap();
        assert!(open().is_err());
        fs::remove_file(&old).unwrap();
        assert!(open().is_ok());
        fs::remove_dir_all(home).unwrap();
    }

    #[test]
    fn assignment_roots_require_explicit_provision_and_fence_restarts() {
        if !in_child() {
            return;
        }
        let (_, home) = crate::host::runtime::scratch::create("vis-steering-roots-").unwrap();
        let home = home.canonicalize().unwrap();
        let db = home.join("ledger");
        let anchor = home.join("trust");
        for path in [&db, &anchor] {
            fs::DirBuilder::new().mode(0o700).create(path).unwrap();
        }
        assert!(AssignmentRoots::pin(&db, &db).is_err());
        assert!(AssignmentRoots::pin(&home, &db).is_err());
        let roots = AssignmentRoots::pin(&db, &anchor).unwrap();
        let gateway = IdentityId::from_genesis(b"{}").unwrap();
        let scope = [7; 32];
        let open = || roots.open(gateway, scope);
        let provision = || roots.provision(gateway, scope);
        let name = vis_codec::etag::hex(&scope);
        let db_assignment = db.join(&name);
        let anchor_assignment = anchor.join(&name);
        assert!(open().is_err());
        assert!(!db_assignment.exists() && !anchor_assignment.exists());
        provision().unwrap();
        assert!(provision().is_err());
        assert!(roots.open(gateway, [8; 32]).is_err());

        let mut storage = open().unwrap();
        assert!(open().is_err());
        let first = storage.next_executor().unwrap();
        assert_eq!(first, NonZeroU64::MIN);
        storage
            .ledger
            .update(|| true, |state| state.enter_project(first, [1; 32], 0, 1))
            .unwrap();
        drop(storage);
        let file = db_assignment.join(steering::FILE);
        let backup = home.join("backup");
        fs::copy(&file, &backup).unwrap();
        let mut storage = open().unwrap();
        let second = storage.next_executor().unwrap();
        assert_eq!(second.get(), 2);
        storage
            .ledger
            .update(|| true, |state| state.enter_project(second, [2; 32], 0, 1))
            .unwrap();

        let old_root = home.join("old-root");
        fs::rename(&anchor, &old_root).unwrap();
        fs::DirBuilder::new().mode(0o700).create(&anchor).unwrap();
        fs::rename(old_root.join(&name), &anchor_assignment).unwrap();
        // The assignment directory is unchanged; the independently pinned root is not.
        assert!(storage.next_executor().is_err());
        assert!(open().is_err());
        fs::rename(&anchor_assignment, old_root.join(&name)).unwrap();
        fs::remove_dir(&anchor).unwrap();
        fs::rename(&old_root, &anchor).unwrap();
        storage
            .ledger
            .update(
                || true,
                |state| state.enter_executor(NonZeroU64::new(u64::MAX - 1)?),
            )
            .unwrap();
        drop(storage);
        let mut storage = open().unwrap();
        let last = storage.next_executor().unwrap();
        assert_eq!(last, NonZeroU64::MAX);
        storage
            .ledger
            .update(|| true, |state| state.enter_executor(last))
            .unwrap();
        assert!(storage.next_executor().is_err());
        drop(storage);
        fs::copy(&backup, &file).unwrap();
        assert!(open().is_err());

        fs::remove_dir_all(&db_assignment).unwrap();
        assert!(open().is_err());
        assert!(provision().is_err());
        assert!(!db_assignment.exists());
        assert!(anchor_assignment.exists());
        let other_scope = [9; 32];
        let other_name = vis_codec::etag::hex(&other_scope);
        fs::DirBuilder::new()
            .mode(0o700)
            .create(db.join(&other_name))
            .unwrap();
        assert!(roots.provision(gateway, other_scope).is_err());
        assert!(!anchor.join(&other_name).exists());
        fs::remove_dir(db.join(&other_name)).unwrap();
        symlink(home.join("missing"), anchor.join(&other_name)).unwrap();
        assert!(roots.provision(gateway, other_scope).is_err());
        assert!(!db.join(other_name).exists());
        fs::remove_dir_all(home).unwrap();
    }
}
