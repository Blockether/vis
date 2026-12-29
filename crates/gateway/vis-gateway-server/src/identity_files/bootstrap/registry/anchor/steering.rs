//! One host-selected pair of private directories per assignment. Keep the
//! anchor outside the SQLite backup domain. The launcher must protect it from
//! rollback and must never call provision as recovery from an open failure.
use super::{
    Anchor, Conflict, Corrupt, Custodian, Domain, IdentityId, LocalFiles, Pinned, StoreError,
    Unreadable,
};
use crate::{host::runtime::member, store::project_admin::separate};
use std::{
    fs::{self, File},
    os::unix::fs::{MetadataExt, OpenOptionsExt},
    path::{Path, PathBuf},
};
use vis_store_sqlite::steering::{self, Ledger};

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
}
impl Lease {
    fn lock(db: &Path, anchor: &Path, gateway: IdentityId) -> Result<Self, StoreError> {
        let files = LocalFiles::open(db, Custodian::Gateway)?;
        files.dir.try_lock().map_err(|_| Conflict)?;
        let slot = Pinned::lock(anchor, gateway, &STEERING)?;
        let lease = Self {
            db: db.into(),
            files,
            anchor: anchor.into(),
            slot,
        };
        if !lease.valid() {
            return Err(Conflict);
        }
        Ok(lease)
    }
    fn valid(&self) -> bool {
        let db = &self.files.dir;
        let anchor = &self.slot.files.dir;
        same_directory(&self.db, db)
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
}
impl Protected {
    pub(crate) fn separate(&self, root: &File) -> bool {
        separate(&self.db, root).is_ok() && separate(&self.anchor, root).is_ok()
    }
}

/// Only the trusted host supplies these paths, not a member or a session row.
pub(crate) struct SteeringStorage {
    ledger: Ledger,
    protected: Option<Protected>,
}
impl SteeringStorage {
    /// Both directory leases stay exclusive until the desk is dropped.
    pub(crate) fn require_fresh(
        &mut self,
        executor: std::num::NonZeroU64,
    ) -> Result<(), StoreError> {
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
    pub(crate) fn provision(
        db: &Path,
        anchor: &Path,
        gateway: IdentityId,
        scope: [u8; 32],
    ) -> Result<(), StoreError> {
        let lease = Lease::lock(db, anchor, gateway)?;
        for path in [db, anchor] {
            if fs::read_dir(path).map_err(|_| Unreadable)?.next().is_some() {
                return Err(Conflict);
            }
        }
        let slot = &lease.slot;
        slot.files.install(STEERING.intent, &[gateway.as_bytes()])?;
        slot.files
            .install(STEERING.head, &[&slot.head(steering::empty_seal(scope))])?;
        File::options()
            .write(true)
            .create_new(true)
            .mode(0o600)
            .open(db.join(steering::FILE))
            .map_err(|_| Unreadable)?;
        let dir = lease.files.dir.try_clone().map_err(|_| Unreadable)?;
        let _ledger = Ledger::open(db, scope, lease).map_err(|_| Corrupt)?;
        dir.sync_all().map_err(|_| Unreadable)
    }
    pub(crate) fn open(
        db: &Path,
        anchor: &Path,
        gateway: IdentityId,
        scope: [u8; 32],
    ) -> Result<Self, StoreError> {
        let lease = Lease::lock(db, anchor, gateway)?;
        lease.slot.read()?;
        private_file(db)?;

        let protected = Protected {
            db: lease.files.dir.try_clone().map_err(|_| Unreadable)?,
            anchor: lease.slot.files.dir.try_clone().map_err(|_| Unreadable)?,
        };
        let ledger = Ledger::existing(db, scope, lease).map_err(|_| Corrupt)?;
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
    use std::os::unix::fs::{DirBuilderExt, symlink};

    #[test]
    fn steering_rejects_replaced_files_and_interrupted_heads() {
        // Reservations are process-wide. Use a clean test process, not a bypass.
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
}
