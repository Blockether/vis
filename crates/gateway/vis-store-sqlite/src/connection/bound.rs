use super::{
    Identity, POOLS, Pool, SqliteStore, WRITE_BUSY_TIMEOUT, check_generation, configure,
    configure_reader,
};
use crate::ownership::session::Binding;
use crate::{Error, Result, cipher::Cipher};
use rusqlite::{Connection, OpenFlags, config::DbConfig, ffi};
use std::ffi::CStr;
use std::os::unix::ffi::OsStrExt;
use std::os::unix::fs::MetadataExt;
use std::path::Path;
use std::sync::{Arc, Mutex, PoisonError, Weak};

impl SqliteStore {
    /// Open an existing session installation pinned by the host. The directory
    /// must resolve without symlinks. As with other SQLite WAL connections, the
    /// host must protect the directory and its auxiliary files from replacement.
    pub fn open_bound(dir: &Path, binding: &Binding, device: u64, inode: u64) -> Result<Self> {
        let canonical = dir.canonicalize()?;
        if canonical != std::path::absolute(dir)? {
            return Err(Error::Invalid("Bound store directory is not canonical."));
        }
        let file = canonical.join("store.db");
        let identity = Identity { device, inode };
        identity.check_path(&file)?;

        let mut pools = POOLS.lock().unwrap_or_else(PoisonError::into_inner);
        pools.retain(|_, pool| pool.strong_count() > 0);
        let pool = if let Some(pool) = pools.get(&file).and_then(Weak::upgrade) {
            // Do not wait on a connection while holding the registry lock.
            drop(pools);
            if pool.identity.as_ref() != Some(&identity) {
                return Err(Error::Invalid(
                    "Cached store does not match the bound file.",
                ));
            }
            let until = std::time::Instant::now() + std::time::Duration::from_millis(250);
            {
                let writer = lock_handle(&pool.writer, until)?;
                check_writer(&writer)?;
                identity.verify(&file, binding, &writer)?;
            }
            for handle in &pool.readers {
                identity.verify(&file, binding, &*lock_handle(handle, until)?)?;
            }
            pool
        } else {
            let reader = identity.open_handle(&file, OpenFlags::SQLITE_OPEN_READ_ONLY)?;
            let snapshot = reader.unchecked_transaction()?;
            identity.verify_snapshot(&file, binding, &snapshot)?;
            // Keep the validated read lock across writer validation. An
            // unvalidated writer must not recover a hot rollback journal.
            let writer = identity.open_handle(&file, OpenFlags::SQLITE_OPEN_READ_WRITE)?;
            check_writer(&writer)?;
            identity.verify(&file, binding, &writer)?;
            snapshot.commit()?;
            let readers = vec![
                Mutex::new(configure_reader(reader)?),
                Mutex::new(identity.bound_reader(&file, binding)?),
            ];
            let cipher = Cipher::existing_in_dir(&canonical)?;
            let writer = configure(writer)?;
            writer.pragma_update(None, "temp_store", "MEMORY")?;
            identity.check_handle(&file, &writer)?;
            writer.set_db_config(DbConfig::SQLITE_DBCONFIG_NO_CKPT_ON_CLOSE, false)?;

            let pool = Arc::new(Pool::new(
                Some(identity),
                Some(file.clone()),
                cipher,
                writer,
                readers,
            ));
            pools.insert(file, Arc::downgrade(&pool));
            pool
        };
        let mut store = Self::from(pool);
        store.binding = Some(Arc::new(binding.clone()));
        store.pool()?;
        Ok(store)
    }
}

// Store startup can still be using the pool while member seats are restored.
// Wait without holding the registry or any other handle. Bound the total wait
// because a caller may itself be serving work needed by the lock holder.
fn lock_handle(
    handle: &Mutex<Connection>,
    until: std::time::Instant,
) -> Result<std::sync::MutexGuard<'_, Connection>> {
    loop {
        match handle.try_lock() {
            Ok(guard) => return Ok(guard),
            Err(std::sync::TryLockError::WouldBlock) if std::time::Instant::now() < until => {
                std::thread::sleep(std::time::Duration::from_millis(1));
            }
            Err(_) => return Err(Error::Invalid("Bound store connection unavailable.")),
        }
    }
}

fn check_writer(db: &Connection) -> Result<()> {
    if db.is_readonly("main")? {
        return Err(Error::Invalid("Bound store writer is read-only."));
    }
    Ok(())
}

impl Identity {
    pub(super) fn check_path(&self, file: &Path) -> Result<()> {
        let stat = file.symlink_metadata()?;
        if !stat.is_file()
            || stat.nlink() != 1
            || stat.dev() != self.device
            || stat.ino() != self.inode
        {
            return Err(Error::Invalid("Bound store file does not match its pin."));
        }
        Ok(())
    }

    fn check_handle(&self, file: &Path, db: &Connection) -> Result<()> {
        self.check_path(file)?;
        let mut moved = 1;
        // SAFETY: The connection is live and exclusively accessed by the
        // caller. SQLite owns the filename and writes an int to `moved`.
        let (same_path, status) = unsafe {
            let handle = db.handle();
            let name = ffi::sqlite3_db_filename(handle, c"main".as_ptr());
            let same_path =
                !name.is_null() && CStr::from_ptr(name).to_bytes() == file.as_os_str().as_bytes();
            let status = ffi::sqlite3_file_control(
                handle,
                c"main".as_ptr(),
                ffi::SQLITE_FCNTL_HAS_MOVED,
                std::ptr::from_mut(&mut moved).cast(),
            );
            (same_path, status)
        };
        if !same_path || status != ffi::SQLITE_OK || moved != 0 {
            return Err(Error::Invalid(
                "SQLite connection does not match the bound file.",
            ));
        }
        self.check_path(file)
    }

    fn open_handle(&self, file: &Path, mode: OpenFlags) -> Result<Connection> {
        self.check_path(file)?;
        let db = Connection::open_with_flags_and_vfs(
            file,
            mode | OpenFlags::SQLITE_OPEN_NOFOLLOW,
            "unix",
        )?;
        // A failed validation must not checkpoint a WAL at close.
        db.set_db_config(DbConfig::SQLITE_DBCONFIG_NO_CKPT_ON_CLOSE, true)?;
        self.check_handle(file, &db)?;
        db.busy_timeout(WRITE_BUSY_TIMEOUT)?;
        Ok(db)
    }

    fn verify(&self, file: &Path, binding: &Binding, db: &Connection) -> Result<()> {
        let tx = db.unchecked_transaction()?;
        self.verify_snapshot(file, binding, &tx)?;
        Ok(tx.commit()?)
    }

    fn verify_snapshot(&self, file: &Path, binding: &Binding, db: &Connection) -> Result<()> {
        self.check_handle(file, db)?;
        let trusted = db.db_config(DbConfig::SQLITE_DBCONFIG_TRUSTED_SCHEMA)?;
        db.set_db_config(DbConfig::SQLITE_DBCONFIG_TRUSTED_SCHEMA, false)?;
        let verified = check_generation(db).and_then(|()| binding.check(db));
        db.set_db_config(DbConfig::SQLITE_DBCONFIG_TRUSTED_SCHEMA, trusted)?;
        verified?;
        self.check_handle(file, db)
    }

    pub(super) fn bound_reader(&self, file: &Path, binding: &Binding) -> Result<Connection> {
        let db = self.open_handle(file, OpenFlags::SQLITE_OPEN_READ_ONLY)?;
        self.verify(file, binding, &db)?;
        configure_reader(db)
    }
}
