//! Host-owned Council databases, outside project and session storage.
use crate::{Error, Result};
use rusqlite::{Connection, OpenFlags};
use std::path::{Path, PathBuf};

pub(crate) fn open(directory: &Path, file: &'static str) -> Result<Connection> {
    connect(directory, file, OpenFlags::SQLITE_OPEN_CREATE)
}

#[cfg(feature = "authority")]
pub(crate) fn existing(directory: &Path, file: &'static str) -> Result<Connection> {
    connect(directory, file, OpenFlags::empty())
}

fn connect(directory: &Path, file: &'static str, mode: OpenFlags) -> Result<Connection> {
    let db = open_path(
        &path(directory, file)?,
        OpenFlags::SQLITE_OPEN_READ_WRITE | mode,
    )?;
    configure(&db)?;
    db.pragma_update(None, "journal_mode", "DELETE")?;
    Ok(db)
}

pub(crate) fn path(directory: &Path, file: &'static str) -> Result<PathBuf> {
    if !directory.is_absolute() || !directory.symlink_metadata()?.is_dir() {
        return Err(Error::Invalid("Expected a private Council directory"));
    }
    #[cfg(unix)]
    if std::os::unix::fs::PermissionsExt::mode(&directory.metadata()?.permissions()) & 0o077 != 0 {
        return Err(Error::Invalid("Council directory must be private"));
    }
    Ok(directory.join(file))
}

pub(crate) fn open_path(path: &Path, mode: OpenFlags) -> Result<Connection> {
    Ok(Connection::open_with_flags(
        path,
        mode | OpenFlags::SQLITE_OPEN_NOFOLLOW,
    )?)
}

pub(crate) fn configure(db: &Connection) -> Result<()> {
    db.execute_batch(
        "PRAGMA trusted_schema=OFF;
         PRAGMA foreign_keys=ON;
         PRAGMA synchronous=FULL;",
    )?;
    Ok(())
}

#[cfg(test)]
pub(crate) mod tests {
    use std::{
        fs,
        path::PathBuf,
        sync::atomic::{AtomicU64, Ordering},
    };

    pub(crate) struct Directory(pub(crate) PathBuf);
    impl Directory {
        pub(crate) fn new() -> Self {
            static ID: AtomicU64 = AtomicU64::new(0);
            let path = std::env::temp_dir().canonicalize().unwrap().join(format!(
                "vis-council-{}-{}",
                std::process::id(),
                ID.fetch_add(1, Ordering::Relaxed)
            ));
            let builder = &mut fs::DirBuilder::new();
            #[cfg(unix)]
            std::os::unix::fs::DirBuilderExt::mode(builder, 0o700);
            builder.create(&path).unwrap();
            Self(path)
        }
    }
    impl Drop for Directory {
        fn drop(&mut self) {
            fs::remove_dir_all(&self.0).unwrap();
        }
    }
}
