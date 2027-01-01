//! Keep the variables of a session outside the guest jail.

pub(super) mod ledger;

#[cfg(windows)]
use crate::compat::fs::{DirBuilderExt, OpenOptionsExt, PermissionsExt};
#[cfg(windows)]
use crate::compat::libc;
#[cfg(unix)]
use std::os::unix::fs::{DirBuilderExt, OpenOptionsExt, PermissionsExt};
use std::{
    fs::{self, File, OpenOptions},
    io,
    path::{Path, PathBuf},
};

/// The session ID is a store-owned UUID. A checkpoint is not a guest path.
fn target(home: &Path, id: &str) -> io::Result<PathBuf> {
    if id.len() != 36 || !id.bytes().all(|b| b.is_ascii_hexdigit() || b == b'-') {
        return Err(io::Error::other("Invalid checkpoint session ID."));
    }
    let home = home.canonicalize()?;
    let dir = home.join("runtime-state");
    match fs::DirBuilder::new().mode(0o700).create(&dir) {
        Err(error) if error.kind() == io::ErrorKind::AlreadyExists => (),
        result => result?,
    }
    if !dir.is_dir() || dir.canonicalize()? != dir {
        return Err(io::Error::other("Use a regular checkpoint directory."));
    }
    Ok(dir.join(id))
}

/// One gateway at a time runs the variables of a session.
pub(super) async fn lock(home: &Path, id: &str) -> io::Result<File> {
    let path = target(home, id)?.with_extension("migration.lock");
    crate::host::spawn_blocking(move || {
        let file = open_lock(&path)?;
        file.lock()?;
        Ok(file)
    })
    .await
    .map_err(io::Error::other)?
}

fn open_lock(path: &Path) -> io::Result<File> {
    let file = OpenOptions::new()
        .read(true)
        .write(true)
        .create(true)
        .truncate(false)
        .mode(0o600)
        .custom_flags(libc::O_NOFOLLOW | libc::O_NONBLOCK)
        .open(path)?;
    let info = file.metadata()?;
    if !info.is_file() || info.permissions().mode() & 0o077 != 0 {
        return Err(io::Error::other("Use a private checkpoint lock."));
    }
    Ok(file)
}
