//! Store verified worker checkpoints outside the guest jail.

pub(super) mod ledger;
pub(crate) use ledger::{PendingCheckpoint, fork_peer_state, reap_startup};

#[cfg(windows)]
use crate::compat::fs::{DirBuilderExt, OpenOptionsExt, PermissionsExt};
#[cfg(windows)]
use crate::compat::libc;
use crate::server::NativeRandom;
#[cfg(unix)]
use std::os::unix::fs::{DirBuilderExt, OpenOptionsExt, PermissionsExt};
use std::{
    fs::{self, File, OpenOptions},
    io::{self, Read, Write},
    path::{Path, PathBuf},
};
use vis_codec::etag::Sha256Hex;
use vis_contract::worker::STATE_BYTES;
use vis_gateway_core::ports::Random;

struct Temp(PathBuf);
impl Drop for Temp {
    fn drop(&mut self) {
        let _ = fs::remove_file(&self.0);
    }
}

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

fn temp(target: &Path) -> io::Result<(Temp, File)> {
    let id = NativeRandom
        .uuid()
        .ok_or_else(|| io::Error::other("Cannot make a state file ID."))?;
    let file = target.with_file_name(format!(".state-{id}"));
    let result = OpenOptions::new()
        .create_new(true)
        .read(true)
        .write(true)
        .mode(0o600)
        .open(&file)?;
    Ok((Temp(file), result))
}

/// Flush a checkpoint file as the SQLite store flushes its files: `fsync`,
/// not the full device cache flush (`F_FULLFSYNC`) of `sync_all` on Apple
/// systems. The seal finds a torn file.
pub(super) fn flush(file: &File) -> io::Result<()> {
    #[cfg(target_vendor = "apple")]
    {
        use std::os::fd::AsRawFd;
        loop {
            // SAFETY: The descriptor stays open for the life of `file`.
            if unsafe { libc::fsync(file.as_raw_fd()) } == 0 {
                return Ok(());
            }
            let error = io::Error::last_os_error();
            if error.kind() != io::ErrorKind::Interrupted {
                return Err(error);
            }
        }
    }
    #[cfg(not(target_vendor = "apple"))]
    file.sync_all()
}

/// Hash the state bytes as they are written, so capture does not read them again.
struct Sealing<'a> {
    file: &'a mut (dyn Write + Send),
    hash: Sha256Hex,
    len: u64,
}

impl Write for Sealing<'_> {
    fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
        let size = u64::try_from(bytes.len()).unwrap_or(u64::MAX);
        if size > u64::from(STATE_BYTES).saturating_sub(self.len) {
            return Err(io::Error::other("The stored checkpoint exceeds its limit."));
        }
        let n = self.file.write(bytes)?;
        let written = bytes.get(..n).unwrap_or_default();
        self.len = self
            .len
            .saturating_add(u64::try_from(n).unwrap_or(u64::MAX));
        self.hash.update(written);
        Ok(n)
    }

    fn flush(&mut self) -> io::Result<()> {
        self.file.flush()
    }
}

fn hash(file: &mut File) -> io::Result<String> {
    let mut input = file.take(STATE_BYTES as u64 + 1);
    let mut hash = Sha256Hex::default();
    let mut buf = vec![0; 65536];
    loop {
        let n = input.read(&mut buf)?;
        if n == 0 {
            break;
        }
        hash.update(buf.get(..n).unwrap_or_default());
    }
    if input.limit() == 0 {
        return Err(io::Error::other("The stored checkpoint exceeds its limit."));
    }
    Ok(hash.finish())
}

/// Removes the destination state unless the store commits its transaction.
pub(crate) struct ForkState(pub(super) Option<PathBuf>);

impl ForkState {
    pub(crate) fn committed(mut self) {
        self.0.take();
    }
}

impl Drop for ForkState {
    fn drop(&mut self) {
        if let Some(path) = self.0.take() {
            let _ = fs::remove_dir_all(path);
        }
    }
}
