//! One offline enrollment attempt in a dedicated operator-owned directory.
//!
//! Use an absolute physical path and mode 0700. Put the device's public
//! `client-genesis.json` (the existing genesis evidence tuple) there with mode
//! 0600. The host publishes the exact enrollment document as `challenge.json`.
//! Sign those bytes on the device as ClientProof, independently compute their
//! SHA-256 digest, and atomically place the JSON JWS in `client-proof.jws`
//! with mode 0600. Do not copy any key or passphrase. Use a fresh directory
//! for each attempt; the host never removes exchange files, even on failure.
use super::{Conflict, Custodian, Grant, LocalFiles, LocalPassphrase, Mode, StoreError, separate};
use crate::identity_files::{READ, open_at, private};
use StoreError::{Corrupt, EntropyUnavailable, Unreadable};
#[cfg(target_os = "linux")]
use std::fs::File;
use std::{
    ffi::{CStr, CString},
    fs,
    io::{self, Read, Write},
    os::{fd::AsRawFd, unix::fs::MetadataExt},
    path::Path,
    time::{Duration, Instant},
};

const GENESIS: &CStr = c"client-genesis.json";
const CHALLENGE: &CStr = c"challenge.json";
const PROOF: &CStr = c"client-proof.jws";
const MAX_BYTES: u64 = 64 * 1024;
const WAIT: Duration = Duration::from_secs(300);
const POLL: Duration = Duration::from_millis(200);

impl LocalPassphrase<'_> {
    /// Pair an owner device without opening any listener or exporting secrets.
    pub(crate) fn pair_offline(
        &self,
        database: &Path,
        exchange: &Path,
        surface: crate::client_proof::enrollment::Surface,
    ) -> Result<(), StoreError> {
        if !super::terminal::available() {
            return Err(Conflict);
        }
        // Keep the owner path stable until with_devices finishes checking and
        // using the same grant. Both leases are shared; neither rewrites it.
        let root = LocalFiles::open(self.root, Custodian::Gateway)?;
        let (grant, _lease) = Grant::locked(&root)?;
        grant.check(self.root, self.home)?;
        if !matches!(grant.mode, Mode::Local) {
            return Err(Conflict);
        }
        let owner = grant.owner.as_deref().ok_or(Conflict)?;
        let human = LocalFiles::open(owner, Custodian::Human)?;
        let home = LocalFiles::open(self.home, Custodian::Gateway)?;
        let exchange = Exchange::open(exchange)?;
        // Compare both paths and on-disk ancestor identities, including case
        // aliases. The selected database is itself a direct child of home.
        separate([
            (exchange.path, &exchange.files.dir),
            (self.root, &root.dir),
            (self.home, &home.dir),
        ])?;
        separate([
            (exchange.path, &exchange.files.dir),
            (owner, &human.dir),
            (self.home, &home.dir),
        ])?;
        exchange.files.dir.try_lock().map_err(|_| Conflict)?;
        let evidence = exchange.preflight()?;
        self.with_devices(database, |devices| {
            let mut nonce = [0; 32];
            getrandom::fill(&mut nonce).map_err(|_| EntropyUnavailable)?;
            exchange.publish(devices.begin_on(evidence, nonce, surface)?)?;
            writeln!(
                io::stderr().lock(),
                "Challenge ready: {}. Transfer it to the device and place {} in the exchange directory within five minutes.",
                CHALLENGE.to_string_lossy(),
                PROOF.to_string_lossy(),
            )
            .map_err(|_| Unreadable)?;
            let proof = exchange.wait_proof(WAIT)?;
            // Validates the exact attempt and requires the independently
            // computed digest on the real foreground terminal before commit.
            devices.finish(&proof).map(|_| ())
        })
    }
}

struct Exchange<'a> {
    path: &'a Path,
    files: LocalFiles,
}

impl<'a> Exchange<'a> {
    fn open(path: &'a Path) -> Result<Self, StoreError> {
        let files = LocalFiles::open(path, Custodian::Gateway)?;
        let exchange = Self { path, files };
        exchange.check_path()?;
        #[cfg(target_os = "linux")]
        {
            // Protected LOCAL paths are on the root mount. Allow scratch on
            // another filesystem, but not a bind alias on the root device.
            let root = File::open("/").map_err(|_| Unreadable)?;
            let dev = |fd: &File| fd.metadata().map(|m| m.dev()).map_err(|_| Unreadable);
            if dev(&root)? == dev(&exchange.files.dir)?
                && mount(&root)? != mount(&exchange.files.dir)?
            {
                return Err(Conflict);
            }
        }
        Ok(exchange)
    }

    fn check_path(&self) -> Result<(), StoreError> {
        private(&self.files.dir, true)?;
        let live = fs::symlink_metadata(self.path).map_err(|_| Unreadable)?;
        let pinned = self.files.dir.metadata().map_err(|_| Unreadable)?;
        if !live.is_dir()
            || (live.dev(), live.ino()) != (pinned.dev(), pinned.ino())
            || self
                .path
                .canonicalize()
                .map_err(|_| Unreadable)?
                .as_os_str()
                != self.path.as_os_str()
        {
            return Err(Conflict);
        }
        Ok(())
    }

    fn mode(&self, name: &CStr) -> Result<Option<libc::mode_t>, StoreError> {
        let mut info = std::mem::MaybeUninit::<libc::stat>::uninit();
        // SAFETY: the directory and name are live and fstatat initializes info on success.
        let result = unsafe {
            libc::fstatat(
                self.files.dir.as_raw_fd(),
                name.as_ptr(),
                info.as_mut_ptr(),
                libc::AT_SYMLINK_NOFOLLOW,
            )
        };
        if result == 0 {
            // SAFETY: fstatat succeeded.
            Ok(Some(unsafe { info.assume_init() }.st_mode))
        } else if io::Error::last_os_error().kind() == io::ErrorKind::NotFound {
            Ok(None)
        } else {
            Err(Unreadable)
        }
    }

    fn read(&self, name: &CStr) -> Result<Option<Vec<u8>>, StoreError> {
        let Some(mode) = self.mode(name)? else {
            return Ok(None);
        };
        if mode & libc::S_IFMT != libc::S_IFREG {
            return Err(Conflict);
        }
        let file = open_at(self.files.dir.as_raw_fd(), name, READ).map_err(|_| Unreadable)?;
        private(&file, false)?;
        #[cfg(target_os = "linux")]
        if mount(&file)? != mount(&self.files.dir)? {
            return Err(Conflict);
        }
        let mut bytes = Vec::new();
        file.take(MAX_BYTES + 1)
            .read_to_end(&mut bytes)
            .map_err(|_| Unreadable)?;
        if bytes.is_empty() || bytes.len() as u64 > MAX_BYTES {
            return Err(Corrupt);
        }
        Ok(Some(bytes))
    }

    fn preflight(&self) -> Result<Vec<u8>, StoreError> {
        self.check_unused()?;
        self.read(GENESIS)?.ok_or(Conflict)
    }

    fn check_unused(&self) -> Result<(), StoreError> {
        self.check_path()?;
        if self.mode(CHALLENGE)?.is_some() || self.mode(PROOF)?.is_some() {
            return Err(Conflict);
        }
        Ok(())
    }

    fn publish(&self, document: &[u8]) -> Result<(), StoreError> {
        self.check_unused()?;
        if document.is_empty() || document.len() as u64 > MAX_BYTES {
            return Err(Corrupt);
        }
        let mut random = [0; 16];
        getrandom::fill(&mut random).map_err(|_| EntropyUnavailable)?;
        let id = u128::from_ne_bytes(random);
        let temp = CString::new(format!(".challenge-{id:032x}")).map_err(|_| Unreadable)?;
        let mut file = open_at(
            self.files.dir.as_raw_fd(),
            &temp,
            libc::O_WRONLY | libc::O_CREAT | libc::O_EXCL,
        )
        .map_err(|_| Unreadable)?;
        private(&file, false)?;
        file.write_all(document).map_err(|_| Unreadable)?;
        file.sync_all().map_err(|_| Unreadable)?;
        // Atomic and no-replace. If publication fails, leave public artifacts
        // alone rather than unlinking a name an operator may have replaced.
        self.files.publish(&temp, CHALLENGE)
    }

    fn wait_proof(&self, timeout: Duration) -> Result<Vec<u8>, StoreError> {
        let start = Instant::now();
        loop {
            self.check_path()?;
            let remaining = timeout.checked_sub(start.elapsed()).ok_or(Conflict)?;
            if let Some(bytes) = self.read(PROOF)? {
                return Ok(bytes);
            }
            std::thread::sleep(POLL.min(remaining));
        }
    }
}

#[cfg(target_os = "linux")]
fn mount(file: &File) -> Result<u64, StoreError> {
    let mut info = std::mem::MaybeUninit::<libc::statx>::uninit();
    // SAFETY: the file is live and statx initializes info on success.
    if unsafe {
        libc::statx(
            file.as_raw_fd(),
            c"".as_ptr(),
            libc::AT_EMPTY_PATH,
            libc::STATX_MNT_ID,
            info.as_mut_ptr(),
        )
    } != 0
    {
        return Err(Unreadable);
    }
    // SAFETY: statx succeeded.
    let info = unsafe { info.assume_init() };
    if info.stx_mask & libc::STATX_MNT_ID == 0 {
        return Err(Unreadable);
    }
    Ok(info.stx_mnt_id)
}

#[cfg(test)]
mod tests;
