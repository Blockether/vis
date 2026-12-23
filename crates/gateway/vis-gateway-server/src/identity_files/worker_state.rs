//! A dedicated, rollback-protected host directory, never mounted in a guest.
//! As for session pins, the host excludes same-UID mutation and substitution.
//! The digest detects a torn or misplaced record, not malicious host writes.
use super::{Custodian, LocalFiles, READ, open_at, private};
use std::{
    ffi::CStr,
    io::{self, Read},
    os::fd::AsRawFd,
    path::Path,
};
use vis_codec::etag::sha256;
use vis_codec::lock::Lock;
use vis_crypto::jws::Invalid;
use zeroize::Zeroizing;

pub(crate) const MAX: usize = 4096;
const HEAD: &CStr = c"worker.state";
const NEXT: &CStr = c"worker.next";

pub(crate) struct State {
    files: LocalFiles,
    scope: [u8; 32],
    current: Lock<Option<[u8; 32]>>,
}

impl State {
    pub(crate) fn open(root: &Path, scope: [u8; 32], fresh: bool) -> Result<Self, Invalid> {
        let files = LocalFiles::open(root, Custodian::Gateway).map_err(|_| Invalid)?;
        files.dir.try_lock().map_err(|_| Invalid)?;
        let slot = Self {
            files,
            scope,
            current: Lock::new(None),
        };
        slot.clean()?;
        if fresh {
            slot.files
                .install(HEAD, &[&slot.digest(&[])])
                .map_err(|_| Invalid)?;
        }
        let (head, _) = slot.read()?;
        slot.files.dir.sync_all().map_err(|_| Invalid)?;
        slot.current.set(Some(head));
        Ok(slot)
    }

    fn digest(&self, bytes: &[u8]) -> [u8; 32] {
        sha256(&[self.scope.as_slice(), &sha256(bytes)].concat())
    }

    fn clean(&self) -> Result<(), Invalid> {
        private(&self.files.dir, true).map_err(|_| Invalid)?;
        match open_at(self.files.dir.as_raw_fd(), NEXT, READ) {
            Err(e) if e.kind() == io::ErrorKind::NotFound => Ok(()),
            _ => Err(Invalid),
        }
    }

    fn read(&self) -> Result<([u8; 32], Zeroizing<Vec<u8>>), Invalid> {
        let mut file = open_at(self.files.dir.as_raw_fd(), HEAD, READ).map_err(|_| Invalid)?;
        private(&file, false).map_err(|_| Invalid)?;
        let mut head = [0; 32];
        file.read_exact(&mut head).map_err(|_| Invalid)?;
        let mut bytes = Zeroizing::new(Vec::with_capacity(MAX + 1));
        file.take(u64::try_from(MAX + 1).map_err(|_| Invalid)?)
            .read_to_end(&mut bytes)
            .map_err(|_| Invalid)?;
        if bytes.len() > MAX || self.digest(&bytes) != head {
            return Err(Invalid);
        }
        Ok((head, bytes))
    }

    pub(crate) fn load(&self) -> Result<Zeroizing<Vec<u8>>, Invalid> {
        self.clean()?;
        let (head, bytes) = self.read()?;
        if Some(head) != self.current.get() {
            return Err(Invalid);
        }
        Ok(bytes)
    }

    pub(crate) fn publish(&self, bytes: &[u8]) -> Result<(), Invalid> {
        if bytes.len() > MAX {
            return Err(Invalid);
        }
        self.load()?;
        self.current.set(None);
        let head = self.digest(bytes);
        self.files
            .install(NEXT, &[&head, bytes])
            .map_err(|_| Invalid)?;
        let fd = self.files.dir.as_raw_fd();
        // SAFETY: fixed NUL-terminated names under the same locked directory.
        if unsafe { libc::renameat(fd, NEXT.as_ptr(), fd, HEAD.as_ptr()) } != 0 {
            return Err(Invalid);
        }
        self.files.dir.sync_all().map_err(|_| Invalid)?;
        self.current.set(Some(head));
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::{fs, os::unix::fs::symlink, process::Command};

    #[test]
    fn exclusive_restart_and_interrupted_publication() {
        const PHASE: &str = "VIS_TEST_PRIVATE_CHECKPOINT_PHASE";
        let scope = [9; 32];
        if let Some(phase) = std::env::var_os(PHASE) {
            let root = std::env::current_dir().unwrap();
            let result = State::open(&root, scope, false);
            if phase == "locked" {
                assert!(result.is_err());
                return;
            }
            assert_eq!(phase, "resume");
            let state = result.unwrap();
            assert_eq!(&**state.load().unwrap(), b"first");
            state.publish(b"second").unwrap();
            return;
        }
        let (_, root) = crate::host::runtime::scratch::create("vis-checkpoint-").unwrap();
        let child = |phase: &str| {
            let name = concat!(
                module_path!(),
                "::exclusive_restart_and_interrupted_publication"
            );
            assert!(
                Command::new(std::env::current_exe().unwrap())
                    .current_dir(&root)
                    .args(["--exact", name.split_once("::").unwrap().1])
                    .env(PHASE, phase)
                    .status()
                    .unwrap()
                    .success()
            );
        };
        let slot = State::open(&root, scope, true).unwrap();
        slot.publish(b"first").unwrap();
        assert!(slot.publish(&[0; MAX + 1]).is_err());
        child("locked");
        drop(slot);
        assert!(State::open(&root, [8; 32], false).is_err());
        child("resume");
        let resume = || State::open(&root, scope, false);
        let slot = resume().unwrap();
        assert_eq!(&**slot.load().unwrap(), b"second");
        let next = root.join("worker.next");
        let head = root.join("worker.state");
        fs::copy(&head, &next).unwrap();
        assert!(slot.load().is_err());
        drop(slot);
        assert!(resume().is_err());
        fs::remove_file(&next).unwrap();
        let saved = root.join("saved");
        fs::copy(&head, &saved).unwrap();
        fs::write(&head, b"torn").unwrap();
        assert!(resume().is_err());
        assert!(State::open(&root, scope, true).is_err());
        fs::remove_file(&head).unwrap();
        symlink(&saved, &head).unwrap();
        assert!(resume().is_err());
        fs::remove_dir_all(root).unwrap();
    }
}
