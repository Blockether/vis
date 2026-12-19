//! Dedicated host directory, separate from the ledger and its backups.
//! As with installation pins, the host must prevent same-UID rollback of
//! this directory. The lock serializes cooperating gateway processes only.
use super::{Conflict, Corrupt, Custodian, StoreError, Unreadable, private, read_record};
use crate::identity_files::LocalFiles;
use std::{ffi::CStr, os::fd::AsRawFd, path::Path};
use vis_codec::etag::sha256;
use vis_crypto::IdentityId;
use vis_store_sqlite::credentials::{Anchor, empty_seal};

const INTENT: &CStr = c"credentials.intent";
const HEAD: &CStr = c"credentials.head";
const NEXT: &CStr = c"credentials.next";

/// Retain the lease through dispatch. The trusted launcher pins the root
/// and gateway independently of any request and of the SQLite database.
#[derive(Debug)]
pub struct CredentialAnchor {
    files: LocalFiles,
    gateway: IdentityId,
}

impl CredentialAnchor {
    fn lock(root: &Path, gateway: IdentityId) -> Result<Self, StoreError> {
        let files = LocalFiles::open(root, Custodian::Gateway)?;
        files.dir.try_lock().map_err(|_| Conflict)?;
        Ok(Self { files, gateway })
    }

    fn head(&self, seal: [u8; 32]) -> [u8; 32] {
        sha256(
            &[
                b"vis:credential-anchor\0".as_slice(),
                self.gateway.as_bytes(),
                &seal,
            ]
            .concat(),
        )
    }

    /// First installation only. A missing head never permits a reset.
    pub fn provision(root: &Path, gateway: IdentityId) -> Result<(), StoreError> {
        let slot = Self::lock(root, gateway)?;
        for name in [INTENT, HEAD, NEXT] {
            if read_record(&slot.files.dir, name)?.is_some() {
                return Err(Conflict);
            }
        }
        slot.files.install(INTENT, &[gateway.as_bytes()])?;
        slot.files.install(HEAD, &[&slot.head(empty_seal())])
    }

    pub fn open(root: &Path, gateway: IdentityId) -> Result<Self, StoreError> {
        let slot = Self::lock(root, gateway)?;
        slot.read()?;
        Ok(slot)
    }

    fn read(&self) -> Result<[u8; 32], StoreError> {
        let dir = &self.files.dir;
        private(dir, true)?;
        if read_record(dir, INTENT)?.as_deref() != Some(self.gateway.as_bytes().as_slice())
            || read_record(dir, NEXT)?.is_some()
        {
            return Err(Corrupt);
        }
        read_record(dir, HEAD)?
            .ok_or(Corrupt)?
            .try_into()
            .map_err(|_| Corrupt)
    }

    fn commit(&self, next: [u8; 32]) -> Result<(), StoreError> {
        self.files.install(NEXT, &[&self.head(next)])?;
        let fd = self.files.dir.as_raw_fd();
        // SAFETY: fixed NUL-terminated names under the same pinned directory.
        if unsafe { libc::renameat(fd, NEXT.as_ptr(), fd, HEAD.as_ptr()) } != 0 {
            return Err(Unreadable);
        }
        self.files.dir.sync_all().map_err(|_| Unreadable)
    }
}

impl Anchor for CredentialAnchor {
    fn current(&self, expected: [u8; 32]) -> bool {
        self.read().is_ok_and(|head| head == self.head(expected))
    }

    fn advance(&mut self, expected: [u8; 32], next: [u8; 32]) -> bool {
        self.current(expected) && self.commit(next).is_ok()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::{fs, os::unix::fs::symlink};

    #[test]
    fn exclusive_pinned_anchor_rejects_stale_interrupted_and_missing_state() {
        let (_, root) = crate::host::runtime::scratch::create("vis-anchor-").unwrap();
        let gateway = IdentityId::from_genesis(b"{}").unwrap();
        let other = IdentityId::from_genesis(br#"{"test":true}"#).unwrap();
        let open = || CredentialAnchor::open(&root, gateway);
        let provision = || CredentialAnchor::provision(&root, gateway);
        assert!(open().is_err());
        provision().unwrap();
        assert!(provision().is_err());
        assert!(CredentialAnchor::open(&root, other).is_err());
        let mut slot = open().unwrap();
        assert!(open().is_err());
        assert!(slot.advance(empty_seal(), [1; 32]));
        assert!(!slot.advance(empty_seal(), [2; 32]));
        drop(slot);
        let slot = open().unwrap();
        assert!(slot.current([1; 32]));
        slot.files.install(NEXT, &[&[3; 32]]).unwrap();
        assert!(!slot.current([1; 32]));
        drop(slot);
        assert!(open().is_err());
        fs::remove_file(root.join("credentials.next")).unwrap();
        let head = root.join("credentials.head");
        fs::rename(&head, root.join("saved")).unwrap();
        assert!(open().is_err());
        assert!(provision().is_err());
        symlink("saved", head).unwrap();
        assert!(open().is_err());
        fs::remove_dir_all(root).unwrap();
    }
}
