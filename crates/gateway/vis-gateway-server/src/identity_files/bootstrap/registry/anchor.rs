//! Dedicated host directory, separate from the ledger and its backups.
//! As with installation pins, the host must prevent same-UID rollback of
//! this directory. The lock serializes cooperating gateway processes only.
use super::{Conflict, Corrupt, Custodian, StoreError, Unreadable, private, read_record};
use crate::identity_files::LocalFiles;
use std::{ffi::CStr, os::fd::AsRawFd, path::Path};
use vis_codec::etag::sha256;
use vis_crypto::IdentityId;
use vis_store_sqlite::{
    admission::Scope,
    credentials::{Anchor, empty_seal},
};

#[cfg_attr(
    not(test),
    expect(dead_code, reason = "Private steering has no runtime entry point")
)]
mod steering;
pub(crate) use steering::{AssignmentRoots, Protected as SteeringRoots, SteeringStorage};

const INTENT: &CStr = c"credentials.intent";
const HEAD: &CStr = c"credentials.head";
const NEXT: &CStr = c"credentials.next";

/// File names and hash domain of one ledger. Heads never fit another ledger.
#[derive(Debug)]
struct Domain {
    tag: &'static [u8],
    intent: &'static CStr,
    head: &'static CStr,
    next: &'static CStr,
}
const CREDENTIALS: Domain = Domain {
    tag: b"vis:credential-anchor\0",
    intent: INTENT,
    head: HEAD,
    next: NEXT,
};
const ADMISSION: Domain = Domain {
    tag: b"vis:admission-anchor\0",
    intent: c"admission.intent",
    head: c"admission.head",
    next: c"admission.next",
};

/// Retain the lease through dispatch. The trusted launcher pins the root
/// and gateway independently of any request and of the SQLite database.
#[derive(Debug)]
pub struct CredentialAnchor(Pinned);

/// The same protection for admission decisions, in its own directory.
#[derive(Debug)]
pub struct AdmissionAnchor(Pinned);

#[derive(Debug)]
struct Pinned {
    files: LocalFiles,
    gateway: IdentityId,
    domain: &'static Domain,
}

impl CredentialAnchor {
    /// First installation only. A missing head never permits a reset.
    pub fn provision(root: &Path, gateway: IdentityId) -> Result<(), StoreError> {
        Pinned::provision(root, gateway, &CREDENTIALS, empty_seal())
    }

    pub fn open(root: &Path, gateway: IdentityId) -> Result<Self, StoreError> {
        Pinned::open(root, gateway, &CREDENTIALS).map(Self)
    }
}

impl AdmissionAnchor {
    /// First activation only. The empty seal also pins the installation owner.
    pub fn provision(
        root: &Path,
        gateway: IdentityId,
        owner: IdentityId,
    ) -> Result<(), StoreError> {
        let scope = Scope {
            gateway: *gateway.as_bytes(),
            owner: *owner.as_bytes(),
        };
        Pinned::provision(root, gateway, &ADMISSION, scope.empty_seal())
    }

    pub fn open(root: &Path, gateway: IdentityId) -> Result<Self, StoreError> {
        Pinned::open(root, gateway, &ADMISSION).map(Self)
    }
}

impl Pinned {
    fn lock(root: &Path, gateway: IdentityId, domain: &'static Domain) -> Result<Self, StoreError> {
        let files = LocalFiles::open(root, Custodian::Gateway)?;
        files.dir.try_lock().map_err(|_| Conflict)?;
        Ok(Self {
            files,
            gateway,
            domain,
        })
    }

    fn head(&self, seal: [u8; 32]) -> [u8; 32] {
        sha256(&[self.domain.tag, self.gateway.as_bytes(), &seal].concat())
    }

    fn provision(
        root: &Path,
        gateway: IdentityId,
        domain: &'static Domain,
        empty: [u8; 32],
    ) -> Result<(), StoreError> {
        let slot = Self::lock(root, gateway, domain)?;
        for name in [domain.intent, domain.head, domain.next] {
            if read_record(&slot.files.dir, name)?.is_some() {
                return Err(Conflict);
            }
        }
        slot.files.install(domain.intent, &[gateway.as_bytes()])?;
        slot.files.install(domain.head, &[&slot.head(empty)])
    }

    fn open(root: &Path, gateway: IdentityId, domain: &'static Domain) -> Result<Self, StoreError> {
        let slot = Self::lock(root, gateway, domain)?;
        slot.read()?;
        Ok(slot)
    }

    fn read(&self) -> Result<[u8; 32], StoreError> {
        let dir = &self.files.dir;
        private(dir, true)?;
        if read_record(dir, self.domain.intent)?.as_deref()
            != Some(self.gateway.as_bytes().as_slice())
            || read_record(dir, self.domain.next)?.is_some()
        {
            return Err(Corrupt);
        }
        read_record(dir, self.domain.head)?
            .ok_or(Corrupt)?
            .try_into()
            .map_err(|_| Corrupt)
    }

    fn commit(&self, next: [u8; 32]) -> Result<(), StoreError> {
        let Domain {
            head, next: staged, ..
        } = self.domain;
        self.files.install(staged, &[&self.head(next)])?;
        let fd = self.files.dir.as_raw_fd();
        // SAFETY: fixed NUL-terminated names under the same pinned directory.
        if unsafe { libc::renameat(fd, staged.as_ptr(), fd, head.as_ptr()) } != 0 {
            return Err(Unreadable);
        }
        self.files.dir.sync_all().map_err(|_| Unreadable)
    }
}

impl Pinned {
    fn current(&self, expected: [u8; 32]) -> bool {
        self.read().is_ok_and(|head| head == self.head(expected))
    }

    fn advance(&self, expected: [u8; 32], next: [u8; 32]) -> bool {
        self.current(expected) && self.commit(next).is_ok()
    }
}

impl Anchor for CredentialAnchor {
    fn current(&self, expected: [u8; 32]) -> bool {
        self.0.current(expected)
    }

    fn advance(&mut self, expected: [u8; 32], next: [u8; 32]) -> bool {
        self.0.advance(expected, next)
    }
}

impl Anchor for AdmissionAnchor {
    fn current(&self, expected: [u8; 32]) -> bool {
        self.0.current(expected)
    }

    fn advance(&mut self, expected: [u8; 32], next: [u8; 32]) -> bool {
        self.0.advance(expected, next)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::{fs, os::unix::fs::symlink};

    #[test]
    fn admission_and_credential_anchors_never_replace_each_other() {
        let (_, base) = crate::host::runtime::scratch::create("vis-anchors-").unwrap();
        let gateway = IdentityId::from_genesis(b"{}").unwrap();
        let owner = IdentityId::from_genesis(br#"{"test":true}"#).unwrap();
        let empty = |owner: IdentityId| {
            Scope {
                gateway: *gateway.as_bytes(),
                owner: *owner.as_bytes(),
            }
            .empty_seal()
        };
        assert!(AdmissionAnchor::open(&base, gateway).is_err());
        AdmissionAnchor::provision(&base, gateway, owner).unwrap();
        assert!(AdmissionAnchor::provision(&base, gateway, owner).is_err());
        assert!(CredentialAnchor::open(&base, gateway).is_err());
        assert!(AdmissionAnchor::open(&base, owner).is_err());
        let slot = AdmissionAnchor::open(&base, gateway).unwrap();
        assert!(slot.current(empty(owner)));
        assert!(!slot.current(empty(gateway)));
        assert!(!slot.current(empty_seal()));
        drop(slot);
        // Renamed files keep the hash domain of the ledger they came from.
        for name in ["intent", "head"] {
            fs::rename(
                base.join(format!("admission.{name}")),
                base.join(format!("credentials.{name}")),
            )
            .unwrap();
        }
        let slot = CredentialAnchor::open(&base, gateway).unwrap();
        assert!(!slot.current(empty(owner)));
        drop(slot);
        fs::remove_dir_all(base).unwrap();
    }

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
        slot.0.files.install(NEXT, &[&[3; 32]]).unwrap();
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
