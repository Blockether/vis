//! Signed genesis records of admitted people and their clients. Each file name
//! is the identity ID, so a swapped file never verifies. Not a grant.
use super::{Conflict, Corrupt, Custodian, READ, StoreError, Unreadable, open_at, private};
use crate::identity_files::LocalFiles;
use std::{ffi::CString, io::Read, os::fd::AsRawFd, path::Path};
use vis_codec::etag::sha256_hex;
use vis_crypto::{
    IdentityId,
    genesis::{Genesis, Kind},
};

/// The same bound applies to a record on the wire.
pub const MAX: usize = 65536;

#[derive(Debug)]
pub struct Evidence(LocalFiles);

/// Decode `[document, identity proof, recovery proof]` and verify all of it.
pub fn verify(kind: Kind, bytes: &[u8]) -> Result<Genesis, StoreError> {
    if bytes.len() > MAX {
        return Err(Corrupt);
    }
    let [document, identity, recovery]: [String; 3] =
        serde_json::from_slice(bytes).map_err(|_| Corrupt)?;
    let id = IdentityId::from_genesis(document.as_bytes()).map_err(|_| Corrupt)?;
    Genesis::verify(
        kind,
        id,
        document.as_bytes(),
        identity.as_bytes(),
        recovery.as_bytes(),
    )
    .map_err(|_| Corrupt)
}

fn name(id: &[u8; 32], kind: &str) -> Result<CString, StoreError> {
    CString::new(format!("{}.{kind}", sha256_hex(id))).map_err(|_| Corrupt)
}

impl Evidence {
    pub fn open(root: &Path) -> Result<Self, StoreError> {
        LocalFiles::open(root, Custodian::Gateway).map(Self)
    }

    /// Save before the approval commits. A leftover file grants nothing.
    pub fn save(&self, kind: Kind, bytes: &[u8]) -> Result<IdentityId, StoreError> {
        let id = verify(kind, bytes)?.id();
        if self.read(id.as_bytes())?.is_some() {
            // Another valid proof of the same identity is enough.
            self.load(kind, id.as_bytes())?;
            // The save that made the file can have failed at this step.
            self.0.sync_dir()?;
            return Ok(id);
        }
        self.0.install(&name(id.as_bytes(), "genesis")?, &[bytes])?;
        Ok(id)
    }

    /// A missing record is an error, never an unknown person.
    pub fn load(&self, kind: Kind, id: &[u8; 32]) -> Result<Genesis, StoreError> {
        let genesis = verify(kind, &self.read(id)?.ok_or(Corrupt)?)?;
        if genesis.id().as_bytes() != id {
            return Err(Conflict);
        }
        Ok(genesis)
    }

    /// Unverified display data of one person. The caller checks its signature.
    pub(crate) fn profile(&self, id: &[u8; 32]) -> Result<Option<Vec<u8>>, StoreError> {
        self.read_file(&name(id, "profile")?)
    }

    pub(crate) fn save_profile(&self, id: &[u8; 32], bytes: &[u8]) -> Result<(), StoreError> {
        self.0.install(&name(id, "profile")?, &[bytes])
    }

    fn read(&self, id: &[u8; 32]) -> Result<Option<Vec<u8>>, StoreError> {
        self.read_file(&name(id, "genesis")?)
    }

    fn read_file(&self, name: &CString) -> Result<Option<Vec<u8>>, StoreError> {
        let dir = &self.0.dir;
        private(dir, true)?;
        let file = match open_at(dir.as_raw_fd(), name, READ) {
            Ok(file) => file,
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => return Ok(None),
            Err(_) => return Err(Unreadable),
        };
        private(&file, false)?;
        let mut bytes = Vec::new();
        file.take(MAX as u64 + 1)
            .read_to_end(&mut bytes)
            .map_err(|_| Unreadable)?;
        Ok(Some(bytes))
    }
}
