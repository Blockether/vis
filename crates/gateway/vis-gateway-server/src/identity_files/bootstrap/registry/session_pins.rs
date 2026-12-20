//! Immutable pins in a protected host directory, separate from the session DB.
//! Host excludes rollback and serializes admission and removal with dispatch.
use super::{private, read_record};
use crate::{
    client_proof::session::{self, Members},
    identity_files::{Custodian, LocalFiles},
};
use std::{ffi::CString, path::Path};
use vis_crypto::{IdentityId, jws::Invalid};
use vis_store_sqlite::SqliteStore;

pub struct SessionPins<F> {
    files: LocalFiles,
    gateway: IdentityId,
    active: F,
}

impl<F> std::fmt::Debug for SessionPins<F> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("SessionPins(..)")
    }
}

impl<F: Fn(IdentityId) -> bool> SessionPins<F> {
    /// `active` checks current membership on every use. A pin is not admission.
    pub fn open(root: &Path, gateway: IdentityId, active: F) -> Result<Self, Invalid> {
        let files = LocalFiles::open(root, Custodian::Gateway).map_err(|_| Invalid)?;
        Ok(Self {
            files,
            gateway,
            active,
        })
    }

    fn name(&self, human: IdentityId) -> Result<CString, Invalid> {
        CString::new(format!(
            "session-owner-{}",
            session::label(self.gateway, human)
        ))
        .map_err(|_| Invalid)
    }

    /// Only for a known first admission, never as recovery for a missing pin.
    /// An interrupted publish can leave an unreachable owner row, never a grant.
    pub fn provision(&self, store: &SqliteStore, human: IdentityId) -> Result<(), Invalid> {
        if !(self.active)(human) {
            return Err(Invalid);
        }
        let name = self.name(human)?;
        if read_record(&self.files.dir, &name)
            .map_err(|_| Invalid)?
            .is_some()
        {
            return Err(Invalid);
        }
        let row = session::provision(store, self.gateway, human)?;
        self.files
            .install(
                &name,
                &[self.gateway.as_bytes(), human.as_bytes(), row.as_bytes()],
            )
            .map_err(|_| Invalid)
    }
}

impl<F: Fn(IdentityId) -> bool> Members for SessionPins<F> {
    fn owner(&self, gateway: IdentityId, human: IdentityId) -> Result<String, Invalid> {
        if gateway != self.gateway || !(self.active)(human) {
            return Err(Invalid);
        }
        private(&self.files.dir, true).map_err(|_| Invalid)?;
        let record = read_record(&self.files.dir, &self.name(human)?)
            .map_err(|_| Invalid)?
            .ok_or(Invalid)?;
        if record.len() != 100
            || &record[..32] != gateway.as_bytes()
            || &record[32..64] != human.as_bytes()
        {
            return Err(Invalid);
        }
        let row = std::str::from_utf8(&record[64..]).map_err(|_| Invalid)?;
        if !vis_codec::id::is_uuid(row) {
            return Err(Invalid);
        }
        Ok(row.to_owned())
    }
}
