//! Only for a trusted single-owner launch. Never fall back to this source
//! when a multi-user membership service is unavailable.
use super::{Platform, StoreError, Vault, with_host};
use crate::{client_proof::authority::picker::Membership, identity_files::bootstrap::OwnerPins};
use std::path::{Path, PathBuf};
use vis_crypto::{IdentityId, jws::Invalid};
use vis_gateway_core::membership::Role;

pub(super) struct SoloOwner<F> {
    root: PathBuf,
    home: PathBuf,
    platform: F,
    pins: OwnerPins,
}

pub(crate) fn open(home: &Path) -> Result<impl Membership, StoreError> {
    let root = option_env!("VIS_BUILD_IDENTITY_ROOT").ok_or(StoreError::Conflict)?;
    SoloOwner::bind(Path::new(root), home, Platform::private_group)
}

impl<V: Vault, F: Fn(&str) -> Result<V, StoreError>> SoloOwner<F> {
    pub(super) fn bind(root: &Path, home: &Path, platform: F) -> Result<Self, StoreError> {
        let pins = with_host(root, home, &platform, |host| host.pin_owner())?;
        Ok(Self {
            root: root.into(),
            home: home.into(),
            platform,
            pins,
        })
    }
}

impl<V: Vault, F: Fn(&str) -> Result<V, StoreError>> Membership for SoloOwner<F> {
    fn current<T>(
        &self,
        gateway: IdentityId,
        human: IdentityId,
        use_role: impl FnOnce(Role, u64) -> Result<T, Invalid>,
    ) -> Result<T, Invalid> {
        with_host(&self.root, &self.home, &self.platform, |host| {
            // AUTH-02 has one irreversible assignment. A different installation
            // requires a new operator, whose device approvals start empty.
            host.with_pinned_owner(&self.pins, gateway, human, || use_role(Role::Owner, 1))
        })
        .map_err(|_| Invalid)?
    }
}
