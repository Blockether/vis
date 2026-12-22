//! Only for a trusted single-owner launch. Never fall back to this source
//! when a multi-user membership service is unavailable.
use super::{Platform, StoreError, Vault, with_grant};
use crate::{
    client_proof::authority::picker::{Directory, Membership},
    identity_files::bootstrap::OwnerPins,
};
use std::path::{Path, PathBuf};
use vis_crypto::{IdentityId, jws::Invalid};
use vis_gateway_core::membership::Role;

pub(super) struct SoloOwner<F> {
    root: PathBuf,
    home: PathBuf,
    platform: F,
    pins: OwnerPins,
    installation: Vec<Directory>,
}

pub(crate) fn open(home: &Path) -> Result<impl Membership, StoreError> {
    let root = option_env!("VIS_BUILD_IDENTITY_ROOT").ok_or(StoreError::Conflict)?;
    SoloOwner::bind(Path::new(root), home, Platform::private_group)
}

impl<V: Vault, F: Fn(&str) -> Result<V, StoreError>> SoloOwner<F> {
    pub(super) fn bind(root: &Path, home: &Path, platform: F) -> Result<Self, StoreError> {
        let (pins, installation) = with_grant(root, home, &platform, |host, grant| {
            let pin = |path: &Path| Directory::pin(path).map_err(|_| StoreError::Conflict);
            let mut installation = vec![pin(root)?, pin(host.home)?];
            if let Some(owner) = &grant.owner {
                installation.push(pin(owner)?);
            }
            check_slots(&installation, &host).map_err(|_| StoreError::Conflict)?;
            Ok((host.pin_owner()?, installation))
        })?;
        Ok(Self {
            root: root.into(),
            home: home.into(),
            platform,
            pins,
            installation,
        })
    }
}

impl<V: Vault, F: Fn(&str) -> Result<V, StoreError>> Membership for SoloOwner<F> {
    fn installation(&self) -> &[Directory] {
        &self.installation
    }

    fn current<T>(
        &self,
        gateway: IdentityId,
        human: IdentityId,
        use_role: impl FnOnce(Role, u64) -> Result<T, Invalid>,
    ) -> Result<T, Invalid> {
        with_grant(&self.root, &self.home, &self.platform, |host, _| {
            // AUTH-02 has one irreversible assignment. A different installation
            // requires a new operator, whose device approvals start empty.
            host.with_pinned_owner(&self.pins, gateway, human, || {
                check_slots(&self.installation, &host)?;
                use_role(Role::Owner, 1)
            })
        })
        .map_err(|_| Invalid)?
    }
}

fn check_slots(installation: &[Directory], host: &super::Startup<'_>) -> Result<(), Invalid> {
    let [gateway, _, owner @ ..] = installation else {
        return Err(Invalid);
    };
    gateway.matches(&host.gateway.files.dir)?;
    match (owner, &host.local) {
        ([], None) => (),
        ([dir], Some(slot)) => dir.matches(&slot.files.dir)?,
        _ => return Err(Invalid),
    }
    installation.iter().try_for_each(Directory::verify)
}
