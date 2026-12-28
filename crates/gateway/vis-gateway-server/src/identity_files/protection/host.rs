//! Opt-in host bootstrap for both direct and TUI-spawned gateway starts.
//! VIS_BUILD_IDENTITY_ROOT is a build input, never a runtime override. It names
//! the pre-provisioned gateway slot (0700), outside the gateway data home.
//! A trusted installer writes host.json (0600) only after checking for prior
//! ownership and remote enrollment. The host protects this state from rollback.
//! Edit host.json in place under an exclusive file lock. Do not replace it.
//! Configure the launcher only for a prepared host. A missing grant or pins
//! cannot turn that host into a normal unconfigured installation.
//! Example for a signed Mac host (use a unique installation ID and private group):
//! ```json
//! {"home":"/Users/example/.vis","installation":"example-installation",
//!  "group":"A123456789.org.example.vis","allow_first_use":false,
//!  "mode":"local","owner":"/Users/example/.vis-owner"}
//! ```
//! The owner slot must also be pre-provisioned. Remote uses mode remote with
//! no owner. No keys, tokens or passwords belong in this file.
use super::{Custodian, Platform, Policy, Protection, Secrets, Slot, StoreError, Vault};
use crate::{
    IdentityMode, KeyStore,
    identity_files::{
        Folder, LocalFiles, READ,
        bootstrap::{Slot as HostSlot, Startup},
        open_at, private,
    },
};
use StoreError::{Conflict, Corrupt, Unreadable};
use serde::Deserialize;
use std::{
    io::Read,
    os::fd::AsRawFd,
    path::{Path, PathBuf},
};

pub(crate) mod solo;
#[cfg(test)]
mod tests;

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Grant {
    home: PathBuf,
    installation: String,
    group: String,
    allow_first_use: bool,
    mode: Mode,
    owner: Option<PathBuf>,
    #[serde(default)]
    folders: Vec<crate::client_proof::authority::picker::Approval>,
}

#[derive(Deserialize)]
#[serde(rename_all = "lowercase")]
enum Mode {
    Local,
    Remote,
}

impl Grant {
    fn read(files: &LocalFiles) -> Result<Self, StoreError> {
        Self::locked(files).map(|(grant, _)| grant)
    }

    fn locked(files: &LocalFiles) -> Result<(Self, std::fs::File), StoreError> {
        let file = open_at(files.dir.as_raw_fd(), c"host.json", READ).map_err(|_| Unreadable)?;
        file.try_lock_shared().map_err(|_| Unreadable)?;
        private(&file, false)?;
        let mut bytes = Vec::new();
        (&file)
            .take(8193)
            .read_to_end(&mut bytes)
            .map_err(|_| Unreadable)?;
        if bytes.len() > 8192 {
            return Err(Corrupt);
        }
        Ok((serde_json::from_slice(&bytes).map_err(|_| Corrupt)?, file))
    }

    fn check(&self, root: &Path, home: &Path) -> Result<(), StoreError> {
        if self.home != home
            || !home.is_absolute()
            || self.installation.trim().is_empty()
            || root.starts_with(home)
            || home.starts_with(root)
        {
            return Err(Conflict);
        }
        match (&self.mode, &self.owner) {
            (Mode::Remote, None) => Ok(()),
            (Mode::Local, Some(path))
                if !path.starts_with(root)
                    && !root.starts_with(path)
                    && !path.starts_with(home)
                    && !home.starts_with(path) =>
            {
                Ok(())
            }
            _ => Err(Conflict),
        }
    }

    fn slot(&self, root: &Path, owner: Custodian) -> Result<Slot, StoreError> {
        use ring::digest::{Context, SHA256};
        let mut hash = Context::new(&SHA256);
        hash.update(b"vis:identity:host\0");
        hash.update(owner.tag());
        for path in [root, &self.home].into_iter().chain(self.owner.as_deref()) {
            hash.update(path.as_os_str().as_encoded_bytes());
            hash.update(b"\0");
        }
        hash.update(self.installation.as_bytes());
        let id = hash.finish().as_ref().try_into().map_err(|_| Corrupt)?;
        Ok(Slot { owner, id })
    }
}

type Lease = Option<(Folder, Option<Folder>)>;

pub(crate) fn start(
    root: &Path,
    home: &Path,
    mode: IdentityMode,
    store: KeyStore,
) -> Result<Lease, StoreError> {
    launch(root, home, mode, store, Platform::private_group)
}

/// Reopen only an existing installation. No runtime override or first-use
/// permission can turn a normal store into an administration endpoint.
pub(crate) fn project_gateway(home: &Path) -> Result<vis_crypto::IdentityId, StoreError> {
    let root = option_env!("VIS_BUILD_IDENTITY_ROOT").ok_or(Conflict)?;
    with_host(
        Path::new(root),
        home,
        Platform::private_group,
        project_identity,
    )
}

/// The live installation record of one activated host.
pub(super) struct Installed<F> {
    root: PathBuf,
    home: PathBuf,
    platform: F,
}

impl<V: Vault, F: Fn(&str) -> Result<V, StoreError>> Installed<F> {
    pub(crate) fn new(root: &Path, home: &Path, platform: F) -> Self {
        Self {
            root: root.into(),
            home: home.into(),
            platform,
        }
    }

    fn with<T>(
        &self,
        action: impl FnOnce(Startup<'_>) -> Result<T, StoreError>,
    ) -> Result<T, vis_crypto::jws::Invalid> {
        with_host(&self.root, &self.home, &self.platform, action)
            .map_err(|_| vis_crypto::jws::Invalid)
    }
}

impl<V: Vault, F: Fn(&str) -> Result<V, StoreError>> crate::client_proof::site::Installation
    for Installed<F>
{
    fn folders(
        &self,
        target: crate::client_proof::enrollment::Target,
    ) -> Result<
        (
            crate::client_proof::authority::picker::Access,
            std::fs::File,
        ),
        vis_crypto::jws::Invalid,
    > {
        use vis_crypto::jws::Invalid;
        let files = LocalFiles::open(&self.root, Custodian::Gateway).map_err(|_| Invalid)?;
        let (grant, lock) = Grant::locked(&files).map_err(|_| Invalid)?;
        grant.check(&self.root, &self.home).map_err(|_| Invalid)?;
        let mut matches = grant.folders.into_iter().filter(|row| {
            row.gateway == crate::client_proof::portal::hex(target.gateway.as_bytes())
                && row.human == crate::client_proof::portal::hex(target.human.as_bytes())
                && row.client == crate::client_proof::portal::hex(target.client.as_bytes())
        });
        let approval = matches.next().ok_or(Invalid)?;
        if matches.next().is_some() || !matches!(grant.mode, Mode::Remote) {
            return Err(Invalid);
        }
        Ok((
            crate::client_proof::authority::picker::Access {
                approval,
                protected: vec![self.root.clone(), self.home.clone()],
                reserved: crate::host::runtime::member::picker_roots(),
            },
            lock,
        ))
    }
    fn gateway(&self) -> Result<vis_crypto::genesis::Genesis, vis_crypto::jws::Invalid> {
        self.with(|host| host.gateway_genesis(&self.home))
    }
    fn owner(&self) -> Result<Option<[u8; 32]>, vis_crypto::jws::Invalid> {
        self.with(|host| host.installation_owner(&self.home))
    }
    fn invited(&self, secret: &[u8; 32]) -> Result<(), vis_crypto::jws::Invalid> {
        self.with(|host| host.check_invitation(&self.home, secret))
    }
    fn claim(
        &self,
        secret: &[u8; 32],
        human: &vis_crypto::genesis::history::History,
        journal: &impl vis_crypto::genesis::history::Journal,
        proof: &[u8],
    ) -> Result<(), vis_crypto::jws::Invalid> {
        self.with(|host| host.claim_owner(&self.home, secret, human, journal, proof))
    }
}

type Remote<V> = crate::client_proof::site::Site<Installed<fn(&str) -> Result<V, StoreError>>>;

/// Open the people and devices of a remote installation. Call it only without
/// a retained lease: every read of the installation takes the same lock.
pub(crate) fn site(
    root: &Path,
    home: &Path,
) -> Result<Option<Box<dyn crate::client_proof::portal::Portal>>, StoreError> {
    Ok(open_site(root, home, Platform::private_group)?.map(|site| Box::new(site) as _))
}

fn open_site<V: Vault>(
    root: &Path,
    home: &Path,
    platform: fn(&str) -> Result<V, StoreError>,
) -> Result<Option<Remote<V>>, StoreError> {
    let grant = Grant::read(&LocalFiles::open(root, Custodian::Gateway)?)?;
    grant.check(root, home)?;
    if matches!(grant.mode, Mode::Local) {
        return Ok(None);
    }
    crate::client_proof::site::Site::open(Installed::new(root, home, platform), root)
        .map(Some)
        .map_err(|_| Corrupt)
}

/// Host administrator only. The link is the single secret of the owner claim,
/// so show it once and never log it.
pub(crate) fn invite_owner(
    root: &Path,
    home: &Path,
) -> Result<zeroize::Zeroizing<String>, StoreError> {
    with_host(root, home, Platform::private_group, |host| {
        owner_link(&host)
    })
}

fn owner_link(host: &Startup<'_>) -> Result<zeroize::Zeroizing<String>, StoreError> {
    use std::fmt::Write;
    let gateway = host.open(host.home, KeyStore::Auto)?.gateway;
    let secret = host.invite_owner(host.home)?;
    let mut link = zeroize::Zeroizing::new(String::with_capacity(160));
    link.push_str("vis://owner/");
    for (part, end) in [(gateway.as_bytes(), "#"), (secret.expose(), "")] {
        for byte in part {
            let _ = write!(link, "{byte:02x}");
        }
        link.push_str(end);
    }
    Ok(link)
}

fn project_identity(mut host: Startup<'_>) -> Result<vis_crypto::IdentityId, StoreError> {
    host.allow_first_use = false;
    Ok(host.open(host.home, KeyStore::Auto)?.gateway)
}

fn launch<V: Vault>(
    root: &Path,
    home: &Path,
    mode: IdentityMode,
    store: KeyStore,
    platform: impl FnOnce(&str) -> Result<V, StoreError>,
) -> Result<Lease, StoreError> {
    with_host(root, home, platform, |host| host.start(home, mode, store))
}

fn with_host<V: Vault, T>(
    root: &Path,
    home: &Path,
    platform: impl FnOnce(&str) -> Result<V, StoreError>,
    action: impl FnOnce(Startup<'_>) -> Result<T, StoreError>,
) -> Result<T, StoreError> {
    with_grant(root, home, platform, |host, _| action(host))
}

fn with_grant<V: Vault, T>(
    root: &Path,
    home: &Path,
    platform: impl FnOnce(&str) -> Result<V, StoreError>,
    action: impl FnOnce(Startup<'_>, &Grant) -> Result<T, StoreError>,
) -> Result<T, StoreError> {
    let gateway = LocalFiles::open(root, Custodian::Gateway)?;
    let grant = Grant::read(&gateway)?;
    grant.check(root, home)?;
    let vault = platform(&grant.group)?;
    let bind = |owner| {
        Secrets::bind(
            grant.slot(root, owner)?,
            Policy::both(Protection::Wrapped),
            &vault,
        )
    };
    let secrets = bind(Custodian::Gateway)?;
    let local = grant
        .owner
        .as_deref()
        .map(|path| {
            let files = LocalFiles::open(path, Custodian::Human)?;
            Ok::<_, StoreError>((files, bind(Custodian::Human)?))
        })
        .transpose()?;
    action(
        Startup {
            home: &grant.home,
            gateway: HostSlot {
                files: &gateway,
                secrets: &secrets,
            },
            local: local
                .as_ref()
                .map(|(files, secrets)| HostSlot { files, secrets }),
            allow_first_use: grant.allow_first_use,
        },
        &grant,
    )
}
