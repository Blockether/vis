//! The offline key and daily password both unlock the same random input. The
//! CLI uses its own Argon2id salt and an installation-specific key domain.
use super::{
    Conflict, Custodian::Gateway, LocalFiles, Operation, Provider, Slot, StoreError, Zeroizing,
};
use crate::client_proof::{
    native::Launcher,
    portal::{Bearer, Reply},
    site::{Installation as SiteInstallation, Site},
};
use crate::identity_files::{
    Prepared,
    bootstrap::{CliKey, Installation, LocalOwner},
    protection::{Authenticated, passphrase::Passphrase},
};
use std::{cell::Cell, ffi::CStr};
use vis_crypto::jws::Invalid;
use vis_identity_client::{NativeClient, Pinned};

mod remote;
pub(crate) use remote::RemoteVault;

const FILE: &CStr = c"local.cli";

#[cfg(test)]
mod remote_tests;

#[derive(Default)]
pub(super) struct Vault(Cell<Option<Zeroizing<Vec<u8>>>>);

fn slot(pair: Installation) -> Result<Slot, StoreError> {
    let mut domain = b"vis:local-cli\0".to_vec();
    domain.extend_from_slice(pair.gateway.as_bytes());
    domain.extend_from_slice(pair.owner.ok_or(Conflict)?.as_bytes());
    Ok(Slot {
        owner: Gateway,
        id: vis_codec::etag::sha256(&domain),
    })
}

impl Vault {
    pub(super) fn prepare(&self, input: Zeroizing<Vec<u8>>) {
        self.0.set(Some(input));
    }

    pub(super) fn create(
        &self,
        files: &LocalFiles,
        pair: Installation,
    ) -> Result<CliKey, StoreError> {
        if files.load_named(FILE)?.is_some() {
            return Err(Conflict);
        }
        let slot = slot(pair)?;
        let provider = Passphrase::fresh(Gateway, slot.id, &mut self.0.take().ok_or(Conflict)?)?;
        provider.provision(slot)?;
        let clear = CliKey::generate()?;
        let expected = CliKey::load(pair, &clear)?.target;
        let sealed = Prepared::authenticated(Authenticated(()), Gateway, (&provider).seal(clear)?)?;
        files.install_named(FILE, &sealed)?;
        let saved = files.load_named(FILE)?.ok_or(Conflict)?;
        let key = CliKey::load(pair, &(&provider).open(&saved)?)?;
        if key.target != expected {
            return Err(Conflict);
        }
        Ok(key)
    }

    pub(super) fn unlock(
        &self,
        files: &LocalFiles,
        pair: Installation,
        site: &Site<LocalOwner<'_>>,
    ) -> Result<CliKey, StoreError> {
        Self::open(files, pair, site, &mut self.0.take().ok_or(Conflict)?)
    }

    pub(super) fn unlock_agent(
        &self,
        files: &LocalFiles,
        pair: Installation,
        site: &Site<LocalOwner<'_>>,
    ) -> Result<(CliKey, RemoteVault), StoreError> {
        // Access::Cli supplies the unwrapped random installation input, never a password.
        let secret = self.0.take().ok_or(Conflict)?;
        let device = Self::open(files, pair, site, &mut secret.clone())?;
        let remotes = RemoteVault::bind(files, pair, &secret)?;
        Ok((device, remotes))
    }

    fn open(
        files: &LocalFiles,
        pair: Installation,
        site: &Site<LocalOwner<'_>>,
        secret: &mut [u8],
    ) -> Result<CliKey, StoreError> {
        let saved = files.load_named(FILE)?.ok_or(Conflict)?;
        let provider = Passphrase::unlock(Gateway, slot(pair)?.id, secret, &saved)?;
        let device = CliKey::load(pair, &(&provider).open(&saved)?)?;
        site.require_device(device.target).map_err(|_| Conflict)?;
        Ok(device)
    }
}

/// The key belongs to one verified LOCAL lease, never to an HTTP request.
pub(super) struct Runtime<'site, 'slot> {
    pub(super) site: &'site mut Site<LocalOwner<'slot>>,
    pub(super) device: Option<CliKey>,
}

impl Runtime<'_, '_> {
    pub(super) fn status(&mut self) -> Result<vis_cli::Output, StoreError> {
        let device = self.device.as_ref().ok_or(Conflict)?;
        // Reauthenticate every call. No bearer survives a command.
        let mut client =
            NativeClient::login(Channel(self.site), device.target, [0; 3], &device.keys)
                .map_err(|_| Conflict)?;
        let result = Launcher(&mut client).command(["gateway", "status"].map(str::to_owned));
        client.logout().map_err(|_| Conflict)?;
        (result.code == 0).then_some(result).ok_or(Conflict)
    }
}

pub(super) struct Channel<'a, I>(pub(super) &'a mut Site<I>);
impl<I: SiteInstallation> Pinned for Channel<'_, I> {
    fn post(
        &mut self,
        path: &'static str,
        authorization: Option<&str>,
        body: &[u8],
    ) -> Result<Vec<u8>, Invalid> {
        let operation = path.strip_prefix("/v1/identity/").ok_or(Invalid)?;
        let bearer = authorization
            .map(|h| Bearer::parse(h).ok_or(Invalid))
            .transpose()?;
        let Reply::Ready(answer) = self.0.dispatch_http(operation, bearer, body)? else {
            return Err(Invalid);
        };
        vis_codec::json::to_vec(&answer).map_err(|_| Invalid)
    }
}
