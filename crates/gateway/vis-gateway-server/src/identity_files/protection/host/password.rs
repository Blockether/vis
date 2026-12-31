//! Local terminal and remote operator pipe are separate trust boundaries.
pub(crate) mod local;
pub(crate) mod terminal;
use super::super::Passphrase;
use super::{
    Access, Conflict, Custodian, Grant, HostSlot, Installed, LocalFiles, Mode, Policy, Protection,
    Secrets, Startup, StoreError, owner_link,
};
use crate::{IdentityMode, KeyStore};
use std::path::Path;
use vis_gateway_core::ports::identity::IdentityFiles;
use zeroize::Zeroizing;

/// Read one raw frame from an operator pipe. No terminal, file, argv or environment.
pub(crate) fn input() -> Result<Zeroizing<Vec<u8>>, StoreError> {
    use std::os::fd::AsFd;
    use std::os::unix::fs::FileTypeExt;
    let fd = std::io::stdin()
        .as_fd()
        .try_clone_to_owned()
        .map_err(|_| Conflict)?;
    let file = std::fs::File::from(fd);
    if !file.metadata().map_err(|_| Conflict)?.file_type().is_fifo() {
        return Err(Conflict);
    }
    frame(file)
}

fn frame(source: impl std::io::Read) -> Result<Zeroizing<Vec<u8>>, StoreError> {
    use std::io::Read;
    let mut buffer = Zeroizing::new(Vec::with_capacity(1026));
    source
        .take(1025)
        .read_to_end(&mut buffer)
        .map_err(|_| Conflict)?;
    if !(1..=1024).contains(&buffer.len()) {
        return Err(Conflict);
    }
    Ok(buffer)
}

#[test]
fn remote_passphrase_pipe_preserves_exact_bytes_and_rejects_truncation() {
    for size in [0, 1, 1024, 1025] {
        let bytes = vec![10; size];
        let result = frame(bytes.as_slice());
        if size == 0 || size > 1024 {
            assert!(result.is_err());
        } else {
            assert_eq!(result.unwrap().as_slice(), bytes);
        }
    }
}

pub(super) const GROUP: &str = "passphrase";

fn check(grant: &Grant, root: &Path, home: &Path) -> Result<(), StoreError> {
    grant.check(root, home)?;
    if grant.group != GROUP || !matches!(grant.mode, Mode::Remote) {
        return Err(Conflict);
    }
    Ok(())
}

impl Access for Passphrase {
    fn authorized<T>(
        &self,
        root: &Path,
        home: &Path,
        files: &LocalFiles,
        grant: &Grant,
        action: impl FnOnce(Startup<'_>) -> Result<T, StoreError>,
    ) -> Result<T, StoreError> {
        check(grant, root, home)?;
        let secrets = Secrets::bind(
            grant.slot(root, Custodian::Gateway)?,
            Policy::both(Protection::Software),
            self,
        )?;
        action(Startup {
            home: &grant.home,
            gateway: HostSlot {
                files,
                secrets: &secrets,
            },
            local: None,
            allow_first_use: false,
        })
    }
}

pub(crate) fn invite(
    root: &Path,
    home: &Path,
    mut password: Zeroizing<Vec<u8>>,
) -> Result<Zeroizing<String>, StoreError> {
    let files = LocalFiles::open(root, Custodian::Gateway)?;
    let (grant, _lock) = Grant::locked(&files)?;
    check(&grant, root, home)?;
    if !grant.allow_first_use || files.load()?.is_some() {
        return Err(Conflict);
    }
    let slot = grant.slot(root, Custodian::Gateway)?;
    let provider = Passphrase::fresh(slot.owner, slot.id, &mut password)?;
    let secrets = provider.secrets(Policy::both(Protection::Software))?;
    owner_link(&Startup {
        home: &grant.home,
        gateway: HostSlot {
            files: &files,
            secrets: &secrets,
        },
        local: None,
        allow_first_use: true,
    })
}

pub(crate) fn site(
    root: &Path,
    home: &Path,
    password: Zeroizing<Vec<u8>>,
) -> Result<Box<dyn crate::client_proof::portal::Portal + Send>, StoreError> {
    let installed = unlock(root, home, password)?;
    let site = crate::client_proof::site::Site::open(installed, root).map_err(|_| Conflict)?;
    Ok(Box::new(site))
}

pub(super) fn unlock(
    root: &Path,
    home: &Path,
    mut password: Zeroizing<Vec<u8>>,
) -> Result<Installed<Passphrase>, StoreError> {
    let files = LocalFiles::open(root, Custodian::Gateway)?;
    let grant = Grant::read(&files)?;
    check(&grant, root, home)?;
    let slot = grant.slot(root, Custodian::Gateway)?;
    let record = files.load()?.ok_or(Conflict)?;
    let provider = Passphrase::unlock(slot.owner, slot.id, &mut password, &record)?;
    provider.access(root, home, |host| {
        host.start(home, IdentityMode::Remote, KeyStore::Passphrase)
    })?;
    Ok(Installed {
        root: root.into(),
        home: home.into(),
        platform: provider,
    })
}
