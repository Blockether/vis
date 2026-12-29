//! The host supplies private, installation-specific directories. A missing
//! registry is not permission to adopt an existing slot or remote enrollment.
use super::{Custodian, Installation, ProtectionPins, Slot, StoreError};
use crate::identity_files::{Folder, READ, open_at, private};
use crate::{IdentityMode, KeyStore};
use StoreError::{Conflict, Corrupt, Unreadable};
use std::{
    ffi::CStr,
    fs::File,
    io::{self, Read},
    os::{fd::AsRawFd, unix::fs::MetadataExt},
    path::Path,
};
use vis_gateway_core::ports::identity::IdentityFiles;

mod activation;
pub use activation::{Activation, ActivationHost, StoragePlan};
mod anchor;
mod change;
mod client_log;
mod evidence;
#[cfg_attr(
    not(test),
    expect(
        dead_code,
        reason = "managed projects stay private until authenticated routing is active"
    )
)]
pub(crate) mod managed;
mod migration;
mod owner;
pub mod personal;
mod session_pins;
pub use anchor::{AdmissionAnchor, CredentialAnchor};
pub(crate) use anchor::{AssignmentRoots, SteeringRoots, SteeringStorage};
pub use change::{Permission, ProtectionChange, ProtectionGrant, ProtectionHost};
pub use client_log::ClientLog;
pub use evidence::{Evidence, verify as verify_genesis};
pub use migration::Migration;
pub use owner::Invitation;
pub(crate) use owner::OwnerPins;
pub use session_pins::SessionPins;

const INTENT: &CStr = c"installation.intent";
const PINS: &CStr = c"installation.pins";
const REMOTE_UNMANAGED: u8 = 0;
const LOCAL: u8 = 1;
const REMOTE: u8 = 2;

/// Bind to the trusted launcher home, never to an HTTP request or a bearer.
/// The host must exclude existing external enrollment before allowing first use.
#[derive(Debug)]
pub struct Startup<'a> {
    pub home: &'a Path,
    pub gateway: Slot<'a>,
    pub local: Option<Slot<'a>>,
    pub allow_first_use: bool,
}

fn lock_dir(slot: &Slot<'_>) -> Result<Folder, StoreError> {
    // Open a new file description even when two callers share LocalFiles.
    let dir = open_at(slot.files.dir.as_raw_fd(), c".", READ | libc::O_DIRECTORY)
        .map_err(|_| Unreadable)?;
    private(&dir, true)?;
    Ok(Folder(dir))
}

fn lock(slot: &Slot<'_>) -> Result<Folder, StoreError> {
    let dir = lock_dir(slot)?;
    dir.lock().map_err(|_| Unreadable)?;
    Ok(dir)
}

fn read_record(dir: &File, name: &CStr) -> Result<Option<Vec<u8>>, StoreError> {
    let file = match open_at(dir.as_raw_fd(), name, READ) {
        Ok(file) => file,
        Err(e) if e.kind() == io::ErrorKind::NotFound => return Ok(None),
        Err(_) => return Err(Unreadable),
    };
    private(&file, false)?;
    let mut bytes = Vec::new();
    // Mode, up to two provider pins and two IDs, plus one byte to detect trailing data.
    file.take(130)
        .read_to_end(&mut bytes)
        .map_err(|_| Unreadable)?;
    Ok(Some(bytes))
}

impl Slot<'_> {
    // Persist the choice before creating any key. An interrupted attempt is
    // never a blank slot, even if the sealed file and final pins are lost.
    pub(super) fn reserve(&self, pin: &[u8; 32], enrolled: bool) -> Result<(), StoreError> {
        if enrolled {
            if read_record(&self.files.dir, INTENT)?.as_deref() != Some(pin.as_slice()) {
                return Err(Conflict);
            }
            Ok(())
        } else {
            self.files.install(INTENT, &[pin])
        }
    }

    pub(super) fn vacant(&self) -> Result<bool, StoreError> {
        Ok(read_record(&self.files.dir, INTENT)?.is_none() && self.files.load()?.is_none())
    }
}

impl Startup<'_> {
    /// Both TUI-launched and standalone gateway starts reach the same hook.
    pub fn run(&self, args: Vec<String>) -> io::Result<()> {
        // Keep both directory locks until a disabled server has stopped.
        let mut lease = None;
        let result = crate::main_with_startup(args, |home, mode, store| {
            lease = self
                .start(home, mode, store)
                .map_err(|_| io::Error::other("identity startup failed"))?;
            Ok(())
        });
        drop(lease);
        result
    }

    /// Service startup only reopens pinned identities. A first-use grant is
    /// not consent to enroll. Retain the disabled-mode lease until shutdown.
    #[must_use = "retain the lease for the lifetime of the server"]
    pub fn start(
        &self,
        home: &Path,
        mode: IdentityMode,
        store: KeyStore,
    ) -> Result<Option<(Folder, Option<Folder>)>, StoreError> {
        match mode {
            IdentityMode::Local if self.local.is_none() => return Err(Conflict),
            IdentityMode::Remote if self.local.is_some() => return Err(Conflict),
            IdentityMode::Disabled => {
                if store != KeyStore::Auto
                    || !self.allow_first_use
                    || home != self.home
                    || !home.is_absolute()
                {
                    return Err(Conflict);
                }
                let locks = self.lock_slots()?;
                if read_record(&locks.0, PINS)?.is_some()
                    || read_record(&locks.0, activation::PENDING)?.is_some()
                    || !self.gateway.vacant()?
                    || !owner::vacant(&locks.0)?
                {
                    return Err(Conflict);
                }
                if let Some(owner) = &self.local
                    && !owner.vacant()?
                {
                    return Err(Conflict);
                }
                // Lost disk records do not make a surviving platform item vacant.
                self.gateway.secrets.check_disabled()?;
                if let Some(owner) = &self.local {
                    owner.secrets.check_disabled()?;
                }
                return Ok(Some(locks));
            }
            IdentityMode::Local | IdentityMode::Remote | IdentityMode::Auto => {}
        }
        self.open_with(home, store, false).map(|_| None)
    }

    fn lock_slots(&self) -> Result<(Folder, Option<Folder>), StoreError> {
        self.lock_with(lock)
    }

    fn lock_with(
        &self,
        lock: impl Fn(&Slot<'_>) -> Result<Folder, StoreError>,
    ) -> Result<(Folder, Option<Folder>), StoreError> {
        self.gateway.check(Custodian::Gateway)?;
        Ok(if let Some(slot) = &self.local {
            slot.check(Custodian::Human)?;
            let a = self.gateway.files.dir.metadata().map_err(|_| Unreadable)?;
            let b = slot.files.dir.metadata().map_err(|_| Unreadable)?;
            // Order by physical directory even when misconfigured hosts swap roots.
            match (a.dev(), a.ino()).cmp(&(b.dev(), b.ino())) {
                std::cmp::Ordering::Equal => return Err(Conflict),
                std::cmp::Ordering::Less => (lock(&self.gateway)?, Some(lock(slot)?)),
                std::cmp::Ordering::Greater => {
                    let owner = lock(slot)?;
                    (lock(&self.gateway)?, Some(owner))
                }
            }
        } else {
            (lock(&self.gateway)?, None)
        })
    }

    /// Trusted host operation. Only allow first use after explicit authorization
    /// for the chosen store, never from service arguments or an upgrade.
    pub fn open(&self, home: &Path, store: KeyStore) -> Result<Installation, StoreError> {
        self.open_with(home, store, self.allow_first_use)
    }

    /// The installed gateway, for hosts that verify peers against it. Only
    /// reopens the pinned identity and never returns its keys.
    pub fn gateway_genesis(&self, home: &Path) -> Result<vis_crypto::genesis::Genesis, StoreError> {
        if home != self.home || !home.is_absolute() {
            return Err(Conflict);
        }
        let (gateway, _owner) = self.lock_slots()?;
        let installation = self.open_locked(&gateway, KeyStore::Auto, false)?;
        let genesis = self.gateway.genesis(
            vis_crypto::genesis::Kind::Gateway,
            &installation.protection.gateway,
        )?;
        if genesis.id() != installation.gateway {
            return Err(Conflict);
        }
        Ok(genesis)
    }

    fn open_with(
        &self,
        home: &Path,
        store: KeyStore,
        first: bool,
    ) -> Result<Installation, StoreError> {
        if !home.is_absolute() || home != self.home {
            return Err(Conflict);
        }
        let (gateway, _owner) = self.lock_slots()?;
        self.open_locked(&gateway, store, first)
    }

    // The headless host has already checked its home. Never retain delivered
    // keys while waiting for another process to release an installation lock.
    pub(super) fn try_open_external(&self) -> Result<Installation, StoreError> {
        let (gateway, _owner) = self.lock_with(|slot| {
            let dir = lock_dir(slot)?;
            dir.try_lock().map_err(|_| Conflict)?;
            Ok(dir)
        })?;
        self.open_locked(&gateway, KeyStore::External, self.allow_first_use)
    }

    fn open_locked(
        &self,
        gateway: &File,
        store: KeyStore,
        first: bool,
    ) -> Result<Installation, StoreError> {
        if read_record(gateway, activation::PENDING)?.is_some() {
            return Err(Conflict);
        }
        let prior = read_record(gateway, PINS)?;
        // Old remote pins can still serve, never invite or claim. They have no
        // trusted ownership state. New remote pins require that state forever.
        let mode = match (
            self.local.is_some(),
            prior.as_deref().and_then(|b| b.first()),
        ) {
            (true, _) => LOCAL,
            (false, Some(&REMOTE_UNMANAGED)) => REMOTE_UNMANAGED,
            (false, _) => REMOTE,
        };
        if (prior.is_none() || mode != REMOTE) && !owner::vacant(gateway)? {
            return Err(Conflict);
        }
        if prior.is_none() && !first {
            return Err(Corrupt);
        }
        let local = self.local.as_ref();
        let protection = ProtectionPins::select(&self.gateway, local, store)?;
        let mut bytes = vec![mode];
        bytes.extend_from_slice(&protection.gateway);
        if let Some(owner) = protection.owner {
            bytes.extend_from_slice(&owner);
        }
        // Never infer the provider for a legacy record or try another on error.
        if let Some(saved) = &prior
            && (!saved.starts_with(&bytes) || saved.len() != if local.is_some() { 129 } else { 65 })
        {
            return Err(Conflict);
        }
        let installation = protection.open(&self.gateway, local, prior.is_some())?;
        bytes.extend_from_slice(installation.gateway.as_bytes());
        if let Some(owner) = installation.owner {
            bytes.extend_from_slice(owner.as_bytes());
        }
        if let Some(saved) = prior {
            if saved != bytes {
                return Err(Conflict);
            }
            if mode == REMOTE {
                owner::read(gateway, installation.gateway)?;
            }
            gateway.sync_all().map_err(|_| Unreadable)?;
        } else {
            if local.is_none() {
                owner::initialize(self.gateway.files, installation.gateway)?;
            }
            self.gateway.files.install(PINS, &[&bytes])?;
        }
        Ok(installation)
    }
}
