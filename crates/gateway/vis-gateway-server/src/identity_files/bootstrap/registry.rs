//! The host supplies private, installation-specific directories. A missing
//! registry is not permission to adopt an existing slot or remote enrollment.
use super::{Custodian, Installation, Kind, Slot, StoreError};
use crate::IdentityMode;
use crate::identity_files::{READ, open_at, private};
use StoreError::{Conflict, Corrupt, Unreadable};
use std::{
    ffi::CStr,
    fs::File,
    io::{self, Read},
    os::{fd::AsRawFd, unix::fs::MetadataExt},
    path::Path,
};
use vis_gateway_core::ports::identity::IdentityFiles;

const PINS: &CStr = c"installation.pins";

/// Bind to the trusted launcher home, never to an HTTP request or a bearer.
/// The host must exclude existing external enrollment before allowing first use.
#[derive(Debug)]
pub struct Startup<'a> {
    pub home: &'a Path,
    pub gateway: Slot<'a>,
    pub local: Option<Slot<'a>>,
    pub allow_first_use: bool,
}

fn lock(slot: &Slot<'_>) -> Result<File, StoreError> {
    // Open a new file description even when two callers share LocalFiles.
    let dir = open_at(slot.files.dir.as_raw_fd(), c".", READ | libc::O_DIRECTORY)
        .map_err(|_| Unreadable)?;
    private(&dir, true)?;
    dir.lock().map_err(|_| Unreadable)?;
    Ok(dir)
}

fn pins(dir: &File) -> Result<Option<Vec<u8>>, StoreError> {
    let file = match open_at(dir.as_raw_fd(), PINS, READ) {
        Ok(file) => file,
        Err(e) if e.kind() == io::ErrorKind::NotFound => return Ok(None),
        Err(_) => return Err(Unreadable),
    };
    private(&file, false)?;
    let mut bytes = Vec::new();
    file.take(66)
        .read_to_end(&mut bytes)
        .map_err(|_| Unreadable)?;
    Ok(Some(bytes))
}

impl Startup<'_> {
    /// Both TUI-launched and standalone gateway starts reach the same hook.
    pub fn run(&self, args: Vec<String>) -> io::Result<()> {
        // Keep both directory locks until a disabled server has stopped.
        let mut lease = None;
        let result = crate::main_with_startup(args, |home, mode| {
            lease = self
                .start(home, mode)
                .map_err(|_| io::Error::other("identity startup failed"))?;
            Ok(())
        });
        drop(lease);
        result
    }

    /// The caller must retain the disabled-mode lease until shutdown.
    #[must_use = "retain the lease for the lifetime of the server"]
    pub fn start(
        &self,
        home: &Path,
        mode: IdentityMode,
    ) -> Result<Option<(File, Option<File>)>, StoreError> {
        match mode {
            IdentityMode::Local if self.local.is_none() => return Err(Conflict),
            IdentityMode::Remote if self.local.is_some() => return Err(Conflict),
            IdentityMode::Disabled => {
                if !self.allow_first_use || home != self.home || !home.is_absolute() {
                    return Err(Conflict);
                }
                let locks = self.lock_slots()?;
                if pins(&locks.0)?.is_some() || self.gateway.files.load()?.is_some() {
                    return Err(Conflict);
                }
                if let Some(owner) = &self.local
                    && owner.files.load()?.is_some()
                {
                    return Err(Conflict);
                }
                return Ok(Some(locks));
            }
            IdentityMode::Local | IdentityMode::Remote | IdentityMode::Auto => {}
        }
        self.open(home).map(|_| None)
    }

    fn lock_slots(&self) -> Result<(File, Option<File>), StoreError> {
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

    pub fn open(&self, home: &Path) -> Result<Installation, StoreError> {
        if !home.is_absolute() || home != self.home {
            return Err(Conflict);
        }
        let (gateway, _owner) = self.lock_slots()?;
        let prior = pins(&gateway)?;
        let mode = u8::from(self.local.is_some());
        if let Some(bytes) = &prior {
            if bytes.first() != Some(&mode)
                || bytes.len() != if self.local.is_some() { 65 } else { 33 }
            {
                return Err(Conflict);
            }
        } else if !self.allow_first_use {
            return Err(Corrupt);
        }
        for slot in std::iter::once(&self.gateway).chain(self.local.iter()) {
            if slot.files.load()?.is_some() != prior.is_some() {
                return Err(Corrupt);
            }
        }
        let installation = Installation {
            gateway: self
                .gateway
                .open_checked(Kind::Gateway, None, Some(prior.is_some()))?,
            owner: self
                .local
                .as_ref()
                .map(|s| s.open_checked(Kind::Human, None, Some(prior.is_some())))
                .transpose()?,
        };
        let mut bytes = vec![mode];
        bytes.extend_from_slice(installation.gateway.as_bytes());
        if let Some(owner) = installation.owner {
            bytes.extend_from_slice(owner.as_bytes());
        }
        if let Some(saved) = prior {
            if saved != bytes {
                return Err(Conflict);
            }
            gateway.sync_all().map_err(|_| Unreadable)?;
        } else {
            self.gateway.files.install(PINS, &[&bytes])?;
        }
        Ok(installation)
    }
}
