//! Opt-in entry point for a trusted service supervisor, not a CLI or environment
//! override. Transfer sole ownership of one anonymous pipe per custodian before
//! starting threads or children. Write exactly 32 random bytes and close the
//! writer before launch. Never retain aliases. Protect pins like host policy,
//! independently of the pipes, and exclude prior enrollment before first use.
use super::{Custodian, Installation, Slot, Startup, StoreError};
use crate::{
    IdentityMode, KeyStore,
    identity_files::{
        LocalFiles, WrappingKey,
        protection::{Policy, Protection, Secrets},
    },
};
use StoreError::Locked;
use ring::digest::{Context, SHA256};
use std::{
    fs::File,
    io,
    os::{
        fd::{AsRawFd, OwnedFd},
        unix::fs::FileTypeExt,
    },
    path::Path,
};
use vis_contract::env::Var;
use zeroize::Zeroizing;

/// The slot ID is installation-specific and stable across restarts. The pin
/// is SHA-256(domain || custodian tag || slot ID || high-entropy wrapping key).
pub struct Input<'a> {
    pub root: &'a Path,
    pub slot: [u8; 32],
    pub pin: [u8; 32],
    pub pipe: OwnedFd,
}

/// The supervisor, never the client, chooses the home and both slot records.
pub struct Headless<'a> {
    pub home: &'a Path,
    pub gateway: Input<'a>,
    pub local: Option<Input<'a>>,
    pub allow_first_use: bool,
}

impl std::fmt::Debug for Input<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Input(..)")
    }
}
impl std::fmt::Debug for Headless<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Headless(..)")
    }
}

/// Compute at trusted provisioning, never from the input received at startup.
pub fn key_pin(owner: Custodian, slot: &[u8; 32], key: &[u8; 32]) -> [u8; 32] {
    let mut hash = Context::new(&SHA256);
    hash.update(b"vis:headless:unlock\0");
    hash.update(owner.tag());
    hash.update(slot);
    hash.update(key);
    let mut pin = [0; 32];
    pin.copy_from_slice(hash.finish().as_ref());
    pin
}

struct Bound {
    files: LocalFiles,
    slot: [u8; 32],
    key: WrappingKey,
}

impl Input<'_> {
    fn protect(&self) -> Result<(), StoreError> {
        let fd = self.pipe.as_raw_fd();
        if fd <= libc::STDERR_FILENO {
            return Err(Locked);
        }
        // SAFETY: the supervisor transfers an exclusively owned descriptor.
        if unsafe { libc::fcntl(fd, libc::F_SETFD, libc::FD_CLOEXEC) } != 0 {
            return Err(Locked);
        }
        Ok(())
    }

    fn read(self, owner: Custodian) -> Result<Bound, StoreError> {
        use std::io::Read;
        let mut file = File::from(self.pipe);
        let fd = file.as_raw_fd();
        if !file.metadata().map_err(|_| Locked)?.file_type().is_fifo() {
            return Err(Locked);
        }
        // SAFETY: owned pipe, no other users. Never wait for more bytes or EOF.
        let flags = unsafe { libc::fcntl(fd, libc::F_GETFL) };
        if flags < 0 || flags & libc::O_ACCMODE != libc::O_RDONLY {
            return Err(Locked);
        }
        // SAFETY: the same owned pipe remains open.
        if unsafe { libc::fcntl(fd, libc::F_SETFL, flags | libc::O_NONBLOCK) } != 0 {
            return Err(Locked);
        }
        let mut bytes = Zeroizing::new([0u8; 33]);
        // Require one atomic write and a closed writer. Never retry or wait.
        if file.read(&mut bytes[..]).map_err(|_| Locked)? != 32
            || file
                .read(bytes.last_chunk_mut::<1>().ok_or(Locked)?)
                .map_err(|_| Locked)?
                != 0
        {
            return Err(Locked);
        }
        drop(file);
        let key = bytes.first_chunk::<32>().ok_or(Locked)?;
        if key_pin(owner, &self.slot, key) != self.pin {
            return Err(Locked);
        }
        Ok(Bound {
            files: LocalFiles::open(self.root, owner)?,
            slot: self.slot,
            key: WrappingKey::import(key.to_vec())?,
        })
    }
}

impl Bound {
    fn secrets(&self, owner: Custodian) -> Result<Secrets<'_>, StoreError> {
        let policy = Policy {
            ml_dsa65: Protection::Software,
            ed25519: Protection::Software,
        };
        Secrets::headless(owner, self.slot, policy, &self.key)
    }
}

impl Headless<'_> {
    fn protect(&self) -> Result<(), StoreError> {
        self.gateway.protect()?;
        if let Some(local) = &self.local {
            local.protect()?;
        }
        Ok(())
    }

    fn open(
        self,
        home: &Path,
        mode: IdentityMode,
        store: KeyStore,
    ) -> Result<Installation, StoreError> {
        if home != self.home
            || !home.is_absolute()
            || !matches!(store, KeyStore::Auto | KeyStore::External)
            || !matches!(
                (mode, self.local.is_some()),
                (IdentityMode::Auto, _)
                    | (IdentityMode::Local, true)
                    | (IdentityMode::Remote, false)
            )
        {
            return Err(Locked);
        }
        let gateway = self.gateway.read(Custodian::Gateway)?;
        let local = self
            .local
            .map(|input| input.read(Custodian::Human))
            .transpose()?;
        if let Some(human) = &local
            && (gateway.slot == human.slot
                || gateway.key.fingerprint(&[]).as_ref() == human.key.fingerprint(&[]).as_ref())
        {
            return Err(Locked);
        }
        let secrets = gateway.secrets(Custodian::Gateway)?;
        let owner = local
            .as_ref()
            .map(|human| human.secrets(Custodian::Human))
            .transpose()?;
        Startup {
            home: self.home,
            gateway: Slot {
                files: &gateway.files,
                secrets: &secrets,
            },
            local: local
                .as_ref()
                .zip(owner.as_ref())
                .map(|(human, secrets)| Slot {
                    files: &human.files,
                    secrets,
                }),
            allow_first_use: self.allow_first_use,
        }
        .try_open_external()
    }

    /// Separate supervisor operation after explicit authorization for external
    /// key storage. Supply fresh pipes to run the service after provisioning.
    pub fn provision(self) -> Result<Installation, StoreError> {
        self.protect()?;
        let home = self.home;
        self.open(home, IdentityMode::Auto, KeyStore::External)
    }

    // Consume all input before CLI dispatch, including login environment probes.
    // Never hand the continuation a key, pipe or borrowed secret.
    fn start(mut self, next: impl FnOnce(&Path) -> io::Result<()>) -> io::Result<()> {
        let denied = || io::Error::other("identity startup failed");
        self.protect().map_err(|_| denied())?;
        let home = self.home;
        if std::env::var_os(Var::VisHome).as_deref() != Some(home.as_os_str()) {
            return Err(denied());
        }
        self.allow_first_use = false;
        self.open(home, IdentityMode::Auto, KeyStore::External)
            .map_err(|_| denied())?;
        next(home)
    }

    /// Dedicated service start. Set VIS_HOME to the pinned canonical home.
    /// Both pipes are closed and keys dropped before the login shell can run.
    pub fn run(self) -> io::Result<()> {
        crate::require_operator_separation()?;
        self.start(|expected| {
            let args = ["gateway", "start", "--key-store=external"].map(str::to_owned);
            crate::main_with_startup(args.into(), |home, mode, store| {
                if home != expected || mode != IdentityMode::Auto || store != KeyStore::External {
                    return Err(io::Error::other("identity startup failed"));
                }
                Ok(())
            })
        })
    }
}

#[cfg(test)]
mod tests;
