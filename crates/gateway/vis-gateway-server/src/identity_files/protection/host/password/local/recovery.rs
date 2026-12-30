//! One random input for the existing pair. The terminal password and offline
//! recovery key independently protect it. Neither wrapper authorizes a login.
use super::{
    Conflict, Custodian::Gateway, LocalFiles, Operation, Provider, Reader, Slot, StoreError,
    Zeroizing, terminal::Input,
};
use crate::identity_files::{
    Prepared, WrappingKey,
    protection::{Authenticated, passphrase::Passphrase},
};
use std::{cell::OnceCell, ffi::CStr, os::fd::AsRawFd};

const PASSWORD: &CStr = c"local.password";
const RECOVERY: &CStr = c"local.recovery";
const NEXT: &CStr = c"local.password.next";
type Secret = Zeroizing<Vec<u8>>;
pub(super) type Display<'a> = &'a dyn Fn(&[u8]) -> Result<(), StoreError>;
pub(super) enum Access<'a> {
    Normal,
    Cli,
    Initialize(Display<'a>),
    Recover {
        saved: OnceCell<Secret>,
        published: &'a std::cell::Cell<bool>,
    },
}

fn random() -> Result<Secret, StoreError> {
    let mut bytes = Zeroizing::new(vec![0; 32]);
    getrandom::fill(&mut bytes).map_err(|_| StoreError::EntropyUnavailable)?;
    Ok(bytes)
}

fn password_record(
    id: [u8; 32],
    password: &mut [u8],
    secret: Secret,
) -> Result<Prepared, StoreError> {
    let provider = Passphrase::fresh(Gateway, id, password)?;
    provider.provision(Slot { owner: Gateway, id })?;
    Prepared::authenticated(Authenticated(()), Gateway, (&provider).seal(secret)?)
}

fn decode(text: &[u8]) -> Result<WrappingKey, StoreError> {
    if text.len() != 64 {
        return Err(Conflict);
    }
    let mut bytes = Zeroizing::new(vec![0; 32]);
    for (out, digits) in bytes.iter_mut().zip(text.as_chunks::<2>().0) {
        let digit = |n: u8| char::from(n).to_digit(16).ok_or(Conflict);
        *out = (digit(digits[0])? * 16 + digit(digits[1])?) as u8;
    }
    WrappingKey::import(std::mem::take(&mut *bytes))
}

fn context(domain: &[u8], slot: Slot) -> [u8; 32] {
    vis_codec::etag::sha256(&[domain, &slot.id].concat())
}

impl Access<'_> {
    pub(super) fn input(
        &self,
        files: &LocalFiles,
        slot: Slot,
        mode: Input,
        read: Reader<'_>,
        cli: &super::cli::Vault,
    ) -> Result<Secret, StoreError> {
        let password = context(b"vis:local-password\0", slot);
        let recovery = context(b"vis:local-recovery\0", slot);
        match (self, mode) {
            (Self::Initialize(display), Input::Setup) => {
                if files.load_named(PASSWORD)?.is_some() || files.load_named(RECOVERY)?.is_some() {
                    return Err(Conflict);
                }
                let mut pass = read(mode)?;
                let secret = random()?;
                let mut raw = random()?;
                let mut text = Zeroizing::new(Vec::with_capacity(64));
                let hex = b"0123456789abcdef";
                for &byte in raw.iter() {
                    text.push(hex[usize::from(byte >> 4)]);
                    text.push(hex[usize::from(byte & 15)]);
                }
                let key = WrappingKey::import(std::mem::take(&mut *raw))?;
                let offline = key.wrap(Gateway, &recovery, secret.to_vec())?;
                let daily = password_record(password, &mut pass, secret.clone())?;
                display(&text)?;
                files.install_named(RECOVERY, &offline)?;
                files.install_named(PASSWORD, &daily)?;
                cli.prepare(secret.clone());
                Ok(secret)
            }
            (Self::Recover { saved, .. }, Input::Unlock) => {
                let record = files.load_named(RECOVERY)?.ok_or(Conflict)?;
                let key = decode(&read(Input::Recovery)?)?;
                let secret = key.open(Gateway, &recovery, &record)?;
                saved.set(secret.clone()).map_err(|_| Conflict)?;
                Ok(secret)
            }
            (Self::Normal | Self::Cli, _) => {
                if let Some(record) = files.load_named(PASSWORD)? {
                    if !matches!(mode, Input::Unlock) {
                        return Err(Conflict);
                    }
                    let provider =
                        Passphrase::unlock(Gateway, password, &mut read(mode)?, &record)?;
                    let secret = (&provider).open(&record)?;
                    if matches!(self, Self::Cli) {
                        cli.prepare(secret.clone());
                    }
                    return Ok(secret);
                }
                if files.load_named(RECOVERY)?.is_some() {
                    return Err(Conflict);
                }
                read(mode)
            }
            _ => Err(Conflict),
        }
    }

    // Only after activated() authenticated both identities, store and owner.
    pub(super) fn finish(
        self,
        files: &LocalFiles,
        slot: Slot,
        read: Reader<'_>,
    ) -> Result<(), StoreError> {
        let Self::Recover { saved, published } = self else {
            return Ok(());
        };
        let secret = saved.into_inner().ok_or(Conflict)?;
        let record = password_record(
            context(b"vis:local-password\0", slot),
            &mut read(Input::Setup)?,
            secret,
        )?;
        files.discard(NEXT)?;
        files.install_named(NEXT, &record)?;
        let fd = files.dir.as_raw_fd();
        // SAFETY: pinned directory and fixed NUL-terminated sibling names under the grant lock.
        if unsafe { libc::renameat(fd, NEXT.as_ptr(), fd, PASSWORD.as_ptr()) } != 0 {
            return Err(StoreError::Unreadable);
        }
        published.set(true);
        files.sync_dir()
    }
}
