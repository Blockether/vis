//! One host-pinned directory per client, outside the ledger backup. The
//! launcher must exclude same-UID rollback. This log does not grant enrollment.
use super::{
    Conflict, Corrupt, Custodian, READ, StoreError, Unreadable, open_at, private, read_record,
};
use crate::identity_files::LocalFiles;
use std::{ffi::CStr, io::Read, os::fd::AsRawFd, path::Path};
use vis_codec::etag::sha256;
use vis_crypto::{
    IdentityId,
    genesis::{
        Genesis, Kind,
        history::{Head, History, Journal, Record},
    },
};

const PIN: &CStr = c"client.pin";
const LOG: &CStr = c"client.log";
const PENDING: &CStr = c"client.pending";
const NEXT: &CStr = c"client.next";
const MAX: usize = 8 * 1024 * 1024;

// Only the locked writer can advance this staged seal. It is never published
// until the entire signed history has been installed and synced.
struct Stage(IdentityId, Head);
impl Journal for Stage {
    fn current(&self, id: IdentityId, seal: Head) -> bool {
        self.0 == id && self.1 == seal
    }
    fn append(&mut self, id: IdentityId, prior: Head, next: Head, _: &Record) -> bool {
        if !self.current(id, prior) {
            return false;
        }
        self.1 = next;
        true
    }
}

struct Slot {
    files: LocalFiles,
    pin: Head,
}
#[cfg(test)]
std::thread_local! {
    // Each test sets the failure of its own thread.
    static FAIL_SYNC: std::cell::Cell<Option<usize>> = const { std::cell::Cell::new(None) };
}

impl Slot {
    fn sync(&self) -> Result<(), StoreError> {
        #[cfg(test)]
        if let Some(left) = FAIL_SYNC.get() {
            FAIL_SYNC.set(left.checked_sub(1));
            if left == 0 {
                return Err(Unreadable);
            }
        }
        self.files.dir.sync_all().map_err(|_| Unreadable)
    }
    fn lock(root: &Path, gateway: IdentityId, client: IdentityId) -> Result<Self, StoreError> {
        let files = LocalFiles::open(root, Custodian::Gateway)?;
        files.dir.try_lock().map_err(|_| Conflict)?;
        let pin = sha256(
            &[
                b"vis:client-log\0".as_slice(),
                gateway.as_bytes(),
                client.as_bytes(),
            ]
            .concat(),
        );
        Ok(Self { files, pin })
    }
    fn replace(&self, from: &CStr, to: &CStr) -> Result<(), StoreError> {
        let fd = self.files.dir.as_raw_fd();
        // SAFETY: fixed NUL-terminated names under one locked directory.
        if unsafe { libc::renameat(fd, from.as_ptr(), fd, to.as_ptr()) } != 0 {
            return Err(Unreadable);
        }
        self.sync()
    }
    fn read(&self) -> Result<Vec<u8>, StoreError> {
        let dir = &self.files.dir;
        private(dir, true)?;
        if read_record(dir, PIN)?.as_deref() != Some(&self.pin)
            || read_record(dir, PENDING)?.is_some()
            || read_record(dir, NEXT)?.is_some()
        {
            return Err(Corrupt);
        }
        let file = open_at(dir.as_raw_fd(), LOG, READ).map_err(|_| Unreadable)?;
        private(&file, false)?;
        let mut bytes = Vec::new();
        file.take(MAX as u64 + 1)
            .read_to_end(&mut bytes)
            .map_err(|_| Unreadable)?;
        if bytes.len() > MAX
            || bytes.len() < 96
            || bytes[..32] != self.pin
            || sha256(&bytes[64..]) != bytes[32..64]
        {
            return Err(Corrupt);
        }
        Ok(bytes)
    }
    fn snapshot(&self, seal: Head, records: &[u8]) -> Result<Vec<u8>, StoreError> {
        if records.len() > MAX - 96 {
            return Err(Conflict);
        }
        let data = [seal.as_slice(), records].concat();
        Ok([self.pin.as_slice(), &sha256(&data), &data].concat())
    }
}

pub struct ClientLog {
    slot: Slot,
    gateway: IdentityId,
    history: History,
    seal: Head,
    digest: Head,
    blocked: bool,
}
impl std::fmt::Debug for ClientLog {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("ClientLog(..)")
    }
}
impl ClientLog {
    #[cfg(test)]
    pub(crate) fn fail_sync_after(successes: usize) {
        FAIL_SYNC.set(Some(successes));
    }
    /// First enrollment only. Never infer first use from a failed open.
    pub fn provision(
        root: &Path,
        gateway: IdentityId,
        client: IdentityId,
    ) -> Result<(), StoreError> {
        let slot = Slot::lock(root, gateway, client)?;
        for name in [PIN, LOG, PENDING, NEXT] {
            if read_record(&slot.files.dir, name)?.is_some() {
                return Err(Conflict);
            }
        }
        slot.files.install(PIN, &[&slot.pin])?;
        slot.files
            .install(LOG, &[&slot.snapshot(*client.as_bytes(), &[])?])
    }
    pub fn open(root: &Path, gateway: IdentityId, genesis: Genesis) -> Result<Self, StoreError> {
        if genesis.kind() != Kind::Client {
            return Err(Conflict);
        }
        let id = genesis.id();
        let slot = Slot::lock(root, gateway, id)?;
        // A previous process may have published a rename but failed to sync it.
        slot.sync()?;
        let bytes = slot.read()?;
        let seal = bytes[64..96].try_into().map_err(|_| Corrupt)?;
        let records = bytes[96..]
            .split_inclusive(|b| *b == b'\n')
            .map(|line| {
                Record::decode_rotation(line.strip_suffix(b"\n").ok_or(Corrupt)?)
                    .map_err(|_| Corrupt)
            })
            .collect::<Result<Vec<_>, _>>()?;
        let stage = Stage(id, seal);
        let history = History::restore(genesis, records, &stage).map_err(|_| Corrupt)?;
        history.active(&stage).ok_or(Corrupt)?;
        Ok(Self {
            slot,
            gateway,
            history,
            seal,
            digest: sha256(&bytes),
            blocked: false,
        })
    }
    fn checked(&self) -> Result<Vec<u8>, StoreError> {
        if self.blocked {
            return Err(Conflict);
        }
        let bytes = self.slot.read()?;
        if sha256(&bytes) != self.digest {
            return Err(Corrupt);
        }
        Ok(bytes)
    }
    pub fn history(&self) -> Result<&History, StoreError> {
        self.checked()?;
        Ok(&self.history)
    }
    pub(crate) fn gateway(&self) -> IdentityId {
        self.gateway
    }
    /// Read only the tail of the exact snapshot verified on open or append.
    pub(crate) fn last_rotation(&self) -> Result<Record, StoreError> {
        let bytes = self.checked()?;
        let records = bytes[96..].strip_suffix(b"\n").ok_or(Conflict)?;
        let last = records.rsplit(|b| *b == b'\n').next().ok_or(Corrupt)?;
        Record::decode_rotation(last).map_err(|_| Corrupt)
    }
    pub fn current(&self, id: IdentityId, seal: Head) -> bool {
        self.history.id() == id && self.seal == seal && self.checked().is_ok()
    }
    /// The enclosing registry must serialize global key reservation with this
    /// operation. A verified fork or interrupted write requires trusted resync.
    /// Only admit a record inside the callback, after the fence is durable.
    /// Never wait for a peer here. A failed fence admits no record.
    pub fn rotate<'a>(&mut self, admit: impl FnOnce() -> &'a Record) -> Result<(), StoreError> {
        let mut bytes = self.checked()?;
        self.blocked = true;
        self.slot.replace(LOG, PENDING)?;
        let record = admit();
        let mut stage = Stage(self.history.id(), self.seal);
        if record.change.recovery.is_some()
            || self.history.apply(&mut stage, record).is_err()
            || stage.1 == self.seal
        {
            self.slot.replace(PENDING, LOG)?;
            self.blocked = false;
            return Err(Conflict);
        }
        bytes.extend(self.history.encode_rotation(record).map_err(|_| Conflict)?);
        bytes.push(b'\n');
        let expected = self.slot.snapshot(stage.1, &bytes[96..])?;
        self.slot.files.install(NEXT, &[&expected])?;
        self.slot.replace(NEXT, PENDING)?;
        self.slot.replace(PENDING, LOG)?;
        self.seal = stage.1;
        if self.slot.read()? != expected {
            return Err(Corrupt);
        }
        self.digest = sha256(&expected);
        self.blocked = false;
        Ok(())
    }
}
