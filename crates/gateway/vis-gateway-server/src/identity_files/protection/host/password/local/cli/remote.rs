//! Immutable, encrypted Native CLI registrations owned by the verified LOCAL lease.
use super::{
    CliKey, Conflict, Gateway, Installation, LocalFiles, Operation, Provider, Slot, StoreError,
    Zeroizing,
};
use crate::{
    client_proof::enrollment::Target,
    identity_files::{Folder, Prepared, READ, WrappingKey, open_at, protection::Authenticated},
    local_agent::valid_alias,
};
use StoreError::{Corrupt, Locked, Unreadable};
use serde::{Deserialize, Serialize};
use std::{
    ffi::{CStr, CString},
    net::{Ipv4Addr, Ipv6Addr, SocketAddr, SocketAddrV4, SocketAddrV6},
    os::fd::AsRawFd,
};
use vis_crypto::{IdentityId, jws::SigningPair};

pub(crate) struct RemoteVault {
    files: LocalFiles,
    local: Installation,
    master: Zeroizing<Vec<u8>>,
}

// Keep IPv6 scope and flow info: SocketAddr's serde representation is lossy.
#[derive(Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "lowercase", deny_unknown_fields)]
enum Address {
    V4 {
        ip: Ipv4Addr,
        port: u16,
    },
    V6 {
        ip: Ipv6Addr,
        port: u16,
        flowinfo: u32,
        scope_id: u32,
    },
}

impl From<SocketAddr> for Address {
    fn from(value: SocketAddr) -> Self {
        match value {
            SocketAddr::V4(addr) => Self::V4 {
                ip: *addr.ip(),
                port: addr.port(),
            },
            SocketAddr::V6(addr) => Self::V6 {
                ip: *addr.ip(),
                port: addr.port(),
                flowinfo: addr.flowinfo(),
                scope_id: addr.scope_id(),
            },
        }
    }
}

impl From<Address> for SocketAddr {
    fn from(value: Address) -> Self {
        match value {
            Address::V4 { ip, port } => SocketAddrV4::new(ip, port).into(),
            Address::V6 {
                ip,
                port,
                flowinfo,
                scope_id,
            } => SocketAddrV6::new(ip, port, flowinfo, scope_id).into(),
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
struct Pins {
    address: Address,
    gateway: [u8; 32],
    human: [u8; 32],
}

struct Entry {
    pins: Pins,
    bytes: Zeroizing<Vec<u8>>,
    device_start: usize,
}

fn locate(alias: &str) -> Result<(CString, Slot), StoreError> {
    if !valid_alias(alias) {
        return Err(Conflict);
    }
    let name = CString::new(format!("remote.cli.{alias}")).map_err(|_| Conflict)?;
    let id =
        vis_codec::etag::sha256(&[b"vis:local-remote-cli\0".as_slice(), alias.as_bytes()].concat());
    Ok((name, Slot { owner: Gateway, id }))
}

fn derive(
    secret: &[u8],
    domain: &[u8],
    context: &[&[u8]],
) -> Result<Zeroizing<Vec<u8>>, StoreError> {
    let salt = ring::hkdf::Salt::new(ring::hkdf::HKDF_SHA256, domain);
    let mut key = Zeroizing::new(vec![0; 32]);
    salt.extract(secret)
        .expand(context, ring::hkdf::HKDF_SHA256)
        .and_then(|output| output.fill(&mut key))
        .map_err(|_| Locked)?;
    Ok(key)
}

impl RemoteVault {
    pub(super) fn bind(
        files: &LocalFiles,
        local: Installation,
        secret: &[u8],
    ) -> Result<Self, StoreError> {
        if secret.len() != 32 {
            return Err(Locked);
        }
        let owner = local.owner.ok_or(Conflict)?;
        let purpose = [local.gateway.as_bytes().as_slice(), owner.as_bytes()];
        let master = derive(secret, b"vis:local-remote-vault\0", &purpose)?;
        // Reopen the pinned directory, not its path or its existing lock handle.
        let dir = open_at(files.dir.as_raw_fd(), c".", READ | libc::O_DIRECTORY)
            .map_err(|_| Unreadable)?;
        Ok(Self {
            files: LocalFiles {
                dir: Folder(dir),
                owner: Gateway,
            },
            local,
            master,
        })
    }

    fn wrapping_key(&self, slot: Slot) -> Result<WrappingKey, StoreError> {
        let mut key = derive(&self.master, b"vis:local-remote-alias-key\0", &[&slot.id])?;
        WrappingKey::import(std::mem::take(&mut *key))
    }

    fn read(&self, name: &CStr, op: &dyn Operation) -> Result<Option<Entry>, StoreError> {
        let Some(record) = self.files.load_named(name)? else {
            return Ok(None);
        };
        let bytes = op.open(&record)?;
        // Header and device bytes remain encrypted on disk.
        let end = bytes.iter().position(|&b| b == b'\n').ok_or(Corrupt)?;
        let pins = serde_json::from_slice(&bytes[..end]).map_err(|_| Corrupt)?;
        Ok(Some(Entry {
            pins,
            bytes,
            device_start: end + 1,
        }))
    }

    pub(crate) fn load(
        &self,
        alias: &str,
    ) -> Result<(SocketAddr, Target, SigningPair, Vec<u8>), StoreError> {
        let (name, slot) = locate(alias)?;
        let wrapping = self.wrapping_key(slot)?;
        let op = wrapping.resolve(slot)?.ok_or(Locked)?;
        let Entry {
            pins,
            bytes,
            device_start,
        } = self.read(&name, &*op)?.ok_or(Conflict)?;
        let key = CliKey::load(self.local, &bytes[device_start..])?;
        let target = Target {
            gateway: IdentityId::from_digest(pins.gateway),
            human: IdentityId::from_digest(pins.human),
            ..key.target
        };
        // A prior publication may have reached rename but failed directory sync.
        // Never release credentials for pairing until the name is durable.
        self.files.sync_dir()?;
        Ok((pins.address.into(), target, key.keys, key.evidence))
    }

    /// The caller serializes forgetting with pairing and alias seat use.
    pub(crate) fn forget(&self, alias: &str) -> Result<(), StoreError> {
        let (name, _) = locate(alias)?;
        crate::identity_files::private(&self.files.dir, true)?;
        self.files.discard(&name)?;
        // A missing file may be the result of an unlink whose sync failed.
        self.files.sync_dir()
    }

    pub(crate) fn create(
        &self,
        alias: &str,
        address: SocketAddr,
        gateway: [u8; 32],
        human: [u8; 32],
    ) -> Result<(), StoreError> {
        let (name, slot) = locate(alias)?;
        let wrapping = self.wrapping_key(slot)?;
        let op = wrapping.resolve(slot)?.ok_or(Locked)?;
        let pins = Pins {
            address: address.into(),
            gateway,
            human,
        };
        let retry = |saved: Pins| {
            if saved != pins {
                return Err(Conflict);
            }
            self.files.sync_dir()
        };
        if let Some(saved) = self.read(&name, &*op)? {
            return retry(saved.pins);
        }
        let device = CliKey::generate()?;
        let header = vis_codec::json::to_vec(&pins).map_err(|_| Corrupt)?;
        let mut clear = Zeroizing::new(Vec::with_capacity(header.len() + 1 + device.len()));
        clear.extend(header);
        clear.push(b'\n');
        clear.extend_from_slice(&device);
        let sealed = Prepared::authenticated(Authenticated(()), Gateway, op.seal(clear)?)?;
        match self.files.install_named(&name, &sealed) {
            Err(Conflict) => retry(self.read(&name, &*op)?.ok_or(Conflict)?.pins),
            result => result,
        }
    }
}
