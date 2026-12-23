//! Explicit Linux Secret Service protection. No session discovery in Vis.
//! The trusted supervisor owns a private channel to its pinned Secret Service
//! adapter and supplies an independent, persistent seal key per installation.
//! Neither the adapter nor other D-Bus clients receive clear wrapping keys.
use super::{
    Custodian, Item, Locked, Policy, Sealed, Secrets, Slot, StoreError, Vault, WrappingKey,
    Zeroizing,
};
use std::{
    io::{Read, Write},
    os::unix::net::UnixStream,
    time::Duration,
};

#[cfg(test)]
mod tests;

const NAMESPACE: &str = "linux:gnome-keyring:login";
const SIZE: usize = 12 + 32 + 16;

/// The installer must verify the service executable, user, collection and
/// encryption at rest. A desktop name or a D-Bus name alone is not evidence.
#[derive(Clone, Copy, Debug)]
pub enum Collection {
    EncryptedGnomeLogin,
    KWallet,
    Unverified,
}

/// Each call returns a fresh, private stream to the trusted host adapter.
/// Do not accept a socket path or a service selection from the environment.
/// The adapter must pin the live owner, reject locked or ambiguous results,
/// never prompt or activate a service, and never replace an existing item.
/// Read one opcode (0 lookup, 1 create), 32 address bytes and, for create,
/// 60 ciphertext bytes. Reply with 0 for absent, 1 plus the 60 stored bytes
/// for success or 2 for failure. Close the stream after one response.
pub struct SecretService<'a> {
    connect: &'a dyn Fn() -> Result<UnixStream, StoreError>,
    seal: &'a WrappingKey,
}

impl std::fmt::Debug for SecretService<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("SecretService(..)")
    }
}

impl<'a> SecretService<'a> {
    pub fn new(
        collection: Collection,
        seal: &'a WrappingKey,
        connect: &'a dyn Fn() -> Result<UnixStream, StoreError>,
    ) -> Result<Self, StoreError> {
        if !matches!(collection, Collection::EncryptedGnomeLogin) {
            return Err(Locked);
        }
        Ok(Self { connect, seal })
    }

    pub fn secrets(
        &self,
        owner: Custodian,
        id: [u8; 32],
        policy: Policy,
    ) -> Result<Secrets<'_>, StoreError> {
        Secrets::bind(Slot { owner, id }, policy, self)
    }

    fn address(slot: Slot) -> [u8; 32] {
        use ring::digest::{Context, SHA256};
        let mut hash = Context::new(&SHA256);
        hash.update(NAMESPACE.as_bytes());
        hash.update(slot.owner.tag());
        hash.update(&slot.id);
        let mut address = [0; 32];
        address.copy_from_slice(hash.finish().as_ref());
        address
    }

    // One operation per channel. Only a verified empty search returns zero.
    // Create must read back the sole matching item, not just acknowledge it.
    fn exchange(
        &self,
        address: &[u8; 32],
        create: Option<&[u8]>,
    ) -> Result<Option<[u8; SIZE]>, StoreError> {
        let mut channel = (self.connect)()?;
        let timeout = Some(Duration::from_secs(5));
        channel.set_read_timeout(timeout).map_err(|_| Locked)?;
        channel.set_write_timeout(timeout).map_err(|_| Locked)?;
        let request = [
            &[u8::from(create.is_some())],
            address.as_slice(),
            create.unwrap_or_default(),
        ]
        .concat();
        channel.write_all(&request).map_err(|_| Locked)?;
        let mut status = [0];
        channel.read_exact(&mut status).map_err(|_| Locked)?;
        let result = match status[0] {
            0 if create.is_none() => Ok(None),
            1 => {
                let mut bytes = [0; SIZE];
                channel.read_exact(&mut bytes).map_err(|_| Locked)?;
                if create.is_some_and(|expected| expected != bytes) {
                    return Err(Locked);
                }
                Ok(Some(bytes))
            }
            _ => Err(Locked),
        }?;
        if channel.read(&mut [0]).map_err(|_| Locked)? != 0 {
            return Err(Locked);
        }
        Ok(result)
    }
}

impl Vault for SecretService<'_> {
    fn namespace(&self) -> &str {
        NAMESPACE
    }
    fn find(&self, slot: Slot) -> Result<Option<Item>, StoreError> {
        let address = Self::address(slot);
        let Some(bytes) = self.exchange(&address, None)? else {
            return Ok(None);
        };
        let sealed = Sealed::from_ciphertext(bytes.to_vec())?;
        let opened = self.seal.unlock(slot.owner, &address, &sealed)?;
        Ok(Some(Item {
            key: WrappingKey::import(opened.expose().to_vec())?,
            reference: Zeroizing::new(bytes.to_vec()),
        }))
    }
    fn insert(&self, slot: Slot, key: &[u8]) -> Result<(), StoreError> {
        let address = Self::address(slot);
        let wrapped = self.seal.wrap(slot.owner, &address, key.to_vec())?;
        self.exchange(&address, Some(wrapped.as_sealed().ciphertext()))?;
        Ok(())
    }
}
