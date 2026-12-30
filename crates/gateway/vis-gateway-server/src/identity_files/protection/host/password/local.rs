//! One operation on the local pair under the host grant and startup locks.
use super::{
    Conflict, Custodian, GROUP, Grant, HostSlot, LocalFiles, Mode, Policy, Protection, Secrets,
    Startup, StoreError, terminal,
};
use crate::KeyStore;
use crate::identity_files::protection::{Operation, Provider, Slot, passphrase::LocalKeys};
use std::{cell::OnceCell, path::Path};
use vis_gateway_core::ports::identity::IdentityFiles;
use zeroize::Zeroizing;

type Reader<'a> = &'a dyn Fn(terminal::Input) -> Result<Zeroizing<Vec<u8>>, StoreError>;

struct Pair<'a> {
    gateway: &'a LocalFiles,
    human: &'a LocalFiles,
    gateway_slot: Slot,
    human_slot: Slot,
    read: Reader<'a>,
    keys: OnceCell<Result<LocalKeys, StoreError>>,
}

impl Pair<'_> {
    fn load(&self, enrolled: bool) -> Result<LocalKeys, StoreError> {
        let gateway = self.gateway.load()?;
        let human = self.human.load()?;
        let (mode, records) = match (enrolled, gateway.as_ref(), human.as_ref()) {
            (false, None, None) => (terminal::Input::Setup, None),
            (true, Some(g), Some(h)) => (terminal::Input::Unlock, Some((g, h))),
            _ => return Err(Conflict),
        };
        let mut password = (self.read)(mode)?;
        LocalKeys::derive(self.gateway_slot, self.human_slot, &mut password, records)
    }

    fn provider(&self, slot: Slot) -> Result<&super::Passphrase, StoreError> {
        let keys = self.keys.get().ok_or(Conflict)?.as_ref().map_err(|e| *e)?;
        Ok(match slot.owner {
            Custodian::Gateway => &keys.gateway,
            Custodian::Human => &keys.human,
        })
    }
}

impl Provider for Pair<'_> {
    fn store(&self) -> (KeyStore, &str) {
        (KeyStore::Passphrase, super::Passphrase::NAMESPACE)
    }
    fn policy(&self) -> Policy {
        Policy::both(Protection::Software)
    }
    fn prepare(&self, enrolled: bool) -> Result<(), StoreError> {
        // Do not prompt from a pin check. Cache failures too: no second attempt
        // for the other custodian. Rechecking freshly sealed records reuses both keys.
        self.keys
            .get_or_init(|| self.load(enrolled))
            .as_ref()
            .map(|_| ())
            .map_err(|e| *e)
    }
    fn resolve(&self, slot: Slot) -> Result<Option<Box<dyn Operation + '_>>, StoreError> {
        self.provider(slot)?.resolve(slot)
    }
    fn provision(&self, slot: Slot) -> Result<(), StoreError> {
        self.provider(slot)?.provision(slot)
    }
}

/// The launcher supplies only an authorized activation or committed reopen.
#[cfg_attr(
    not(test),
    expect(dead_code, reason = "local launcher dispatch follows in DOGFOOD-01.2d")
)]
pub(crate) fn with_local<T>(
    root: &Path,
    home: &Path,
    action: impl FnOnce(Startup<'_>) -> Result<T, StoreError>,
) -> Result<T, StoreError> {
    with_reader(root, home, &terminal::input, action)
}

pub(in crate::identity_files::protection::host) fn with_reader<T>(
    root: &Path,
    home: &Path,
    read: Reader<'_>,
    action: impl FnOnce(Startup<'_>) -> Result<T, StoreError>,
) -> Result<T, StoreError> {
    let gateway = LocalFiles::open(root, Custodian::Gateway)?;
    let (grant, _lock) = Grant::locked(&gateway)?;
    grant.check(root, home)?;
    if grant.group != GROUP || !matches!(grant.mode, Mode::Local) {
        return Err(Conflict);
    }
    let human = LocalFiles::open(grant.owner.as_deref().ok_or(Conflict)?, Custodian::Human)?;
    let pair = Pair {
        gateway: &gateway,
        human: &human,
        gateway_slot: grant.slot(root, Custodian::Gateway)?,
        human_slot: grant.slot(root, Custodian::Human)?,
        read,
        keys: OnceCell::new(),
    };
    let first = Secrets::bind(pair.gateway_slot, pair.policy(), &pair)?;
    let second = Secrets::bind(pair.human_slot, pair.policy(), &pair)?;
    action(Startup {
        home: &grant.home,
        gateway: HostSlot {
            files: &gateway,
            secrets: &first,
        },
        local: Some(HostSlot {
            files: &human,
            secrets: &second,
        }),
        allow_first_use: grant.allow_first_use,
    })
}
