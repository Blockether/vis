//! One operation on the local pair under the host grant and startup locks.
pub(crate) mod cli;
#[cfg(test)]
pub(super) mod device;
mod exchange;
mod ownership;
mod recovery;

/// Reconcile a lost directory sync by reopening, never by restoring old files.
#[derive(Debug, PartialEq)]
pub enum RecoveryError {
    Unchanged(StoreError),
    PublicationUnconfirmed,
}

use super::{
    Conflict, Custodian, GROUP, Grant, HostSlot, LocalFiles, Mode, Policy, Protection, Secrets,
    Startup, StoreError, terminal,
};
use crate::identity_files::bootstrap::{Activation, ActivationHost};
use crate::identity_files::protection::{Operation, Provider, Slot, passphrase::LocalKeys};
use crate::{IdentityMode, KeyStore};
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

/// A trusted launcher's local slots. A grant is not permission to activate.
/// The host pins the selected home and store, and supplies the migration verifier.
pub struct LocalPassphrase<'a> {
    root: &'a Path,
    home: &'a Path,
    display: recovery::Display<'a>,
    read: Reader<'a>,
}

impl std::fmt::Debug for LocalPassphrase<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("LocalPassphrase(..)")
    }
}

impl<'a> LocalPassphrase<'a> {
    pub fn new(root: &'a Path, home: &'a Path) -> Self {
        Self {
            root,
            home,
            display: &terminal::display_recovery,
            read: &terminal::input,
        }
    }

    #[cfg(test)]
    pub(in crate::identity_files::protection::host) fn reading(mut self, read: Reader<'a>) -> Self {
        self.display = &|_| Ok(());
        self.read = read;
        self
    }

    #[cfg(test)]
    pub(in crate::identity_files::protection::host) fn displaying(
        mut self,
        display: recovery::Display<'a>,
    ) -> Self {
        self.display = display;
        self
    }

    /// Explicit operator action only, never called by service startup.
    pub fn activate(&self, host: &mut impl ActivationHost) -> Result<Activation, StoreError> {
        with_reader(self.root, self.home, self.read, |startup, _| {
            startup.activate(self.home, KeyStore::Passphrase, host)
        })
    }

    /// Run the native launcher under a trusted migration host. It must bind the
    /// selected database and install the verified access policy before serving.
    /// Never pass a fixture or a legacy token policy to a live gateway.
    pub fn run(
        &self,
        args: Vec<String>,
        host: &impl ActivationHost,
        accept: impl FnMut(Activation) -> std::io::Result<()>,
    ) -> std::io::Result<()> {
        crate::main_with_startup(args, self.launcher(host, accept))
    }

    pub(in crate::identity_files::protection::host) fn launcher<'b>(
        &'b self,
        host: &'b impl ActivationHost,
        mut accept: impl FnMut(Activation) -> std::io::Result<()> + 'b,
    ) -> impl FnMut(&Path, IdentityMode, KeyStore) -> std::io::Result<()> + 'b {
        move |home, mode, store| {
            let missing_terminal = std::cell::Cell::new(false);
            let read = |mode| {
                if !terminal::available() {
                    missing_terminal.set(true);
                    return Err(Conflict);
                }
                (self.read)(mode)
            };
            let launcher = LocalPassphrase {
                read: &read,
                ..*self
            };
            let active = launcher.start(home, mode, store, host).map_err(|_| {
                std::io::Error::other(if missing_terminal.get() {
                    "Local identity unlock requires a foreground terminal. Run gateway start interactively."
                } else {
                    "local identity unlock failed"
                })
            })?;
            accept(active)
        }
    }

    /// The gateway start hook. Only committed records can reach the unlock prompt.
    /// A verified snapshot is not a login or permission to serve legacy routes.
    pub(in crate::identity_files::protection::host) fn start(
        &self,
        home: &Path,
        mode: IdentityMode,
        store: KeyStore,
        host: &impl ActivationHost,
    ) -> Result<Activation, StoreError> {
        if home != self.home
            || !matches!(mode, IdentityMode::Auto | IdentityMode::Local)
            || !matches!(store, KeyStore::Auto | KeyStore::Passphrase)
        {
            return Err(Conflict);
        }
        with_reader(self.root, home, self.read, |startup, _| {
            startup.activated(home, host)
        })
    }
}

// Different spellings can address the same directory on a case-insensitive
// volume. Check ancestors against both open slots, not just path prefixes.
fn separate(roots: [(&Path, &std::fs::File); 3]) -> Result<(), StoreError> {
    use std::os::unix::fs::MetadataExt;
    let id = |meta: std::fs::Metadata| (meta.dev(), meta.ino());
    let mut ids = [(0, 0); 3];
    for ((path, dir), slot) in roots.into_iter().zip(&mut ids) {
        let meta = dir.metadata().map_err(|_| Conflict)?;
        if !meta.is_dir()
            || path.canonicalize().map_err(|_| Conflict)?.as_os_str() != path.as_os_str()
        {
            return Err(Conflict);
        }
        *slot = id(meta);
    }
    for (i, (path, _)) in roots.into_iter().enumerate() {
        for ancestor in path.ancestors() {
            let current = id(ancestor.metadata().map_err(|_| Conflict)?);
            if ancestor == path && current != ids[i]
                || ids
                    .iter()
                    .enumerate()
                    .any(|(j, other)| i != j && current == *other)
            {
                return Err(Conflict);
            }
        }
    }
    Ok(())
}

pub(in crate::identity_files::protection::host) fn with_reader<T>(
    root: &Path,
    home: &Path,
    read: Reader<'_>,
    action: impl FnOnce(Startup<'_>, &Path) -> Result<T, StoreError>,
) -> Result<T, StoreError> {
    with_access(
        root,
        home,
        read,
        recovery::Access::Normal,
        |startup, human, _, _| action(startup, human),
    )
}

fn with_access<T>(
    root: &Path,
    home: &Path,
    read: Reader<'_>,
    access: recovery::Access<'_>,
    action: impl FnOnce(Startup<'_>, &Path, &cli::Vault, Option<&Path>) -> Result<T, StoreError>,
) -> Result<T, StoreError> {
    let gateway = LocalFiles::open(root, Custodian::Gateway)?;
    let (grant, _lock) = if matches!(access, recovery::Access::Recover { .. }) {
        Grant::exclusive(&gateway)?
    } else {
        Grant::locked(&gateway)?
    };
    grant.check(root, home)?;
    if grant.group != GROUP || !matches!(grant.mode, Mode::Local) {
        return Err(Conflict);
    }
    let owner = grant.owner.as_deref().ok_or(Conflict)?;
    #[cfg(any(target_arch = "x86_64", target_arch = "aarch64"))]
    if matches!(access, recovery::Access::Cli) {
        crate::host::runtime::member::check_installation(root, owner, home)
            .map_err(|_| Conflict)?;
    }
    let human = LocalFiles::open(owner, Custodian::Human)?;
    use std::os::unix::fs::OpenOptionsExt;
    let home_dir = std::fs::File::options()
        .read(true)
        .custom_flags(libc::O_DIRECTORY | libc::O_NOFOLLOW)
        .open(home)
        .map_err(|_| Conflict)?;
    separate([(root, &gateway.dir), (owner, &human.dir), (home, &home_dir)])?;
    let slot = grant.slot(root, Custodian::Gateway)?;
    let cli = cli::Vault::default();
    let input = |mode| access.input(&gateway, slot, mode, read, &cli);
    let pair = Pair {
        gateway: &gateway,
        human: &human,
        gateway_slot: slot,
        human_slot: grant.slot(root, Custodian::Human)?,
        read: &input,
        keys: OnceCell::new(),
    };
    let first = Secrets::bind(pair.gateway_slot, pair.policy(), &pair)?;
    let second = Secrets::bind(pair.human_slot, pair.policy(), &pair)?;
    let result = action(
        Startup {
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
        },
        owner,
        &cli,
        grant.owner_projects.as_deref(),
    )?;
    access.finish(&gateway, slot, read)?;
    Ok(result)
}
