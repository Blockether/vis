//! Host startup owns the sole administration handle. Never pass it to a
//! request handler or infer authority from a user role or a local connection.
#[cfg(any(target_os = "macos", target_os = "linux"))]
pub(crate) use super::backend::project::execution::Execution;
pub(crate) use super::backend::project::{Pin, Right};
use super::{
    NativeStore, StoreError, StoreResult, Worker,
    backend::{Backend, artifacts::Archive, council::identity},
};
use crate::client_proof::{authority::Client, credentials::Approved};
use std::{
    collections::HashMap,
    fs::File,
    path::PathBuf,
    sync::{Arc, RwLock},
    thread::JoinHandle,
};
use vis_crypto::genesis::HumanId;

#[path = "note_share.rs"]
pub(crate) mod note_share;
#[path = "project_picker.rs"]
pub(crate) mod picker;
#[path = "project_files.rs"]
mod project_files;

#[path = "project_sharing.rs"]
pub(crate) mod sharing;

/// A request may queue project work, never legacy Store or raw worker jobs.
#[derive(Clone)]
pub(crate) struct ProjectStore(NativeStore);

pub(crate) struct Requests<'a>(&'a mut Worker);

impl ProjectStore {
    pub(crate) async fn call<T: Send + 'static>(
        &self,
        work: impl FnOnce(Requests<'_>) -> vis_store::Result<T> + Send + 'static,
    ) -> StoreResult<T> {
        self.0.call(move |worker| work(Requests(worker))).await
    }
}

impl Requests<'_> {
    #[cfg(any(target_os = "macos", target_os = "linux"))]
    pub(crate) fn execution(
        &mut self,
        client: &Client<'_, impl Approved>,
        project: &str,
        pin: &Pin,
    ) -> vis_store::Result<Execution> {
        client
            .authority
            .interactive(client.credential, client.target, client.parties, |proof| {
                let host = self
                    .0
                    .hosted
                    .as_ref()
                    .ok_or(vis_store::Error::Closed)?
                    .live
                    .clone();
                self.0
                    .project_archive()?
                    .assignment(proof, project)?
                    .execution(pin, project, host)
            })
            .map_err(|_| vis_store::Error::Closed)?
    }

    pub(crate) fn accept(
        &mut self,
        client: Client<'_, impl Approved>,
        project: &str,
        offer: &Pin,
    ) -> vis_store::Result<Pin> {
        self.0
            .project_archive()?
            .accept_project(client, project, offer)
    }

    pub(crate) fn manage(
        &mut self,
        client: Client<'_, impl Approved>,
        target: HumanId,
        project: &str,
        mandate: &Pin,
        revision: u64,
        rights: &[(Right, u64)],
    ) -> vis_store::Result<Pin> {
        self.0
            .project_archive()?
            .manage_project(client, target, project, mandate, revision, rights)
    }

    pub(crate) fn revision(
        &mut self,
        client: Client<'_, impl Approved>,
        target: HumanId,
        project: &str,
    ) -> vis_store::Result<u64> {
        self.0
            .project_archive()?
            .recipient_revision(client, target, project)
    }

    /// The trusted adapter chooses the operation. Commit synchronously under
    /// the credential gate. Never wait for a peer or return a reusable permit.
    pub(crate) fn perform(
        &mut self,
        client: &Client<'_, impl Approved>,
        project: &str,
        pin: &Pin,
        action: Action,
        commit: impl FnOnce() -> vis_store::Result<()>,
    ) -> vis_store::Result<()> {
        client
            .authority
            .interactive(client.credential, client.target, client.parties, |proof| {
                let host = self.0.hosted.as_mut().ok_or(vis_store::Error::Closed)?;
                // Keep shutdown behind the entire synchronous commit, not just lookup.
                let live = host.live.read().map_err(|_| vis_store::Error::Closed)?;
                if !*live {
                    return Err(vis_store::Error::Closed);
                }
                let grant = host.archive.assignment(proof, project)?;
                if let Some(root) = host.roots.get(project).and_then(Option::as_ref)
                    && let Some(selected) = &root.selected
                {
                    if root.detached
                        || !matches!(action, Action::Read)
                        || !selected.allows(client.target, client.credential)
                    {
                        return Err(vis_store::Error::Closed);
                    }
                    return selected
                        .while_current(|| {
                            host.check_overlap(root)?;
                            grant.deadline(pin, Right::Read)?;
                            commit()
                        })
                        .map_err(|_| vis_store::Error::Closed)?;
                }
                if let Some(root) = host.roots.get(project).and_then(Option::as_ref) {
                    host.check_overlap(root)?;
                }
                grant.deadline(
                    pin,
                    match action {
                        Action::Read => Right::Read,
                        Action::Write => Right::Write,
                        Action::Execute => Right::Execute,
                    },
                )?;
                commit()
            })
            .map_err(|_| vis_store::Error::Closed)?
    }
}

pub(crate) enum Action {
    Read,
    Write,
    Execute,
}

pub(crate) struct ProjectAdmin {
    store: NativeStore,
    live: Arc<RwLock<bool>>,
}

impl Drop for ProjectAdmin {
    fn drop(&mut self) {
        // Drain synchronous worker commits, not the lifetime of a child.
        if let Ok(mut live) = self.live.write() {
            *live = false;
        }
    }
}

/// Host-only restart metadata. Never accept this from a peer. The supervisor
/// must keep the original directory pinned and authenticate the record.
#[derive(Clone, Debug, Eq, PartialEq, serde::Serialize, serde::Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct FolderRecord {
    project: String,
    gateway: [u8; 32],
    owner: [u8; 32],
    client: [u8; 32],
    surface: String,
    chain: Vec<(u64, u128)>,
}

impl FolderRecord {
    pub(crate) fn project(&self) -> &str {
        &self.project
    }
}

/// Single-use host intent. Neither the ID nor the descriptor comes from the client.
pub(crate) struct FolderOffer {
    live: Arc<RwLock<bool>>,
    owner: HumanId,
    previous: Option<FolderRecord>,
    project: String,
    directory: File,
}

impl FolderOffer {
    pub(crate) fn project(&self) -> &str {
        &self.project
    }
}

struct Root {
    directory: File,
    personal: Option<vis_crypto::IdentityId>,
    selected: Option<crate::client_proof::authority::picker::BoundFolder>,
    detached: bool,
}

pub(super) struct Hosted {
    gateway: vis_crypto::IdentityId,
    personal_base: Option<File>,
    archive: Archive,
    // None seals an unbound project for this worker's lifetime.
    roots: HashMap<String, Option<Root>>,
    live: Arc<RwLock<bool>>,
    _lock: File,
}

impl Worker {
    /// A surviving store clone cannot keep the host's grants alive.
    fn project_archive(&mut self) -> vis_store::Result<&mut Archive> {
        self.hosted
            .as_mut()
            .filter(|h| h.live.read().is_ok_and(|live| *live))
            .map(|h| &mut h.archive)
            .ok_or(vis_store::Error::Closed)
    }
}

impl ProjectAdmin {
    #[cfg(test)]
    pub(crate) fn shutdown_blocked(&self) -> impl Fn() -> bool + 'static {
        let live = self.live.clone();
        move || matches!(live.try_write(), Err(std::sync::TryLockError::WouldBlock))
    }

    /// A running store cannot be upgraded to an administrator. The installer
    /// prepares the private Council directory under the pinned gateway home.
    #[cfg(any(target_os = "macos", target_os = "linux"))]
    pub(crate) async fn open(
        backend: Backend,
        home: PathBuf,
    ) -> StoreResult<(ProjectStore, Self, JoinHandle<()>)> {
        Self::start(backend, home, |home| {
            crate::identity_files::protection::host::project_gateway(home)
                .map_err(|_| StoreError::Failed)
        })
        .await
    }

    async fn start(
        backend: Backend,
        home: PathBuf,
        bind: impl FnOnce(&std::path::Path) -> StoreResult<vis_crypto::IdentityId>,
    ) -> StoreResult<(ProjectStore, Self, JoinHandle<()>)> {
        use std::os::unix::fs::{MetadataExt, OpenOptionsExt};
        let private = home.join("council");
        let lock = File::options()
            .read(true)
            .custom_flags(libc::O_DIRECTORY | libc::O_NOFOLLOW)
            .open(&private)
            .map_err(|_| StoreError::Unavailable)?;
        #[cfg(any(target_os = "macos", target_os = "linux"))]
        crate::identity_files::private(&lock, true).map_err(|_| StoreError::Failed)?;
        lock.try_lock().map_err(|_| StoreError::Conflict)?;
        let gateway = bind(&home)?;
        let (store, opened, worker) =
            NativeStore::open(backend, home).map_err(|_| StoreError::Unavailable)?;
        opened
            .await
            .map_err(|_| StoreError::Unavailable)?
            .map_err(|_| StoreError::Failed)?;
        let owner = Arc::new(RwLock::new(true));
        let live = owner.clone();
        store
            .call(move |w| {
                let pinned = lock.metadata()?;
                let same_directory = || -> vis_store::Result<()> {
                    let current = private.symlink_metadata()?;
                    if (current.dev(), current.ino()) != (pinned.dev(), pinned.ino()) {
                        return Err(vis_store::Error::Closed);
                    }
                    Ok(())
                };
                same_directory()?;
                let archive = Archive::open(&private, &identity(gateway))?;
                same_directory()?;
                w.hosted = Some(Hosted {
                    gateway,
                    archive,
                    personal_base: None,
                    roots: HashMap::new(),
                    live,
                    _lock: lock,
                });
                Ok(())
            })
            .await?;
        let admin = ProjectAdmin {
            store: store.clone(),
            live: owner,
        };
        Ok((ProjectStore(store), admin, worker))
    }

    #[cfg(test)]
    pub(crate) async fn fixture(
        backend: Backend,
        home: PathBuf,
        gateway: vis_crypto::IdentityId,
    ) -> StoreResult<(ProjectStore, Self, JoinHandle<()>)> {
        Self::start(backend, home, |_| Ok(gateway)).await
    }

    /// The resulting offer is inert until the named human accepts. Replacing
    /// a mandate also withdraws grants issued under its previous generation.
    pub(crate) async fn appoint(
        &mut self,
        human: HumanId,
        project: &str,
        manage_until: u64,
        mut rights: Vec<(Right, u64)>,
    ) -> StoreResult<Pin> {
        rights.push((Right::Manage, manage_until));
        self.replace(human, project, rights).await
    }

    /// Replace a person's rights directly, without appointing a manager.
    /// A management mandate must use the separate offer and acceptance flow.
    pub(crate) async fn grant(
        &mut self,
        human: HumanId,
        project: &str,
        rights: Vec<(Right, u64)>,
    ) -> StoreResult<Pin> {
        if rights.is_empty() || rights.iter().any(|(right, _)| *right == Right::Manage) {
            return Err(StoreError::Failed);
        }
        self.replace(human, project, rights).await
    }

    async fn replace(
        &mut self,
        human: HumanId,
        project: &str,
        rights: Vec<(Right, u64)>,
    ) -> StoreResult<Pin> {
        let project = project.to_owned();
        self.store
            .call(move |w| {
                if let Some(root) = w
                    .hosted
                    .as_ref()
                    .and_then(|host| host.roots.get(&project.to_ascii_lowercase()))
                    .and_then(Option::as_ref)
                    && !rights.is_empty()
                    && (root.selected.is_some()
                        || root.personal.is_some_and(|owner| {
                            owner != human.id()
                                || rights
                                    .iter()
                                    .any(|(right, _)| matches!(right, Right::Manage | Right::Share))
                        }))
                {
                    return Err(vis_store::Error::Closed);
                }
                let pin = w
                    .project_archive()?
                    .replace_project(human, &project, &rights)?;
                w.hosted
                    .as_mut()
                    .ok_or(vis_store::Error::Closed)?
                    .roots
                    .entry(project.to_ascii_lowercase())
                    .or_insert(None);
                Ok(pin)
            })
            .await
    }

    /// Revocation requires neither client availability nor acceptance.
    pub(crate) async fn withdraw(&mut self, human: HumanId, project: &str) -> StoreResult<()> {
        self.replace(human, project, Vec::new()).await.map(|_| ())
    }
}
