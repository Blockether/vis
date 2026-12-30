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
use crate::identity_files::Folder;
use std::{
    collections::HashMap,
    fs::File,
    path::PathBuf,
    sync::{Arc, RwLock},
    thread::JoinHandle,
};
use vis_contract::turns::RequestKind;
use vis_crypto::genesis::HumanId;

#[path = "note_share.rs"]
pub(crate) mod note_share;
#[path = "project_picker.rs"]
pub(crate) mod picker;
#[path = "project_files.rs"]
mod project_files;
pub(crate) use project_files::separate;

#[path = "project_sharing.rs"]
pub(crate) mod sharing;

#[cfg(test)]
mod project_history_tests;

/// A request may queue project work, never legacy Store or raw worker jobs.
#[derive(Clone)]
pub(crate) struct ProjectStore(NativeStore);

#[derive(serde::Serialize)]
pub(crate) struct SharedSession {
    #[serde(skip)]
    pub(crate) epoch: vis_store_sqlite::handoff::SessionEpoch,
    pub(crate) id: String,
    title: Option<String>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub(crate) spaces: Vec<String>,
}

pub(crate) struct Requests<'a>(&'a mut Worker);

impl ProjectStore {
    #[cfg(test)]
    pub(crate) fn native(&self) -> &NativeStore {
        &self.0
    }

    pub(crate) async fn call<T: Send + 'static>(
        &self,
        work: impl FnOnce(Requests<'_>) -> vis_store::Result<T> + Send + 'static,
    ) -> StoreResult<T> {
        self.0.call(move |worker| work(Requests(worker))).await
    }
}

/// One exchange as a recipient sees it.
#[derive(Debug, PartialEq, Eq, serde::Serialize)]
pub(crate) struct SharedMessage {
    turn_id: String,
    question: String,
    answer: Option<String>,
}

impl SharedMessage {
    /// `answered` is true when a model made the last step. The output of a host
    /// command has the same shape, so its missing model is the only sign.
    fn from_turn(turn: vis_store::Turn, answered: bool) -> Option<Self> {
        if turn.meta.request_kind != RequestKind::User || turn.council.is_some() {
            return None;
        }
        let clip = |text: &str| text.chars().take(4096).collect::<String>();
        let question = turn.display_request.or(turn.user_request)?;
        let is_answer = answered && turn.meta.status == vis_store::TurnStatus::Done;
        let answer = is_answer
            .then(|| vis_store::final_answer(&turn.meta.id, &turn.content))
            .flatten();
        Some(Self {
            turn_id: turn.meta.id,
            question: clip(&question),
            answer: answer.map(clip),
        })
    }
}

impl Requests<'_> {
    /// Only an active project of the owner in the main store can be shared. Returns its
    /// folder.
    pub(crate) fn shareable(&self, project: &str) -> vis_store::Result<Option<String>> {
        self.0
            .db
            .project_get(project)?
            .filter(|row| {
                row.id == project
                    && row.archived_at.is_none()
                    && row.owner_id == crate::store::MAIN_OWNER
            })
            .map(|row| {
                self.0.keep_apart(&row.owner_id, row.root.as_deref())?;
                Ok(row.root)
            })
            .unwrap_or(Err(vis_store::Error::Closed))
    }

    /// Seed navigation on first entry. The member cannot remove the Personal project,
    /// so its presence means we must leave their Spaces alone on later entries.
    #[cfg(any(target_os = "macos", target_os = "linux"))]
    pub(crate) fn personal(&self, owner: &str, root: &str) -> vis_store::Result<()> {
        self.0.keep_apart(owner, Some(root))?;
        if self.0.db.project_get_by_root(Some(owner), root)?.is_some() {
            return Ok(());
        }
        let spaces = self
            .0
            .db
            .space_list(Some(owner), vis_store::ArchiveFilter::Include)?;
        if !spaces.iter().any(|space| space.name == "Personal") {
            self.0.db.space_create(Some(owner), "Personal", None)?;
        }
        // Write the project last so a failed seed can be retried.
        self.0.db.project_create(&vis_store::NewProject {
            name: "Personal".into(),
            owner_id: Some(owner.into()),
            root: Some(root.into()),
            ..Default::default()
        })?;
        Ok(())
    }

    /// Active projects of the main store: id and name.
    pub(crate) fn projects(&self) -> vis_store::Result<Vec<(String, String)>> {
        let rows = self
            .0
            .db
            .project_list(None, vis_store::ArchiveFilter::Exclude)?;
        Ok(rows.into_iter().map(|row| (row.id, row.name)).collect())
    }

    /// Seed the main store in a test.
    #[cfg(test)]
    pub(crate) fn db(&mut self) -> &mut dyn vis_store::Store {
        &mut *self.0.db
    }

    /// A subagent or a prompt audit is internal work, not a shared session.
    fn internal(&self, session: &str, external: Option<&str>) -> vis_store::Result<bool> {
        Ok(external.is_some_and(|id| id.starts_with("prompt-audit:"))
            || self.0.db.agent_info(session)?.is_some())
    }

    /// Active sessions of one project: id and title. Check access around it.
    pub(crate) fn project_sessions(
        &self,
        project: &str,
        main: &vis_store_sqlite::SqliteStore,
        rooms: &HashMap<String, String>,
    ) -> vis_store::Result<Vec<SharedSession>> {
        self.shareable(project)?;
        let mut sessions = Vec::new();
        for row in self.0.db.session_list(None)? {
            if row.project_id.as_deref() == Some(project)
                && row.archived_at.is_none()
                && !self.internal(&row.id, row.external_id.as_deref())?
            {
                let gate = vis_store_sqlite::handoff::SessionGate::open(main, &row.id)
                    .map_err(|_| vis_store::Error::Closed)?;
                let pin = gate.pin(main).map_err(|_| vis_store::Error::Closed)?;
                let epoch = gate.capture(&pin);
                let row = self
                    .0
                    .db
                    .session_get(&row.id)?
                    .filter(|s| s.project_id.as_deref() == Some(project) && s.archived_at.is_none())
                    .ok_or(vis_store::Error::Closed)?;
                let spaces = row
                    .space_ids
                    .iter()
                    .filter_map(|id| rooms.get(id).cloned())
                    .collect();
                sessions.push(SharedSession {
                    epoch,
                    id: row.id,
                    title: row.title,
                    spaces,
                });
            }
        }
        Ok(sessions)
    }

    /// The newest questions and final answers. Never tool calls, code,
    /// reasoning, raw pastes, Council turns or Space turns.
    pub(crate) fn project_history(
        &self,
        project: &str,
        session: &str,
    ) -> vis_store::Result<Vec<SharedMessage>> {
        self.shareable(project)?;
        let row = self
            .0
            .db
            .session_get(session)?
            .filter(|row| row.project_id.as_deref() == Some(project) && row.archived_at.is_none())
            .ok_or(vis_store::Error::Closed)?;
        if self.internal(&row.id, row.external_id.as_deref())? {
            return Err(vis_store::Error::Closed);
        }
        let ids = self.0.db.project_history_turn_ids(session, 20)?;
        let mut turns = self.0.db.session_read_turns(session, &ids)?;
        let steps = self.0.db.iterations_meta(&ids)?;
        let answered = |id: &String| {
            let last = steps.get(id).and_then(|steps| steps.last());
            last.is_some_and(|step| step.provider.is_some())
        };
        Ok(ids
            .iter()
            .filter_map(|id| SharedMessage::from_turn(turns.remove(id)?, answered(id)))
            .collect())
    }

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
    _lock: Folder,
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

/// The locked Council directory and pinned gateway of one start. Take it before
/// the store opens, so a second gateway stops before it touches the store.
pub(crate) struct Prepared {
    private: PathBuf,
    lock: Folder,
    gateway: vis_crypto::IdentityId,
}

impl Prepared {
    /// Recheck the portal's installation after acquiring the Council lock.
    #[cfg(any(target_os = "macos", target_os = "linux"))]
    pub(crate) fn installed(
        home: &std::path::Path,
        portal: &dyn crate::client_proof::portal::Portal,
    ) -> StoreResult<Self> {
        Self::new(home, |home| {
            portal.pinned_gateway(home).map_err(|_| StoreError::Failed)
        })
    }

    /// A gateway without an installation in the platform vault.
    #[cfg(test)]
    pub(crate) fn fixture(
        home: &std::path::Path,
        gateway: vis_crypto::IdentityId,
    ) -> StoreResult<Self> {
        Self::new(home, |_| Ok(gateway))
    }

    fn new(
        home: &std::path::Path,
        bind: impl FnOnce(&std::path::Path) -> StoreResult<vis_crypto::IdentityId>,
    ) -> StoreResult<Self> {
        use std::os::unix::fs::OpenOptionsExt;
        let private = home.join("council");
        let lock = File::options()
            .read(true)
            .custom_flags(libc::O_DIRECTORY | libc::O_NOFOLLOW)
            .open(&private)
            .map_err(|_| StoreError::Unavailable)?;
        #[cfg(any(target_os = "macos", target_os = "linux"))]
        crate::identity_files::private(&lock, true).map_err(|_| StoreError::Failed)?;
        lock.try_lock().map_err(|_| StoreError::Conflict)?;
        let gateway = bind(home)?;
        Ok(Self {
            private,
            lock: Folder(lock),
            gateway,
        })
    }

    /// Call once, right after the store opened and before it serves a request.
    /// A store that already has an administrator refuses a second one.
    pub(crate) async fn finish(
        self,
        store: NativeStore,
    ) -> StoreResult<(ProjectStore, ProjectAdmin)> {
        use std::os::unix::fs::MetadataExt;
        let Self {
            private,
            lock,
            gateway,
        } = self;
        let owner = Arc::new(RwLock::new(true));
        let live = owner.clone();
        store
            .call(move |w| {
                if w.hosted.is_some() {
                    return Err(vis_store::Error::Closed);
                }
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
        Ok((ProjectStore(store), admin))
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
        let prepared = Prepared::new(&home, bind)?;
        let (store, opened, worker) =
            NativeStore::open(backend, home).map_err(|_| StoreError::Unavailable)?;
        opened
            .await
            .map_err(|_| StoreError::Unavailable)?
            .map_err(|_| StoreError::Failed)?;
        let (store, admin) = prepared.finish(store).await?;
        Ok((store, admin, worker))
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
                let hosted = w.hosted.as_mut().ok_or(vis_store::Error::Closed)?;
                // No folder joins rights that exist. A withdrawal gives none.
                if !rights.is_empty() {
                    let slot = hosted.roots.entry(project.to_ascii_lowercase());
                    slot.or_insert(None);
                }
                Ok(pin)
            })
            .await
    }

    /// Revocation requires neither client availability nor acceptance.
    pub(crate) async fn withdraw(&mut self, human: HumanId, project: &str) -> StoreResult<()> {
        self.replace(human, project, Vec::new()).await.map(|_| ())
    }
}
