//! One native worker owns the store handle. A dropped caller never blocks it.

use crate::view_store::ViewStore;
use serde_json::{Value, json};
use std::{
    any::Any,
    collections::{BTreeMap, BTreeSet},
    fs, io,
    panic::Location,
    path::{Path, PathBuf},
    thread,
    time::{Duration, Instant},
};
use tokio::sync::{mpsc, oneshot};
use vis_contract::{
    agents::{Agent, AgentCreate, AgentMoment, AgentPatch, SpawnedAgent, TeamClock},
    automations::{AutomationRecord, CallbackRecord, DueCallback, Run, RunRecord, RunStatus},
    content::Block,
    council::{
        CouncilEntry, CouncilPing, CouncilPublication, CouncilReplay, CouncilThread,
        NewCouncilEntry,
    },
    search::{SessionMatch, TranscriptSearch},
    sessions::ModelPref,
    steps::{SessionArtifact, StepRead},
    turns::{
        AttachmentAudience, Turn, TurnCost, TurnRole, TurnSteps, TurnTokens, VisualizationState,
    },
    usage::UsageTotals,
};
use vis_engine::queue::Status;
use vis_gateway_core::automation::RunFilter;
use vis_gateway_core::{ports::BoxFuture, secrets::SecretRow, store::*, views::ViewRecord};
use vis_store as db;

pub(crate) mod agents;
mod automation;
pub(crate) mod backend;
mod config_env;
pub(crate) mod context;
#[cfg(test)]
mod context_bench;
mod council;
mod delivered;
pub(crate) mod devices;
pub(crate) mod folds;
#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
pub(crate) mod guest_files;
mod image_replay;
mod project_change;
pub(crate) use delivered::Untold;
pub(crate) use image_replay::ImageReplay;
mod direct;
mod maintenance;
mod metrics;
mod pictures;
#[cfg(all(unix, feature = "identity-bootstrap"))]
#[cfg_attr(
    not(test),
    expect(
        dead_code,
        reason = "host administration is private until authenticated routing is active"
    )
)]
pub(crate) mod project_admin;
mod readers;
use direct::{Direct, Ticket};
use readers::{Read, ReadJob, Readers, Reading};
pub(crate) mod restart;
mod secrets;
mod snapshots;
mod steps;
mod tool_output;
mod transcript;
pub(crate) use transcript::council_authors;
pub(crate) mod turns;
mod voice;

fn remove_checkpoints(home: &Path, id: &str) -> io::Result<()> {
    if id.len() != 36 || !id.bytes().all(|b| b.is_ascii_hexdigit() || b == b'-') {
        return Err(io::Error::other("Invalid checkpoint session ID."));
    }
    let dir = home.join("runtime-state");
    match fs::symlink_metadata(&dir) {
        Err(error) if error.kind() == io::ErrorKind::NotFound => return Ok(()),
        Ok(info) if info.is_dir() => (),
        Ok(_) => return Err(io::Error::other("Use a regular checkpoint directory.")),
        Err(error) => return Err(error),
    }
    match fs::remove_dir_all(dir.join(id).with_extension("peer")) {
        Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(()),
        result => result,
    }
}

#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
fn finish_fork(w: &Worker, id: &str, through: &str, root: &str) -> db::Result<String> {
    use crate::host::runtime::checkpoint::fork_peer_state;
    let mut staged = None;
    let created =
        w.db.session_fork_with_state(id, through, root, &mut |dest, peers| {
            drop(staged.take());
            if !peers.is_empty() {
                staged = Some(fork_peer_state(&w.home, id, dest, peers)?);
            }
            Ok(())
        })?
        .ok_or(db::Error::Invalid("Missing forked session."))?;
    if let Some(state) = staged {
        state.committed();
    }
    Ok(created)
}

#[cfg(not(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
)))]
fn finish_fork(w: &Worker, id: &str, through: &str, root: &str) -> db::Result<String> {
    w.db.session_fork_with_state(id, through, root, &mut |_, peers| {
        if peers.is_empty() {
            Ok(())
        } else {
            Err(db::Error::Invalid("Cannot copy the saved runtime state."))
        }
    })?
    .ok_or(db::Error::Invalid("Missing forked session."))
}

struct Worker {
    #[cfg(all(unix, feature = "identity-bootstrap"))]
    hosted: Option<project_admin::Hosted>,
    contexts: context::Contexts,
    fold_views: context::cache::Cache<(u64, u64), vis_engine::fold::FoldSnapshot>,
    identities: context::Identities,
    omitted: context::Images,
    public: context::Public,
    shells: context::ShellSamples,
    db: Box<dyn db::Store>,
    readers: Option<Readers>,
    creates: BTreeMap<(String, String), (Instant, SessionFacts)>,
    views: ViewStore,
    home: PathBuf,
    council_publications: BTreeMap<(String, u64), Vec<CouncilPublication>>,
    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    guest_attachments: Vec<guest_files::Pending>,
}

impl Worker {
    fn run(&mut self, job: Job) {
        match job {
            Job::Work(work, reply, ticket) => {
                let answer = work(self);
                drop(ticket);
                let _ = reply.send(answer);
            }
            Job::Read(job) => {
                let kept = match &self.readers {
                    Some(readers) => readers.send(job).err(),
                    None => Some(job),
                };
                if let Some((read, reply)) = kept {
                    let _ = reply.send(read(&Reading {
                        db: &*self.db,
                        home: &self.home,
                    }));
                }
            }
        }
    }

    fn session_facts(&mut self, id: &str) -> db::Result<Option<SessionFacts>> {
        self.session_page(id)?
            .map(|page| facts(&*self.db, page, true))
            .transpose()
    }

    /// A key belongs to one owner, so it never answers with a foreign session.
    fn replay(&mut self, owner: Option<&str>, key: &str) -> db::Result<Option<SessionFacts>> {
        const TTL: Duration = Duration::from_secs(600);
        self.creates.retain(|_, (at, _)| at.elapsed() < TTL);
        let made = self.creates.get(&replay_key(owner, key));
        let Some(facts) = made.map(|(_, facts)| facts.clone()) else {
            return Ok(None);
        };
        // The session can have another folder now, and a folder can be reserved for a
        // member later. An error, not `None`: that would make a second session.
        let Some(page) = self.session_page(&facts.session.id)? else {
            check_apart(owner, facts.root.as_deref())?;
            return Ok(Some(facts));
        };
        let root = page.root.clone();
        check_apart(owner, root.as_deref())?;
        // A repeated request gets its first answer, unless that names an old folder.
        if root == facts.root {
            return Ok(Some(facts));
        }
        // Keep the folder that was checked.
        let now = crate::store::facts(&*self.db, page, true)?;
        Ok(Some(SessionFacts { root, ..now }))
    }

    /// Resolve a new session's folder before a write. Only an unfiled session can
    /// default to the gateway directory. A member starts in an own project's folder.
    fn session_place(&self, input: &NewSession) -> db::Result<Option<String>> {
        let owner = input.owner.as_deref().unwrap_or(MAIN_OWNER);
        let project = match input.project_id.as_deref() {
            Some(id) => self.db.project_get(id)?,
            None => None,
        };
        if project.as_ref().is_some_and(|p| p.owner_id != owner) {
            return Err(db::Error::Invalid("Session and project owners differ."));
        }
        if input.require_project_root
            && !project
                .as_ref()
                .is_some_and(|project| project.root.is_some() && project.root == input.root)
        {
            return Err(db::Error::Conflict(vis_store::Conflict::Constraint));
        }
        for id in &input.space_ids {
            if self.db.space_get(id)?.is_none_or(|s| s.owner_id != owner) {
                return Err(db::Error::Invalid("Session and Space owners differ."));
            }
        }
        if owner == MAIN_OWNER {
            let root = input.root.clone().or_else(|| project.and_then(|p| p.root));
            if input.project_id.is_some() && root.is_none() {
                return Err(db::Error::Invalid("A session in a project needs a folder."));
            }
            return Ok(root);
        }
        let root = project
            .filter(|project| project.archived_at.is_none())
            .and_then(|project| project.root)
            .ok_or(db::Error::Invalid("A member session needs an own project."))?;
        if input.root.as_ref().is_some_and(|given| *given != root) {
            return Err(db::Error::Invalid(
                "A member session starts in the folder of its project.",
            ));
        }
        Ok(Some(root))
    }

    /// Refuse a folder of a member for the gateway owner. The member writes the files
    /// there, and a session of the owner would read them with the owner's rights. Only the
    /// text of the path counts here: a slow disk must not stop the store writer.
    #[cfg_attr(
        not(feature = "identity-bootstrap"),
        expect(
            clippy::unused_self,
            reason = "Only a gateway with members has such folders"
        )
    )]
    fn keep_apart(&self, owner: &str, root: Option<&str>) -> db::Result<()> {
        check_apart(Some(owner), root)
    }

    fn delete_session_tree(&mut self, id: &str) -> db::Result<Vec<String>> {
        let deleted = self.db.session_delete_tree(id)?.deleted_session_ids;
        // The store writer also publishes checkpoints and copies fork state.
        for id in &deleted {
            self.forget_context(id);
            self.fold_views.remove(id);
            self.views.invalidate(id);
            if let Err(error) = remove_checkpoints(&self.home, id) {
                glog!(session = id; "Cannot remove a deleted session checkpoint: {error}");
            }
            // Logs of a deleted session go at once, not at the next log maintenance.
            crate::session_logs::remove(&crate::runtime_dir::logs(&self.home), id);
        }
        Ok(deleted)
    }
}

const MAIN_OWNER: &str = "local";

fn owns_space(db: &dyn db::Store, owner: &str, id: &str) -> db::Result<bool> {
    Ok(db
        .space_get(id)?
        .is_some_and(|space| space.owner_id == owner))
}

/// How many sessions a member can have.
const MEMBER_SESSIONS: u64 = 1000;

fn replay_key(owner: Option<&str>, key: &str) -> (String, String) {
    (owner.unwrap_or(MAIN_OWNER).to_owned(), key.to_owned())
}

type Opened = oneshot::Receiver<Result<(), String>>;
type Reply = StoreResult<Box<dyn Any + Send>>;
type Work = Box<dyn FnOnce(&mut Worker) -> Reply + Send>;
enum Job {
    Work(Work, oneshot::Sender<Reply>, Ticket),
    Read(ReadJob),
}

#[derive(Clone)]
pub(crate) struct NativeStore {
    identity: bool,
    pub(crate) turns: std::sync::Arc<vis_codec::lock::Lock<crate::turns::WeakTurns>>,
    public: context::Public,
    shells: context::ShellSamples,
    identities: context::Identities,
    /// Before `jobs`: the store thread closes the store after the last sender is gone.
    direct: Direct,
    jobs: mpsc::Sender<Job>,
    #[cfg(test)]
    pub(crate) fail_history_read: std::sync::Arc<std::sync::atomic::AtomicBool>,
    #[cfg(test)]
    pub(crate) fail_checkpoint_read: std::sync::Arc<std::sync::atomic::AtomicBool>,
    /// The `VIS_HOME` that the configuration tier of the store reads.
    home: PathBuf,
    replay_history: turns::ReplayCache,
    pictures: pictures::Pictures,
}

impl NativeStore {
    /// Ask for the next step of a child. The step count and the status change in one write.
    pub(crate) fn agent_claim(&self, id: String) -> StoreFuture<'_, vis_store::AgentClaim> {
        self.call(move |w| w.db.agent_claim_iteration(&id))
    }

    pub(crate) fn app_notes(
        &self,
        id: String,
    ) -> StoreFuture<'_, (std::sync::Weak<()>, Vec<vis_contract::context::AppNote>)> {
        self.call(move |w| w.views.app_notes(&id))
    }
    /// Open a SQLite store at `path`, or in memory for `:memory:`.
    pub(crate) fn start(
        path: String,
        home: PathBuf,
    ) -> io::Result<(Self, Opened, thread::JoinHandle<()>)> {
        Self::open(backend::Backend::parse(path), home)
    }

    /// Open the store of `backend` on its own thread. The worker holds only a `dyn` store.
    pub(crate) fn open(
        backend: backend::Backend,
        home: PathBuf,
    ) -> io::Result<(Self, Opened, thread::JoinHandle<()>)> {
        let persistent = !matches!(backend, backend::Backend::SqliteMemory);
        Self::open_with(move || backend.open(), persistent, home)
    }

    /// Open a store in memory that the test also holds. It outlives this gateway.
    #[cfg(test)]
    pub(crate) fn shared(
        db: vis_store_sqlite::SqliteStore,
        home: PathBuf,
    ) -> io::Result<(Self, Opened, thread::JoinHandle<()>)> {
        Self::open_with(move || Ok(Box::new(db)), false, home)
    }

    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "linux", target_os = "macos")
    ))]
    pub(crate) fn open_local(
        verified: crate::server::identity::local::Verified,
        home: PathBuf,
    ) -> io::Result<(Self, Opened, thread::JoinHandle<()>)> {
        Self::open_with(move || verified.open(), true, home)
    }

    fn open_with(
        open: impl FnOnce() -> db::Result<Box<dyn db::Store>> + Send + 'static,
        persistent: bool,
        home: PathBuf,
    ) -> io::Result<(Self, Opened, thread::JoinHandle<()>)> {
        let (jobs, mut inbox) = mpsc::channel::<Job>(64);
        let (opened, ready) = oneshot::channel();
        let store = Self::handle(jobs, home.clone());
        let public = store.public.clone();
        let shells = store.shells.clone();
        let identities = store.identities.clone();
        let direct = store.direct.clone();
        let worker = thread::Builder::new()
            .name("vis-store".into())
            .spawn(move || {
                let startup = tokio::runtime::Builder::new_current_thread()
                    .enable_time()
                    .build()
                    .map_err(db::Error::from)
                    .and_then(|clock| open().map(|db| (clock, db)));
                let (clock, db) = match startup {
                    Ok(pair) => pair,
                    Err(error) => {
                        let _ = opened.send(Err(error.to_string()));
                        return;
                    }
                };
                // Without them the store thread makes the reads itself.
                let readers = Readers::start(db.as_ref(), &home).unwrap_or_else(|error| {
                    glog!("Cannot read beside the store thread: {error}");
                    None
                });
                if let Err(error) = direct.open(db.as_ref()) {
                    glog!("Cannot read outside the store threads: {error}");
                }
                drop(direct);
                let mut worker = Worker {
                    #[cfg(all(unix, feature = "identity-bootstrap"))]
                    hosted: None,
                    contexts: Default::default(),
                    fold_views: Default::default(),
                    identities,
                    omitted: Default::default(),
                    public,
                    shells,
                    db,
                    readers,
                    creates: BTreeMap::new(),
                    views: ViewStore::new(&home),
                    home,
                    council_publications: BTreeMap::new(),
                    #[cfg(any(
                        all(
                            any(target_os = "macos", target_os = "linux"),
                            any(target_arch = "aarch64", target_arch = "x86_64")
                        ),
                        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
                    ))]
                    guest_attachments: Vec::new(),
                };
                #[cfg(any(unix, windows))]
                if persistent
                    && let Err(error) = crate::host::runtime::checkpoint::reap_startup(
                        &worker.home,
                        worker.db.as_ref(),
                    )
                {
                    glog!("Cannot clean orphaned session checkpoints: {error}");
                }
                if opened.send(Ok(())).is_err() {
                    return;
                }
                maintenance::run(&clock, &mut inbox, &mut worker, persistent);
                drop(worker.readers.take());
                worker.db.close();
            })?;
        Ok((store, ready, worker))
    }

    pub(crate) fn with_identity(mut self, identity: bool) -> Self {
        self.identity = identity;
        self
    }

    pub(crate) fn has_identity(&self) -> bool {
        self.identity
    }

    fn handle(jobs: mpsc::Sender<Job>, home: PathBuf) -> Self {
        Self {
            jobs,
            identity: false,
            turns: Default::default(),
            public: Default::default(),
            shells: Default::default(),
            identities: Default::default(),
            direct: Default::default(),
            home,
            replay_history: Default::default(),
            pictures: Default::default(),
            #[cfg(test)]
            fail_history_read: Default::default(),
            #[cfg(test)]
            fail_checkpoint_read: Default::default(),
        }
    }

    #[cfg(any(unix, windows))]
    pub(crate) fn claim_runtime_checkpoint(
        &self,
        identity: db::CheckpointIdentity,
        generation: String,
    ) -> StoreFuture<'_, Option<db::CheckpointHead>> {
        self.call(move |w| w.db.session_claim_checkpoint(&identity, &generation))
    }

    #[cfg(any(unix, windows))]
    pub(crate) fn commit_runtime_checkpoint(
        &self,
        artifact: Option<String>,
        pending: crate::host::runtime::checkpoint::PendingCheckpoint,
    ) -> StoreFuture<'_, bool> {
        self.call(move |w| pending.publish(&*w.db, artifact.as_deref()))
    }

    pub(crate) fn sessions_known(
        &self,
        ids: Vec<String>,
    ) -> StoreFuture<'_, std::collections::BTreeSet<String>> {
        self.read(move |r| r.db.sessions_known(&ids))
    }

    pub(crate) fn recent_root_sessions(&self, limit: u32) -> StoreFuture<'_, Vec<String>> {
        self.read(move |r| r.db.recent_root_sessions(limit))
    }

    pub(crate) fn set_model_pin(&self, id: String, pin: Option<ModelPref>) -> StoreFuture<'_, ()> {
        self.call(move |w| {
            if w.db.session_get(&id)?.is_some() {
                let pin = pin.as_ref();
                let provider = pin.map(|p| p.provider.as_str());
                let model = pin.map(|p| p.model.as_str());
                let account = pin.and_then(|p| p.account.as_deref());
                w.db.session_set_model_pref(&id, provider, model, account)?;
            }
            Ok(())
        })
    }

    #[track_caller]
    fn call<T: Send + 'static>(
        &self,
        work: impl FnOnce(&mut Worker) -> db::Result<T> + Send + 'static,
    ) -> StoreFuture<'_, T> {
        self.call_at(Location::caller(), work)
    }

    fn call_at<T: Send + 'static>(
        &self,
        place: &'static Location<'static>,
        work: impl FnOnce(&mut Worker) -> db::Result<T> + Send + 'static,
    ) -> StoreFuture<'_, T> {
        typed(self.dispatch(|reply| {
            let queued = metrics::queued();
            #[cfg(all(
                feature = "identity-bootstrap",
                any(target_os = "macos", target_os = "linux")
            ))]
            let verify = crate::server::identity::writer();
            let work: Work = Box::new(move |worker| {
                let _run = queued.start(false, place);
                #[cfg(all(
                    feature = "identity-bootstrap",
                    any(target_os = "macos", target_os = "linux")
                ))]
                let _authority = verify()?;
                Ok(Box::new(work(worker).map_err(|e| job_error(e, place))?))
            });
            Job::Work(work, reply, self.direct.jobs.ticket())
        }))
    }

    /// Run a read that needs nothing of the worker, beside the store thread when it can.
    /// It sees each write that was queued before it, and one snapshot of the store.
    #[track_caller]
    fn read<T: Send + 'static>(
        &self,
        read: impl FnOnce(&Reading<'_>) -> db::Result<T> + Send + 'static,
    ) -> StoreFuture<'_, T> {
        self.read_at(Location::caller(), read)
    }

    fn read_at<T: Send + 'static>(
        &self,
        place: &'static Location<'static>,
        read: impl FnOnce(&Reading<'_>) -> db::Result<T> + Send + 'static,
    ) -> StoreFuture<'_, T> {
        typed(self.dispatch(|reply| {
            let queued = metrics::queued();
            let read: Read = Box::new(move |store| {
                let _run = queued.start(true, place);
                Ok(Box::new(read(store).map_err(|e| job_error(e, place))?))
            });
            Job::Read((read, reply))
        }))
    }

    /// `read` for a small read: a few rows by their key. It runs on this thread while the store
    /// thread has no job. A long read here would hold up the other work of this thread.
    #[track_caller]
    fn read_now<T: Send + 'static>(
        &self,
        read: impl FnOnce(&Reading<'_>) -> db::Result<T> + Send + 'static,
    ) -> StoreFuture<'_, T> {
        let place = Location::caller();
        Box::pin(async move {
            match self.direct.read(&self.home, place, read) {
                Ok(answer) => answer,
                Err(read) => self.read_at(place, read).await,
            }
        })
    }

    /// Make an answer from the row of a session. The store thread observes a new or changed
    /// identity, because its caches depend on it. The row of a known session is a small read.
    #[track_caller]
    fn session<R: context::Identified, T: Send + 'static>(
        &self,
        id: String,
        make: fn(&dyn db::Store, R) -> db::Result<T>,
    ) -> impl Future<Output = StoreResult<Option<T>>> + Send {
        let place = Location::caller();
        async move {
            let known = self
                .direct
                .read(&self.home, place, |r| match R::read(r.db, &id)? {
                    Some(row) if self.identities.has(&id, &row) => make(r.db, row).map(Some),
                    _ => Ok(None),
                });
            if let Ok(Ok(Some(answer))) = known {
                return Ok(Some(answer));
            }
            self.call_at(place, move |w| {
                w.observed(&id)?.map(|row| make(&*w.db, row)).transpose()
            })
            .await
        }
    }

    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    pub(crate) fn shell_task_number(&self) -> Box<vis_tools::TaskNumber> {
        let store = self.clone();
        Box::new(move |session| {
            let id = session.to_owned();
            store
                .call_blocking(move |worker| worker.db.next_task_number(&id))
                .ok()
                .and_then(|n| n.try_into().ok())
        })
    }

    #[track_caller]
    fn call_blocking<T: Send + 'static>(
        &self,
        work: impl FnOnce(&mut Worker) -> db::Result<T> + Send + 'static,
    ) -> StoreResult<T> {
        let place = Location::caller();
        let (send, receive) = oneshot::channel();
        let queued = metrics::queued();
        let work: Work = Box::new(move |worker| {
            let _run = queued.start(false, place);
            Ok(Box::new(work(worker).map_err(|e| job_error(e, place))?))
        });
        self.jobs
            .blocking_send(Job::Work(work, send, self.direct.jobs.ticket()))
            .map_err(|_| StoreError::Unavailable)?;
        receive
            .blocking_recv()
            .map_err(|_| StoreError::Unavailable)??
            .downcast::<T>()
            .map(|v| *v)
            .map_err(|_| StoreError::Failed)
    }

    fn dispatch(
        &self,
        job: impl FnOnce(oneshot::Sender<Reply>) -> Job,
    ) -> StoreFuture<'_, Box<dyn Any + Send>> {
        let (send, receive) = oneshot::channel();
        self.queue(job(send), receive)
    }

    #[inline(never)]
    fn queue(
        &self,
        job: Job,
        receive: oneshot::Receiver<Reply>,
    ) -> StoreFuture<'_, Box<dyn Any + Send>> {
        Box::pin(async move {
            self.jobs
                .send(job)
                .await
                .map_err(|_| StoreError::Unavailable)?;
            receive.await.map_err(|_| StoreError::Unavailable)?
        })
    }
}

fn typed<T: Send + 'static>(
    mut pending: StoreFuture<'_, Box<dyn Any + Send>>,
) -> StoreFuture<'_, T> {
    Box::pin(std::future::poll_fn(move |cx| {
        pending.as_mut().poll(cx).map(|result| {
            result?
                .downcast::<T>()
                .map(|v| *v)
                .map_err(|_| StoreError::Failed)
        })
    }))
}

/// The error of the job from `place`. A client reads only its kind, so the log names the cause.
#[cold]
#[inline(never)]
fn job_error(error: db::Error, place: &Location<'_>) -> StoreError {
    let text = error.to_string();
    let error = store_error(error);
    glog!("A store job failed: {place} {error:?}: {text}");
    error
}

#[cold]
#[inline(never)]
fn store_error(error: db::Error) -> StoreError {
    match error {
        db::Error::Io(error) if error.kind() == io::ErrorKind::StorageFull => StoreError::Full,
        db::Error::Closed => StoreError::Unavailable,
        db::Error::Conflict(_) => StoreError::Conflict,
        _ => StoreError::Failed,
    }
}

/// The directory of the gateway process, for a session without a root.
fn current_dir() -> String {
    std::env::current_dir().map_or_else(|_| ".".into(), |path| path.to_string_lossy().into_owned())
}

/// Refuse a record of the gateway owner in the folder of a member. The gateway reads
/// instructions, settings and media in a folder with the rights of the owner. Without
/// the folder the record would work in a default one, so a single read gives an error.
#[cfg_attr(
    not(feature = "identity-bootstrap"),
    expect(
        unused_variables,
        clippy::unnecessary_wraps,
        reason = "Only a gateway with members has such folders"
    )
)]
fn check_apart(owner: Option<&str>, root: Option<&str>) -> db::Result<()> {
    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    ))]
    if owner.is_none_or(|owner| owner == MAIN_OWNER)
        && root.is_some_and(|path| !crate::server::identity::project_allowed(Path::new(path)))
    {
        return Err(db::Error::Invalid("This project folder is unavailable."));
    }
    #[cfg(feature = "identity-bootstrap")]
    if owner.is_none_or(|owner| owner == MAIN_OWNER)
        && root.is_some_and(|root| crate::host::runtime::member::names(Path::new(root)))
    {
        return Err(db::Error::Invalid("This folder belongs to a member."));
    }
    Ok(())
}

/// `check_apart` for one session that a caller wants to use.
fn check_page(page: &db::SessionPageFacts) -> db::Result<()> {
    check_apart(page.session.owner_id.as_deref(), page.root.as_deref())
}

/// One project that a caller wants to use.
fn open_project(p: db::ProjectRecord) -> db::Result<Project> {
    check_apart(Some(&p.owner_id), p.root.as_deref())?;
    Ok(with_folder(p))
}

/// A project whose folder the caller may use.
fn with_folder(mut p: db::ProjectRecord) -> Project {
    let root = p.root.take();
    p.with_root(root)
}

/// One session that a caller wants to use. The folder is checked once and kept: a folder
/// that is reserved in between must not turn into a session without a folder.
fn open_session(
    page: db::SessionPageFacts,
    make: impl FnOnce(db::SessionPageFacts) -> db::Result<SessionFacts>,
) -> db::Result<SessionFacts> {
    check_page(&page)?;
    let root = page.root.clone();
    Ok(SessionFacts {
        root,
        ..make(page)?
    })
}

/// The folder of a session or project in a list. The row stays, its folder does not.
fn visible_root(owner: Option<&str>, root: Option<String>) -> Option<String> {
    #[cfg(feature = "identity-bootstrap")]
    if owner.is_none_or(|owner| owner == MAIN_OWNER) {
        return root.filter(|root| check_apart(owner, Some(root)).is_ok());
    }
    #[cfg(not(feature = "identity-bootstrap"))]
    let _ = owner;
    root
}

fn project(mut p: db::ProjectRecord) -> Project {
    let root = p.root.take();
    let root = visible_root(Some(&p.owner_id), root);
    p.with_root(root)
}

fn scope(page: db::SessionPageFacts, is_claimed: bool) -> SessionFacts {
    let session = page.session;
    SessionFacts {
        project_epoch: crate::host::project_work::generation(&session.id),
        last_activity_ms: session.created_at,
        answer_count: 0,
        turn_count: 0,
        was_failed: false,
        was_interrupted: false,
        team: page.team,
        root: visible_root(session.owner_id.as_deref(), page.root),
        session,
        is_claimed,
    }
}

fn facts(
    store: &dyn db::Store,
    page: db::SessionPageFacts,
    is_claimed: bool,
) -> db::Result<SessionFacts> {
    let id = page.session.id.clone();
    let turns = store.sessions_turn_summary(std::slice::from_ref(&id))?;
    Ok(with_turns(
        page,
        is_claimed,
        turns.get(&id).copied().unwrap_or_default(),
    ))
}

fn with_turns(
    page: db::SessionPageFacts,
    is_claimed: bool,
    turns: db::TurnSummary,
) -> SessionFacts {
    let mut scoped = scope(page, is_claimed);
    if let Some(at) = turns.newest_turn_at {
        scoped.last_activity_ms = at;
    }
    scoped.turn_count = turns.turn_count;
    scoped.answer_count = turns.answer_count;
    scoped.was_failed = turns.last_status == Some(db::TurnStatus::Error);
    scoped.was_interrupted = turns.last_status == Some(db::TurnStatus::Interrupted);
    scoped
}

fn session(store: &dyn db::Store, id: &str) -> db::Result<Option<SessionFacts>> {
    store
        .session_page(id)?
        .map(|page| open_session(page, |page| facts(store, page, true)))
        .transpose()
}

// Keep learned metadata out of the editable settings and their revision checks.
const DICTATION_LANGUAGE: &str = "voice.dictation_language";

impl vis_inference::SpokenLanguageStore for NativeStore {
    fn load_languages(&self, session: &str) -> vis_inference::SpokenLanguages {
        let id = session.to_owned();
        self.call_blocking(move |w| {
            let settings = w.db.session_settings(&id)?;
            // Saved settings are a map of setting ids, and an extension adds its own.
            // ast-grep-ignore: json-read-by-name
            let session = settings.get(DICTATION_LANGUAGE).and_then(Value::as_str);
            Ok(vis_inference::SpokenLanguages {
                session: session.map(str::to_owned),
                counts: voice::spoken_languages(&*w.db)?,
            })
        })
        .unwrap_or_default()
    }

    fn save_language(&self, session: &str, language: &str) {
        let id = session.to_owned();
        let language = language.to_owned();
        // A failed preference write must not discard a successful transcript.
        let _ = self.call_blocking(move |w| {
            w.db.edit_session_settings(&id, &mut |current| {
                let mut next = current.clone();
                next.insert(DICTATION_LANGUAGE.into(), json!(language));
                Ok(next)
            })?;
            voice::count_language(&*w.db, language)
        });
    }
}

/// One store read supplies the agent row and the setting owners for a block.
pub(crate) struct BlockInputs {
    pub agent: Option<Agent>,
    pub root: Option<String>,
    pub session: Settings,
}

impl NativeStore {
    pub(crate) fn block_inputs(&self, id: String) -> StoreFuture<'_, BlockInputs> {
        let inputs = self.session(id, |db, page: db::SessionPageFacts| {
            let session = db.session_settings(&page.session.id)?;
            let project = if let Some(pid) = page.session.project_id {
                db.project_get(&pid)?
            } else if let Some(root) = &page.root {
                db.project_get_by_root(None, root)?
            } else {
                None
            };
            let root = project.and_then(|p| p.root).or(page.root);
            check_apart(page.session.owner_id.as_deref(), root.as_deref())?;
            Ok(BlockInputs {
                agent: page.agent.map(Into::into),
                root,
                session,
            })
        });
        Box::pin(async move { inputs.await?.ok_or(StoreError::Failed) })
    }
}

fn editable(mut settings: Settings) -> Settings {
    settings.remove(DICTATION_LANGUAGE);
    settings
}

fn scoped(owner: &SettingOwner) -> Option<&str> {
    match owner {
        SettingOwner::Session(id) => Some(id),
        SettingOwner::Global | SettingOwner::Project(_) => None,
    }
}

fn apply_changes(before: &Settings, changes: &SettingChanges) -> Settings {
    let mut next = before.clone();
    for (key, value) in changes {
        if let Some(value) = value {
            next.insert(key.clone(), value.clone());
        } else {
            next.remove(key);
        }
    }
    next
}

fn turn_request(row: &db::Turn) -> Option<String> {
    match &row.council {
        None => row.user_request.clone(),
        Some(council) => match &council.entries {
            Some(entries) if !entries.is_empty() => entries
                .iter()
                .map(|e| e.content.as_str())
                .collect::<Vec<_>>()
                .join("\n\n")
                .into(),
            _ => Some(council.content.clone()),
        },
    }
}

/// The answer of a test turn.
#[cfg(test)]
pub(crate) fn prose(text: &str) -> Vec<Block> {
    vec![Block::Prose {
        id: "block_1".into(),
        markdown: text.into(),
    }]
}

/// The error of an interrupted turn.
pub(crate) const GATEWAY_STOPPED: &str = "The gateway stopped before the turn ended.";

/// The turn status that a stored row gives.
pub(crate) fn turn_status(row: &db::Turn) -> Status {
    match row.meta.status {
        db::TurnStatus::Running => Status::Streaming,
        db::TurnStatus::Done => Status::Completed,
        db::TurnStatus::Error => Status::Failed,
        db::TurnStatus::Interrupted if row.is_cancelled() => Status::Cancelled,
        db::TurnStatus::Interrupted => Status::Interrupted,
    }
}

/// The stored author of the initial input and each delivered message.
impl NativeStore {
    pub(crate) fn turn_author(
        &self,
        sid: String,
        turn: String,
    ) -> StoreFuture<'_, db::MessageAuthors> {
        self.read(move |r| {
            let mut authors = r.db.message_authors(&sid, std::slice::from_ref(&turn))?;
            Ok(authors.remove(&turn).unwrap_or_default())
        })
    }
}

fn with_authors(mut turn: Turn, authors: db::MessageAuthors) -> Turn {
    if let vis_contract::nullable::Nullable::Value(council) = &mut turn.council {
        council_authors(council, &authors);
    }
    turn.author = Some(authors.initial);
    turn
}

/// The stored turn as the routes give it.
pub(crate) fn turn_wire(sid: &str, row: db::Turn) -> Turn {
    let count = |value: i64| u64::try_from(value).unwrap_or_default();
    let status = turn_status(&row);
    let created_at = count(row.meta.created_at);
    let ended = row.meta.status != db::TurnStatus::Running;
    let completed_at = ended.then(|| created_at.saturating_add(count(row.duration_ms)));
    let is_asked = row.prior_outcome == Some(db::PriorOutcome::Complete);
    let request = turn_request(&row);
    let error = row.error.and_then(|error| error.message);
    let stopped = status == Status::Interrupted;
    Turn {
        position: Some(count(row.meta.position)),
        role: Some(TurnRole::Assistant),
        request: request.into(),
        council: row.council.into(),
        content: Some(row.content),
        iteration_count: Some(count(row.iteration_count)),
        duration_ms: Some(count(row.duration_ms)),
        tokens: Some(TurnTokens {
            input: row.input_tokens,
            input_regular: row.input_regular_tokens,
            cache_created: row.input_cache_write_tokens,
            cached: row.input_cache_read_tokens,
            output: row.output_tokens,
            reasoning: row.output_reasoning_tokens,
            total: None,
        }),
        cost: Some(TurnCost {
            provider: row.provider,
            model: row.model,
            ..TurnCost::new(row.total_cost)
        }),
        completed_at: completed_at.into(),
        display_request: row.display_request,
        error: error.or_else(|| stopped.then(|| GATEWAY_STOPPED.into())),
        is_needs_input: is_asked.then_some(true),
        ..Turn::new(
            row.meta.id.into(),
            sid.into(),
            status,
            row.meta.request_kind,
            created_at,
        )
    }
}

impl Store for NativeStore {
    fn automations(&self) -> StoreFuture<'_, Vec<AutomationRecord>> {
        self.autos(None)
    }
    fn automation_get(&self, id: String) -> StoreFuture<'_, Option<AutomationRecord>> {
        Box::pin(async move { Ok(self.autos(Some(id)).await?.pop()) })
    }
    fn automation_put(&self, row: AutomationRecord) -> StoreFuture<'_, ()> {
        self.auto_put(row)
    }
    fn automation_delete(&self, id: String) -> StoreFuture<'_, bool> {
        self.call(move |w| w.db.automation_delete(&id))
    }
    fn automation_runs(&self, filter: RunFilter) -> StoreFuture<'_, Vec<RunRecord>> {
        self.auto_runs(filter)
    }
    fn automation_run(&self, id: String) -> StoreFuture<'_, Option<RunRecord>> {
        self.auto_run(id)
    }
    fn automation_claim(&self, run: RunRecord) -> StoreFuture<'_, Option<RunRecord>> {
        self.auto_claim(run)
    }
    fn automation_update(&self, run: Run, expected: RunStatus) -> StoreFuture<'_, bool> {
        self.auto_update(run, expected)
    }
    fn automation_callback_put(&self, row: CallbackRecord) -> StoreFuture<'_, bool> {
        self.auto_callback_put(row)
    }
    fn automation_callback_due(&self, now: u64, limit: i64) -> StoreFuture<'_, Vec<DueCallback>> {
        self.auto_callback_due(now, limit)
    }
    fn automation_callback_update(&self, row: CallbackRecord) -> StoreFuture<'_, bool> {
        self.auto_callback_update(row)
    }

    /// The stored rows of `session` plus the ones that its `vis.yml` holds now.
    fn secret_rows(&self, session: String) -> StoreFuture<'_, Vec<SecretRow>> {
        Box::pin(async move {
            let mut rows = self.secret_rows(session.clone()).await?;
            rows.extend(self.config_rows(session).await?);
            Ok(rows)
        })
    }
    fn secret_put(&self, row: SecretRow) -> StoreFuture<'_, ()> {
        self.secret_put(row)
    }
    fn secret_maintain(&self, now: i64) -> StoreFuture<'_, usize> {
        self.secret_maintain(now)
    }
    fn secret_jail(&self, session: String) -> StoreFuture<'_, bool> {
        self.secret_jail(session)
    }
    fn secret_delete(&self, session: Option<String>, name: String) -> StoreFuture<'_, bool> {
        self.secret_delete(session, name)
    }

    fn agent_task_number(&self, id: String) -> StoreFuture<'_, i64> {
        self.call(move |w| w.db.next_task_number(&id))
    }

    fn agent_get(&self, id: String) -> StoreFuture<'_, Option<Agent>> {
        agents::get(self, id)
    }
    fn agent_list(&self, leader: String) -> StoreFuture<'_, Vec<Agent>> {
        agents::list(self, leader)
    }
    fn agent_spawned(&self, parent: String, key: String) -> StoreFuture<'_, Option<SpawnedAgent>> {
        agents::spawned(self, parent, key)
    }
    fn team_members(&self, sessions: Vec<String>) -> StoreFuture<'_, Vec<Agent>> {
        agents::members(self, sessions)
    }
    fn team_clocks(&self, leader: String) -> StoreFuture<'_, Vec<TeamClock>> {
        agents::clocks(self, leader)
    }
    fn agent_create(&self, input: AgentCreate) -> StoreFuture<'_, SpawnedAgent> {
        agents::create(self, input)
    }
    fn agent_patch(&self, id: String, patch: AgentPatch) -> StoreFuture<'_, Option<Agent>> {
        agents::patch(self, id, patch)
    }
    fn agent_resume(&self, id: String, turns: u64, at: u64) -> StoreFuture<'_, Option<Agent>> {
        agents::resume(self, id, turns, at)
    }
    fn agent_timeline(&self, id: String, since: u64) -> StoreFuture<'_, Vec<AgentMoment>> {
        self.read(move |r| r.db.agent_timeline(&id, since))
    }
    fn agent_answer(&self, id: String, after: u64) -> StoreFuture<'_, Option<Vec<Block>>> {
        self.read(move |r| r.db.agent_answer(&id, after))
    }

    fn council_deliver_reply(&self, sid: String, id: u64) -> StoreFuture<'_, ()> {
        let at = crate::server::wall_ms().cast_signed();
        self.call(move |w| {
            w.db.council_delivered(&sid, None, &[id.cast_signed()], at)
                .map(|_| ())
        })
    }

    fn council_take_pings(
        &self,
        sid: String,
        space: String,
        turn: Option<String>,
        at: u64,
    ) -> StoreFuture<'_, Vec<CouncilPing>> {
        council::take_pings(self, sid, space, turn, at)
    }

    fn council_unavailable(&self, id: u64, session: String) -> StoreFuture<'_, ()> {
        self.call(move |w| w.db.council_unavailable(id, &session).map(|_| ()))
    }
    fn council_get(&self, id: u64) -> StoreFuture<'_, Option<CouncilEntry>> {
        council::get(self, id)
    }
    fn council_page(
        &self,
        space: String,
        thread: Option<u64>,
        after: u64,
        limit: u64,
    ) -> StoreFuture<'_, Vec<CouncilEntry>> {
        council::page(self, space, thread, after, limit)
    }
    fn council_threads(
        &self,
        space: String,
        after: u64,
        limit: u64,
    ) -> StoreFuture<'_, Vec<CouncilThread>> {
        council::threads(self, space, after, limit)
    }
    fn council_replay(
        &self,
        session: String,
        key: String,
    ) -> StoreFuture<'_, Option<CouncilReplay>> {
        council::replay(self, session, key)
    }
    fn council_insert(
        &self,
        entry: NewCouncilEntry,
        recipients: Vec<String>,
        infer_reply: bool,
    ) -> StoreFuture<'_, CouncilReplay> {
        council::insert(self, entry, recipients, infer_reply)
    }

    fn view_get(&self, sid: Option<String>, id: String) -> StoreFuture<'_, Option<ViewRecord>> {
        self.call(move |w| w.views.get(sid.as_deref(), &id))
    }
    fn view_list(&self, sid: Option<String>) -> StoreFuture<'_, Vec<ViewRecord>> {
        self.call(move |w| w.views.list(sid.as_deref()))
    }
    fn view_put(&self, row: ViewRecord) -> StoreFuture<'_, ()> {
        self.call(move |w| w.views.put(&row))
    }

    fn project_get(&self, id: String) -> StoreFuture<'_, Option<Project>> {
        self.read_now(move |r| r.db.project_get(&id)?.map(open_project).transpose())
    }
    fn project_by_root(
        &self,
        owner: Option<String>,
        root: String,
    ) -> StoreFuture<'_, Option<Project>> {
        self.read(move |r| {
            r.db.project_get_by_root(owner.as_deref(), &root)?
                .map(open_project)
                .transpose()
        })
    }
    fn project_id_by_root(
        &self,
        owner: Option<String>,
        root: String,
    ) -> StoreFuture<'_, Option<String>> {
        self.read(move |r| {
            let project = r.db.project_get_by_root(owner.as_deref(), &root)?;
            Ok(project.map(|project| project.id))
        })
    }
    fn project_list(
        &self,
        owner: Option<String>,
        a: ArchiveFilter,
    ) -> StoreFuture<'_, Vec<Project>> {
        self.read(move |r| {
            Ok(r.db
                .project_list(owner.as_deref(), a)?
                .into_iter()
                .map(project)
                .collect())
        })
    }
    fn project_ensure(
        &self,
        owner: Option<String>,
        root: String,
        name: String,
    ) -> StoreFuture<'_, Project> {
        self.call(move |w| {
            w.keep_apart(owner.as_deref().unwrap_or(MAIN_OWNER), Some(&root))?;
            // The folder is checked once, before the write. The answer keeps it.
            if let Some(found) = w.db.project_get_by_root(owner.as_deref(), &root)? {
                return Ok(with_folder(found));
            }
            let input = NewProject {
                owner_id: owner,
                root: Some(root),
                name,
                ..Default::default()
            };
            let made = match w.db.project_create(&input) {
                Ok(value) => Ok(value),
                Err(error) => {
                    w.db.project_get_by_root(
                        input.owner_id.as_deref(),
                        input.root.as_deref().unwrap_or_default(),
                    )?
                    .ok_or(error)
                }
            };
            made.map(with_folder)
        })
    }
    fn project_create(&self, input: NewProject) -> StoreFuture<'_, Project> {
        self.call(move |w| {
            let owner = input.owner_id.as_deref().unwrap_or(MAIN_OWNER);
            w.keep_apart(owner, input.root.as_deref())?;
            w.db.project_create(&input).map(project)
        })
    }
    fn project_patch(&self, id: String, patch: ProjectPatch) -> StoreFuture<'_, Option<Project>> {
        self.change_project(id, Some(patch))
    }
    fn project_delete(&self, id: String) -> StoreFuture<'_, ()> {
        Box::pin(async move { self.change_project(id, None).await.map(drop) })
    }
    fn project_members(&self, id: String) -> StoreFuture<'_, Vec<String>> {
        self.read(move |r| r.db.project_session_ids(&id))
    }
    fn project_reorder(&self, id: String, order: Vec<String>) -> StoreFuture<'_, usize> {
        self.call(move |w| w.db.project_reorder_sessions(&id, &order, true))
    }
    fn space_get(&self, id: String) -> StoreFuture<'_, Option<Space>> {
        self.read(move |r| r.db.space_get(&id))
    }
    fn space_list(&self, owner: Option<String>, a: ArchiveFilter) -> StoreFuture<'_, Vec<Space>> {
        self.read(move |r| {
            r.db.space_list(Some(owner.as_deref().unwrap_or(MAIN_OWNER)), a)
        })
    }
    fn space_create(
        &self,
        owner: Option<String>,
        name: String,
        color: Option<SpaceColor>,
    ) -> StoreFuture<'_, Space> {
        self.call(move |w| w.db.space_create(owner.as_deref(), &name, color))
    }
    fn space_patch(
        &self,
        owner: String,
        id: String,
        patch: SpacePatch,
    ) -> StoreFuture<'_, Option<Space>> {
        changed(self.call(move |w| {
            if !owns_space(&*w.db, &owner, &id)? {
                return Ok(None);
            }
            w.db.space_update(&id, &patch)
        }))
    }
    fn space_members(&self, owner: String, id: String) -> StoreFuture<'_, Vec<String>> {
        self.read(move |r| {
            if owns_space(r.db, &owner, &id)? {
                r.db.space_session_ids(&id)
            } else {
                Ok(Vec::new())
            }
        })
    }
    fn space_membership(
        &self,
        owner: String,
        id: String,
        session: String,
        joins: bool,
    ) -> StoreFuture<'_, Option<()>> {
        changed(self.call(move |w| {
            if !owns_space(&*w.db, &owner, &id)? {
                return Ok(None);
            }
            let owned_session = if owner == MAIN_OWNER {
                w.db.session_get(&session)?
                    .is_some_and(|row| row.owner_id.as_deref().unwrap_or(MAIN_OWNER) == MAIN_OWNER)
            } else {
                w.db.session_is_owned(&session, &owner)? && w.db.agent_info(&session)?.is_none()
            };
            if !owned_session {
                return Ok(None);
            }
            if joins {
                w.db.space_add_session(&id, &session)?;
            } else {
                w.db.space_remove_session(&id, &session)?;
            }
            Ok(Some(()))
        }))
    }
    fn space_delete(
        &self,
        owner: String,
        id: String,
        delete_sessions: bool,
    ) -> StoreFuture<'_, Option<SpaceDeletion>> {
        changed(self.call(move |w| {
            if !owns_space(&*w.db, &owner, &id)? || (delete_sessions && owner != MAIN_OWNER) {
                return Ok(None);
            }
            let members = w.db.space_session_ids(&id)?;
            let mut deletion = SpaceDeletion {
                space_id: id.clone(),
                session_count: members.len(),
                ..Default::default()
            };
            for session in members {
                // A session of another Space only leaves this one.
                if delete_sessions
                    && w.session_page(&session)?.is_some_and(|page| {
                        page.session.owner_id.as_deref().unwrap_or(MAIN_OWNER) == MAIN_OWNER
                            && page.session.space_ids.len() == 1
                    })
                {
                    deletion
                        .deleted_session_ids
                        .extend(w.delete_session_tree(&session)?);
                } else {
                    deletion.scattered_session_ids.push(session);
                }
            }
            Ok(w.db.space_delete(&id)?.then_some(deletion))
        }))
    }
    fn session_get(&self, id: String) -> StoreFuture<'_, Option<SessionFacts>> {
        self.work_facts(id)
    }
    fn session_last_route(&self, sid: String) -> StoreFuture<'_, Option<TurnRoute>> {
        self.read(move |r| r.db.session_route(&sid))
    }
    fn session_pinned(&self, sid: String) -> StoreFuture<'_, bool> {
        self.read(move |r| r.db.session_pinned(&sid))
    }
    fn session_scope(&self, id: String) -> StoreFuture<'_, Option<SessionScope>> {
        self.work_scope(id)
    }
    fn session_is_owned(&self, id: String, owner: String) -> StoreFuture<'_, bool> {
        self.read(move |r| r.db.session_is_owned(&id, &owner))
    }
    fn session_record(&self, id: String) -> StoreFuture<'_, Option<SessionFacts>> {
        Box::pin(self.session(id, |_, page: db::SessionPageFacts| Ok(scope(page, true))))
    }
    fn session_list(&self, filter: SessionLookup) -> StoreFuture<'_, Vec<SessionFacts>> {
        self.read(move |r| {
            let pages = r.db.session_pages(&db::SessionListFilter {
                owner_id: filter.owner,
                channel: filter.channel,
                ..Default::default()
            })?;
            let ids: Vec<_> = pages.iter().map(|page| page.session.id.clone()).collect();
            let turns = r.db.sessions_turn_summary(&ids)?;
            let facts = pages.into_iter().map(|page| {
                let turns = turns.get(&page.session.id).copied().unwrap_or_default();
                with_turns(page, true, turns)
            });
            Ok(facts.collect())
        })
    }
    fn session_search(
        &self,
        channel: Option<String>,
        query: String,
        scope: Option<Vec<String>>,
    ) -> StoreFuture<'_, BTreeMap<String, SessionMatch>> {
        self.read(move |r| {
            let sessions =
                r.db.session_search(channel.as_deref(), &query, scope.as_deref())?;
            let sessions = sessions
                .into_iter()
                .map(|session| (session.id, session.found));
            Ok(sessions.collect())
        })
    }
    fn transcript_search(
        &self,
        id: String,
        find: TranscriptFind,
        offset: usize,
        limit: usize,
    ) -> StoreFuture<'_, Option<TranscriptSearch>> {
        self.read(move |r| {
            if r.db.session_get(&id)?.is_none() {
                return Ok(None);
            }
            let mode = db::FindMode {
                match_case: find.match_case,
                regex: find.regex,
            };
            let found =
                r.db.transcript_search(&id, &find.query, mode, offset, limit)?;
            Ok(Some(found))
        })
    }
    fn session_usage(&self, id: String) -> StoreFuture<'_, Option<UsageTotals>> {
        self.call(move |w| {
            let extensions = w.db.session_extension_usage(&id)?;
            let Some(mut usage) = w.db.session_usage(&id, extensions.is_some())? else {
                return Ok(None);
            };
            let subagents = w.db.session_subagent_usage(&id)?;
            usage.total_cost_usd = usage.cost_usd
                + subagents.as_ref().map_or(0.0, |u| u.cost_usd)
                + extensions.as_ref().map_or(0.0, |u| u.cost_usd);
            if let Some(health) = usage.health.as_mut().filter(|health| health.stale) {
                health.projected_input_tokens = w.projected_input(&id)?;
            }
            usage.subagents = subagents;
            usage.extensions = extensions;
            Ok(Some(usage))
        })
    }
    fn session_turns(&self, id: String) -> StoreFuture<'_, Vec<Turn>> {
        self.read(move |r| {
            let turns = r.db.session_turns(&id)?;
            let keys = turns.iter().map(|t| t.meta.id.clone()).collect::<Vec<_>>();
            let mut authors = r.db.message_authors(&id, &keys)?;
            let mut attachments = r.db.turns_attachments(
                &keys,
                &db::AttachmentReadOptions {
                    inline_limit: Some(256 * 1024),
                    ..Default::default()
                },
            )?;
            Ok(turns
                .into_iter()
                .map(|t| {
                    let files = attachments.remove(&t.meta.id).unwrap_or_default();
                    let files: Vec<_> = files.into_iter().map(transcript::turn_file).collect();
                    let authors = authors.remove(&t.meta.id).unwrap_or_default();
                    with_authors(
                        Turn {
                            attachments: (!files.is_empty()).then_some(files),
                            ..turn_wire(&id, t)
                        },
                        authors,
                    )
                })
                .collect())
        })
    }
    fn session_turn(&self, id: String, turn: String) -> StoreFuture<'_, Option<Turn>> {
        self.read(move |r| {
            let Some(row) = r.db.session_turn(&id, &turn)? else {
                return Ok(None);
            };
            let mut authors = r.db.message_authors(&id, std::slice::from_ref(&turn))?;
            Ok(Some(with_authors(
                turn_wire(&id, row),
                authors.remove(&turn).unwrap_or_default(),
            )))
        })
    }
    fn turn_steps(
        &self,
        id: String,
        turn: String,
        read: StepRead,
    ) -> StoreFuture<'_, Option<TurnSteps>> {
        self.read(move |r| {
            if r.db.session_turn(&id, &turn)?.is_none() {
                return Ok(None);
            }
            let ids = std::slice::from_ref(&turn);
            // A revision needs no sender, no usage and no file. A turn reads only these when it
            // starts and when it ends.
            if read == StepRead::NONE {
                let stored = r.db.turns_steps(ids, &read)?.remove(&turn);
                let stored = stored.unwrap_or_default().into_iter();
                return Ok(Some(TurnSteps {
                    turn_id: turn.into(),
                    revisions: stored.map(|step| step.revision).collect(),
                    steps: Vec::new(),
                }));
            }
            let authors = r.db.message_authors(&id, ids)?;
            let mut found = steps::load(r.db, ids, &authors, &read)?;
            let found = found.remove(&turn).unwrap_or_default();
            Ok(Some(TurnSteps {
                turn_id: turn.into(),
                revisions: found.revisions,
                steps: found.steps,
            }))
        })
    }
    fn session_fork(&self, id: String, through: Option<String>) -> StoreFuture<'_, ForkOutcome> {
        self.call(move |w| {
            let turns = w.db.session_turns_meta(&id)?;
            let Some(last) = turns.last() else {
                return Ok(ForkOutcome::NoTurns);
            };
            let through = through.unwrap_or_else(|| last.id.clone());
            if !turns.iter().any(|t| t.id == through) {
                return Ok(ForkOutcome::UnknownTurn);
            }
            let source = w
                .session_facts(&id)?
                .ok_or(db::Error::Invalid("Missing source session."))?;
            if source.is_member() {
                // The same project again: this refuses a closed one and another folder.
                let project = source.session.project_id.as_deref();
                w.db.session_set_project(&id, project)?;
            }
            // The facts hide the folder of a member, so the stored one decides.
            let stored = w.session_page(&id)?.and_then(|page| page.root);
            let owner = source.session.owner_id.as_deref();
            w.keep_apart(owner.unwrap_or(MAIN_OWNER), stored.as_deref())?;
            let root = source.root.unwrap_or_else(current_dir);
            let created = finish_fork(w, &id, &through, &root)?;
            let facts = w
                .session_facts(&created)?
                .ok_or(db::Error::Invalid("Missing forked session."))?;
            Ok(ForkOutcome::Created(Box::new(facts)))
        })
    }
    fn session_create_replay(
        &self,
        owner: Option<String>,
        key: String,
    ) -> StoreFuture<'_, Option<SessionFacts>> {
        self.call(move |w| w.replay(owner.as_deref(), &key))
    }
    fn session_create(&self, input: NewSession) -> StoreFuture<'_, SessionCreation> {
        self.call(move |w| {
            let owner = input.owner.clone();
            let key = input
                .idempotency_key
                .clone()
                .filter(|key| !key.trim().is_empty());
            let prior = match key.as_deref() {
                Some(key) => w.replay(owner.as_deref(), key)?,
                None => None,
            };
            if let Some(prior) = prior {
                return Ok(SessionCreation {
                    facts: prior,
                    is_new: false,
                });
            }
            let root = w.session_place(&input)?;
            // The store thread makes one session at a time, so nobody passes the limit.
            if let Some(member) = owner.as_deref().filter(|_| input.is_member())
                && w.db.session_count(member)? >= MEMBER_SESSIONS
            {
                return Err(db::Error::Conflict(vis_store::Conflict::Constraint));
            }
            let should_file = input.project_id.is_none() && root.is_some();
            let root = root.unwrap_or_else(current_dir);
            w.keep_apart(owner.as_deref().unwrap_or(MAIN_OWNER), Some(&root))?;
            let checked = root.clone();
            let id = w.db.session_create(&db::NewSession {
                root: root.clone(),
                title: input.title,
                channel: input.channel,
                runtime_id: input.runtime_id,
                external_id: input.external_id,
                model: input.model.as_ref().map(|p| p.model.clone()),
                provider: input.model.as_ref().map(|p| p.provider.clone()),
                owner_id: input.owner,
                ..Default::default()
            })?;
            if let Some(sources) = input.sources
                && vis_config::ConfigSources::of(Some(&sources)) != Default::default()
            {
                w.db.set_session_setting(&id, vis_config::SESSION_SOURCES, Some(&json!(sources)))?;
            }
            for gid in &input.space_ids {
                w.db.space_add_session(gid, &id)?;
            }
            if let Some(project) = input.project_id {
                w.db.session_set_project(&id, Some(&project))?;
            }
            if should_file && std::path::Path::new(&root).is_dir() {
                let owner = Some("local");
                let project = match w.db.project_get_by_root(owner, &root)? {
                    Some(found) => found,
                    None => w.db.project_create(&NewProject {
                        owner_id: owner.map(str::to_owned),
                        name: root
                            .rsplit('/')
                            .find(|s| !s.is_empty())
                            .unwrap_or("/")
                            .into(),
                        root: Some(root),
                        ..Default::default()
                    })?,
                };
                w.db.session_set_project(&id, Some(&project.id))?;
            }
            let reply = w
                .session_facts(&id)?
                .ok_or(db::Error::Invalid("Missing new session."))?;
            // The folder was checked before the write. The answer keeps it.
            let reply = SessionFacts {
                root: Some(checked),
                ..reply
            };
            if let Some(key) = key {
                w.creates.insert(
                    replay_key(owner.as_deref(), &key),
                    (Instant::now(), reply.clone()),
                );
            }
            Ok(SessionCreation {
                facts: reply,
                is_new: true,
            })
        })
    }
    fn session_pin_model(&self, id: String, pin: ModelPref) -> StoreFuture<'_, ()> {
        self.set_model_pin(id, Some(pin))
    }
    fn session_patch(
        &self,
        id: String,
        patch: SessionPatch,
    ) -> StoreFuture<'_, Option<SessionFacts>> {
        self.call(move |w| {
            match patch {
                SessionPatch::Title(title) => {
                    w.db.session_update_title(&id, Some(&title))?;
                }
                SessionPatch::Favorite(value) => {
                    w.db.session_set_favorite(&id, value)?;
                }
                SessionPatch::Archive(value) => {
                    w.db.session_set_archived(&id, value)?;
                }
                SessionPatch::Project(project) => {
                    w.db.session_set_project(&id, project.as_deref())?;
                }
            }
            w.session_facts(&id)
        })
    }
    fn session_auto_title(
        &self,
        id: String,
        title: String,
        project_epoch: u64,
    ) -> StoreFuture<'_, bool> {
        let accepts = move |id: &str| crate::host::project_work::accepts(id, project_epoch);
        self.call(move |w| {
            crate::host::hand_over(|| {
                Ok(accepts(&id) && w.db.session_update_title(&id, Some(&title))?)
            })
        })
    }
    fn session_change_root(
        &self,
        id: String,
        root: String,
    ) -> StoreFuture<'_, Option<SessionFacts>> {
        self.call(move |w| {
            if let Some(session) = w.db.session_get(&id)? {
                let owner = session.owner_id.as_deref().unwrap_or(MAIN_OWNER);
                w.keep_apart(owner, Some(&root))?;
            }
            w.db.session_change_root(&id, &root)?;
            w.session_facts(&id)
        })
    }
    fn session_delete_scope(&self, roots: Vec<String>) -> StoreFuture<'_, Vec<String>> {
        self.call(move |w| w.db.session_delete_scope(&roots))
    }
    fn session_delete(&self, id: String) -> StoreFuture<'_, Vec<String>> {
        self.call(move |w| w.delete_session_tree(&id))
    }
    fn session_context(
        &self,
        id: String,
    ) -> StoreFuture<'_, Option<vis_contract::context::SessionContext>> {
        let context = self.call(move |w| {
            let Some(view) = w.session_context(&id)? else {
                return Ok(None);
            };
            let owner = w.db.session_get(&id)?.and_then(|session| session.owner_id);
            // The view can come from a cache that is older than the reservation.
            check_apart(owner.as_deref(), view.session_root.as_deref())?;
            Ok(Some((view, owner.is_some_and(|owner| owner != "local"))))
        });
        Box::pin(async move {
            Ok(context.await?.map(|(mut view, is_member)| {
                context::overlay_root(&mut view, is_member);
                view
            }))
        })
    }
    fn session_mark_read(
        &self,
        reader: String,
        id: String,
        seen: i64,
    ) -> StoreFuture<'_, Option<i64>> {
        self.call(move |w| w.db.session_mark_read(&reader, &id, seen))
    }
    fn session_read_marks(&self, reader: String) -> StoreFuture<'_, BTreeMap<String, i64>> {
        self.read(move |r| r.db.session_read_marks(&reader))
    }
    fn session_seed_read_marks(
        &self,
        reader: String,
        marks: BTreeMap<String, i64>,
    ) -> StoreFuture<'_, Vec<String>> {
        self.call(move |w| w.db.session_seed_read_marks(&reader, &marks))
    }
    fn transcript(&self, id: String, query: TranscriptQuery) -> StoreFuture<'_, TranscriptPage> {
        self.read(move |r| transcript::load(r.db, &crate::runtime_dir::logs(r.home), &id, query))
    }
    fn history(
        &self,
        id: String,
        offset: i64,
        limit: i64,
        steps: bool,
    ) -> StoreFuture<'_, TranscriptPage> {
        self.read(move |r| transcript::history(r.db, &id, offset, limit, steps))
    }
    fn session_artifacts(&self, id: String) -> StoreFuture<'_, Vec<SessionArtifact>> {
        self.read(move |r| transcript::artifacts(r.db, &id))
    }
    fn session_child_ids(&self, id: String) -> StoreFuture<'_, Vec<String>> {
        self.read(move |r| {
            Ok(r.db
                .agent_list(Some(&id))?
                .into_iter()
                .map(|a| a.session_id)
                .collect())
        })
    }
    fn artifact_bytes(
        &self,
        id: String,
        iteration: String,
        index: usize,
    ) -> StoreFuture<'_, Option<ArtifactBytes>> {
        self.read(move |r| transcript::bytes(r.db, &id, &iteration, index))
    }
    fn visualization(
        &self,
        sid: String,
        id: String,
        save: Option<VisualizationState>,
    ) -> StoreFuture<'_, VisualizationState> {
        self.call(move |w| {
            if let Some(state) = save {
                w.db.save_visualization(&sid, &id, &state)?;
                return Ok(state);
            }
            Ok(w.db.visualization(&sid, &id)?.unwrap_or_default())
        })
    }

    fn attachment_note_put(
        &self,
        sid: String,
        id: String,
        title: Option<String>,
        note: Option<String>,
    ) -> StoreFuture<'_, ()> {
        self.call(move |w| w.views.note(&sid, &id, title, note))
    }
    fn artifact_meta(
        &self,
        id: String,
        iteration: String,
        index: usize,
    ) -> StoreFuture<'_, Option<StoredFile>> {
        self.call(move |w| {
            let file = transcript::artifact_meta(&*w.db, &id, &iteration, index)?;
            Ok(file.map(|file| StoredFile {
                id: file.id,
                media_type: file.media_type,
                filename: file.filename,
                storage_uri: file.storage_uri,
            }))
        })
    }
    fn turn_attachment_bytes(
        &self,
        id: String,
        turn: String,
        attachment: String,
    ) -> StoreFuture<'_, Option<ArtifactBytes>> {
        self.read(move |r| transcript::turn_bytes(r.db, &id, &turn, &attachment))
    }
    fn turn_attachments(
        &self,
        id: String,
        turn: String,
        attachment: Option<String>,
        descriptors: bool,
    ) -> StoreFuture<'_, Option<TurnFiles>> {
        self.read(move |r| {
            // A held edit still lives in the queue, not in the transcript. Queued
            // inputs have no attachment ids and expose only user-supplied fields.
            if attachment.is_none()
                && let Some(row) = r.db.queued_turn(&id, &turn)?
                && let Some(queued) = turns::queued_turn(&row.payload)
            {
                let rows = queued.input.attachments.into_iter();
                let rows = rows
                    .filter(|row| row.audience != Some(AttachmentAudience::Model))
                    .map(|mut row| {
                        row.kind = None;
                        row.audience = None;
                        row.base64 = row.base64.filter(|_| !descriptors);
                        row
                    });
                return Ok(Some(TurnFiles::Waiting(rows.collect())));
            }
            let rows = transcript::turn_attachments(r.db, &id, &turn, attachment, descriptors)?;
            let files = |rows: Vec<_>| rows.into_iter().map(transcript::turn_file).collect();
            Ok(rows.map(|rows| TurnFiles::Saved(files(rows))))
        })
    }
    fn settings_read(&self, owner: SettingOwner) -> StoreFuture<'_, Settings> {
        self.read_now(move |r| {
            if let Some(id) = scoped(&owner) {
                return r.db.session_settings(id).map(editable);
            }
            Err(db::Error::Invalid(
                "Global and project settings use config files.",
            ))
        })
    }
    fn settings_write(
        &self,
        owner: SettingOwner,
        expected: Settings,
        changes: SettingChanges,
    ) -> StoreFuture<'_, Settings> {
        changed(self.call(move |w| {
            if let Some(id) = scoped(&owner) {
                if changes.contains_key(DICTATION_LANGUAGE) {
                    return Err(db::Error::Invalid("Reserved session metadata"));
                }
                return w
                    .db
                    .edit_session_settings(id, &mut |s| {
                        if editable(s.clone()) != expected {
                            return Err(db::Conflict::StaleRevision.into());
                        }
                        Ok(apply_changes(s, &changes))
                    })
                    .map(editable);
            }
            Err(db::Error::Invalid(
                "Global and project settings use config files.",
            ))
        }))
    }
    fn release_leases(&self, ids: Vec<String>) -> BoxFuture<'_, ()> {
        Box::pin(async move {
            // No lease-local database rows yet. Acknowledge in worker order.
            let _ = self
                .call(move |_| {
                    drop(ids);
                    Ok(())
                })
                .await;
        })
    }
}

/// A write that can change the prompt of a session makes the kept prompt parts
/// old when it ends.
fn changed<'a, T: 'a>(work: StoreFuture<'a, T>) -> StoreFuture<'a, T> {
    Box::pin(async move {
        let out = work.await;
        crate::host::prompt_watch::bump();
        out
    })
}

#[cfg(test)]
#[test]
fn app_notes_share_reads_and_expire_only_for_the_written_session() {
    let home = tests::Shadow::new();
    let mut views = ViewStore::new(&home.0);
    let sid = "aaaaaaaa-0000-4000-8000-000000000001";
    let other = "bbbbbbbb-0000-4000-8000-000000000002";
    let id = "cccccccc-0000-4000-8000-000000000003";
    let (empty, rows) = views.app_notes(sid).unwrap();
    assert!(rows.is_empty());
    let (peer, _) = views.app_notes(other).unwrap();
    views.note(sid, "page", None, Some("first".into())).unwrap();
    assert!(empty.upgrade().is_none());
    let (page, rows) = views.app_notes(sid).unwrap();
    assert_eq!(rows[0].agent_note, "first");
    assert!(page.ptr_eq(&views.app_notes(sid).unwrap().0));

    let mut row = crate::view_store::noted_app(id, sid, "app");
    views.put(&row).unwrap();
    assert!(page.upgrade().is_none());
    let (live, rows) = views.app_notes(sid).unwrap();
    assert_eq!(rows.len(), 2);
    row.result = Some(vis_contract::view::ViewEnding::Text("closed".into()));
    views.put(&row).unwrap();
    assert!(live.upgrade().is_none());
    assert_eq!(views.app_notes(sid).unwrap().1.len(), 1);
    assert!(peer.ptr_eq(&views.app_notes(other).unwrap().0));
}

#[cfg(test)]
#[test]
fn app_notes_evict_idle_sessions() {
    let home = tests::Shadow::new();
    let mut views = ViewStore::new(&home.0);
    let active = "aaaaaaaa-0000-4000-8000-000000000001";
    let (hot, _) = views.app_notes(active).unwrap();
    let (idle, _) = views
        .app_notes("bbbbbbbb-0000-4000-8000-000000000002")
        .unwrap();
    for i in 0..db::CONTEXT_CACHE_SESSIONS {
        let sid = format!("cccccccc-0000-4000-8000-{i:012}");
        views.app_notes(&sid).unwrap();
        assert!(hot.ptr_eq(&views.app_notes(active).unwrap().0));
    }
    assert!(idle.upgrade().is_none());
}

#[cfg(test)]
#[test]
fn failed_note_writes_expire_cached_rows_and_reads_retry() {
    let home = tests::Shadow::new();
    let mut views = ViewStore::new(&home.0);
    let sid = "aaaaaaaa-0000-4000-8000-000000000001";
    views.note(sid, "page", None, Some("old".into())).unwrap();
    let (old, _) = views.app_notes(sid).unwrap();
    let path = home
        .0
        .join("gateway/rust-views")
        .join(sid)
        .join("page-notes.json");
    fs::write(&path, b"[").unwrap();
    assert!(views.note(sid, "page", None, None).is_err());
    assert!(old.upgrade().is_none());
    assert!(views.app_notes(sid).is_err());
    fs::write(path, b"[]").unwrap();
    assert!(views.app_notes(sid).unwrap().1.is_empty());
}

#[cfg(test)]
#[tokio::test]
async fn session_create_refuses_a_project_root_changed_since_prepare() {
    let home = tests::Shadow::new();
    let first = home.0.join("first");
    let second = home.0.join("second");
    fs::create_dir(&first).unwrap();
    fs::create_dir(&second).unwrap();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let project = store
        .project_create(NewProject {
            name: "Project".into(),
            root: Some(first.to_string_lossy().into_owned()),
            ..Default::default()
        })
        .await
        .unwrap();
    let prepared = NewSession {
        project_id: Some(project.id.clone()),
        root: project.root,
        require_project_root: true,
        ..Default::default()
    };
    store
        .project_patch(
            project.id.clone(),
            ProjectPatch {
                root: Some(second.to_string_lossy().into_owned()),
                ..Default::default()
            },
        )
        .await
        .unwrap();
    assert!(matches!(
        store.session_create(prepared).await,
        Err(StoreError::Conflict)
    ));
    assert_eq!(
        store
            .project_get(project.id)
            .await
            .unwrap()
            .unwrap()
            .session_count,
        0
    );
    drop(store);
    worker.join().unwrap();
}

#[cfg(test)]
mod title_races {
    use super::*;
    use crate::{events::NativeEvents, host::project_work};
    use std::{
        cell::Cell,
        sync::Arc,
        task::{Context, Waker},
    };
    use vis_engine::title::Titling;
    use vis_gateway_core::{
        Config, Gateway, Ports,
        ports::Readiness,
        services::{Events, Services},
        testing::{CountedIds, InlineSpawner, ManualClock},
    };

    async fn title_session() -> (NativeStore, Gateway, SessionFacts, thread::JoinHandle<()>) {
        let (store, opened, worker) =
            NativeStore::start(":memory:".into(), std::env::temp_dir()).unwrap();
        opened.await.unwrap().unwrap();
        let facts = store
            .session_create(NewSession::default())
            .await
            .unwrap()
            .facts;
        let clock = Arc::new(ManualClock::default());
        let events = Arc::new(NativeEvents::new(Arc::new(store.clone()), clock.clone()));
        events.created(&facts);
        let gateway = Gateway::with_services(
            Config::default(),
            Ports {
                clock,
                random: Arc::new(CountedIds::default()),
                spawner: Arc::new(InlineSpawner),
            },
            Readiness::Ready,
            Services {
                store: Arc::new(store.clone()),
                events,
                ..Services::default()
            },
        );
        (store, gateway, facts, worker)
    }

    #[tokio::test]
    async fn automatic_title_cannot_write_after_waiting_on_the_store_thread() {
        let (store, gateway, facts, worker) = title_session().await;
        let sid = &facts.session.id;
        let epoch = facts.project_epoch;
        let (started, waiting) = oneshot::channel();
        let (resume, held) = oneshot::channel::<()>();
        let block = Cell::new(Some((started, held)));
        let checks = Cell::new(0);
        let titling = Titling::default();
        let title = titling.at_start(&gateway, (sid, epoch), "Opening topic", |sid, epoch| {
            checks.set(checks.get() + 1);
            if checks.get() == 2 {
                let (started, held) = block.take().unwrap();
                let mut pending = store.call(move |_| {
                    started.send(()).unwrap();
                    held.blocking_recv().unwrap();
                    Ok(())
                });
                // Queue a write ahead of the title; its completion need not be polled.
                assert!(
                    pending
                        .as_mut()
                        .poll(&mut Context::from_waker(Waker::noop()))
                        .is_pending()
                );
            }
            project_work::accepts(sid, epoch)
        });
        let change = async {
            waiting.await.unwrap();
            drop(project_work::Fence::close(vec![sid.clone()]).unwrap());
            resume.send(()).unwrap();
        };
        tokio::time::timeout(Duration::from_secs(5), async {
            tokio::join!(title, change)
        })
        .await
        .unwrap();
        let saved = store.session_get(sid.clone()).await.unwrap().unwrap();
        drop(gateway);
        drop(store);
        worker.join().unwrap();
        assert_eq!(saved.session.title, facts.session.title);
    }

    #[tokio::test]
    async fn automatic_title_cannot_publish_with_a_new_project_generation() {
        let (store, gateway, facts, worker) = title_session().await;
        let sid = &facts.session.id;
        let epoch = facts.project_epoch;
        let checks = Cell::new(0);
        let before = gateway.services().events.hub().head(sid);
        Titling::default()
            .at_start(&gateway, (sid, epoch), "Opening topic", |sid, epoch| {
                checks.set(checks.get() + 1);
                let accepted = project_work::accepts(sid, epoch);
                if checks.get() == 3 {
                    // The write succeeded and the caller's check passed, but the event has not begun.
                    drop(project_work::Fence::close(vec![sid.to_owned()]).unwrap());
                }
                accepted
            })
            .await;
        let after = gateway.services().events.hub().head(sid);
        let saved = store.session_get(sid.clone()).await.unwrap().unwrap();
        drop(gateway);
        drop(store);
        worker.join().unwrap();
        assert_eq!(saved.session.title.as_deref(), Some("Opening topic"));
        assert_eq!(after, before);
    }
}

#[cfg(test)]
mod tests;

/// The row of a turn run. The engine keeps the ID as text, because it also runs work
/// that has no row, such as a title.
fn run_state(run: &vis_engine::driver::Run) -> db::TurnStateId {
    db::TurnStateId::new(run.run_id.as_str())
}

#[cfg(test)]
impl NativeStore {
    /// A running turn of `sid`: its ID and its run ID.
    pub(crate) async fn turn_for_proof(&self, sid: String) -> (String, String) {
        self.call(move |w| {
            let turn = w.db.turn_create(&db::NewTurn {
                session_id: sid,
                ..Default::default()
            })?;
            let run = w.db.turn_states(&turn)?[0].state_id.to_string();
            Ok((turn, run))
        })
        .await
        .unwrap()
    }
}
