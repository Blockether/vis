//! Local storage port. Each method completes one store operation.

use crate::{ApiError, ports::BoxFuture};
use serde::Serialize;
use serde_json::Value;
use std::collections::BTreeMap;
use vis_contract::{
    agents::{Agent, AgentCreate, AgentMoment, AgentPatch, SpawnedAgent, TeamClock},
    automations::{AutomationRecord, CallbackRecord, DueCallback, Run, RunRecord, RunStatus},
    content::Block,
    council::{CouncilEntry, CouncilPing, CouncilThread},
    gateway::{ModelPref, ModelRoute, SessionGoal, SessionOrigin, Step, StepRevision, Turn},
    open::Object,
};

pub mod attachment;
pub mod context;

pub type StoreResult<T> = Result<T, StoreError>;
pub type StoreFuture<'a, T> = BoxFuture<'a, StoreResult<T>>;

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum StoreError {
    Full,
    Unavailable,
    Failed,
    Conflict,
}

impl From<StoreError> for ApiError {
    fn from(error: StoreError) -> Self {
        match error {
            StoreError::Unavailable => {
                Self::new(503, "store-unavailable", "The store is not available.")
            }
            StoreError::Full => Self::new(
                500,
                "internal-error",
                "Storage is full. Free up space on the machine running Vis, then retry.",
            ),
            StoreError::Failed | StoreError::Conflict => {
                Self::new(500, "internal-error", "The store operation failed.")
            }
        }
    }
}

/// One find in a transcript: the query, and whether it matches case or reads as a regex.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct TranscriptFind {
    pub query: String,
    pub match_case: bool,
    pub regex: bool,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Archive {
    #[default]
    Exclude,
    Include,
    Only,
}

#[derive(Clone, Debug, Serialize)]
pub struct Project {
    pub id: String,
    pub owner_id: String,
    pub name: String,
    pub color: Option<String>,
    pub position: i64,
    pub created_at: i64,
    pub archived_at: Option<i64>,
    pub root: Option<String>,
    pub session_count: i64,
}

#[derive(Clone, Debug)]
pub struct NewProject {
    pub name: String,
    pub owner_id: Option<String>,
    pub color: Option<String>,
    pub root: Option<String>,
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct ProjectPatch {
    pub name: Option<String>,
    pub color: Option<Option<String>>,
    pub position: Option<i64>,
    pub archived: Option<bool>,
    pub root: Option<String>,
}

#[derive(Clone, Debug, Serialize)]
pub struct Space {
    pub id: String,
    pub owner_id: String,
    pub name: String,
    pub color: String,
    pub active_at: i64,
    pub created_at: i64,
    pub archived_at: Option<i64>,
    pub session_count: i64,
}

#[derive(Clone, Debug, Default)]
pub struct SpacePatch {
    pub name: Option<String>,
    pub color: Option<String>,
    pub archived: Option<bool>,
}

#[derive(Clone, Debug, Default, Serialize)]
pub struct SpaceDeletion {
    pub space_id: String,
    pub scattered_session_ids: Vec<String>,
    pub deleted_session_ids: Vec<String>,
    pub session_count: usize,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
pub struct ModelPin {
    pub provider: String,
    pub model: String,
}

#[derive(Clone, Debug, Serialize)]
pub struct Session {
    pub id: String,
    #[serde(rename = "type")]
    pub kind: String,
    pub channel: String,
    pub runtime_id: String,
    pub external_id: Option<String>,
    pub title: Option<String>,
    pub goal: Option<SessionGoal>,
    pub model: Option<String>,
    pub version: i64,
    pub created_at: i64,
    pub owner_id: Option<String>,
    pub project_id: Option<String>,
    pub project_position: i64,
    /// Every Space that holds the session.
    pub space_ids: Vec<String>,
    pub favorite_rank: Option<i64>,
    pub archived_at: Option<i64>,
    pub origin: Option<SessionOrigin>,
    pub imported_from: Option<Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub provider: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub project_name: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub model_pref: Option<ModelPref>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub forked_from: Option<Value>,
}

#[derive(Clone, Debug)]
pub struct SessionFacts {
    pub session: Session,
    /// The directory of the session.
    pub root: Option<String>,
    pub last_activity_ms: i64,
    pub answer_count: i64,
    pub turn_count: i64,
    pub is_claimed: bool,
    pub was_failed: bool,
    pub was_interrupted: bool,
    pub team: vis_contract::agents::TeamCounts,
}

impl SessionFacts {
    /// A session of a person other than the owner of the gateway. It gets none
    /// of the rights that the owner has on this machine.
    pub fn is_member(&self) -> bool {
        self.session
            .owner_id
            .as_deref()
            .is_some_and(|owner| owner != "local")
    }
}

#[derive(Clone, Debug)]
pub struct SessionCreation {
    pub facts: SessionFacts,
    pub is_new: bool,
}

#[derive(Clone, Debug, Default)]
pub struct NewSession {
    /// The owner row of a member. `None` is the owner of the gateway.
    pub owner: Option<String>,
    pub root: Option<String>,
    pub project_id: Option<String>,
    pub space_ids: Vec<String>,
    pub channel: Option<String>,
    pub runtime_id: Option<String>,
    pub external_id: Option<String>,
    pub title: Option<String>,
    pub model: Option<ModelPin>,
    /// A requested pin, so a Store can refuse unsupported creates before a write.
    pub model_pref: Option<ModelPin>,
    pub idempotency_key: Option<String>,
    pub sources: Option<Vec<String>>,
    pub extensions: Option<Vec<String>>,
    pub client_extensions: Option<Value>,
}

impl NewSession {
    /// True for the session of a member, not of the gateway owner.
    pub fn is_member(&self) -> bool {
        self.owner.as_deref().is_some_and(|owner| owner != "local")
    }
}

#[derive(Clone, Debug)]
pub enum SessionPatch {
    Title(String),
    Favorite(bool),
    Archive(bool),
    Project(Option<String>),
}

#[derive(Clone, Debug, Default)]
pub struct SessionLookup {
    /// The owner row of a member. `None` is the owner of the gateway.
    pub owner: Option<String>,
    pub channel: Option<String>,
}

#[derive(Clone, Debug)]
pub enum ForkOutcome {
    Created(Box<SessionFacts>),
    NoTurns,
    UnknownTurn,
    RuntimeUnavailable,
}

#[derive(Clone, Copy, Debug, Default)]
pub struct TranscriptQuery {
    pub limit: Option<i64>,
    pub offset: Option<i64>,
    /// Read this many of the newest stored steps of each turn in full. An earlier one has
    /// only its id, position, revision and status.
    pub step_limit: Option<usize>,
    pub attachments: TranscriptAttachments,
}

#[derive(Clone, Copy, Debug, Default)]
pub enum TranscriptAttachments {
    #[default]
    InlineSmall,
    Descriptors,
    Full,
}

#[derive(Clone, Debug, Default)]
pub struct TranscriptPage {
    pub total: i64,
    pub offset: i64,
    pub rows: Vec<TranscriptTurn>,
}

#[derive(Clone, Debug)]
pub struct TranscriptTurn {
    pub id: String,
    pub fields: Value,
    /// Every step of the turn, by position.
    pub revisions: Vec<StepRevision>,
    /// The steps, whole. A limited read can leave out earlier ones.
    pub steps: Vec<Step>,
    /// The saved model calls of these steps.
    pub calls: Vec<StepCall>,
}

/// One saved model call of a turn: its time, its tokens and its route.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct StepCall {
    pub iteration_id: String,
    /// The position of its step.
    pub position: u64,
    pub finished_at: Option<i64>,
    pub llm_full_duration_ms: Option<i64>,
    pub output_tokens: Option<i64>,
    pub route: CallRoute,
}

/// The route that the user selected and the one that answered.
#[derive(Clone, Debug, Default, PartialEq, Serialize)]
pub struct CallRoute {
    pub llm_selected: Option<ModelRoute>,
    pub llm_actual: Option<ModelRoute>,
    pub is_llm_fallback: bool,
    /// What the router tried. Only the logs have it, which log maintenance deletes.
    pub llm_routing_trace: Option<Vec<Object>>,
}

/// A complete projection at one Activity revision.
#[derive(Clone, Debug)]
pub struct ActivityPage {
    pub after: i64,
    pub next_after: Option<i64>,
    pub revision: i64,
    pub projection: Value,
}

#[derive(Clone, Debug)]
pub struct ActivityQuery {
    pub after: i64,
    pub limit: usize,
    pub search: Option<String>,
}

#[derive(Clone, Debug)]
pub struct ArtifactBytes {
    pub media_type: String,
    pub bytes: Vec<u8>,
}

#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub enum SettingOwner {
    Global,
    Project(String),
    Session(String),
}

pub type Settings = BTreeMap<String, Value>;
pub type SettingChanges = BTreeMap<String, Option<Value>>;

macro_rules! store_methods {
    ($($method:ident($($key:ident: $arg:ty),*) -> $ret:ty;)*) => {
        $(fn $method(&self, $($key: $arg),*) -> StoreFuture<'_, $ret> {
            $(let _ = $key;)*
            Box::pin(async { Err(StoreError::Unavailable) })
        })*
    };
}

/// The host implements this port over one `vis_store::Store` on the store thread, so the
/// core never blocks on storage.
pub trait Store: Send + Sync {
    /// Look up session and root facts without transcript statistics.
    fn session_scope(&self, id: String) -> StoreFuture<'_, Option<SessionFacts>> {
        self.session_get(id)
    }

    /// Whether the session belongs to this member. A host reads only the owner for it.
    fn session_is_owned(&self, id: String, owner: String) -> StoreFuture<'_, bool> {
        let record = self.session_record(id);
        Box::pin(async move {
            let owned = |facts: SessionFacts| facts.session.owner_id == Some(owner);
            Ok(record.await?.is_some_and(owned))
        })
    }

    /// The row of a session that is only put away or listed, never opened. A host that
    /// refuses to open the folder of the session still answers, without the folder.
    fn session_record(&self, id: String) -> StoreFuture<'_, Option<SessionFacts>> {
        self.session_scope(id)
    }

    /// The project of a folder, only to find its sessions. It never opens the folder.
    fn project_id_by_root(
        &self,
        owner: Option<String>,
        root: String,
    ) -> StoreFuture<'_, Option<String>> {
        let project = self.project_by_root(owner, root);
        Box::pin(async move { Ok(project.await?.map(|project| project.id)) })
    }

    /// Read all descendants of the roots, before the core publishes a delete fence.
    fn session_delete_scope(&self, roots: Vec<String>) -> StoreFuture<'_, Vec<String>> {
        Box::pin(async move { Ok(roots) })
    }

    /// The subagents among these sessions, with the leader of each.
    fn team_members(&self, _sessions: Vec<String>) -> StoreFuture<'_, Vec<Agent>> {
        Box::pin(async { Ok(Vec::new()) })
    }

    store_methods! {
        secret_rows(session: String) -> Vec<crate::secrets::SecretRow>;
        secret_put(row: crate::secrets::SecretRow) -> ();
        secret_delete(session: Option<String>, name: String) -> bool;
        secret_maintain(now: i64) -> usize;
        secret_jail(session: String) -> bool;
        automations() -> Vec<AutomationRecord>;
        automation_get(id: String) -> Option<AutomationRecord>;
        automation_put(row: AutomationRecord) -> ();
        automation_delete(id: String) -> bool;
        automation_runs(filter: crate::automation::RunFilter) -> Vec<RunRecord>;
        automation_run(id: String) -> Option<RunRecord>;
        automation_claim(run: RunRecord) -> Option<RunRecord>;
        automation_update(run: Run, expected: RunStatus) -> bool;
        automation_callback_put(row: CallbackRecord) -> bool;
        automation_callback_due(now: u64, limit: i64) -> Vec<DueCallback>;
        automation_callback_update(row: CallbackRecord) -> bool;
        project_get(id: String) -> Option<Project>;
        project_by_root(owner: Option<String>, root: String) -> Option<Project>;
        project_list(owner: Option<String>, archive: Archive) -> Vec<Project>;
        project_ensure(owner: Option<String>, root: String, name: String) -> Project;
        project_create(input: NewProject) -> Project;
        project_patch(id: String, patch: ProjectPatch) -> Option<Project>;
        project_delete(id: String) -> ();
        project_members(id: String) -> Vec<String>;
        project_reorder(id: String, order: Vec<String>) -> usize;
        space_get(id: String) -> Option<Space>;
        space_list(owner: Option<String>, archive: Archive) -> Vec<Space>;
        space_create(owner: Option<String>, name: String, color: Option<String>) -> Space;
        space_patch(id: String, patch: SpacePatch) -> Option<Space>;
        space_members(id: String) -> Vec<String>;
        space_add_session(id: String, session: String) -> bool;
        space_remove_session(id: String, session: String) -> bool;
        space_delete(id: String, delete_sessions: bool) -> SpaceDeletion;
        session_get(id: String) -> Option<SessionFacts>;
        session_list(filter: SessionLookup) -> Vec<SessionFacts>;
        session_search(channel: Option<String>, query: String, scope: Option<Vec<String>>) -> BTreeMap<String, Value>;
        transcript_search(id: String, find: TranscriptFind, offset: usize, limit: usize) -> Option<Value>;
        session_usage(id: String) -> Option<Value>;
        session_turns(id: String) -> Vec<Turn>;
        session_turn(id: String, turn: String) -> Option<Turn>;
        turn_steps(id: String, turn: String) -> Option<Vec<Step>>;
        session_fork(id: String, through: Option<String>) -> ForkOutcome;
        session_create(input: NewSession) -> SessionCreation;
        session_pin_model(id: String, pin: ModelPin, account: Option<String>) -> ();
        session_patch(id: String, patch: SessionPatch) -> Option<SessionFacts>;
        session_change_root(id: String, root: String) -> Option<SessionFacts>;
        session_delete(id: String) -> Vec<String>;
        session_context(id: String) -> Option<Value>;
        session_mark_read(reader: String, id: String, seen: i64) -> Option<i64>;
        session_read_marks(reader: String) -> BTreeMap<String, i64>;
        session_seed_read_marks(reader: String, marks: BTreeMap<String, i64>) -> Vec<String>;
        transcript(id: String, query: TranscriptQuery) -> TranscriptPage;
        history(id: String, offset: i64, limit: i64, steps: bool) -> TranscriptPage;
        session_artifacts(id: String) -> Vec<Value>;
        activity_page(id: String, activity: String, query: ActivityQuery) -> Option<ActivityPage>;
        session_child_ids(id: String) -> Vec<String>;
        artifact_bytes(id: String, iteration: String, index: usize) -> Option<ArtifactBytes>;
        artifact_meta(id: String, iteration: String, index: usize) -> Option<Value>;
        turn_attachment_bytes(id: String, turn: String, attachment: String) -> Option<ArtifactBytes>;
        turn_attachments(id: String, turn: String, attachment: Option<String>, descriptors: bool) -> Option<Vec<Value>>;
        agent_task_number(id: String) -> i64;
        agent_get(id: String) -> Option<Agent>;
        agent_list(leader: String) -> Vec<Agent>;
        agent_spawned(parent: String, key: String) -> Option<SpawnedAgent>;
        team_clocks(leader: String) -> Vec<TeamClock>;
        agent_create(input: AgentCreate) -> SpawnedAgent;
        agent_patch(id: String, patch: AgentPatch) -> Option<Agent>;
        agent_resume(id: String, turns: u64, at: u64) -> Option<Agent>;
        agent_timeline(id: String, since: u64) -> Vec<AgentMoment>;
        agent_answer(id: String, after: u64) -> Option<Vec<Block>>;
        agent_checkpoint(id: String) -> Option<Value>;
        council_unavailable(id: u64, session: String) -> ();
        council_deliver_reply(session: String, id: u64) -> ();
        council_take_pings(session: String, space: String, turn: Option<String>, at: u64) -> Vec<CouncilPing>;
        council_get(id: u64) -> Option<CouncilEntry>;
        council_page(space: String, thread: Option<u64>, after: u64, limit: u64) -> Vec<CouncilEntry>;
        council_threads(space: String, after: u64, limit: u64) -> Vec<CouncilThread>;
        council_replay(session: String, key: String) -> Option<crate::council::Replay>;
        council_insert(input: crate::council::Publication) -> crate::council::Replay;
        settings_read(owner: SettingOwner) -> Settings;
        settings_write(owner: SettingOwner, expected: Settings, changes: SettingChanges) -> Settings;
    }

    /// The route and account (None: primary) of the session's last turn since its model pick.
    fn session_last_route(
        &self,
        _sid: String,
    ) -> StoreFuture<'_, Option<(ModelPin, Option<String>)>> {
        Box::pin(async { Ok(None) })
    }

    /// The person chose the session's model, as `vis_store` `session_pinned`.
    fn session_pinned(&self, _sid: String) -> StoreFuture<'_, bool> {
        Box::pin(async { Ok(false) })
    }

    /// Read the original answer for a retry, before any create-only work.
    fn session_create_replay(
        &self,
        _owner: Option<String>,
        _key: String,
    ) -> StoreFuture<'_, Option<SessionFacts>> {
        Box::pin(async { Ok(None) })
    }

    fn visualization(
        &self,
        _sid: String,
        _id: String,
        _save: Option<Value>,
    ) -> StoreFuture<'_, Value> {
        Box::pin(async { Err(StoreError::Unavailable) })
    }

    fn attachment_note_put(
        &self,
        _sid: String,
        _id: String,
        _title: Option<String>,
        _note: Option<String>,
    ) -> StoreFuture<'_, ()> {
        Box::pin(async { Err(StoreError::Unavailable) })
    }

    /// Read or write a scoped View snapshot and the full retained log.
    fn view_get(
        &self,
        _sid: Option<String>,
        _id: String,
    ) -> StoreFuture<'_, Option<crate::views::ViewRecord>> {
        Box::pin(async { Ok(None) })
    }
    fn view_list(&self, _sid: Option<String>) -> StoreFuture<'_, Vec<crate::views::ViewRecord>> {
        Box::pin(async { Ok(Vec::new()) })
    }
    fn view_put(&self, _row: crate::views::ViewRecord) -> StoreFuture<'_, ()> {
        Box::pin(async { Ok(()) })
    }

    /// The host releases any store resources associated with these leases.
    fn release_leases(&self, _ids: Vec<String>) -> BoxFuture<'_, ()> {
        Box::pin(async {})
    }
}

pub(crate) struct UnavailableStore;
impl Store for UnavailableStore {}
