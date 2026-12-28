//! Optional services supplied by slices that do not own HTTP admission.

use crate::{
    ApiError, Request, Response,
    events::Sources,
    ports::{BoxFuture, Inference, LiveReadiness},
    store::{ModelPin, NewSession, SessionFacts, Store, UnavailableStore},
};
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};
use std::{
    borrow::Cow,
    collections::{BTreeMap, BTreeSet},
    sync::Arc,
};

mod provider;
pub use provider::{
    NewProvider, ProviderOp, ProviderTarget, ResetAsk, SignInConfirm, SignInStep, ThinkingEdit,
    ThinkingSetting,
};
pub use vis_contract::shell::{ShellRange, ShellStart, ShellStream};
use vis_contract::{
    config::Sandbox,
    context::{MoreShells, Shell},
    event::Payload,
    foreign,
    gateway::GatewayMetrics,
    open::or_default,
    provider::AuthStatus,
    runtime::RuntimeDescriptor,
    sessions::{ModelPref, SessionRole},
    settings::{SettingScope, SettingsExtension},
    task::{
        SessionResource, SessionResourceEnd, SessionResourceStop, SessionResources, Task,
        TaskAcknowledgement, TaskCancel, TaskList, TaskLog, TaskStatus,
    },
    turns::{QueuePaused, Turn},
};

pub type ApiFuture<'a, T> = BoxFuture<'a, Result<T, ApiError>>;

/// A loaded session. The host does not release its events while this value lives, so a
/// reader keeps it until its subscription exists.
#[derive(Debug, Default)]
#[expect(dead_code, reason = "the host waits for the drop of this value")]
pub struct LoadedSession(Option<Box<dyn std::any::Any + Send + Sync>>);

impl LoadedSession {
    /// `hold` is the value that stops the host from releasing the session.
    pub fn new(hold: impl std::any::Any + Send + Sync) -> Self {
        Self(Some(Box::new(hold)))
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Probe {
    #[default]
    None,
    Changed,
    /// Ask the providers with no good check in the last minutes.
    Recent,
    All,
}

/// What the route order needs of a provider: a small part of its catalog row.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct RouteRow {
    pub provider: String,
    /// False only when a check found that nobody is signed in.
    pub is_usable: bool,
    /// The wanted models that the provider offers.
    pub models: Vec<String>,
}

impl RouteRow {
    /// The rows of a whole catalog snapshot, with the models that `wanted` names.
    pub fn from_snapshot(snapshot: &Value, wanted: &[ModelPref]) -> Vec<Self> {
        let Catalog { providers } = foreign::view(snapshot);
        let rows = providers.into_iter();
        rows.filter_map(|row| {
            let provider = row.id?;
            Some(Self {
                is_usable: AuthStatus::deserialize(&row.status)
                    .map_or(true, |status| status.is_usable()),
                models: wanted
                    .iter()
                    .filter(|pin| pin.provider == provider)
                    .filter(|pin| row.models.iter().any(|model| *model == pin.model))
                    .map(|pin| pin.model.clone())
                    .collect(),
                provider: provider.into_owned(),
            })
        })
        .collect()
    }
}

/// The part of a catalog snapshot that the gateway reads. The rest goes to the clients as it is.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(crate) struct Catalog<'a> {
    #[serde(borrow, deserialize_with = "foreign::rows")]
    pub(crate) providers: Vec<CatalogProvider<'a>>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
pub(crate) struct CatalogProvider<'a> {
    #[serde(borrow, deserialize_with = "foreign::word")]
    pub(crate) id: Option<Cow<'a, str>>,
    status: Value,
    #[serde(borrow, deserialize_with = "foreign::texts")]
    models: Vec<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "foreign::rows")]
    pub(crate) accounts: Vec<CatalogAccount<'a>>,
    #[serde(borrow, deserialize_with = "foreign::rows")]
    pub(crate) model_details: Vec<CatalogDetail<'a>>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
pub(crate) struct CatalogAccount<'a> {
    #[serde(borrow, deserialize_with = "foreign::word")]
    pub(crate) account: Option<Cow<'a, str>>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
pub(crate) struct CatalogDetail<'a> {
    #[serde(borrow, deserialize_with = "foreign::word")]
    pub(crate) name: Option<Cow<'a, str>>,
}

/// The router owns the model catalog and makes no live call for `Probe::None`.
pub trait Routing: Send + Sync {
    /// Refresh shared quota state without probing model catalogs.
    fn refresh_limits(&self) -> BoxFuture<'_, ()> {
        Box::pin(async {})
    }

    fn snapshot(&self, _probe: Probe) -> ApiFuture<'_, Value> {
        Box::pin(async { Ok(json!({"providers": []})) })
    }

    /// Read the catalog in a session project, or use the machine catalog.
    fn snapshot_scoped<'a>(&'a self, probe: Probe, _session: &'a str) -> ApiFuture<'a, Value> {
        self.snapshot(probe)
    }

    /// The providers of `snapshot_scoped` that `wanted` names, without the details that
    /// only a picker shows. Each open of a session asks for them.
    fn route_rows<'a>(
        &'a self,
        session: &'a str,
        wanted: &'a [ModelPref],
    ) -> ApiFuture<'a, Vec<RouteRow>> {
        Box::pin(async move {
            let snapshot = self.snapshot_scoped(Probe::None, session).await?;
            Ok(RouteRow::from_snapshot(&snapshot, wanted))
        })
    }

    /// Report whether a route can be tried now. Do not probe a provider.
    fn route_available(&self, _provider: &str) -> bool {
        true
    }

    /// Report whether one account of a provider is signed in and has quota now. Do not probe it.
    fn account_available(&self, _provider: &str, _account: &str) -> bool {
        true
    }

    /// The id of the account that a route without an account runs on.
    fn primary_account(&self, _provider: &str) -> Option<String> {
        None
    }

    /// Project providers of a session that cannot take a turn now (rule 6). Their health
    /// belongs to the session's project, so `route_available` does not see it.
    fn project_blocked<'a>(&'a self, _session: &'a str) -> ApiFuture<'a, BTreeSet<String>> {
        Box::pin(async { Ok(BTreeSet::new()) })
    }

    /// Suggest a fallback only while the preferred provider cannot take a turn.
    fn preview_fallback(&self, _configured: Option<&ModelPin>) -> Option<ModelPin> {
        None
    }

    fn validate_pin_scoped<'a>(
        &'a self,
        pin: ModelPin,
        _session: &'a str,
    ) -> ApiFuture<'a, ModelPin> {
        self.validate_pin(pin)
    }

    fn validate_pin(&self, pin: ModelPin) -> ApiFuture<'_, ModelPin> {
        Box::pin(async move {
            Err(ApiError::new(
                400,
                "unknown-provider",
                "Select a provider configured on this gateway.",
            )
            .extra("provider_id", pin.provider))
        })
    }

    fn default_model(&self) -> ApiFuture<'_, ModelPin> {
        Box::pin(async {
            Err(ApiError::new(
                503,
                "no-provider",
                "make-router requires at least one provider",
            ))
        })
    }
}

/// What the calls of a running block did until now.
#[derive(Clone, Debug, PartialEq)]
pub struct BlockActivity {
    /// The step and the block that run.
    pub position: u64,
    pub index: u64,
    pub activity: vis_contract::activity::Projection,
}

/// Running work, cursors and event delivery use one event hub.
pub trait Events: Send + Sync {
    fn hub(&self) -> &vis_events::Hub;
    fn metrics(&self) -> GatewayMetrics {
        GatewayMetrics {
            turn_concurrency_limit: crate::turns::DEFAULT_CONCURRENCY_LIMIT.into(),
            ..GatewayMetrics::default()
        }
    }
    fn sources(&self) -> Option<Arc<dyn Sources>> {
        None
    }
    fn release_leases(&self, ids: &[String]) {
        let sources = self.sources();
        for id in ids {
            self.hub().release_client(id);
            if let Some(sources) = &sources {
                sources.release_client(id);
            }
        }
    }
    /// Publish View events through the same sequencer as turn events.
    fn publish_view<'a>(
        &'a self,
        sid: Option<&'a str>,
        ts: u64,
        payload: Payload,
        durable: bool,
    ) -> ApiFuture<'a, ()> {
        Box::pin(async move {
            let hub = self.hub();
            let failed =
                |_| ApiError::new(500, "internal-error", "The event sequence is unavailable.");
            let Some(sid) = sid else {
                return hub.publish_fleet(None, ts, payload).map_err(failed);
            };
            let sent = hub.publish(sid, ts, payload, durable);
            sent.map(|_| ()).map_err(failed)
        })
    }
    /// New Activity of a running block. It reaches the step that the turn runs.
    fn block_activity<'a>(&'a self, _sid: &'a str, _change: BlockActivity) -> ApiFuture<'a, ()> {
        Box::pin(async { Ok(()) })
    }
    /// Load a session for a new reader. `None` means that it does not exist.
    fn load_session<'a>(&'a self, session: &'a str) -> ApiFuture<'a, Option<LoadedSession>> {
        Box::pin(async move { Ok(self.hub().head(session).map(|_| LoadedSession::default())) })
    }
    /// Prepare a session before the attach capture.
    fn load_attach<'a>(&'a self, session: &'a str) -> ApiFuture<'a, Option<LoadedSession>> {
        self.load_session(session)
    }
    /// Update the slow metadata for a generation after its capture is queued.
    fn load_attach_detail<'a>(&'a self, _session: &'a str) -> ApiFuture<'a, ()> {
        Box::pin(async { Ok(()) })
    }
    fn session_exists<'a>(&'a self, session: &'a str) -> ApiFuture<'a, bool> {
        Box::pin(async move { Ok(self.load_session(session).await?.is_some()) })
    }
    fn created(&self, _session: &SessionFacts) {}
    fn renamed<'a>(&'a self, _session: &'a str, _title: &'a str) -> BoxFuture<'a, ()> {
        Box::pin(async {})
    }
    /// An automatic title belongs to the project generation that produced it.
    fn renamed_at<'a>(
        &'a self,
        _session: &'a str,
        _title: &'a str,
        _project_epoch: u64,
    ) -> BoxFuture<'a, ()> {
        Box::pin(async {})
    }
    /// The replay floor for a new snapshot.
    fn cursor(&self, session: &str) -> i64 {
        i64::try_from(self.hub().cursor(session)).unwrap_or(i64::MAX)
    }
    fn working(&self, session: &str) -> bool {
        self.current_turn(session).is_some()
    }
    fn current_turn(&self, session: &str) -> Option<String> {
        self.hub().current_turn(session)
    }
    fn running_turn(&self, _session: &str, _turn: &str) -> Option<Turn> {
        None
    }
    fn awaiting_count(&self, _session: &str) -> usize {
        0
    }
    fn awaiting(&self, session: &str) -> bool {
        self.awaiting_count(session) != 0
    }
    fn queue_paused(&self, _session: &str) -> Option<QueuePaused> {
        None
    }
    fn running_client(&self, _session: &str) -> Option<String> {
        None
    }
    fn queued(&self, _session: &str) -> Vec<Turn> {
        Vec::new()
    }
    /// The store deletes these sessions next. A host reads here what `deleted` needs.
    fn deleting<'a>(&'a self, _sessions: &'a [String]) -> BoxFuture<'a, ()> {
        Box::pin(async {})
    }
    fn deleted<'a>(&'a self, sessions: &'a [String]) -> BoxFuture<'a, ()> {
        Box::pin(async move {
            for session in sessions {
                self.hub().forget(session);
            }
        })
    }
}

impl Events for vis_events::Hub {
    fn hub(&self) -> &vis_events::Hub {
        self
    }
}

/// What a reader of the session prompt asks for. Without a value the session decides.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct PromptOptions {
    pub runtime: Option<String>,
    pub audience: Option<SessionRole>,
    pub interactive: Option<bool>,
}

/// A rendered session prompt as JSON bytes, and the time in microseconds that
/// the host took to build it.
#[derive(Clone, Debug)]
pub struct PromptReply {
    pub json: Arc<[u8]>,
    pub micros: u64,
}

/// One page of the log files of a session, for `read_session(view="logs")`. Without `log`
/// the page lists the files. With `log` it is text of that file, and `offset` and `limit`
/// count bytes.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct LogQuery {
    pub log: Option<String>,
    pub offset: Option<u64>,
    pub limit: Option<u64>,
}

pub(crate) fn verified_blocks_unavailable() -> ApiError {
    ApiError::new(
        403,
        "permission-denied",
        "Verified block execution is unavailable.",
    )
}

/// What a log is, and what is known besides its text.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub enum HistoryLogKind {
    Routing(RoutingFailure),
    Shell(ShellEnd),
    /// The output of a block.
    #[default]
    Runtime,
}

/// A model that failed, and the one that took its place.
#[derive(Clone, Debug, Default, PartialEq, Eq, Serialize)]
pub struct RoutingFailure {
    pub kind: String,
    pub from_model: Option<String>,
    pub to_model: Option<String>,
    pub reason: Option<String>,
    pub error: Option<String>,
}

/// How a shell process ended. Without a field, nothing kept it.
#[derive(Clone, Debug, Default, PartialEq, Eq, Deserialize)]
#[serde(default)]
pub struct ShellEnd {
    #[serde(deserialize_with = "or_default")]
    pub state: Option<String>,
    #[serde(deserialize_with = "or_default")]
    pub exit: Option<i64>,
    /// It printed nothing, so it has no log.
    pub is_silent: bool,
}

/// One routing failure, runtime output or shell log of a turn, for `read_session`.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct HistoryLog {
    pub kind: HistoryLogKind,
    /// The address that `history_log_text` reads; empty for routing.
    pub name: String,
    /// The shell alias; empty otherwise.
    pub label: String,
    pub turn_id: String,
    /// The iteration by id, as routing knows it.
    pub iteration_id: Option<String>,
    /// The iteration by position, as an execution log knows it.
    pub step: Option<i64>,
    /// The block that wrote or started it.
    pub block: Option<i64>,
    pub bytes: u64,
    pub chars: u64,
    pub lines: u64,
    /// The first characters of the text.
    pub preview: String,
}

/// Runtime-independent hooks. The default does not bind or inspect guest code.
pub trait SessionHost: Send + Sync {
    /// The logs of the turns `turns` of a session. The host reads files, never the store.
    fn history_logs(
        &self,
        _session: String,
        _turns: Vec<String>,
    ) -> ApiFuture<'_, Vec<HistoryLog>> {
        Box::pin(async { Ok(Vec::new()) })
    }

    /// The whole text of one log from `history_logs`, or None when it is gone.
    fn history_log_text(&self, _session: String, _name: String) -> ApiFuture<'_, Option<String>> {
        Box::pin(async { Ok(None) })
    }

    /// Read the log files of a session. The host reads files, never the store.
    fn session_logs(&self, _session: String, _query: LogQuery) -> ApiFuture<'_, Value> {
        Box::pin(async {
            Err(ApiError::new(
                503,
                "logs-unavailable",
                "This gateway keeps no log files.",
            ))
        })
    }

    fn runtimes(&self) -> ApiFuture<'_, Vec<RuntimeDescriptor>> {
        Box::pin(async { Ok(Vec::new()) })
    }

    /// Run one block in the approved session guest without calling a model.
    /// `activation` is the block's activation; the caller holds it while the block runs.
    fn run_block(
        &self,
        _session: SessionFacts,
        _activation: String,
        _code: String,
    ) -> ApiFuture<'_, (String, bool)> {
        Box::pin(async {
            Err(ApiError::new(
                503,
                "runtime-unavailable",
                "Select an available session runtime.",
            ))
        })
    }

    /// Only a confined, isolated executor with scoped callbacks may opt in.
    fn supports_verified_blocks(&self) -> bool {
        false
    }

    /// Verified blocks need a host that preserves the authority through native callbacks.
    /// A host without this support must not fall back to the single-user executor.
    fn run_verified_block(
        &self,
        _authority: crate::VerifiedBlock,
        _session: SessionFacts,
        _code: String,
    ) -> ApiFuture<'_, (String, bool)> {
        Box::pin(async { Err(verified_blocks_unavailable()) })
    }

    fn canonical_root(&self, root: String) -> ApiFuture<'_, String> {
        Box::pin(async { Ok(root) })
    }

    /// Refuse an explicit root that is not a directory on this host.
    fn session_root(&self, root: String) -> ApiFuture<'_, String> {
        self.canonical_root(root)
    }

    /// Build the prompt inputs of a new session in the background.
    /// Never fail and never delay the caller.
    fn warm_prompt(&self, _session: &SessionFacts) {}

    fn prepare(&self, session: NewSession) -> ApiFuture<'_, NewSession> {
        Box::pin(async { Ok(session) })
    }

    /// The session prompt as JSON bytes.
    fn prompt(
        &self,
        _facts: SessionFacts,
        _opts: PromptOptions,
    ) -> ApiFuture<'_, Option<PromptReply>> {
        Box::pin(async {
            Err(ApiError::new(
                503,
                "runtime-unavailable",
                "Select an available session runtime.",
            ))
        })
    }

    fn preview_setting(&self, id: String, _slot: String, _value: String) -> ApiFuture<'_, bool> {
        Box::pin(async move {
            Err(
                ApiError::new(404, "unknown-setting", "This setting has no preview")
                    .extra("id", id),
            )
        })
    }

    /// Read local branches.
    /// Resolve a new directory relative to the old root, without changing the saved session.
    fn resolve_root(&self, _current: Option<String>, _path: String) -> ApiFuture<'_, String> {
        Box::pin(async {
            Err(ApiError::new(
                503,
                "root-unavailable",
                "Session root is unavailable.",
            ))
        })
    }

    /// Load the Companion standalone transcript template, when installed.
    fn transcript_template(&self) -> ApiFuture<'_, Option<String>> {
        Box::pin(async { Ok(None) })
    }

    fn release_session(&self, _id: String) -> BoxFuture<'_, ()> {
        Box::pin(async {})
    }

    /// Live session resources for `/metrics`, such as extension workers.
    fn extension_counts(&self) -> ExtensionCounts {
        ExtensionCounts::default()
    }

    fn release_leases(&self, _ids: Vec<String>) -> BoxFuture<'_, ()> {
        Box::pin(async {})
    }
}

/// What the host keeps for its extensions and sessions.
#[derive(Clone, Copy, Debug, Default)]
pub struct ExtensionCounts {
    /// Guests without a turn that stay for the next one.
    pub kept_guests: usize,
    pub scopes: usize,
    pub workers: usize,
    pub processes: usize,
}

#[derive(Clone, Debug, PartialEq)]
pub enum ShellCall {
    Start(ShellStart),
    List,
    Read {
        id: String,
        wait_ms: u64,
    },
    Output {
        id: String,
        range: ShellRange,
    },
    Input {
        id: String,
        text: String,
        is_enter: bool,
        is_last: bool,
    },
    Stop {
        id: String,
    },
}

const SHELL_ARGUMENTS: &str = "Check the SDK request arguments.";

fn shell_arguments() -> ApiError {
    ApiError::new(400, "invalid-request", SHELL_ARGUMENTS).public(SHELL_ARGUMENTS)
}

impl ShellCall {
    /// Read one Shell route below `/v1/sessions/<sid>/`. HTTP, native workers and
    /// loose extensions all parse Shell calls here.
    pub fn route(
        method: &str,
        tail: &str,
        query: impl Fn(&str) -> Option<String>,
        body: impl FnOnce() -> Result<Value, ApiError>,
    ) -> Result<Self, ApiError> {
        let parts: Vec<&str> = tail.split('/').collect();
        match (method.to_ascii_uppercase().as_str(), parts.as_slice()) {
            ("POST", ["shell" | "bash"]) => Self::start(body()?),
            ("GET", ["shell" | "bash"]) => Ok(Self::List),
            ("GET", ["shell" | "bash", id]) => {
                Ok(Self::read((*id).into(), query("wait_ms").as_deref()))
            }
            ("GET", ["shell" | "bash", id, "output"]) => Self::output((*id).into(), query),
            ("POST", ["shell" | "bash", id, "input"]) => {
                Self::input((*id).into(), &body()?).ok_or_else(shell_arguments)
            }
            ("POST", ["shell" | "bash", id, "stop"]) => Self::stop((*id).into(), &body()?),
            _ => {
                let message = "This Shell operation is not available.";
                Err(ApiError::new(405, "forbidden-route", message).public(message))
            }
        }
    }

    /// The value of `name` in a raw `a=1&b=2` query.
    #[must_use]
    pub fn query(raw: &str, name: &str) -> Option<String> {
        raw.split('&')
            .filter_map(|pair| pair.split_once('='))
            .find_map(|(key, value)| (key == name).then(|| value.to_owned()))
    }

    /// The body that starts a Shell process.
    pub fn start(body: Value) -> Result<Self, ApiError> {
        serde_json::from_value::<ShellStart>(body)
            .ok()
            .filter(ShellStart::is_valid)
            .map(Self::Start)
            .ok_or_else(shell_arguments)
    }

    /// A missing or unreadable `wait_ms` reads without waiting.
    #[must_use]
    pub fn read(id: String, wait_ms: Option<&str>) -> Self {
        Self::Read {
            id,
            wait_ms: wait_ms.and_then(|raw| raw.trim().parse().ok()).unwrap_or(0),
        }
    }

    /// The part of a stream from the query: `stream`, `offset` and `limit`.
    pub fn output(id: String, query: impl Fn(&str) -> Option<String>) -> Result<Self, ApiError> {
        let number = |name| {
            let raw = query(name);
            raw.map(|raw| raw.trim().parse::<u64>().map_err(|_| shell_arguments()))
                .transpose()
        };
        let stream = query("stream")
            .and_then(|name| ShellStream::from_wire(&name))
            .ok_or_else(shell_arguments)?;
        let range = ShellRange {
            stream,
            offset: number("offset")?,
            limit: number("limit")?,
        };
        Ok(Self::Output { id, range })
    }

    /// Stop takes an empty object body.
    pub fn stop(id: String, body: &Value) -> Result<Self, ApiError> {
        if body.as_object().is_some_and(serde_json::Map::is_empty) {
            Ok(Self::Stop { id })
        } else {
            Err(shell_arguments())
        }
    }

    /// Parse SDK shell input, shared by HTTP and extension bridges.
    #[must_use]
    pub fn input(id: String, body: &Value) -> Option<Self> {
        let fields = body.as_object()?;
        let flag = |name, default| fields.get(name).map_or(Some(default), Value::as_bool);
        if fields
            .keys()
            .any(|key| !matches!(key.as_str(), "text" | "is_enter" | "is_last"))
        {
            return None;
        }
        Some(Self::Input {
            id,
            text: fields.get("text")?.as_str()?.into(),
            is_enter: flag("is_enter", true)?,
            is_last: flag("is_last", false)?,
        })
    }
}

#[derive(Clone, Debug, PartialEq)]
pub enum WorkCall {
    Resources,
    ResourceLogs(String),
    ResourceStop(String),
    Tasks,
    Task {
        id: String,
        include_record: bool,
    },
    TaskCancel(String),
    /// Stop shells when their subagent finishes.
    OwnerEnded,
    /// Stop these tasks: the call that waited for them has ended.
    WaiterEnded(Vec<String>),
    TaskLog(String),
    TaskAcknowledge(String),
}

/// The answer to a [`WorkCall`], and the body of its route.
#[derive(Clone, Debug, PartialEq, serde::Serialize)]
#[serde(untagged)]
pub enum WorkAnswer {
    Resources(SessionResources),
    ResourceStop(SessionResourceStop),
    Tasks(TaskList),
    Task(Box<TaskStatus>),
    Cancel(TaskCancel),
    Acknowledged(TaskAcknowledgement),
    Log(TaskLog),
    /// The answer to `OwnerEnded` and `WaiterEnded`. No route gives it.
    Ended,
}

impl WorkAnswer {
    pub const fn tasks(tasks: Vec<Task>) -> Self {
        Self::Tasks(TaskList { tasks })
    }

    pub const fn resources(resources: Vec<SessionResource>) -> Self {
        Self::Resources(SessionResources { resources })
    }

    pub const fn log(lines: Option<Vec<String>>) -> Self {
        Self::Log(TaskLog { lines })
    }

    /// The tasks of a list. Empty for each other answer.
    pub fn into_tasks(self) -> Vec<Task> {
        if let Self::Tasks(list) = self {
            list.tasks
        } else {
            Vec::new()
        }
    }

    /// The rows of a resource list. Empty for each other answer.
    pub fn into_resources(self) -> Vec<SessionResource> {
        if let Self::Resources(list) = self {
            list.resources
        } else {
            Vec::new()
        }
    }
}

impl WorkCall {
    /// A valid session with no live task or resource owner.
    pub fn offline(self) -> Result<WorkAnswer, ApiError> {
        match self {
            Self::Resources => Ok(WorkAnswer::resources(Vec::new())),
            Self::ResourceLogs(_) => Ok(WorkAnswer::log(None)),
            Self::ResourceStop(id) => Ok(WorkAnswer::ResourceStop(SessionResourceStop {
                id: Some(id),
                message: Some("No such resource in this session.".into()),
                ..SessionResourceStop::new(SessionResourceEnd::Unknown)
            })),
            Self::Tasks => Ok(WorkAnswer::tasks(Vec::new())),
            Self::OwnerEnded | Self::WaiterEnded(_) => Ok(WorkAnswer::Ended),
            Self::Task { .. }
            | Self::TaskCancel(_)
            | Self::TaskLog(_)
            | Self::TaskAcknowledge(_) => Err(ApiError::new(404, "task-not-found", "unknown Task")),
        }
    }
}

/// The host verifies the named SDK lease and session before dispatch. A
/// gateway bearer token alone does not grant use of the SDK shell.
/// An installed extension that asks for an SDK Shell process in its bound session.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct ExtensionShell {
    pub name: String,
    /// Declared read grants, after `~` expansion.
    pub read: Vec<String>,
    /// Declared read-write grants, after `~` expansion.
    pub read_write: Vec<String>,
    /// The worker's own scratch directory.
    pub scratch: String,
}

/// The running tasks that the model sees: the newest by ID, and a count of the others.
#[derive(Clone, Debug, Default, Eq, PartialEq, Serialize)]
pub struct Shells {
    pub rows: BTreeMap<String, Shell>,
    pub more: Option<MoreShells>,
}

/// A shell boundary that has not yet been sent to the model.
#[derive(Clone, Debug, Default)]
pub struct ShellUpdate {
    pub had_running: bool,
    pub shells: Shells,
    /// The exit code of each task that ended. A task that a signal stopped has none.
    pub finished: BTreeMap<String, Option<i32>>,
}

/// Encode once on the sampling worker, not once per HTTP client.
#[derive(Clone, Debug)]
pub struct ResourceReport {
    json: Arc<[u8]>,
    gzip: Option<Arc<[u8]>>,
}

impl ResourceReport {
    pub fn new(value: &Value) -> Self {
        let json = vis_codec::wire::canonical_json_str(value).into_bytes();
        let gzip =
            (json.len() >= crate::coding::MIN_COMPRESS).then(|| crate::coding::gzip(&json).into());
        Self {
            json: json.into(),
            gzip,
        }
    }

    pub fn unavailable() -> Self {
        Self::new(
            &json!({"partial":true,"processes":[],"host_memory_bytes":null,"host_used_bytes":null,"host_cpu_count":null,"host_cpu_percent":null,"host_swap_bytes":null,"host_swap_used_bytes":null,
            "gateway":{"pid":null,"cpu_percent":null,"rss_bytes":null},
            "other":{"cpu_percent":null,"rss_bytes":null}}),
        )
    }

    pub(crate) fn response(&self, request: &Request) -> Response {
        let compressed = self
            .gzip
            .as_ref()
            .filter(|_| crate::coding::request_accepts_gzip(request));
        let mut response = Response::bytes(
            200,
            "application/json",
            compressed.unwrap_or(&self.json).to_vec(),
        );
        if compressed.is_some() {
            response.headers.insert("content-encoding", "gzip");
        }
        response.headers.insert("cache-control", "no-store");
        response
    }
}

pub trait ShellHost: Send + Sync {
    fn processes(&self) -> ApiFuture<'_, ResourceReport> {
        Box::pin(async { Ok(ResourceReport::unavailable()) })
    }

    fn sample_shells<'a>(&'a self, _session: &'a str) -> BoxFuture<'a, ()> {
        Box::pin(async {})
    }

    fn shell_update(&self, _session: &str) -> ShellUpdate {
        ShellUpdate::default()
    }

    fn shell_sent(&self, _session: &str, _update: &ShellUpdate) {}

    /// Ready after the next end of a process of any session. It counts from this call,
    /// not from the first poll. A host that cannot tell is never ready.
    fn next_shell_end(&self) -> BoxFuture<'static, ()> {
        Box::pin(std::future::pending())
    }

    /// Run a Shell call for an installed extension under the session jail and its grants.
    fn extension_shell<'a>(
        &'a self,
        _session: String,
        _caller: ExtensionShell,
        _call: ShellCall,
    ) -> ApiFuture<'a, Value> {
        Box::pin(async {
            let message = "The Shell jail is unavailable.";
            Err(ApiError::new(503, "shell-unavailable", message).public(message))
        })
    }

    /// Person-facing work, after the route authorizes the gateway request.
    fn work<'a>(&'a self, _session: String, call: WorkCall) -> ApiFuture<'a, WorkAnswer> {
        Box::pin(async move { call.offline() })
    }

    fn shell<'a>(
        &'a self,
        _request: &'a Request,
        _session: String,
        _call: ShellCall,
    ) -> ApiFuture<'a, Value> {
        Box::pin(async {
            let message = "A live named SDK client lease is required";
            Err(ApiError::new(403, "permission-denied", message).public(message))
        })
    }
}

#[derive(Clone, Debug, PartialEq)]
pub enum FileCall {
    Browse {
        path: Option<String>,
    },
    CreateFolder {
        path: String,
        name: String,
    },
    Preview {
        path: String,
        line: u64,
    },
    Content,
    /// Open a file in an opener of the gateway host. `None` uses `VIS_FILE_EDITOR`.
    Open {
        path: String,
        editor: Option<String>,
        line: Option<u64>,
    },
    /// The openers installed on the gateway host.
    Openers,
    Suggest {
        folder: Option<String>,
        hidden: bool,
        query: String,
        limit: usize,
        now_ms: u64,
    },
    Sdk(FileAction),
}

#[derive(Clone, Debug, PartialEq)]
pub enum FileAction {
    Read {
        path: String,
        encoding: Option<String>,
    },
    Write {
        path: String,
        data: String,
        base64: bool,
        append: bool,
    },
    List(String),
    Stat(String),
    Exists(String),
    Mkdir(String),
    Remove(String),
    Copy {
        from: String,
        to: String,
    },
    Move {
        from: String,
        to: String,
    },
}

/// The host admits SDK callers, then checks the session and policy. The
/// browser routes use the gateway credential, not an SDK write grant.
/// One already scoped file request. A reference can name any allowed regular
/// file; a preview link can serve only a file with a recognized audio or video header.
#[derive(Clone, Debug)]
pub enum FileContent {
    Preview {
        path: String,
    },
    Reference {
        path: String,
        media_type: String,
        filename: Option<String>,
    },
}

pub trait FileHost: Send + Sync {
    /// Check that the session may read the referenced file. Do not retain the grant.
    fn check_reference<'a>(
        &'a self,
        _request: &'a Request,
        _session: String,
        _path: String,
    ) -> ApiFuture<'a, ()> {
        Box::pin(async { Err(files_unavailable()) })
    }

    /// Check the current grant and open the file, with Range support.
    fn content<'a>(
        &'a self,
        _request: &'a Request,
        _session: String,
        _call: FileContent,
    ) -> ApiFuture<'a, Response> {
        Box::pin(async { Err(files_unavailable()) })
    }

    fn files<'a>(
        &'a self,
        _request: &'a Request,
        _session: Option<String>,
        _call: FileCall,
    ) -> ApiFuture<'a, Value> {
        Box::pin(async { Err(files_unavailable()) })
    }

    /// Start the file index of the session root in the background.
    /// Never fail and never delay the caller.
    fn prewarm(&self, _session: String) -> BoxFuture<'_, ()> {
        Box::pin(async {})
    }
}

fn files_unavailable() -> ApiError {
    ApiError::new(
        503,
        "files-unavailable",
        "The file service is not available.",
    )
}

/// The host owns provider HTTP, OAuth state, persistent picks and the SDK vault.
pub trait ProviderRoutes: Send + Sync {
    fn provider(&self, _op: ProviderOp, _target: ProviderTarget) -> ApiFuture<'_, Value> {
        unavailable_provider_route()
    }

    fn session_default(&self, _session: &SessionFacts) -> ApiFuture<'_, Option<ModelPin>> {
        Box::pin(async { Ok(None) })
    }

    /// Pin the session to the model that the person chose. `None` goes back to Auto.
    fn session_pin(&self, _id: String, _pin: Option<ModelPref>) -> ApiFuture<'_, ()> {
        unavailable_provider_route()
    }

    fn reveal_secret(&self, _handle: String) -> ApiFuture<'_, Option<String>> {
        Box::pin(async { Ok(None) })
    }

    fn forget_secret(&self, _handle: String) -> ApiFuture<'_, bool> {
        Box::pin(async { Ok(false) })
    }
}

fn unavailable_provider_route<T>() -> ApiFuture<'static, T> {
    Box::pin(async {
        Err(ApiError::new(
            503,
            "provider-unavailable",
            "No provider host is available.",
        ))
    })
}

#[derive(Clone, Debug)]
pub struct LiveStart {
    pub session: String,
    pub body: Value,
    pub origin: Option<String>,
    pub readiness: LiveReadiness,
}

#[derive(Clone)]
pub struct VoiceTicket {
    pub session: String,
    pub voice: String,
    pub origin: Option<String>,
    pub ticket: String,
}

impl std::fmt::Debug for VoiceTicket {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("VoiceTicket")
            .field("session", &self.session)
            .field("voice", &self.voice)
            .finish_non_exhaustive()
    }
}

/// A request-scoped host adapter pairs a successful ticket claim with the
/// socket upgrade when it gets HTTP 101. Never upgrade on claim alone.
pub trait VoiceMedia: Send + Sync {
    fn start(&self, request: LiveStart) -> ApiFuture<'_, vis_contract::voice::VoiceLiveStart>;
    fn snapshot(
        &self,
        session: String,
        voice: String,
    ) -> ApiFuture<'_, Option<vis_contract::voice::VoiceSnapshot>>;
    fn close(&self, session: String, voice: String) -> ApiFuture<'_, bool>;
    fn claim(&self, ticket: VoiceTicket) -> ApiFuture<'_, bool>;
}

/// Configuration file paths and the host that owns them.
#[derive(Clone)]
pub struct Configuration {
    pub files: Arc<dyn vis_config::ConfigFiles>,
    pub paths: vis_config::ConfigPaths,
    pub settings: Arc<dyn SettingHost>,
}

impl Configuration {
    /// The value of a built-in machine setting, or its default. `None` when the
    /// configuration cannot be read. The store does not have these settings.
    pub async fn machine_setting(&self, id: &str) -> Option<Value> {
        let paths = vis_config::ConfigPaths {
            home: self.paths.home.clone(),
            root: None,
        };
        let config = vis_config::Config::read(self.files.clone(), paths, Default::default());
        vis_config::settings::global_value(&config.await.ok()?, id)
    }
}

impl std::fmt::Debug for Configuration {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Configuration")
            .field("paths", &self.paths)
            .finish_non_exhaustive()
    }
}

/// Coordinates of a scoped settings read or write.
#[derive(Clone, Copy, Debug)]
pub struct SettingTarget<'a> {
    pub root: Option<&'a str>,
    pub scope: SettingScope,
    pub id: Option<&'a str>,
    pub sources: vis_config::ConfigSources,
}

/// The host can load settings and their external values in one pass.
#[derive(Clone, Debug, Default)]
pub struct HostSettings {
    pub specs: Vec<vis_config::SettingSpec>,
    pub external: vis_config::settings::Values,
    pub change_hooks: BTreeSet<String>,
    /// Standalone skill switch IDs and their installation names.
    pub skill_sources: BTreeMap<String, String>,
    /// Extension states that own settings in this scope.
    pub sections: Vec<SettingsExtension>,
}

/// Additional settings come from the extensions that the host loads.
pub trait SettingHost: Send + Sync {
    fn catalog<'a>(&'a self, _target: SettingTarget<'a>) -> ApiFuture<'a, HostSettings> {
        Box::pin(async { Ok(HostSettings::default()) })
    }
    fn write_external<'a>(
        &'a self,
        _target: SettingTarget<'a>,
        _spec: &'a vis_config::SettingSpec,
        _value: Option<Value>,
    ) -> ApiFuture<'a, ()> {
        Box::pin(async {
            Err(ApiError::new(
                503,
                "setting-unavailable",
                "The setting owner is not available",
            ))
        })
    }
    fn check_value<'a>(&'a self, _id: &'a str, _value: &'a Value) -> ApiFuture<'a, ()> {
        Box::pin(async { Ok(()) })
    }
    fn changed<'a>(
        &'a self,
        _target: SettingTarget<'a>,
        _spec: &'a vis_config::SettingSpec,
        _old: &'a Value,
        _new: &'a Value,
    ) -> ApiFuture<'a, ()> {
        Box::pin(async { Ok(()) })
    }
    fn check_access<'a>(
        &'a self,
        _root: &'a str,
        host: &'a Sandbox,
        desired: &'a Sandbox,
    ) -> ApiFuture<'a, ()> {
        Box::pin(async move {
            // Without a canonical path adapter, refuse a changed project grant.
            if host == desired {
                return Ok(());
            }
            Err(ApiError::new(
                400,
                "settings/host-policy",
                "Project access settings cannot expand the host policy; change the global policy first",
            ))
        })
    }
    fn reload_extensions(&self, _root: Option<String>) -> ApiFuture<'_, Value> {
        Box::pin(async {
            Err(ApiError::new(
                501,
                "not-implemented",
                "route is not implemented",
            ))
        })
    }
}

#[derive(Debug, Default)]
pub struct NoSettingHost;
impl SettingHost for NoSettingHost {}

impl Default for Configuration {
    fn default() -> Self {
        Self {
            files: Arc::new(vis_config::MemoryConfigFiles::default()),
            paths: vis_config::ConfigPaths {
                home: "/.vis".into(),
                root: None,
            },
            settings: Arc::new(NoSettingHost),
        }
    }
}

pub struct Services {
    pub configuration: Configuration,
    pub store: Arc<dyn Store>,
    pub routing: Arc<dyn Routing>,
    pub providers: Arc<dyn ProviderRoutes>,
    pub events: Arc<dyn Events>,
    pub sessions: Arc<dyn SessionHost>,
    pub shell: Arc<dyn ShellHost>,
    pub files: Arc<dyn FileHost>,
    pub turns: Arc<dyn crate::turns::Turns>,
    pub inference: Option<Arc<dyn Inference>>,
    pub voice_media: Option<Arc<dyn VoiceMedia>>,
    pub views: Arc<dyn crate::views::ViewHost>,
    pub devices: Option<Arc<dyn crate::devices::Devices>>,
    pub automation_io: Option<Arc<dyn crate::automation::AutomationIo>>,
    pub mcp: Arc<crate::mcp::Registry>,
    pub extensions: Arc<dyn crate::extensions::Host>,
    pub client_extensions: Arc<crate::extensions::client::Registry>,
    pub site: Option<Arc<dyn SiteHost>>,
    pub snapshots: Option<Arc<dyn Snapshots>>,
    pub audit: Arc<dyn PromptAuditStore>,
    pub review: Option<Arc<dyn ReviewHost>>,
}

pub trait ReviewHost: Send + Sync {
    fn review<'a>(
        &'a self,
        gateway: &'a crate::Gateway,
        facts: SessionFacts,
        request: Value,
    ) -> ApiFuture<'a, Value>;
}

impl Default for Services {
    fn default() -> Self {
        struct Offline;
        impl Routing for Offline {}
        impl ProviderRoutes for Offline {}
        impl SessionHost for Offline {}
        impl ShellHost for Offline {}
        impl FileHost for Offline {}
        impl crate::turns::Turns for Offline {}
        impl PromptAuditStore for Offline {}
        Self {
            configuration: Configuration::default(),
            store: Arc::new(UnavailableStore),
            routing: Arc::new(Offline),
            providers: Arc::new(Offline),
            events: Arc::new(vis_events::Hub::default()),
            sessions: Arc::new(Offline),
            shell: Arc::new(Offline),
            files: Arc::new(Offline),
            turns: Arc::new(Offline),
            inference: None,
            voice_media: None,
            views: Arc::new(crate::views::Offline),
            devices: None,
            automation_io: None,
            mcp: Arc::default(),
            extensions: Arc::new(crate::extensions::Offline),
            client_extensions: Arc::default(),
            site: None,
            snapshots: None,
            audit: Arc::new(Offline),
            review: None,
        }
    }
}

impl std::fmt::Debug for Services {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Services { .. }")
    }
}

/// The prompt audit ledger of a session root: `.vis/prompt-audit`.
#[derive(Clone, Debug, Default)]
pub struct AuditLedger {
    /// The text of `baseline.json`.
    pub baseline: Option<String>,
    /// The text of `decisions.jsonl`.
    pub decisions: Option<String>,
}

/// One write of the prompt audit ledger.
#[derive(Clone, Debug)]
pub enum AuditWrite {
    /// Append one decision row to `decisions.jsonl`.
    Decision(Value),
    /// Replace `baseline.json`.
    Baseline(Value),
}

/// The host reads and writes the ledger files. The core keeps no files.
pub trait PromptAuditStore: Send + Sync {
    fn audit_read(&self, _session: SessionFacts) -> ApiFuture<'_, AuditLedger> {
        Box::pin(async { Ok(AuditLedger::default()) })
    }

    fn audit_write(&self, _session: SessionFacts, _write: AuditWrite) -> ApiFuture<'_, ()> {
        Box::pin(async {
            Err(ApiError::new(
                503,
                "audit-unavailable",
                "This gateway keeps no prompt audit ledger.",
            ))
        })
    }
}

/// Installed site files are supplied by the host. A missing file falls through.
pub trait SiteHost: Send + Sync {
    fn doc(&self, _relative: String) -> ApiFuture<'_, Option<Vec<u8>>> {
        Box::pin(async { Ok(None) })
    }

    fn brand(&self, _replace: Option<Option<Value>>) -> ApiFuture<'_, Value> {
        Box::pin(async { Ok(json!({})) })
    }
}

#[derive(Clone, Debug, Default)]
pub struct SnapshotImport {
    pub root: Option<String>,
    pub space_id: Option<String>,
    pub key: Option<String>,
}

/// Snapshot store operations run on the host. Imports must publish atomically.
pub trait Snapshots: Send + Sync {
    fn trajectory(
        &self,
        _id: String,
        _limit: usize,
        _version: String,
        _gateway_token: String,
    ) -> ApiFuture<'_, Option<Value>> {
        Box::pin(async {
            Err(ApiError::new(
                503,
                "store-unavailable",
                "Session export is not available.",
            ))
        })
    }

    fn export(
        &self,
        id: String,
        limit: usize,
        version: String,
        gateway_token: String,
    ) -> ApiFuture<'_, Option<Vec<u8>>>;
    fn import(
        &self,
        bytes: Vec<u8>,
        limit: usize,
        options: SnapshotImport,
    ) -> ApiFuture<'_, (SessionFacts, bool)>;
}
