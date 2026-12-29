//! Managed work uses the same turn and Council ports as other sessions.

use crate::{
    ApiError, Gateway,
    council::{self, Message, Ping, Purpose, ReadAnswer, ReadKind},
    services::{ApiFuture, RouteRow},
    signal::Signal,
    store::{ModelPin, SessionFacts},
    turns::{Call, Operation, Query},
    views::Sent,
};
use serde::{Deserialize, Serialize, de::DeserializeOwned};
use serde_json::{Map, Value};
use std::{
    borrow::Cow,
    collections::{BTreeMap, BTreeSet},
    fmt,
    future::Future,
    sync::{
        Arc, LazyLock, OnceLock,
        atomic::{AtomicI64, Ordering},
    },
};
use vis_codec::lock::Lock;
use vis_codec::{etag::sha256_hex, wire::canonical_json_str};
use vis_contract::{
    MAX_ACTIVE_CHILDREN,
    activity::State,
    agents::{
        Agent, AgentCancelled, AgentCreate, AgentMoment, AgentMomentKind, AgentOutcome, AgentPatch,
        AgentRecord, AgentRecordError, AgentRecordErrorCode, AgentRecordStatus, AgentRole,
        AgentStatus, AgentTimeline, SpawnedAgent, SubagentTask, TeamChange, TeamClock, TeamCounts,
        TeamUpdate,
    },
    content::Block,
    council::{
        CouncilEntry, CouncilPing, CouncilReadiness, CouncilRequest, CouncilWatchTask,
        CouncilWatchTaskKind,
    },
    event::{Payload, StepTextField, TaskChanged},
    foreign,
    ids::{AgentRef, SessionId, TurnId},
    nullable::Nullable,
    refs::Ref,
    sessions::{ModelPref, TurnRoute},
    steps::StepStatus,
    task::{Task, TaskKind, TaskOrigin, TaskState, TaskStatus},
};

/// The exact model input is supplied by the current turn owner, not the client.
#[derive(Clone, Debug)]
pub struct ParentContext {
    pub turn_id: String,
    pub activation_id: String,
    pub route: Option<ModelPin>,
    pub checkpoint: Option<ParentCheckpoint>,
}

/// Writes the JSON text of the parent context. The host can keep the exact sent input without
/// writing it on each call.
#[derive(Clone)]
pub struct ParentCheckpoint(Arc<dyn Fn() -> Option<String> + Send + Sync>);

impl ParentCheckpoint {
    pub fn defer(project: impl Fn() -> Option<String> + Send + Sync + 'static) -> Self {
        Self(Arc::new(project))
    }

    fn project(&self) -> Option<String> {
        (self.0)()
    }
}

impl fmt::Debug for ParentCheckpoint {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("ParentCheckpoint(..)")
    }
}

#[derive(Clone, Debug)]
struct OpenRequest {
    parent: String,
    entry: u64,
    sequence: i64,
    question: String,
}

#[derive(Clone, Debug)]
struct Attempt {
    owner: String,
    child: String,
    started_at: i64,
    ended_at: Option<i64>,
    record: Option<AgentRecord>,
    detached: bool,
}

/// How a watch ended.
#[derive(Clone, Debug, PartialEq)]
enum Ready {
    Cancelled,
    Batch(CouncilReadiness),
}

#[derive(Clone, Debug)]
struct Watch {
    since: i64,
    ready: Option<Ready>,
    /// Council pings to the owner also end the watch.
    council: bool,
    /// The owner had open children, so the end of the last one ends the watch.
    children: bool,
}

#[derive(Debug, Default)]
struct ChildProgress {
    leader: String,
    /// `None` until the leader got the full row of this child.
    team: Option<TeamCounts>,
    note: Option<String>,
    activity: Option<String>,
    /// The prose that streams now. It becomes the note when it is complete.
    prose: String,
    last_full: u64,
}

#[derive(Debug, Default)]
pub struct Team {
    progress: Lock<BTreeMap<String, ChildProgress>>,
    epoch: OnceLock<String>,
    sequence: AtomicI64,
    requests: Lock<BTreeMap<String, OpenRequest>>,
    watches: Lock<BTreeMap<(String, String), Watch>>,
    stopping: Lock<BTreeSet<String>>,
    advancing: Lock<BTreeMap<String, bool>>,
    attempts: Lock<BTreeMap<String, Attempt>>,
    changes: Signal,
}

impl Team {
    /// The change count that `woken` compares against.
    pub fn generation(&self) -> u64 {
        self.changes.serial()
    }

    /// Wait until a Task, a watch or a child request changes after `since`.
    pub fn woken(&self, since: u64) -> impl Future<Output = ()> {
        self.changes.changed(since)
    }

    fn wake(&self) {
        self.changes.notify();
    }

    /// A delivered question that a person can answer when the leader suspends.
    /// Whether a leader continued without the running attempt of this child session.
    pub fn is_detached(&self, child: &str) -> bool {
        self.attempts
            .lock()
            .values()
            .any(|a| a.child == child && a.detached && a.record.is_none())
    }

    pub fn has_open_question(&self, parent: &str, through: u64) -> bool {
        self.requests
            .lock()
            .values()
            .any(|request| request.parent == parent && request.entry <= through)
    }

    fn epoch(&self, gw: &Gateway) -> Result<&str, ApiError> {
        if let Some(epoch) = self.epoch.get() {
            return Ok(epoch);
        }
        let epoch = council::call_id(gw)?;
        Ok(self.epoch.get_or_init(|| epoch))
    }

    fn batch(&self, epoch: &str, parent: &str, since: i64) -> CouncilReadiness {
        let rows = self.requests.lock();
        let mut rows: Vec<_> = rows
            .iter()
            .filter(|(_, r)| r.parent == parent && r.sequence > since)
            .collect();
        rows.sort_unstable_by_key(|(_, r)| r.sequence);
        let end = rows.last().map_or(since, |(_, r)| r.sequence);
        let requests = rows.into_iter().map(|(child, request)| CouncilRequest {
            session_id: child.as_str().into(),
            entry_id: request.entry,
        });
        CouncilReadiness {
            cursor: format!("{epoch}:{parent}:{end}"),
            pings: Vec::new(),
            requests: requests.collect(),
        }
    }

    pub(crate) async fn changed(
        &self,
        gw: &Gateway,
        session: &str,
        after: Sent<String>,
    ) -> Result<CouncilWatchTask, ApiError> {
        let epoch = self.epoch(gw)?;
        let since = council::position(epoch, session, &after)?;
        let id = self.new_watch(gw, session).await?;
        let children = has_open_children(gw, session).await?;
        let logs = council_logs(gw, session).await?;
        let mut batch = self.batch(epoch, session, since);
        batch.pings = take_pings(gw, session, &logs).await?;
        let any = !batch.requests.is_empty() || !batch.pings.is_empty();
        let name = format!("{id} council.changed()");
        let mut reply = CouncilWatchTask::new(id.clone(), CouncilWatchTaskKind::Tool, name);
        // HTTP omits value when the watch settles without a request.
        reply.value = any.then(|| batch.clone());
        let is_settled = any || !children && logs.is_empty();
        let watch = Watch {
            since,
            ready: is_settled.then_some(Ready::Batch(batch)),
            council: !logs.is_empty(),
            children,
        };
        self.watches.lock().insert((session.into(), id), watch);
        self.settle_watches(session, false);
        Ok(reply)
    }

    async fn new_watch(&self, gw: &Gateway, owner: &str) -> Result<String, ApiError> {
        let n = gw.services().store.agent_task_number(owner.into()).await?;
        let n = u64::try_from(n).map_err(|_| invalid("No watch id is available"))?;
        Ok(Ref::Watch(n).to_string())
    }

    pub fn open(&self, parent: &str, child: &str, entry: u64, question: &str) {
        {
            // A reader with this lock sees no gap: a cursor past a request that
            // is not in the map yet would hide it for good.
            let mut requests = self.requests.lock();
            let sequence = self
                .sequence
                .fetch_add(1, Ordering::SeqCst)
                .saturating_add(1);
            requests.insert(
                child.into(),
                OpenRequest {
                    parent: parent.into(),
                    entry,
                    sequence,
                    question: question.into(),
                },
            );
        }
        self.settle_watches(parent, false);
    }

    fn settle_watches(&self, parent: &str, children_ended: bool) {
        let Some(epoch) = self.epoch.get() else {
            return;
        };
        for ((owner, _), watch) in self.watches.lock().iter_mut() {
            if owner == parent && watch.ready.is_none() {
                let batch = self.batch(epoch, owner, watch.since);
                if children_ended || !batch.requests.is_empty() {
                    watch.ready = Some(Ready::Batch(batch));
                }
            }
        }
        self.wake();
    }

    pub fn end_watches(&self, owner: &str) {
        self.watches
            .lock()
            .retain(|(session, _), _| session != owner);
        self.wake();
    }

    pub fn published(&self, entry: &CouncilEntry) {
        if let Some(id) = entry.reply_to {
            self.requests
                .lock()
                .retain(|_, request| request.entry != id);
        }
        // The pinged owner of an open watch takes the ping when it reads the watch.
        let pinged = self.watches.lock().iter().any(|((owner, _), watch)| {
            watch.ready.is_none() && watch.council && entry.ping.contains(owner)
        });
        if pinged {
            self.wake();
        }
    }

    /// Track a new run of the child `id` (`a2`). A follow-up replaces its last run.
    fn new_attempt(&self, gw: &Gateway, owner: &str, child: &str, id: AgentRef) {
        self.attempts.lock().insert(
            format!("{owner}:{id}"),
            Attempt {
                owner: owner.into(),
                child: child.into(),
                started_at: wall_at(gw),
                ended_at: None,
                record: None,
                detached: false,
            },
        );
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Command {
    Spawn,
    Run,
    Answer,
    Record,
}

/// What a subagent operation answers.
#[derive(Clone, Debug, Serialize)]
#[serde(untagged)]
pub enum Done {
    Spawned(Box<Agent>),
    Started(Vec<SubagentTask>),
    Rows([Box<AgentRecord>; 1]),
}

fn conflict(kind: &'static str, message: impl Into<String>) -> ApiError {
    ApiError::new(409, kind, message)
}

fn invalid(message: impl Into<String>) -> ApiError {
    ApiError::new(400, "invalid-request", message)
}

fn unknown(message: &'static str) -> ApiError {
    ApiError::new(404, "session-not-found", message)
}

/// The fields of a call that can have the fields `names`.
fn sent<T: DeserializeOwned>(args: Map<String, Value>, names: &[&str]) -> Result<T, ApiError> {
    if let Some(key) = args.keys().find(|key| !names.contains(&key.as_str())) {
        return Err(invalid(format!(
            "Unknown subagent field {key:?}. Use {}.",
            names.join(", ")
        )));
    }
    T::deserialize(args).map_err(|_| invalid("Expected an agents JSON object"))
}

fn needed(field: Sent<String>, name: &str) -> Result<String, ApiError> {
    let text = field.into_value().filter(|text| !text.is_empty());
    text.ok_or_else(|| invalid(format!("Missing or invalid {name}")))
}

fn bounded(field: Sent<String>, name: &str, max: usize) -> Result<String, ApiError> {
    let text = needed(field, name)?;
    if text.trim().is_empty() || text.chars().count() > max {
        return Err(invalid(format!("Invalid subagent {name}")));
    }
    Ok(text)
}

fn one_line(field: Sent<String>, name: &str, max: usize) -> Result<String, ApiError> {
    let text = bounded(field, name, max)?;
    if text.contains(['\r', '\n']) {
        return Err(invalid(format!("Invalid subagent {name}")));
    }
    Ok(text)
}

/// The clock time of a Task.
fn wall_at(gw: &Gateway) -> i64 {
    i64::try_from(gw.ports().clock.wall_ms()).unwrap_or(i64::MAX)
}

pub async fn resolve(gw: &Gateway, actor: &str, reference: &str) -> Result<String, ApiError> {
    let reference = vis_contract::refs::session_id(reference);
    let Some(id) = AgentRef::parse(reference) else {
        return Ok(reference.into());
    };
    let store = &gw.services().store;
    let (parent, leader) = match store.agent_get(actor.into()).await? {
        Some(own) => (own.parent_id, own.leader_id),
        None => (actor.into(), actor.into()),
    };
    let rows = store.agent_list(leader.to_string()).await?;
    let named = rows
        .iter()
        .find(|row| row.id == Some(id) && row.parent_id == parent);
    Ok(named.map_or_else(|| id.to_string(), |row| row.session_id.to_string()))
}

/// The subagent that `reference` names. Only its parent and its leader control it.
async fn controlled(gw: &Gateway, actor: &str, reference: &str) -> Result<Agent, ApiError> {
    let sid = resolve(gw, actor, reference).await?;
    if AgentRef::parse(&sid).is_some() {
        return Err(invalid(format!(
            "No subagent has task id {reference}. Use the id from a child handle."
        )));
    }
    let row = gw.services().store.agent_get(sid).await?;
    row.filter(|row| is_own(row, actor))
        .ok_or_else(|| conflict("not-owner", "This session does not own that subagent"))
}

/// Whether `sid` is the parent or the leader of this subagent.
pub(crate) fn is_own(row: &Agent, sid: &str) -> bool {
    row.parent_id.as_str() == sid || row.leader_id.as_str() == sid
}

async fn validate_pair(gw: &Gateway, owner: &str, pair: ModelPin) -> Result<ModelPin, ApiError> {
    gw.services()
        .routing
        .validate_pin_scoped(pair, owner)
        .await
        .map_err(|error| invalid(error.message()))
}

fn fit_title(title: Sent<String>) -> Result<String, ApiError> {
    let title = title.into_value().unwrap_or_default();
    let title = title.trim();
    if title.is_empty() || title.contains(['\r', '\n']) {
        return Err(invalid(
            "Each subagent needs a title: one short line for people, like \
             {\"title\": \"Check the parser\", \"task\": ...}. No subagent started.",
        ));
    }
    // Only the display label is bounded. Preserve the full task.
    Ok(title.chars().take(60).collect())
}

/// One task to start.
#[derive(Debug, Serialize)]
struct SpawnRequest {
    task: String,
    title: String,
    role: AgentRole,
    #[serde(skip_serializing_if = "Option::is_none")]
    after: Option<Vec<String>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    key: Option<String>,
}

impl SpawnRequest {
    /// The digest of the request. A spawn key names one request.
    fn fingerprint(&self) -> String {
        sha256_hex(canonical_json_str(self).as_bytes())
    }
}

fn read_spawn(args: Map<String, Value>, batch: bool) -> Result<SpawnRequest, ApiError> {
    #[derive(Default, Deserialize)]
    #[serde(default)]
    struct Task {
        task: Sent<String>,
        title: Sent<String>,
        role: Sent<AgentRole>,
        after: Sent<Vec<String>>,
        key: Sent<String>,
    }
    const FIELDS: &[&str] = &["task", "title", "role", "after", "key"];
    let names = if batch { FIELDS.get(..4) } else { None };
    let sent: Task = sent(args, names.unwrap_or(FIELDS))?;
    let task = needed(sent.task, "task")?;
    council::safe_text(&task, 65_536)?;
    let title = fit_title(sent.title)?;
    let key = match sent.key {
        Sent::Absent => None,
        key @ (Sent::Null | Sent::Wrong | Sent::Value(_)) => Some(bounded(key, "key", 256)?),
    };
    let after = read_after(sent.after)?;
    let role = match sent.role {
        Sent::Absent => AgentRole::Implement,
        Sent::Value(role) => role,
        Sent::Null | Sent::Wrong => return Err(invalid("Invalid subagent role")),
    };
    Ok(SpawnRequest {
        task,
        title,
        role,
        after,
        key,
    })
}

/// The earlier tasks that a new task waits for, each one time.
fn read_after(after: Sent<Vec<String>>) -> Result<Option<Vec<String>>, ApiError> {
    if after.is_absent() {
        return Ok(None);
    }
    let after = after.into_value().unwrap_or_default();
    let each: BTreeSet<_> = after.iter().collect();
    if !(1..=128).contains(&after.len())
        || after.iter().any(String::is_empty)
        || each.len() != after.len()
    {
        return Err(invalid("Invalid subagent after"));
    }
    Ok(Some(after))
}

/// The status of a task that waits for tasks with these statuses.
fn dependency_status(deps: &[AgentStatus]) -> AgentStatus {
    let is_done = |status: &AgentStatus| *status == AgentStatus::Completed;
    if deps.iter().all(is_done) {
        AgentStatus::Queued
    } else if deps.iter().any(|dep| !is_done(dep) && dep.is_terminal()) {
        AgentStatus::Blocked
    } else {
        AgentStatus::Waiting
    }
}

fn active_count(rows: &[Agent]) -> usize {
    rows.iter().filter(|row| row.status.is_active()).count()
}

/// A spawn key names one request. The same request again gives the child that it started.
fn same_request(spawned: SpawnedAgent, fingerprint: &str) -> Result<Agent, ApiError> {
    if spawned.fingerprint == fingerprint {
        Ok(spawned.agent)
    } else {
        Err(conflict(
            "idempotency-conflict",
            "The spawn key already names a different delegation",
        ))
    }
}

/// The first route of a new child: the top of `subagent_models`, not the leader's last route.
async fn spawn_route(
    gw: &Gateway,
    parent: &SessionFacts,
    context: &ParentContext,
) -> Result<ModelPin, ApiError> {
    let sid = &parent.session.id;
    let configured = configured_routes(gw, sid, "subagent_models").await?;
    if let Some(first) = configured.and_then(|routes| routes.into_iter().next()) {
        return Ok(ModelPin {
            provider: first.provider,
            model: first.model,
        });
    }
    let session = &parent.session;
    let pair = context.route.clone().or_else(|| {
        Some(ModelPin {
            provider: session.provider.clone()?,
            model: session.model.clone()?,
        })
    });
    match pair {
        Some(pair) => validate_pair(gw, sid, pair).await,
        None => gw
            .services()
            .routing
            .default_model()
            .await
            .map_err(|_| invalid("Provider/model is not available on the shared router")),
    }
}

/// The tasks that `after` names, with their statuses.
async fn dependencies(
    gw: &Gateway,
    sid: &str,
    children: &[Agent],
    after: Option<&[String]>,
) -> Result<(Vec<AgentRef>, Vec<AgentStatus>), ApiError> {
    let mut deps = (Vec::new(), Vec::new());
    for reference in after.into_iter().flatten() {
        let id = resolve(gw, sid, reference).await?;
        let (id, status) = children
            .iter()
            .find(|row| row.session_id.as_str() == id && row.parent_id.as_str() == sid)
            .and_then(|row| Some((row.id?, row.status)))
            .ok_or_else(|| {
                invalid(format!(
                    "{reference} in after names no earlier task of this session."
                ))
            })?;
        deps.0.push(id);
        deps.1.push(status);
    }
    Ok(deps)
}

async fn spawn(
    gw: &Gateway,
    parent: &SessionFacts,
    request: SpawnRequest,
    batch: Option<(&str, usize)>,
) -> Result<Agent, ApiError> {
    let sid = &parent.session.id;
    let store = &gw.services().store;
    if store.agent_get(sid.clone()).await?.is_some() {
        return Err(conflict(
            "not-allowed",
            "A subagent cannot start subagents. End your turn with an answer that asks your parent for them: name each part, its files and its done condition.",
        ));
    }
    let context = gw.services().turns.parent_context(sid);
    let fingerprint = request.fingerprint();
    let key = request.key.map(|key| format!("key:sdk:{key}")).or_else(|| {
        context.as_ref().map(|c| match batch {
            Some((id, n)) => format!("{}:{id}:{n}", c.turn_id),
            None => format!("{}:{fingerprint}", c.turn_id),
        })
    });
    if let Some(key) = &key
        && let Some(previous) = store.agent_spawned(sid.clone(), key.clone()).await?
    {
        return same_request(previous, &fingerprint);
    }
    let Some(context) = context else {
        return Err(conflict(
            "inactive-session",
            "Spawn requires an active parent with Council enabled",
        ));
    };
    let pair = spawn_route(gw, parent, &context).await?;
    let checkpoint = context
        .checkpoint
        .and_then(|input| input.project())
        .ok_or_else(|| {
            conflict(
                "no-checkpoint",
                "Spawn requires the parent's complete model-input checkpoint",
            )
        })?;
    let children = store.agent_list(sid.clone()).await?;
    let (after, deps) = dependencies(gw, sid, &children, request.after.as_deref()).await?;
    let mut status = dependency_status(&deps);
    if status == AgentStatus::Queued && active_count(&children) >= MAX_ACTIVE_CHILDREN {
        if batch.is_none() {
            return Err(conflict(
                "agent-limit",
                "The leader already has the maximum active subagents",
            ));
        }
        status = AgentStatus::Waiting;
    }
    let child = council::call_id(gw)?;
    let created = store
        .agent_create(AgentCreate {
            id: child.clone(),
            state_id: council::call_id(gw)?,
            parent: sid.clone(),
            turn: context.turn_id,
            task: request.task,
            title: request.title,
            role: request.role,
            status,
            model: pair.model,
            provider: pair.provider,
            inherited_turns: 0,
            key: key.unwrap_or_default(),
            fingerprint: fingerprint.clone(),
            checkpoint,
            created_at: gw.ports().clock.wall_ms(),
            after,
        })
        .await?;
    let row = same_request(created, &fingerprint)?;
    if row.session_id.as_str() != child {
        return Ok(row);
    }
    if row.status == AgentStatus::Queued {
        return dispatch(gw, row).await;
    }
    changed_row(gw, &row).await?;
    Ok(row)
}

async fn dispatch(gw: &Gateway, row: Agent) -> Result<Agent, ApiError> {
    if let Err(error) = delegate(gw, &row).await {
        let failed = fail_dispatch(gw, &row, error.message()).await?;
        advance_waiting(gw, failed.leader_id.as_str()).await?;
        return Ok(failed);
    }
    changed_row(gw, &row).await?;
    Ok(row)
}

pub(crate) async fn fail_dispatch(
    gw: &Gateway,
    row: &Agent,
    message: &str,
) -> Result<Agent, ApiError> {
    let patch = AgentPatch {
        expected_status: Some(AgentStatus::Queued),
        result: Some(message.chars().take(400).collect()),
        ..AgentStatus::Failed.into()
    };
    let store = &gw.services().store;
    let failed = store
        .agent_patch(row.session_id.to_string(), patch)
        .await?
        .ok_or_else(|| unknown("Unknown subagent of this session"))?;
    if failed.status.is_terminal() {
        settle_attempts(gw, &failed).await?;
    }
    changed_row(gw, &failed).await?;
    Ok(failed)
}

/// The key of the Council entry that starts this run of the child.
fn delegation_key(row: &Agent) -> String {
    let resumed = row.resumed_at.value().map(u64::to_string);
    let resumed = resumed.as_deref().unwrap_or("null");
    format!("agent-task:{}:{resumed}", row.session_id)
}

async fn delegate(gw: &Gateway, row: &Agent) -> Result<(), ApiError> {
    let sid = row.parent_id.as_str();
    let context = gw.services().turns.parent_context(sid).ok_or_else(|| {
        conflict(
            "inactive-session",
            "Spawn requires an active parent with Council enabled",
        )
    })?;
    let mut message = Message::new(row.task.clone(), Some(context.activation_id));
    message.purpose = Purpose::Task;
    message.ping = Some(Ping::Sessions(vec![row.session_id.to_string()]));
    message.idempotency_key = Some(delegation_key(row));
    council::publish(gw, sid, message).await?;
    Ok(())
}

pub(crate) async fn start_council_turn(
    gw: &Gateway,
    child: &str,
    entry: &CouncilEntry,
) -> Result<bool, ApiError> {
    let Some(facts) = gw.services().store.session_get(child.into()).await? else {
        return Ok(false);
    };
    if facts.session.archived_at.is_some() {
        return Ok(false);
    }
    gw.services().turns.council_turn(facts, entry.clone()).await
}

/// The subagents in `tree` whose leader stays when the tree goes. Read before the delete.
pub(crate) async fn departing(gw: &Gateway, tree: &[String]) -> Result<Vec<Agent>, ApiError> {
    let mut members = gw.services().store.team_members(tree.to_vec()).await?;
    let tree: BTreeSet<_> = tree.iter().map(String::as_str).collect();
    members.retain(|member| !tree.contains(member.leader_id.as_str()));
    Ok(members)
}

/// Tell each leader that stays which subagents are gone: one event for each leader.
pub(crate) async fn departed(gw: &Gateway, members: Vec<Agent>) -> Result<(), ApiError> {
    let mut teams = BTreeMap::<SessionId, (Vec<SessionId>, BTreeSet<TurnId>)>::new();
    for member in members {
        let (gone, turns) = teams.entry(member.leader_id.clone()).or_default();
        turns.extend(member.turns().iter().cloned());
        gone.push(member.session_id);
    }
    for (leader, (gone, mut turns)) in teams {
        let leader = leader.as_str();
        let rows = gw.services().store.agent_list(leader.into()).await?;
        let team = team_counts(&rows);
        {
            let mut children = gw.team().progress.lock();
            children.retain(|sid, _| !gone.iter().any(|id| id.as_str() == sid));
            for child in children.values_mut().filter(|child| child.leader == leader) {
                child.team = Some(team);
            }
        }
        let mut clocks = gw.services().store.team_clocks(leader.into()).await?;
        clocks.retain(|clock| turns.remove(&clock.turn_id));
        // No subagent of these turns is left, so a client drops the old time.
        clocks.extend(turns.into_iter().map(|turn| TeamClock::new(turn, 0)));
        let mut update = TeamUpdate::new(team, Vec::new());
        update.team_clocks = Some(clocks);
        update.removed = Some(gone);
        publish_team(gw, leader, update).await?;
    }
    Ok(())
}

fn team_counts(rows: &[Agent]) -> TeamCounts {
    TeamCounts {
        active: active_count(rows) as u64,
        total: rows.len() as u64,
    }
}

async fn publish_team(gw: &Gateway, leader: &str, update: TeamUpdate) -> Result<(), ApiError> {
    gw.services()
        .events
        .publish_view(
            Some(leader),
            gw.ports().clock.wall_ms(),
            Payload::SessionTeamUpdated(update),
            false,
        )
        .await
}

async fn changed_row(gw: &Gateway, row: &Agent) -> Result<(), ApiError> {
    let store = &gw.services().store;
    let leader = row.leader_id.as_str();
    let rows = store.agent_list(leader.into()).await?;
    // Starting the worker can claim the first step before spawn returns.
    let row = rows
        .iter()
        .find(|r| r.session_id == row.session_id)
        .unwrap_or(row);
    let view = agent_view(gw, row).await?;
    let mut clocks = store.team_clocks(leader.into()).await?;
    clocks.retain(|clock| row.turns().contains(&clock.turn_id));
    let team = team_counts(&rows);
    let sid = row.session_id.as_str();
    {
        let mut children = gw.team().progress.lock();
        if row.status.is_terminal() {
            children.remove(sid);
        }
        for child in children.values_mut().filter(|child| child.leader == leader) {
            child.team = Some(team);
        }
        if let Some(child) = children.get_mut(sid) {
            child.last_full = gw.ports().clock.monotonic_ms();
        }
    }
    let mut update = TeamUpdate::new(team, vec![view]);
    update.team_clocks = Some(clocks);
    publish_team(gw, leader, update).await
}

/// Claiming the first iteration changes the persisted status and starts the clock.
pub async fn child_started(gw: &Gateway, row: &Agent) -> Result<(), ApiError> {
    gw.team().progress.lock().insert(
        row.session_id.to_string(),
        ChildProgress {
            leader: row.leader_id.to_string(),
            ..ChildProgress::default()
        },
    );
    changed_row(gw, row).await
}

/// What an event of a running child changes in its team row.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum Progress {
    /// A part of the streamed prose at the UTF-16 `offset`. It changes no row yet.
    Prose { offset: u64, text: String },
    /// The prose of a step that stopped, whole.
    Note(String),
    /// A tool call, so the streamed prose is complete. It has the Activity line, if any.
    Block(Option<String>),
}

/// The part of a row that `Progress` replaces, cut to its bound. `None` without text.
fn hint(text: &str) -> Option<String> {
    let text = text.trim();
    (!text.is_empty()).then(|| text.chars().take(300).collect())
}

/// The progress in an event of a child. Only prose and block events have some.
pub fn progress(event: &Payload) -> Option<Progress> {
    if let Payload::StepText(delta) = event {
        let is_prose = delta.field == StepTextField::AssistantProse;
        return is_prose.then(|| Progress::Prose {
            offset: delta.offset,
            text: delta.text.clone(),
        });
    }
    if let Payload::StepUpdated(updated) = event {
        let step = &updated.step;
        let prose = step.assistant_prose.as_deref();
        let prose = prose.filter(|_| step.status != StepStatus::Running)?;
        return hint(prose).map(Progress::Note);
    }
    let Payload::BlockUpdated(updated) = event else {
        return None;
    };
    let line = updated.block.activity.as_ref().and_then(|activity| {
        let rows = &activity.rows;
        let row = rows
            .iter()
            .rfind(|row| row.state == State::Running)
            .or(rows.last())?;
        let view = row.presentation.as_ref()?;
        hint(&[view.headline.trim(), view.summary.trim()].join(" "))
    });
    Some(Progress::Block(line))
}

/// Put `tail` at the UTF-16 `offset` of `text`. A gap drops the text, because a part of it is lost.
fn splice(text: &mut String, offset: u64, tail: &str) {
    let offset = usize::try_from(offset).unwrap_or(usize::MAX);
    let mut units = 0_usize;
    let end = text.char_indices().find_map(|(at, c)| {
        let is_end = units >= offset;
        units = units.saturating_add(c.len_utf16());
        is_end.then_some(at)
    });
    match end {
        Some(at) => text.truncate(at),
        None if units != offset => return text.clear(),
        None => {}
    }
    text.push_str(tail);
}

impl Team {
    pub fn tracks_progress(&self, sid: &str) -> bool {
        self.progress.lock().contains_key(sid)
    }
}

/// Keep each child's current hint available to both subscribers and a new attach.
pub async fn child_progress(gw: &Gateway, sid: &str, progress: Progress) -> Result<(), ApiError> {
    let mut change = TeamChange::new(sid.into());
    let (leader, team) = {
        let mut children = gw.team().progress.lock();
        let Some(child) = children.get_mut(sid) else {
            return Ok(());
        };
        let (note, activity) = match progress {
            Progress::Prose { offset, text } => {
                splice(&mut child.prose, offset, &text);
                return Ok(());
            }
            Progress::Note(note) => {
                child.prose.clear();
                (Some(note), None)
            }
            Progress::Block(activity) => (hint(&std::mem::take(&mut child.prose)), activity),
        };
        let mut is_changed = false;
        for (shown, sent, text) in [
            (&mut child.note, &mut change.note, note),
            (&mut child.activity, &mut change.activity, activity),
        ] {
            if let Some(text) = text.filter(|text| shown.as_ref() != Some(text)) {
                *shown = Some(text.clone());
                *sent = Nullable::Value(text);
                is_changed = true;
            }
        }
        if !is_changed {
            return Ok(());
        }
        let age = gw
            .ports()
            .clock
            .monotonic_ms()
            .saturating_sub(child.last_full);
        (child.leader.clone(), child.team.filter(|_| age < 30_000))
    };
    let Some(team) = team else {
        if let Some(row) = gw.services().store.agent_get(sid.into()).await? {
            changed_row(gw, &row).await?;
        }
        return Ok(());
    };
    let mut update = TeamUpdate::new(team, Vec::new());
    update.changes = Some(vec![change]);
    publish_team(gw, &leader, update).await
}

/// The team rows and stored clocks of `sid` for the `session.detail` frame of an attach.
/// A leader gets each child that it started. A subagent gets each member of its team.
pub async fn team_frame(gw: &Gateway, sid: &str) -> Result<(Vec<Agent>, Vec<TeamClock>), ApiError> {
    let store = &gw.services().store;
    let (leader, rows) = match store.agent_get(sid.into()).await? {
        Some(own) => {
            let leader = own.leader_id.to_string();
            let mut rows = store.agent_list(leader.clone()).await?;
            rows.retain(|row| row.team_id == own.team_id);
            (leader, rows)
        }
        None => (sid.to_owned(), store.agent_list(sid.into()).await?),
    };
    if rows.is_empty() {
        return Ok((vec![], vec![]));
    }
    let mut agents = Vec::with_capacity(rows.len());
    for row in &rows {
        agents.push(agent_view(gw, row).await?);
    }
    let turns: BTreeSet<_> = rows.iter().flat_map(Agent::turns).collect();
    // A store without team clocks still gives the rows.
    let mut clocks = store.team_clocks(leader).await.unwrap_or_default();
    clocks.retain(|clock| turns.contains(&clock.turn_id));
    Ok((agents, clocks))
}

/// A stored subagent as the clients see it, with what only the gateway knows.
async fn agent_view(gw: &Gateway, row: &Agent) -> Result<Agent, ApiError> {
    let id = row.session_id.as_str();
    let mut view = Agent {
        started_at: None,
        turn_ids: Some(row.turns().to_vec()),
        ..row.clone()
    };
    if let Some(progress) = gw.team().progress.lock().get(id) {
        view.note = progress.note.clone().or(view.note);
        view.activity = progress.activity.clone().or(view.activity);
    }
    if let Some(open) = gw.team().requests.lock().get(id) {
        view.question = Some(open.question.clone());
        view.question_entry_id = Some(open.entry);
    }
    if let Some(facts) = gw.services().store.session_get(id.into()).await? {
        view.provider = facts.session.provider.or(view.provider);
        view.model = facts.session.model.or(view.model);
    }
    let pending = gw.services().events.awaiting_count(id);
    view.pending_input = Some(pending > 0);
    view.pending_input_count = Some(pending as u64);
    Ok(view)
}

/// The value of a routing setting.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Routing<'a> {
    #[serde(borrow, deserialize_with = "foreign::text")]
    mode: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "foreign::word")]
    preset: Option<Cow<'a, str>>,
    #[serde(deserialize_with = "foreign::list")]
    custom: Option<Vec<Entry>>,
}

/// One entry of a priority list.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Entry {
    #[serde(deserialize_with = "foreign::filled")]
    provider: Option<String>,
    #[serde(deserialize_with = "foreign::filled")]
    model: Option<String>,
    /// The only account that can run the entry. Absent: each account of the provider.
    #[serde(deserialize_with = "foreign::filled")]
    account: Option<String>,
}

/// The models that a routing setting names, in order.
#[derive(Debug)]
pub(crate) struct Priority {
    models: Cow<'static, [ModelPref]>,
    is_custom: bool,
    /// False also for a list whose entries name no model.
    is_empty: bool,
}

impl Priority {
    pub(crate) fn of(setting: &Value) -> Self {
        static PRESETS: LazyLock<BTreeMap<String, Vec<ModelPref>>> = LazyLock::new(|| {
            serde_json::from_slice(&vis_codec::compression::embedded(include_bytes!(
                "model-presets.gen.json.zst"
            )))
            .unwrap_or_default()
        });
        let routing: Routing<'_> = foreign::view(setting);
        let is_custom = routing.mode == "custom";
        if let Some(custom) = routing.custom.filter(|_| is_custom) {
            let is_empty = custom.is_empty();
            let named = |entry: Entry| {
                Some(ModelPref {
                    provider: entry.provider?,
                    model: entry.model?,
                    account: entry.account,
                })
            };
            return Self {
                models: custom.into_iter().filter_map(named).collect(),
                is_custom,
                is_empty,
            };
        }
        let preset = routing.preset.as_deref().unwrap_or("balanced");
        let models = PRESETS.get(preset).map_or(&[][..], Vec::as_slice);
        Self {
            models: Cow::Borrowed(models),
            is_custom,
            is_empty: models.is_empty(),
        }
    }

    pub(crate) fn models(&self) -> &[ModelPref] {
        &self.models
    }
}

/// Resolve against one project catalog and its cached limits, never a request per model.
fn ordered_routes(
    wanted: &[ModelPref],
    rows: &[RouteRow],
    ready: impl Fn(&str, Option<&str>) -> bool,
) -> Vec<ModelPref> {
    let mut listed = Vec::new();
    let mut live = Vec::new();
    // A list names one provider for many models.
    let mut checked = BTreeMap::new();
    for entry in wanted {
        let Some(row) = rows.iter().find(|row| row.provider == entry.provider) else {
            continue;
        };
        // The row has the sign-in of the primary. `ready` checks the one of a named account.
        let is_usable = row.is_usable || entry.account.is_some();
        if !is_usable || !row.models.contains(&entry.model) {
            continue;
        }
        let account = (entry.provider.as_str(), entry.account.as_deref());
        if *checked
            .entry(account)
            .or_insert_with(|| ready(account.0, account.1))
        {
            live.push(entry);
        }
        listed.push(entry);
    }
    let usable = if live.is_empty() { listed } else { live };
    usable.into_iter().cloned().collect()
}

async fn configured_routes(
    gw: &Gateway,
    sid: &str,
    key: &str,
) -> Result<Option<Vec<ModelPref>>, ApiError> {
    let Some(setting) = crate::routes::settings::effective_setting(gw, Some(sid), key).await?
    else {
        return Ok(None);
    };
    let wanted = Priority::of(&setting);
    if wanted.is_empty {
        return Ok(None);
    }
    let routing = &gw.services().routing;
    let rows = routing.route_rows(sid, wanted.models()).await?;
    scoped_routes(gw, &wanted, &rows, sid).await
}

/// The routes of a session in priority order. A provider that the router or the session's
/// project has blocked counts as unavailable (rule 6).
pub(crate) async fn scoped_routes(
    gw: &Gateway,
    wanted: &Priority,
    rows: &[RouteRow],
    sid: &str,
) -> Result<Option<Vec<ModelPref>>, ApiError> {
    let routing = &gw.services().routing;
    let blocked = routing.project_blocked(sid).await?;
    let routes = ordered_routes(wanted.models(), rows, |provider, account| {
        !blocked.contains(provider)
            && account.map_or_else(
                || routing.route_available(provider),
                |account| routing.account_available(provider, account),
            )
    });
    if routes.is_empty() && wanted.is_custom {
        return Err(ApiError::new(
            503,
            "no-provider",
            "No model in the custom priority list is available.",
        ));
    }
    Ok((!routes.is_empty()).then_some(routes))
}

/// Routes in priority order, and the account the first runs on (None: its primary).
#[derive(Debug)]
pub struct Sticky {
    pub routes: Vec<ModelPref>,
    pub account: Option<String>,
}

impl Sticky {
    /// The `model_priority` list. The account of the session comes first, then the same model
    /// on every account, so a spent account still falls back to the others (rule 2). An entry
    /// that names its account has no others.
    pub fn priority(self) -> Vec<ModelPref> {
        let first = self.routes.first().filter(|first| first.account.is_none());
        let kept = first.zip(self.account).map(|(first, account)| ModelPref {
            account: Some(account),
            ..first.clone()
        });
        kept.into_iter().chain(self.routes).collect()
    }
}

pub async fn session_routes(gw: &Gateway, sid: &str) -> Result<Option<Sticky>, ApiError> {
    sticky_routes(gw, sid, "model_routing", None).await
}

/// A session stays on the route and account it last ran on while they work. Only a pin
/// moves it. A session with no turn yet starts at the top of the order; a new subagent
/// takes its leader's account when the leader's route is first there (rule 4).
async fn sticky_routes(
    gw: &Gateway,
    sid: &str,
    key: &str,
    leader: Option<&str>,
) -> Result<Option<Sticky>, ApiError> {
    let Some(mut routes) = configured_routes(gw, sid, key).await? else {
        return Ok(None);
    };
    let store = &gw.services().store;
    let routing = &gw.services().routing;
    let mut last = store.session_last_route(sid.into()).await?;
    if let Some(route) = &last {
        keep_first(&mut routes, route, |provider| {
            routing.primary_account(provider)
        });
    } else if let Some(leader) = leader {
        last = store.session_last_route(leader.into()).await?;
    }
    let account = routes.first().and_then(|first| {
        first.account.clone().or_else(|| {
            let last = last.filter(|last| is_same_model(first, last))?;
            let is_free = |id: &String| routing.account_available(&last.provider, id);
            last.account.filter(is_free)
        })
    });
    Ok(Some(Sticky { routes, account }))
}

fn is_same_model(entry: &ModelPref, last: &TurnRoute) -> bool {
    entry.provider == last.provider && entry.model == last.model
}

/// Move the entry that `last` ran on to the front and keep the order of the rest. An entry that
/// names another account stays in its place. `last` without an account ran on the primary.
fn keep_first(
    routes: &mut [ModelPref],
    last: &TurnRoute,
    primary: impl Fn(&str) -> Option<String>,
) {
    let is_kept = |entry: &ModelPref| {
        is_same_model(entry, last)
            && entry.account.as_ref().is_none_or(|id| {
                let ran_on = last.account.clone().or_else(|| primary(&last.provider));
                ran_on.as_ref() == Some(id)
            })
    };
    if let Some(at) = routes.iter().position(is_kept)
        && let Some(prefix) = routes.get_mut(..=at)
    {
        prefix.rotate_right(1);
    }
}

pub async fn subagent_routes(gw: &Gateway, sid: &str) -> Result<Option<Sticky>, ApiError> {
    let child = gw.services().store.agent_get(sid.into()).await?;
    let leader = child.as_ref().map(|row| row.leader_id.as_str());
    sticky_routes(gw, sid, "subagent_models", leader).await
}

/// Why a child failed. `content` is the reply of its last turn, `None` without a turn.
fn turn_failure(content: Option<&[Block]>, not_started: Option<&str>) -> AgentRecordError {
    const LIMITED: &str = "provider_rate_limit";
    let Some(blocks) = content else {
        let message = not_started
            .filter(|text| !text.is_empty())
            .unwrap_or("The child turn never started. Run the task again.");
        return AgentRecordError {
            code: AgentRecordErrorCode::NotStarted,
            message: message.into(),
        };
    };
    let mut errors: Vec<_> = blocks
        .iter()
        .filter_map(|block| {
            if let Block::Error(error) = block {
                Some(error)
            } else {
                None
            }
        })
        .collect();
    // The rate limit says more than another provider error, and that one more than the rest.
    errors.sort_by_key(|error| (error.code != LIMITED, !error.code.starts_with("provider_")));
    let Some(error) = errors.first() else {
        return AgentRecordError {
            code: AgentRecordErrorCode::TurnFailed,
            message: "The child turn failed.".into(),
        };
    };
    let title = error.title.as_ref().unwrap_or(&error.message);
    let (code, message) = if error.code == LIMITED {
        (AgentRecordErrorCode::RateLimited, title)
    } else if error.code.starts_with("provider_") {
        (AgentRecordErrorCode::ProviderFailed, title)
    } else {
        (AgentRecordErrorCode::TurnFailed, &error.message)
    };
    AgentRecordError {
        code,
        message: message.clone(),
    }
}

async fn record(gw: &Gateway, row: &Agent) -> Result<AgentRecord, ApiError> {
    let sid = row.session_id.as_str();
    let content = if row.status.is_terminal() {
        let store = &gw.services().store;
        store.agent_answer(sid.into(), row.earlier_turns()).await?
    } else {
        None
    };
    let error = if row.status == AgentStatus::Failed {
        Some(turn_failure(content.as_deref(), row.result.as_deref()))
    } else {
        (row.status == AgentStatus::Blocked).then(|| AgentRecordError {
            code: AgentRecordErrorCode::DependencyFailed,
            message: "This task never started: a task in its after did not complete.".into(),
        })
    };
    let has_no_verdict =
        row.status.is_terminal() && row.role == Some(AgentRole::Verify) && row.outcome.is_none();
    let open = gw.team().requests.lock().get(sid).cloned();
    let status = match open {
        Some(_) => AgentRecordStatus::Asking,
        None => row.status.into(),
    };
    Ok(AgentRecord {
        session_id: row.session_id.clone(),
        id: row.id.into(),
        status,
        after: row.after.clone().into(),
        result: row.result.clone().into(),
        outcome: row.outcome.into(),
        answer: content.as_deref().and_then(answer_text).into(),
        question_entry_id: open.as_ref().map(|open| open.entry).into(),
        question: open.map(|open| open.question).into(),
        iterations_used: Nullable::Value(row.iterations_used),
        notes: Nullable::Null,
        messages: Nullable::Null,
        step_ms: Nullable::Null,
        elapsed_ms: Nullable::Null,
        alerts: Nullable::Null,
        warning: has_no_verdict
            .then(|| "No verifier outcome.".to_owned())
            .into(),
        error: error.into(),
    })
}

/// The Markdown of a reply. `None` for a reply without prose.
fn answer_text(blocks: &[Block]) -> Option<String> {
    let parts: Vec<_> = blocks.iter().filter_map(Block::prose).collect();
    (!parts.is_empty()).then(|| parts.join("\n"))
}

pub async fn timeline(
    gw: &Gateway,
    actor: &str,
    reference: &str,
) -> Result<AgentTimeline, ApiError> {
    let store = &gw.services().store;
    let child = resolve(gw, actor, reference).await?;
    let row = store
        .agent_get(child.clone())
        .await?
        .filter(|row| is_own(row, actor))
        .ok_or_else(|| unknown("Unknown subagent of this session"))?;
    let created = row.created_at.unwrap_or_default();
    let mut items = store
        .agent_timeline(child, created.saturating_sub(1000))
        .await?;
    if row.status.is_terminal() {
        let last = items.last().map(|item| item.at);
        let at = row.finished_at.or(last).unwrap_or(created);
        items.push(AgentMoment {
            text: row.result,
            status: Some(row.status),
            outcome: row.outcome,
            ..AgentMoment::new(at, AgentMomentKind::Finished)
        });
    }
    Ok(AgentTimeline {
        session_id: row.session_id,
        items,
    })
}

async fn reply_request(
    gw: &Gateway,
    actor: &str,
    child: &str,
    text: String,
) -> Result<bool, ApiError> {
    let open = gw.team().requests.lock().get(child).cloned();
    let Some(open) = open else { return Ok(false) };
    let activation = gw
        .services()
        .turns
        .parent_context(actor)
        .map(|p| p.activation_id);
    let mut message = Message::new(text, activation);
    message.reply_to = Some(open.entry);
    council::publish(gw, actor, message).await?;
    Ok(true)
}

/// Track a child that a Council ping resumed, as council.run tracks a new child.
pub(crate) async fn follow_up(
    gw: &Gateway,
    owner: &str,
    row: &Agent,
) -> Result<SubagentTask, ApiError> {
    let id = row
        .id
        .ok_or_else(|| invalid("This subagent has no task id"))?;
    gw.team()
        .new_attempt(gw, owner, row.session_id.as_str(), id);
    announce_attempt(gw, owner, &id.to_string()).await?;
    Ok(SubagentTask {
        id,
        session_id: row.session_id.clone(),
    })
}

async fn run(
    gw: &Gateway,
    parent: &SessionFacts,
    args: Map<String, Value>,
) -> Result<Vec<SubagentTask>, ApiError> {
    #[derive(Default, Deserialize)]
    #[serde(default)]
    struct Run {
        tasks: Sent<Vec<Map<String, Value>>>,
    }
    let Run { tasks } = sent(args, &["tasks"])?;
    let tasks = tasks.into_value().filter(|tasks| !tasks.is_empty());
    let tasks = tasks.ok_or_else(|| {
        invalid(
            "Invalid subagent run arguments: tasks. Give a non-empty list of \
             {\"title\": ..., \"task\": ..., \"role\": \"research|implement|verify\"}. No subagent started.",
        )
    })?;
    let owner = &parent.session.id;
    let mut requests = Vec::with_capacity(tasks.len());
    for task in tasks {
        requests.push(read_spawn(task, true)?);
    }
    let batch = council::call_id(gw)?;
    let mut started = Vec::new();
    for (index, request) in requests.into_iter().enumerate() {
        let row = spawn(gw, parent, request, Some((&batch, index))).await?;
        started.push(follow_up(gw, owner, &row).await?);
    }
    Ok(started)
}

// The route and the guest host use one operation future.
#[inline(never)]
pub fn operation<'a>(
    gw: &'a Gateway,
    actor: &'a str,
    operation: Command,
    args: Map<String, Value>,
) -> ApiFuture<'a, Done> {
    /// The answer to a question of a child, or the child alone.
    #[derive(Default, Deserialize)]
    #[serde(default)]
    struct Answer {
        session_id: Sent<String>,
        text: Sent<String>,
    }
    Box::pin(async move {
        let store = &gw.services().store;
        let parent = store
            .session_get(actor.into())
            .await?
            .ok_or_else(|| unknown("Unknown session"))?;
        Ok(match operation {
            Command::Run => Done::Started(run(gw, &parent, args).await?),
            Command::Spawn => {
                let row = spawn(gw, &parent, read_spawn(args, false)?, None).await?;
                Done::Spawned(Box::new(agent_view(gw, &row).await?))
            }
            Command::Answer => {
                let answer: Answer = sent(args, &["session_id", "text"])?;
                let row = controlled(gw, actor, &needed(answer.session_id, "session_id")?).await?;
                let text = bounded(answer.text, "text", 8192)?;
                if !reply_request(gw, actor, row.session_id.as_str(), text).await? {
                    return Err(invalid("That subagent has no open question"));
                }
                Done::Rows([Box::new(record(gw, &row).await?)])
            }
            Command::Record => {
                let Answer { session_id, .. } = sent(args, &["session_id"])?;
                let row = controlled(gw, actor, &needed(session_id, "session_id")?).await?;
                Done::Rows([Box::new(record(gw, &row).await?)])
            }
        })
    })
}

/// Stop one child using its stored row, whether or not its attempt is in memory.
// A guest call, a Task and the stop of a leader use one future.
#[inline(never)]
fn cancel_child(gw: &Gateway, row: Agent) -> ApiFuture<'_, AgentCancelled> {
    Box::pin(async move {
        if row.status.is_terminal() {
            return Ok(AgentCancelled {
                session_id: row.session_id,
                status: row.status,
                cancelled: Vec::new(),
            });
        }
        let store = &gw.services().store;
        let id = row.session_id.to_string();
        let row = store
            .agent_patch(id.clone(), AgentStatus::Cancelled.into())
            .await?
            .ok_or_else(|| unknown("Unknown subagent of this session"))?;
        gw.team().requests.lock().remove(&id);
        let stopped = if let Some(session) = store.session_get(id).await? {
            gw.services()
                .turns
                .call(Call {
                    op: Operation::CancelActiveChild,
                    session,
                    turn_id: String::new(),
                    query: Query::default(),
                })
                .await
                .map(|_| ())
        } else {
            Ok(())
        };
        settle_attempts(gw, &row).await?;
        changed_row(gw, &row).await?;
        let leader = row.leader_id.as_str();
        advance_waiting(gw, leader).await?;
        if !has_open_children(gw, leader).await? {
            gw.team().settle_watches(leader, true);
        }
        stopped?;
        Ok(AgentCancelled {
            cancelled: vec![row.session_id.clone()],
            session_id: row.session_id,
            status: row.status,
        })
    })
}

async fn cancel_by_id(
    gw: &Gateway,
    actor: &str,
    args: Map<String, Value>,
) -> Result<AgentCancelled, ApiError> {
    #[derive(Default, Deserialize)]
    #[serde(default)]
    struct Cancel {
        task: Sent<String>,
    }
    let Cancel { task } = sent(args, &["task"])?;
    let row = controlled(gw, actor, &one_line(task, "task", 256)?).await?;
    if row.leader_id.as_str() != actor || row.parent_id.as_str() != actor {
        return Err(conflict(
            "not-owner",
            "Only the leader can cancel this subagent",
        ));
    }
    cancel_child(gw, row).await
}

/// Stable role guidance. An adapter may add runtime-specific call examples.
pub fn role_guide(child: bool) -> &'static str {
    if child {
        "## Council: child
- Do only your task, solo. Parent history gives context, not permission.
- For gaps, read the parent's requests and answers by turn or keywords.
- Ask only the parent, once: council.ask(question). Report unanswered blockers.
- The prose beside your tool calls is your note. The parent and the user read it in the team. Say what you start, what you found and what comes next.
- Lead with the result. Follow the requested format or give checks and evidence."
    } else {
        "## Council: lead
- Delegate only on user request or for 2+ large independent tasks. Keep coupled and critical work.
- Assign research, implement or verify. Provide facts, paths and success criteria. Children inherit rules and recent dialogue, not tool output. Let reviewers judge the work independently.
- A task that verifies the result of another child always names that child in `after`, also when it has already ended. If that child did not complete, resume it first: otherwise the new task is blocked.
- Work in parallel. Wait on a single child by its handle. For several, wait for the first child or council.changed. Keep the watch across child completions; cancel when done.
- Stop one with council.cancel(task) by task or session ID.
- Check files and tests. Rerun reported failures.
- Resume any ended child with council.publish(content, ping=[session_id]). Wait on the returned handle in `tasks` to reuse its context."
    }
}

/// A finished child keeps no extension workers, MCP clients or sandbox. A
/// resumed child starts them again. The release can wait for another scope to
/// load, so it runs on its own.
fn release_later(gw: &Gateway, sid: &str) {
    let (mcp, sessions, id) = (
        gw.services().mcp.clone(),
        gw.services().sessions.clone(),
        sid.to_owned(),
    );
    gw.ports().spawner.spawn(Box::pin(async move {
        mcp.release_session(&id).await;
        sessions.release_session(id).await;
    }));
}

/// The turn owner calls this after its final answer is committed.
pub async fn finish(
    gw: &Gateway,
    sid: &str,
    previous: &Agent,
    status: AgentStatus,
) -> Result<(), ApiError> {
    let store = &gw.services().store;
    let row = store.agent_get(sid.into()).await?;
    // A follow-up can start before the cancelled turn ends. The row is then its own.
    let is_continued = |row: &Agent| row.resumed_at.value() != previous.resumed_at.value();
    if row.as_ref().is_some_and(is_continued) {
        return Ok(());
    }
    gw.team().requests.lock().remove(sid);
    gw.team().progress.lock().remove(sid);
    let Some(mut row) = row else {
        return Ok(());
    };
    if status.is_terminal() {
        gw.services()
            .shell
            .work(sid.into(), crate::services::WorkCall::OwnerEnded)
            .await?;
        release_later(gw, sid);
    }
    loop {
        let has_no_verdict = row.role == Some(AgentRole::Verify) && row.outcome.is_none();
        let status = if row.status == AgentStatus::Cancelled {
            AgentStatus::Cancelled
        } else if status == AgentStatus::Completed && has_no_verdict {
            AgentStatus::Failed
        } else {
            status
        };
        let result = if row.result.is_none() {
            let after = previous.resumed_turns.unwrap_or_default();
            let content = store.agent_answer(sid.into(), after).await?;
            content.as_deref().and_then(first_line)
        } else {
            None
        };
        // The leader turns of the row stay: a turn of the child is not one of them.
        let change = AgentPatch {
            expected_status: Some(row.status),
            finished_at: Some(gw.ports().clock.wall_ms()),
            result,
            ..status.into()
        };
        // A row whose status changed in the meantime comes back as it is.
        let Some(next) = store.agent_patch(sid.into(), change).await? else {
            return Ok(());
        };
        if is_continued(&next) {
            return Ok(());
        }
        row = next;
        if row.status == status {
            break;
        }
    }
    settle_attempts(gw, &row).await?;
    changed_row(gw, &row).await?;
    advance_waiting(gw, row.leader_id.as_str()).await
}

/// The result of a child that reported none: the first line of its answer.
fn first_line(content: &[Block]) -> Option<String> {
    let answer = answer_text(content)?;
    let line = answer.lines().find(|line| !line.trim().is_empty())?;
    Some(line.trim().chars().take(400).collect())
}

/// Stop active attempts when the user stops a leader turn, not during shutdown.
#[inline(never)]
pub async fn stop_children(gw: &Gateway, leader: &str) -> Result<(), ApiError> {
    let stopping = &gw.team().stopping;
    if !stopping.lock().insert(leader.into()) {
        return Ok(());
    }
    struct Stop<'a>(&'a Lock<BTreeSet<String>>, &'a str);
    impl Drop for Stop<'_> {
        fn drop(&mut self) {
            self.0.lock().remove(self.1);
        }
    }
    let _stop = Stop(stopping, leader);
    let rows = gw.services().store.agent_list(leader.into()).await?;
    let mut failure = None;
    for row in rows {
        if row.status.is_terminal() || row.parent_id.as_str() != leader {
            continue;
        }
        // The stop of one child can change the rows after it.
        let stopped = match controlled(gw, leader, row.session_id.as_str()).await {
            Ok(row) => cancel_child(gw, row).await.map(|_| ()),
            Err(error) => Err(error),
        };
        if let Err(error) = stopped {
            failure.get_or_insert(error);
        }
    }
    failure.map_or(Ok(()), Err)
}

/// Fail admissions lost before the previous leader activation ended. The host
/// calls this before exposing the new Council context, so waiting tasks cannot
/// be promoted concurrently by a child finishing in the old team.
pub async fn recover_queued(gw: &Gateway, leader: &str) -> Result<(), ApiError> {
    let store = &gw.services().store;
    for row in store.agent_list(leader.into()).await? {
        if row.status != AgentStatus::Queued {
            continue;
        }
        let child = row.session_id.as_str();
        let has_turn = store
            .session_get(child.into())
            .await?
            .and_then(|facts| u64::try_from(facts.turn_count).ok())
            .is_some_and(|turns| turns > row.earlier_turns());
        if has_turn || gw.services().turns.has_pending_turn(child).await? {
            continue;
        }
        fail_dispatch(
            gw,
            &row,
            "The previous leader turn ended before dispatching this task. Run it again.",
        )
        .await?;
        // A crash between publishing and admission can also leave a wake behind.
        if let Some(record) = store
            .council_replay(leader.into(), delegation_key(&row))
            .await?
        {
            store
                .council_unavailable(record.entry.entry_id, child.into())
                .await?;
        }
    }
    Ok(())
}

/// Move waiting tasks into slots freed by completed or refused attempts.
pub async fn advance_waiting(gw: &Gateway, leader: &str) -> Result<(), ApiError> {
    let Some(mut pass) = Pass::start(&gw.team().advancing, leader) else {
        return Ok(());
    };
    loop {
        if gw.team().stopping.lock().contains(leader) {
            return Ok(());
        }
        promote_waiting(gw, leader).await?;
        if pass.is_done() {
            return Ok(());
        }
    }
}

/// One pass for each leader. A second caller asks the first one to look again.
struct Pass<'a> {
    passes: &'a Lock<BTreeMap<String, bool>>,
    leader: Option<&'a str>,
}

impl<'a> Pass<'a> {
    fn start(passes: &'a Lock<BTreeMap<String, bool>>, leader: &'a str) -> Option<Self> {
        let mut open = passes.lock();
        if let Some(is_asked) = open.get_mut(leader) {
            *is_asked = true;
            return None;
        }
        open.insert(leader.into(), false);
        Some(Self {
            passes,
            leader: Some(leader),
        })
    }

    /// End the pass unless a caller asked meanwhile. Both happen in one step, so
    /// no request falls between the last look and the end.
    fn is_done(&mut self) -> bool {
        let Some(leader) = self.leader else {
            return true;
        };
        let mut open = self.passes.lock();
        if open.get_mut(leader).is_some_and(std::mem::take) {
            return false;
        }
        open.remove(leader);
        self.leader = None;
        true
    }
}

impl Drop for Pass<'_> {
    fn drop(&mut self) {
        if let Some(leader) = self.leader {
            self.passes.lock().remove(leader);
        }
    }
}

async fn promote_waiting(gw: &Gateway, leader: &str) -> Result<(), ApiError> {
    let store = &gw.services().store;
    let mut rows = store.agent_list(leader.into()).await?;
    let mut slots = MAX_ACTIVE_CHILDREN.saturating_sub(active_count(&rows));
    // The store returns newest first. Schedule earlier tasks first.
    rows.sort_by_key(|row| row.id);
    for i in 0..rows.len() {
        let Some(row) = rows.get(i) else {
            break;
        };
        if row.status != AgentStatus::Waiting {
            continue;
        }
        let deps: Vec<_> = row
            .after
            .iter()
            .flatten()
            .filter_map(|id| {
                rows.iter()
                    .find(|other| other.id == Some(*id) && other.parent_id == row.parent_id)
            })
            .map(|dep| dep.status)
            .collect();
        let status = dependency_status(&deps);
        let can_start = || {
            let turns = &gw.services().turns;
            slots > 0 && turns.parent_context(row.parent_id.as_str()).is_some()
        };
        if status == AgentStatus::Waiting || status == AgentStatus::Queued && !can_start() {
            continue;
        }
        let patch = AgentPatch {
            expected_status: Some(AgentStatus::Waiting),
            ..status.into()
        };
        let Some(next) = store.agent_patch(row.session_id.to_string(), patch).await? else {
            continue;
        };
        let next = settle_promotion(gw, next).await?;
        if next.status.is_active() {
            slots = slots.saturating_sub(1);
        }
        if let Some(slot) = rows.get_mut(i) {
            *slot = next;
        }
    }
    Ok(())
}

async fn settle_promotion(gw: &Gateway, next: Agent) -> Result<Agent, ApiError> {
    if next.status == AgentStatus::Queued {
        if let Err(error) = delegate(gw, &next).await {
            return fail_dispatch(gw, &next, error.message()).await;
        }
    } else if next.status == AgentStatus::Blocked {
        settle_attempts(gw, &next).await?;
    }
    changed_row(gw, &next).await?;
    Ok(next)
}

/// A Council call of a guest.
#[derive(Clone, Copy)]
enum GuestCall {
    Team(Command),
    Read(ReadKind, &'static [&'static str]),
    Publish,
    Cancel,
    Changed,
    Ask,
    Result,
}

impl GuestCall {
    fn named(name: &str) -> Option<Self> {
        let entries = &["after", "thread_id", "space_id", "limit"];
        Some(match name {
            "council.run" => Self::Team(Command::Run),
            "council.answer" => Self::Team(Command::Answer),
            "council.record" => Self::Team(Command::Record),
            "council.read" => Self::Read(ReadKind::Entries, entries),
            "council.get" => Self::Read(ReadKind::Entry, &["entry_id", "space_id"]),
            "council.members" => Self::Read(ReadKind::Members, &["space_id"]),
            "council.threads" => Self::Read(ReadKind::Threads, &["after", "space_id", "limit"]),
            "council.publish" => Self::Publish,
            "council.cancel" => Self::Cancel,
            "council.changed" => Self::Changed,
            "council.ask" => Self::Ask,
            "council.result" => Self::Result,
            _ => return None,
        })
    }
}

/// What a Council call of a guest answers.
#[derive(Debug, Serialize)]
#[serde(untagged)]
pub enum GuestAnswer {
    Team(Done),
    Read(ReadAnswer),
    Published(Box<CouncilEntry>),
    Cancelled(AgentCancelled),
    Watch(Box<CouncilWatchTask>),
    /// The answer of the parent, or null without one.
    Reply(Option<String>),
    Reported,
}

/// Execute a guest Council call for a session verified by the runtime host.
/// The host, not guest arguments, supplies both the session and its activation.
/// `waiting` gets only the time in the admitted Council reply wait.
pub async fn host_call(
    gw: &Gateway,
    sid: &str,
    activation: &str,
    name: &str,
    args: Map<String, Value>,
    waiting: &(dyn Fn(bool) + Sync),
) -> Result<GuestAnswer, ApiError> {
    #[derive(Default, Deserialize)]
    #[serde(default)]
    struct Cursor {
        after: Sent<String>,
    }
    require_activation(gw, sid, activation)?;
    let call = GuestCall::named(name).ok_or_else(|| invalid("Unknown Council host call"))?;
    Ok(match call {
        GuestCall::Team(command) => GuestAnswer::Team(operation(gw, sid, command, args).await?),
        GuestCall::Read(kind, fields) => {
            let request = council::sent(args, fields)?;
            GuestAnswer::Read(council::read(gw, sid, kind, request).await?)
        }
        GuestCall::Publish => {
            let mut message = Message::read(args, Purpose::Talk)?;
            message.activation_id = Some(activation.into());
            GuestAnswer::Published(Box::new(council::publish(gw, sid, message).await?))
        }
        GuestCall::Cancel => GuestAnswer::Cancelled(cancel_by_id(gw, sid, args).await?),
        GuestCall::Changed => {
            let Cursor { after } = sent(args, &["after"])?;
            GuestAnswer::Watch(Box::new(gw.team().changed(gw, sid, after).await?))
        }
        GuestCall::Ask => GuestAnswer::Reply(ask(gw, sid, activation, args, waiting).await?),
        GuestCall::Result => {
            report_result(gw, sid, args).await?;
            GuestAnswer::Reported
        }
    })
}

async fn report_result(gw: &Gateway, sid: &str, args: Map<String, Value>) -> Result<(), ApiError> {
    #[derive(Default, Deserialize)]
    #[serde(default)]
    struct Report {
        text: Sent<String>,
        outcome: Sent<AgentOutcome>,
    }
    let report: Report = sent(args, &["text", "outcome"])?;
    let text = one_line(report.text, "text", 400)?;
    let store = &gw.services().store;
    let Some(row) = store.agent_get(sid.into()).await? else {
        return Err(invalid("Only a subagent can report a result"));
    };
    let outcome = match report.outcome {
        Sent::Absent => None,
        Sent::Value(outcome) => Some(outcome),
        Sent::Null | Sent::Wrong => return Err(invalid("Outcome must be passed or failed")),
    };
    let patch = AgentPatch {
        result: Some(text),
        outcome,
        ..AgentPatch::default()
    };
    let row = store.agent_patch(sid.into(), patch).await?.unwrap_or(row);
    changed_row(gw, &row).await
}

fn require_activation(gw: &Gateway, sid: &str, activation: &str) -> Result<(), ApiError> {
    if gw
        .services()
        .turns
        .parent_context(sid)
        .is_some_and(|ctx| ctx.activation_id == activation)
    {
        Ok(())
    } else {
        Err(conflict(
            "inactive-session",
            "Council author is not in this active execution",
        ))
    }
}

/// A `timeout` in seconds, rounded up to a whole second.
fn timeout(field: &Sent<f64>, name: &str, default: u64) -> Result<u64, ApiError> {
    if field.is_absent() {
        return Ok(default);
    }
    let seconds = field.value().filter(|n| (1.0..=1800.0).contains(*n));
    let whole = seconds.and_then(|n| (1u32..=1800).find(|&s| f64::from(s) >= *n));
    let whole = whole.map(u64::from);
    whole.ok_or_else(|| invalid(format!("{name} must be a number of seconds from 1 to 1800")))
}

async fn has_open_children(gw: &Gateway, actor: &str) -> Result<bool, ApiError> {
    let rows = gw.services().store.agent_list(actor.into()).await?;
    Ok(rows
        .iter()
        .any(|row| row.parent_id.as_str() == actor && !row.status.is_terminal()))
}

async fn ask(
    gw: &Gateway,
    sid: &str,
    activation: &str,
    args: Map<String, Value>,
    waiting: &(dyn Fn(bool) + Sync),
) -> Result<Option<String>, ApiError> {
    #[derive(Default, Deserialize)]
    #[serde(default)]
    struct Ask {
        question: Sent<String>,
        reply_timeout: Sent<f64>,
    }
    let store = &gw.services().store;
    let Some(child) = store.agent_get(sid.into()).await? else {
        return Err(invalid("Only a subagent can ask its parent"));
    };
    let parent = child.parent_id.as_str();
    if gw.services().turns.parent_context(parent).is_none() {
        return Ok(None);
    }
    if gw.team().requests.lock().contains_key(sid) {
        return Err(conflict(
            "pending-request",
            "The subagent already has an open request",
        ));
    }
    let asked: Ask = sent(args, &["question", "reply_timeout"])?;
    let seconds = timeout(&asked.reply_timeout, "reply_timeout", 600)?;
    let question = bounded(asked.question, "question", 8192)?;
    let mut message = Message::new(question.clone(), Some(activation.into()));
    message.ping = Some(Ping::Sessions(vec![parent.into()]));
    message.reply_required = true;
    let id = council::publish(gw, sid, message).await?.entry_id;
    gw.team().open(parent, sid, id, &question);
    struct Close<'a>(&'a Team, &'a str, u64);
    impl Drop for Close<'_> {
        fn drop(&mut self) {
            self.0
                .requests
                .lock()
                .retain(|sid, req| sid != self.1 || req.entry != self.2);
        }
    }
    let close = Close(gw.team(), sid, id);
    changed_row(gw, &child).await?;
    let clock = &gw.ports().clock;
    let deadline = clock.monotonic_ms().saturating_add(seconds * 1000);
    let reply = loop {
        if let Some(row) = store.agent_get(sid.into()).await?
            && row.status == AgentStatus::Cancelled
        {
            break None;
        }
        if let Some(entry) = store.council_get(id).await?
            && let Some(reply) = entry
                .replies
                .iter()
                .flatten()
                .find(|reply| reply.session_id == child.parent_id)
                .and_then(|reply| reply.reply_entry_id)
        {
            store.council_deliver_reply(sid.into(), reply).await?;
            break store.council_get(reply).await?.map(|entry| entry.content);
        }
        let turns = &gw.services().turns;
        if (turns.parent_context(parent).is_none() && !turns.waits_for_person(parent))
            || clock.monotonic_ms() >= deadline
        {
            break None;
        }
        waiting(true);
        clock.sleep(50).await;
        waiting(false);
    };
    // If the caller drops this call, the row keeps the question until its next change.
    drop(close);
    changed_row(gw, &child).await?;
    Ok(reply)
}

fn attempt_task(id: &str, attempt: &Attempt) -> Task {
    let state = match &attempt.record {
        None => TaskState::Running,
        Some(record) if record.status == AgentRecordStatus::Cancelled => TaskState::Cancelled,
        Some(_) => TaskState::Done,
    };
    Task {
        id: id.into(),
        session_id: attempt.owner.as_str().into(),
        kind: TaskKind::Subagent,
        name: format!("{id} council.run()"),
        label: None,
        state,
        origin: TaskOrigin::default(),
        started_at: attempt.started_at,
        ended_at: attempt.ended_at,
        cancel_reason: None,
        error: None,
        view_ids: Vec::new(),
        detached: attempt.detached,
    }
}

async fn announce_attempt(gw: &Gateway, owner: &str, id: &str) -> Result<(), ApiError> {
    let key = format!("{owner}:{id}");
    let entry = gw.team().attempts.lock().get(&key).cloned();
    if let Some(a) = entry {
        let task = attempt_task(id, &a);
        task_event(gw, owner, Payload::TaskStarted, task).await?;
        // A child that ended meanwhile can have sent its end first. The end must be last.
        let latest = gw.team().attempts.lock().get(&key).cloned();
        if let Some(ended) = latest.filter(|a| a.record.is_some()) {
            let task = attempt_task(id, &ended);
            return task_event(gw, owner, Payload::TaskEnded, task).await;
        }
        let current = gw.services().store.agent_get(a.child).await?;
        if let Some(current) = current.filter(|row| row.status.is_terminal()) {
            settle_attempts(gw, &current).await?;
        }
    }
    Ok(())
}

async fn task_event(
    gw: &Gateway,
    owner: &str,
    event: fn(TaskChanged) -> Payload,
    task: Task,
) -> Result<(), ApiError> {
    gw.services()
        .events
        .publish_view(
            Some(owner),
            gw.ports().clock.wall_ms(),
            event(TaskChanged { task }),
            false,
        )
        .await
}

async fn settle_attempts(gw: &Gateway, row: &Agent) -> Result<(), ApiError> {
    let is_open = |a: &Attempt| a.child == row.session_id.as_str() && a.record.is_none();
    if !gw.team().attempts.lock().values().any(is_open) {
        return Ok(());
    }
    let rec = record(gw, row).await?;
    let events = {
        let mut attempts = gw.team().attempts.lock();
        attempts
            .iter_mut()
            .filter(|(_, a)| is_open(a))
            .filter_map(|(key, a)| {
                a.record = Some(rec.clone());
                a.ended_at = Some(wall_at(gw));
                Some((a.owner.clone(), attempt_task(key.rsplit_once(':')?.1, a)))
            })
            .collect::<Vec<_>>()
    };
    gw.team().wake();
    for (owner, task) in events {
        task_event(gw, &owner, Payload::TaskEnded, task).await?;
    }
    Ok(())
}

async fn ready_watch(gw: &Gateway, sid: &str, id: &str) -> Result<Option<Ready>, ApiError> {
    let key = (sid.into(), id.into());
    let Some(watch) = gw.team().watches.lock().get(&key).cloned() else {
        return Err(invalid("No task has that id"));
    };
    if watch.ready.is_some() {
        return Ok(watch.ready);
    }
    let pings = take_pings(gw, sid, &council_logs(gw, sid).await?).await?;
    if pings.is_empty() && (has_open_children(gw, sid).await? || (!watch.children && watch.council))
    {
        return Ok(None);
    }
    let mut batch = gw.team().batch(gw.team().epoch(gw)?, sid, watch.since);
    let mut watches = gw.team().watches.lock();
    let w = watches
        .get_mut(&key)
        .ok_or_else(|| invalid("No task has that id"))?;
    match &mut w.ready {
        // Another read settled the watch meanwhile: keep the pings this read took.
        Some(Ready::Batch(ready)) => ready.pings.extend(pings),
        Some(Ready::Cancelled) => {}
        None => {
            batch.pings = pings;
            w.ready = Some(Ready::Batch(batch));
        }
    }
    Ok(w.ready.clone())
}

/// The Council logs whose pings reach `sid`. An unsaved session has none.
async fn council_logs(gw: &Gateway, sid: &str) -> Result<Vec<String>, ApiError> {
    match council::scopes(gw, sid).await {
        Ok(scopes) => Ok(scopes.active()),
        Err(error) if error.status == 404 => Ok(Vec::new()),
        Err(error) => Err(error),
    }
}

/// Take the pings that wait for `sid` in `logs`, as delivered to its running turn.
async fn take_pings(
    gw: &Gateway,
    sid: &str,
    logs: &[String],
) -> Result<Vec<CouncilPing>, ApiError> {
    let turn = gw
        .services()
        .turns
        .parent_context(sid)
        .map(|context| context.turn_id);
    let at = gw.ports().clock.wall_ms();
    let store = &gw.services().store;
    let mut pings = Vec::new();
    for log in logs {
        pings.extend(
            store
                .council_take_pings(sid.into(), log.clone(), turn.clone(), at)
                .await?,
        );
    }
    pings.sort_by_key(|ping| ping.entry_id);
    Ok(pings)
}

/// The leader turn, as `tN`, whose cancellation ended Task `id` of `sid`.
/// A guest loses its handles with a cancelled turn; this names why.
pub async fn cancelled_turn(gw: &Gateway, sid: &str, id: &str) -> Result<Option<String>, ApiError> {
    let child = gw
        .team()
        .attempts
        .lock()
        .get(&format!("{sid}:{id}"))
        .map(|a| a.child.clone());
    let Some(child) = child else {
        return Ok(None);
    };
    let store = &gw.services().store;
    let row = store
        .agent_get(child)
        .await?
        .filter(|row| row.status == AgentStatus::Cancelled && row.leader_id.as_str() == sid);
    let Some(turn) = row.as_ref().and_then(|row| row.turns().last()) else {
        return Ok(None);
    };
    Ok(store
        .session_turns(sid.into())
        .await?
        .iter()
        .find(|row| row.turn_id.as_str() == turn.as_str())
        .and_then(|row| row.position)
        .map(|n| Ref::Turn(n).to_string()))
}

/// Select the state that the guest needs for this operation.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum GuestTask {
    Await,
    /// The state, with the current record as `snapshot`.
    Inspect,
}

/// Cancel a Task that this session owns. False when it had already ended.
pub async fn cancel_task(
    gw: &Gateway,
    sid: &str,
    activation: &str,
    id: &str,
) -> Result<bool, ApiError> {
    require_activation(gw, sid, activation)?;
    if let Some(watch) = gw.team().watches.lock().get_mut(&(sid.into(), id.into())) {
        let cancelled = watch.ready.is_none();
        if cancelled {
            watch.ready = Some(Ready::Cancelled);
        }
        gw.team().wake();
        return Ok(cancelled);
    }
    let attempt = gw
        .team()
        .attempts
        .lock()
        .get(&format!("{sid}:{id}"))
        .cloned()
        .ok_or_else(|| invalid("No subagent task has that id"))?;
    if attempt.record.is_some() {
        return Ok(false);
    }
    let row = controlled(gw, sid, &attempt.child).await?;
    Ok(!cancel_child(gw, row).await?.cancelled.is_empty())
}

/// The state of a Task for the guest that owns it.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize)]
#[serde(rename_all = "lowercase")]
pub enum GuestState {
    Running,
    Done,
    Cancelled,
    /// The leader continued without the running attempt.
    Detached,
    Missing,
}

/// What a Task of `council.run` or `council.changed` gives.
#[derive(Clone, Debug, PartialEq, Serialize)]
#[serde(untagged)]
pub enum GuestValue {
    Record(Box<AgentRecord>),
    Batch(CouncilReadiness),
}

/// `session-services.json` `/$defs/task_outcome`, for the Tasks of the Council.
#[derive(Clone, Debug, PartialEq, Serialize)]
pub struct GuestOutcome {
    pub state: GuestState,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub value: Option<GuestValue>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub snapshot: Option<GuestValue>,
}

impl From<GuestState> for GuestOutcome {
    fn from(state: GuestState) -> Self {
        Self {
            state,
            value: None,
            snapshot: None,
        }
    }
}

impl GuestOutcome {
    fn done(value: GuestValue) -> Self {
        Self {
            value: Some(value),
            ..GuestState::Done.into()
        }
    }

    /// The end of a subagent. A cancelled one gives no value.
    fn ended(record: AgentRecord) -> Self {
        if record.status == AgentRecordStatus::Cancelled {
            GuestState::Cancelled.into()
        } else {
            Self::done(GuestValue::Record(Box::new(record)))
        }
    }
}

/// Read an attempt or a watch from the active guest without parking the worker.
pub async fn guest_task(
    gw: &Gateway,
    sid: &str,
    activation: &str,
    id: &str,
    mode: GuestTask,
) -> Result<GuestOutcome, ApiError> {
    require_activation(gw, sid, activation)?;
    let key = format!("{sid}:{id}");
    let Some(attempt) = gw.team().attempts.lock().get(&key).cloned() else {
        return guest_watch(gw, sid, id, mode).await;
    };
    let is_inspected = mode == GuestTask::Inspect;
    let with_snapshot = |outcome: GuestOutcome, record: AgentRecord| GuestOutcome {
        snapshot: is_inspected.then(|| GuestValue::Record(Box::new(record))),
        ..outcome
    };
    if let Some(record) = attempt.record {
        return Ok(with_snapshot(GuestOutcome::ended(record.clone()), record));
    }
    let Some(row) = gw.services().store.agent_get(attempt.child.clone()).await? else {
        return Ok(GuestState::Missing.into());
    };
    if row.status.is_terminal() {
        let record = record(gw, &row).await?;
        return Ok(with_snapshot(GuestOutcome::ended(record.clone()), record));
    }
    if is_inspected {
        let record = record(gw, &row).await?;
        return Ok(with_snapshot(GuestState::Running.into(), record));
    }
    if !gw.team().requests.lock().contains_key(&attempt.child) {
        return Ok(GuestState::Running.into());
    }
    if let Some(attempt) = gw.team().attempts.lock().get_mut(&key) {
        attempt.detached = true;
    }
    Ok(GuestState::Detached.into())
}

async fn guest_watch(
    gw: &Gateway,
    sid: &str,
    id: &str,
    mode: GuestTask,
) -> Result<GuestOutcome, ApiError> {
    let key = (sid.into(), id.into());
    if !gw.team().watches.lock().contains_key(&key) {
        return Ok(GuestState::Missing.into());
    }
    Ok(match ready_watch(gw, sid, id).await? {
        None => GuestState::Running.into(),
        Some(Ready::Cancelled) => GuestState::Cancelled.into(),
        Some(Ready::Batch(batch)) => {
            let batch = GuestValue::Batch(batch);
            GuestOutcome {
                snapshot: (mode == GuestTask::Inspect).then(|| batch.clone()),
                ..GuestOutcome::done(batch)
            }
        }
    })
}

pub(crate) async fn task_status(
    gw: &Gateway,
    owner: &str,
    id: &str,
    include_record: bool,
) -> Result<Option<TaskStatus>, ApiError> {
    let key = format!("{owner}:{id}");
    let Some(attempt) = gw.team().attempts.lock().get(&key).cloned() else {
        return Ok(None);
    };
    let child = attempt.child.clone();
    let Some(row) = gw.services().store.agent_get(child).await? else {
        return Ok(None);
    };
    let mut reply = TaskStatus::new(attempt_task(id, &attempt));
    if include_record {
        reply.record = Some(match attempt.record {
            Some(saved) => saved,
            None => record(gw, &row).await?,
        });
    }
    Ok(Some(reply))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        store::StoreFuture,
        testing::{object, race},
    };
    use serde_json::json;
    use std::sync::atomic::{AtomicU64, AtomicUsize, Ordering};

    fn child(id: &str, team: &str, status: AgentStatus) -> Agent {
        let leader = || "leader".into();
        let (title, task) = ("Check".to_owned(), "check".to_owned());
        Agent {
            iterations_used: 1,
            ..Agent::new(
                id.into(),
                leader(),
                leader(),
                team.into(),
                title,
                task,
                status,
            )
        }
    }

    fn reply_to(id: u64) -> CouncilEntry {
        let entry = json!({"entry_id":8,"thread_id":7,"space_id":"space","content":"yes","ping":[],
            "author_session_id":"leader","created_at":1,"source":"host","reply_to":id});
        serde_json::from_value(entry).unwrap()
    }

    #[test]
    fn a_sticky_account_leads_and_keeps_the_same_model_on_the_other_accounts() {
        let pin = |provider: &str, model: &str| ModelPref::new(provider.into(), model.into());
        let priority = |account: Option<&str>| {
            let account = account.map(str::to_owned);
            let routes = vec![pin("p", "astra"), pin("q", "opus")];
            json!(Sticky { routes, account }.priority())
        };
        assert_eq!(
            priority(Some("b")),
            json!([{"provider":"p","account":"b","model":"astra"},
                {"provider":"p","model":"astra"},{"provider":"q","model":"opus"}])
        );
        assert_eq!(
            priority(None),
            json!([{"provider":"p","model":"astra"},{"provider":"q","model":"opus"}])
        );
    }

    #[test]
    fn a_setting_can_limit_an_entry_to_one_account() {
        let on = |account: &str, model: &str| ModelPref {
            account: Some(account.into()),
            ..ModelPref::new("p".into(), model.into())
        };
        let each = |model: &str| ModelPref::new("p".into(), model.into());
        let setting = json!({"mode":"custom","custom":[
            {"provider":"p","model":"astra","account":"b"}, {"provider":"p","model":"opus"}]});
        let wanted = Priority::of(&setting);
        let row = |is_usable| RouteRow {
            provider: "p".into(),
            is_usable,
            models: vec!["astra".into(), "opus".into()],
        };
        let routes = |spent: Option<&str>, is_usable| {
            ordered_routes(wanted.models(), &[row(is_usable)], |_, id| {
                id != spent || spent.is_none()
            })
        };
        assert_eq!(routes(None, true), [on("b", "astra"), each("opus")]);
        assert_eq!(routes(Some("b"), true), [each("opus")]);
        // The sign-in of the primary says nothing of account `b`.
        assert_eq!(routes(None, false), [on("b", "astra")]);

        // An entry for one account has no entry for the others behind it.
        let sticky = Sticky {
            routes: routes(None, true),
            account: Some("b".into()),
        };
        assert_eq!(sticky.priority(), [on("b", "astra"), each("opus")]);

        // A session stays on an entry only when that entry allows its account.
        let last = |account: Option<&str>| TurnRoute {
            provider: "p".into(),
            model: "astra".into(),
            account: account.map(Into::into),
        };
        let kept = |account: Option<&str>| {
            let mut routes = [each("opus"), on("a", "astra"), on("b", "astra")];
            keep_first(&mut routes, &last(account), |_| Some("a".into()));
            routes[0].clone()
        };
        assert_eq!(kept(Some("b")), on("b", "astra"));
        assert_eq!(kept(None), on("a", "astra"));
        assert_eq!(kept(Some("c")), each("opus"));
    }

    /// The rows in the store have the digest of the fields in the order of the SDK.
    #[test]
    fn a_spawn_digest_does_not_depend_on_the_order_of_the_fields() {
        let row = r#"{"task":"Check","title":"Parser","role":"verify","key":"k"}"#;
        for args in [
            json!({"task":"Check","title":" Parser ","role":"verify","key":"k"}),
            json!({"key":"k","role":"verify","title":"Parser","task":"Check"}),
        ] {
            let request = read_spawn(object(args), false).unwrap();
            assert_eq!(request.fingerprint(), sha256_hex(row.as_bytes()));
        }
    }

    #[test]
    fn long_subagent_titles_do_not_reject_the_batch_or_shorten_the_task() {
        let task = "Verify the changes on both hosts. ".repeat(10);
        for batch in [false, true] {
            let args = |title: Value| object(json!({"task":task, "title":title}));
            let request = read_spawn(args("Ł".repeat(65).into()), batch).unwrap();
            assert_eq!(request.task, task);
            assert_eq!(request.title.chars().count(), 60);
            for invalid in [json!(null), json!(" "), json!("two\nlines"), json!(42)] {
                assert!(read_spawn(args(invalid), batch).is_err());
            }
            // A title is never optional.
            assert!(read_spawn(object(json!({ "task": task })), batch).is_err());
        }
    }

    #[test]
    fn a_detached_attempt_stays_detached_until_it_ends() {
        let team = Team::default();
        let attempt = Attempt {
            owner: "leader".into(),
            child: "child".into(),
            started_at: 1,
            ended_at: None,
            record: None,
            detached: false,
        };
        team.attempts.lock().insert("leader:a1".into(), attempt);
        assert!(!team.is_detached("child"));
        team.attempts.lock().get_mut("leader:a1").unwrap().detached = true;
        assert!(team.is_detached("child"));
        assert!(!team.is_detached("leader"));
        assert!(attempt_task("a1", &team.attempts.lock()["leader:a1"]).detached);
        let record = AgentRecord::new("child".into(), AgentRecordStatus::Completed);
        team.attempts.lock().get_mut("leader:a1").unwrap().record = Some(record);
        assert!(!team.is_detached("child"));
    }

    #[test]
    fn parent_checkpoint_projects_only_when_requested() {
        let reads = Arc::new(AtomicUsize::new(0));
        let tracked = reads.clone();
        let checkpoint = ParentCheckpoint::defer(move || {
            tracked.fetch_add(1, Ordering::SeqCst);
            Some("Keep this input".to_owned())
        });
        let snapshot = checkpoint.clone();
        assert_eq!(reads.load(Ordering::SeqCst), 0);
        assert_eq!(snapshot.project().unwrap(), "Keep this input");
        assert_eq!(reads.load(Ordering::SeqCst), 1);
    }

    #[test]
    fn only_a_delivered_and_unanswered_child_question_can_suspend_the_leader() {
        let team = Team::default();
        team.open("leader", "child", 7, "May I?");
        assert!(!team.has_open_question("leader", 6));
        assert!(!team.has_open_question("other", 8));
        assert!(team.has_open_question("leader", 7));
        team.published(&reply_to(7));
        assert!(!team.has_open_question("leader", 8));
    }

    #[test]
    fn finished_dependency_does_not_block_an_unfinished_sibling() {
        use AgentStatus::{Blocked, Completed, Failed, Queued, Running, Waiting};
        assert_eq!(dependency_status(&[Completed]), Queued);
        assert_eq!(dependency_status(&[Completed, Running]), Waiting);
        assert_eq!(dependency_status(&[Completed, Running, Failed]), Blocked);
    }

    #[test]
    fn a_pass_never_ends_over_a_new_request() {
        race(
            || {
                let passes = Lock::new(BTreeMap::from([("leader".to_owned(), false)]));
                (passes, AtomicU64::new(0))
            },
            |(passes, looks)| {
                let mut pass = Pass {
                    passes,
                    leader: Some("leader"),
                };
                while !pass.is_done() {
                    looks.fetch_add(1, Ordering::SeqCst);
                }
            },
            |(passes, looks)| {
                // Either the first pass looks again or this caller has its own.
                if let Some(mut pass) = Pass::start(passes, "leader") {
                    looks.fetch_add(1, Ordering::SeqCst);
                    assert!(pass.is_done());
                }
            },
            |(passes, looks)| {
                assert!(passes.lock().is_empty());
                assert_eq!(looks.into_inner(), 1);
            },
        );
    }

    #[test]
    fn a_reader_never_passes_a_request_that_is_not_there() {
        race(
            Team::default,
            |team| team.open("leader", "one", 1, "?"),
            |team| team.open("leader", "two", 2, "?"),
            |team| {
                let batch = team.batch("epoch", "leader", 0);
                assert_eq!(batch.cursor, "epoch:leader:2");
                assert_eq!(batch.requests.len(), 2);
            },
        );
    }

    #[test]
    fn ready_watch_keeps_the_request_after_reply_and_is_scoped_to_owner() {
        let team = Team::default();
        team.epoch.set("epoch".into()).unwrap();
        for owner in ["leader", "other"] {
            team.watches.lock().insert(
                (owner.into(), "w1".into()),
                Watch {
                    since: 0,
                    ready: None,
                    council: false,
                    children: true,
                },
            );
        }
        team.open("leader", "child", 7, "May I?");
        team.published(&reply_to(7));
        let watches = team.watches.lock();
        let Some(Ready::Batch(batch)) = &watches[&("leader".into(), "w1".into())].ready else {
            panic!("the watch is not ready");
        };
        assert_eq!(
            json!(batch),
            json!({"cursor":"epoch:leader:1","requests":[{"session_id":"child","entry_id":7}],"pings":[]})
        );
        assert!(watches[&("other".into(), "w1".into())].ready.is_none());
        drop(watches);
        team.end_watches("leader");
        assert_eq!(team.watches.lock().len(), 1);
    }

    #[test]
    fn recommended_anthropic_routes_prefer_current_models_and_keep_older_catalogs() {
        for provider in ["anthropic", "anthropic-coding-plan"] {
            for (preset, family) in [
                ("quality", "opus"),
                ("balanced", "sonnet"),
                ("cost", "sonnet"),
            ] {
                let wanted = Priority::of(&json!({"mode":"recommended","preset":preset}));
                let wanted = wanted.models();
                let current = format!("claude-{family}-5-6");
                let previous = format!("claude-{family}-5-5");
                for models in [
                    vec![previous.as_str(), current.as_str()],
                    vec![previous.as_str()],
                ] {
                    let fleet = crate::testing::fleet(&[(provider, &models)]);
                    let rows = RouteRow::from_fleet(&fleet, wanted);
                    let routes = ordered_routes(wanted, &rows, |_, _| true);
                    assert_eq!(routes[0].model, *models.last().unwrap());
                    assert_eq!(routes.len(), models.len());
                }
            }
        }
    }

    #[test]
    fn priority_uses_the_project_catalog_and_skips_exhausted_providers() {
        let fleet = crate::testing::fleet(&[
            (
                "openai-codex",
                &["gpt-6-luna", "gpt-6.2-sol", "gpt-6.3-astra"],
            ),
            ("other", &["local"]),
        ]);
        for (preset, model) in [
            ("quality", "gpt-6.3-astra"),
            ("balanced", "gpt-6.2-sol"),
            ("cost", "gpt-6-luna"),
        ] {
            let setting = json!({"mode":"recommended", "preset":preset,"custom":[]});
            let wanted = Priority::of(&setting);
            let rows = RouteRow::from_fleet(&fleet, wanted.models());
            let routes = ordered_routes(wanted.models(), &rows, |_, _| true);
            assert_eq!(routes[0].model, model);
        }
        let custom = json!({"mode":"custom","preset":"balanced","custom":[
            {"provider":"other","model":"missing"}, {"provider":"other","model":"local"},
            {"provider":"openai-codex","model":"gpt-6-luna"}]});
        let wanted = Priority::of(&custom);
        let rows = RouteRow::from_fleet(&fleet, wanted.models());
        let routes = ordered_routes(wanted.models(), &rows, |id, _| id != "other");
        assert_eq!(routes.len(), 1);
        assert_eq!(routes[0].model, "gpt-6-luna");
        let routes = ordered_routes(wanted.models(), &rows, |_, _| false);
        assert_eq!(routes[0].model, "local");
    }

    /// Rule 6: a project provider that its project's health blocks is skipped when routes
    /// are chosen, as a blocked machine provider is.
    #[test]
    fn a_blocked_project_provider_is_skipped_when_routes_are_chosen() {
        use crate::{
            Config, Ports,
            ports::Readiness,
            services::{ApiFuture, Routing, Services},
            testing::{CountedIds, InlineSpawner, ManualClock, ready},
        };
        use std::{collections::BTreeSet, sync::Arc};

        struct Fleet;
        impl Routing for Fleet {
            fn project_blocked<'a>(&'a self, session: &'a str) -> ApiFuture<'a, BTreeSet<String>> {
                let blocked = (session == "s").then(|| "project".to_owned());
                Box::pin(async move { Ok(blocked.into_iter().collect()) })
            }
        }
        let gw = Gateway::with_services(
            Config::default(),
            Ports {
                clock: Arc::new(ManualClock::default()),
                random: Arc::new(CountedIds::default()),
                spawner: Arc::new(InlineSpawner),
            },
            Readiness::Ready,
            Services {
                routing: Arc::new(Fleet),
                ..Services::default()
            },
        );
        let fleet = crate::testing::fleet(&[("project", &["m"]), ("machine", &["n"])]);
        let setting = json!({"mode":"custom","preset":"balanced","custom":[
            {"provider":"project","model":"m"}, {"provider":"machine","model":"n"}]});
        let wanted = Priority::of(&setting);
        let rows = RouteRow::from_fleet(&fleet, wanted.models());
        let first = |sid| {
            ready(scoped_routes(&gw, &wanted, &rows, sid))
                .unwrap()
                .unwrap()[0]
                .provider
                .clone()
        };
        assert_eq!(first("s"), "machine");
        assert_eq!(first("other"), "project");
    }

    #[test]
    fn agent_model_validation_uses_the_owner_project() {
        use crate::{
            Config, Ports,
            ports::Readiness,
            services::{ApiFuture, Routing, Services},
            testing::{CountedIds, InlineSpawner, ManualClock, ready},
        };
        use std::sync::Arc;

        struct Fleet;
        impl Routing for Fleet {
            fn validate_pin_scoped<'a>(
                &'a self,
                pin: ModelPin,
                owner: &'a str,
            ) -> ApiFuture<'a, ModelPin> {
                if owner == "leader" && pin.provider == "project-provider" {
                    Box::pin(async { Ok(pin) })
                } else {
                    self.validate_pin(pin)
                }
            }
        }
        let gw = Gateway::with_services(
            Config::default(),
            Ports {
                clock: Arc::new(ManualClock::default()),
                random: Arc::new(CountedIds::default()),
                spawner: Arc::new(InlineSpawner),
            },
            Readiness::Ready,
            Services {
                routing: Arc::new(Fleet),
                ..Services::default()
            },
        );
        let pair = ModelPin {
            provider: "project-provider".into(),
            model: "fixture".into(),
        };
        assert_eq!(
            ready(validate_pair(&gw, "leader", pair.clone())).unwrap(),
            pair
        );
        assert!(ready(validate_pair(&gw, "unrelated", pair)).is_err());
    }

    fn team_gateway(store: Arc<dyn crate::store::Store>) -> Gateway {
        team_gateway_with_shell(store, crate::services::Services::default().shell)
    }

    fn team_gateway_with_shell(
        store: Arc<dyn crate::store::Store>,
        shell: Arc<dyn crate::services::ShellHost>,
    ) -> Gateway {
        team_gateway_with(store, shell, crate::services::Services::default().sessions)
    }

    fn team_gateway_with(
        store: Arc<dyn crate::store::Store>,
        shell: Arc<dyn crate::services::ShellHost>,
        sessions: Arc<dyn crate::services::SessionHost>,
    ) -> Gateway {
        use crate::{
            Config, Ports,
            ports::Readiness,
            services::Services,
            testing::{CountedIds, InlineSpawner, ManualClock},
        };
        Gateway::with_services(
            Config::default(),
            Ports {
                clock: Arc::new(ManualClock::default()),
                random: Arc::new(CountedIds::default()),
                spawner: Arc::new(InlineSpawner),
            },
            Readiness::Ready,
            Services {
                store,
                shell,
                sessions,
                ..Services::default()
            },
        )
    }

    #[derive(Default)]
    struct Rows {
        agents: Vec<Agent>,
        patches: Lock<Vec<AgentPatch>>,
    }

    fn rows(agents: Vec<Agent>) -> Arc<Rows> {
        let patches = Lock::default();
        Arc::new(Rows { agents, patches })
    }

    impl crate::store::Store for Rows {
        fn session_get(&self, _: String) -> StoreFuture<'_, Option<SessionFacts>> {
            Box::pin(async { Ok(None) })
        }
        fn agent_get(&self, id: String) -> StoreFuture<'_, Option<Agent>> {
            let row = self.agents.iter().find(|row| row.session_id.as_str() == id);
            Box::pin(async move { Ok(row.cloned()) })
        }
        fn agent_list(&self, leader: String) -> StoreFuture<'_, Vec<Agent>> {
            let mut rows = self.agents.clone();
            rows.retain(|row| row.leader_id.as_str() == leader);
            Box::pin(async move { Ok(rows) })
        }
        fn team_clocks(&self, _: String) -> StoreFuture<'_, Vec<TeamClock>> {
            let mut busy = TeamClock::new("t2".into(), 5);
            busy.busy_started_at = Some(9);
            let (first, gone) = (
                TeamClock::new("t1".into(), 30),
                TeamClock::new("gone".into(), 1),
            );
            Box::pin(async { Ok(vec![first, busy, gone]) })
        }
        fn agent_answer(&self, _: String, _: u64) -> StoreFuture<'_, Option<Vec<Block>>> {
            Box::pin(async { Ok(None) })
        }
        fn agent_patch(&self, _: String, patch: AgentPatch) -> StoreFuture<'_, Option<Agent>> {
            self.patches.lock().push(patch);
            Box::pin(async { Ok(None) })
        }
    }

    #[test]
    fn only_a_leader_can_cancel_a_child_by_id() {
        let store = rows(vec![child("child", "t1", AgentStatus::Queued)]);
        let gw = team_gateway(store.clone());
        for (actor, args, status) in [
            ("child", json!({"task":"child"}), 409),
            ("peer", json!({"task":"child"}), 409),
            ("leader", json!({}), 400),
            ("leader", json!({"task":""}), 400),
        ] {
            let error = crate::testing::ready(cancel_by_id(&gw, actor, object(args))).unwrap_err();
            assert_eq!(error.status, status);
        }
        assert!(store.patches.lock().is_empty());
    }

    #[test]
    fn child_notes_and_activity_reach_the_leader_and_survive_reattach() {
        use crate::testing::ready;
        use vis_events::Kind;
        let row = child("a", "t1", AgentStatus::Running);
        let gw = team_gateway(rows(vec![row.clone()]));
        ready(child_started(&gw, &row)).unwrap();
        let hub = gw.services().events.hub();
        let start = hub.head("leader").unwrap();
        let event = |kind, body| progress(&Payload::read(kind, &body).unwrap());
        let delta = |field: &str, text: &str| {
            json!({"turn_id":"t","step_id":"t:1","base_revision":1,"revision":2,
                "field":field,"offset":0,"text":text})
        };
        assert_eq!(event(Kind::StepText, delta("thinking", "private")), None);
        let row = json!({"id":"r1","sequence":1,"operation":"read","presenter":"generic",
            "signal":"generic","state":"running","summary":"","resources":[],"evidence":[],
            "presentation":{"headline":"Reading","summary":"src.rs","content":[]}});
        let activity = json!({"state":"running","rows":[row],
            "counts":{"running":1,"succeeded":0,"failed":0,"cancelled":0}});
        let block = json!({"turn_id":"t","step_id":"t:1","base_revision":2,"revision":3,
            "block":{"id":"t:1:0","index":0,"status":"running","activity":activity}});
        for (kind, fields) in [
            (
                Kind::StepText,
                delta("assistant_prose", "Checking workers."),
            ),
            (Kind::BlockUpdated, block),
        ] {
            let progress = event(kind, fields).unwrap();
            ready(child_progress(&gw, "a", progress.clone())).unwrap();
            ready(child_progress(&gw, "a", progress)).unwrap();
        }
        // The block completes the prose, so one change has the note and the Activity line.
        assert_eq!(hub.head("leader"), Some(start + 1));
        let (agents, clocks) = ready(team_frame(&gw, "leader")).unwrap();
        assert_eq!(agents[0].note.as_deref(), Some("Checking workers."));
        assert_eq!(agents[0].activity.as_deref(), Some("Reading src.rs"));
        assert_eq!(clocks[0].turn_id, "t1".into());
    }

    #[test]
    fn a_streamed_note_is_the_whole_prose_not_its_first_delta() {
        use crate::testing::ready;
        use vis_events::Kind;
        let row = child("a", "t1", AgentStatus::Running);
        let gw = team_gateway(rows(vec![row.clone()]));
        ready(child_started(&gw, &row)).unwrap();
        let send = |kind, body: Value| {
            if let Some(progress) = progress(&Payload::read(kind, &body).unwrap()) {
                ready(child_progress(&gw, "a", progress)).unwrap();
            }
        };
        let delta = |offset: u64, text: &str| {
            json!({"turn_id":"t","step_id":"t:1","base_revision":1,"revision":2,
                "field":"assistant_prose","offset":offset,"text":text})
        };
        let note = || ready(team_frame(&gw, "leader")).unwrap().0[0].note.clone();
        send(Kind::StepText, delta(0, "`"));
        send(Kind::StepText, delta(1, "clippy` is 🙂"));
        send(Kind::StepText, delta(14, " clean."));
        // The text still grows, so the row does not show a part of it.
        assert_eq!(note(), None);
        let block = json!({"turn_id":"t","step_id":"t:1","base_revision":4,"revision":5,
            "block":{"id":"t:1:0","index":0,"status":"running"}});
        send(Kind::BlockUpdated, block);
        assert_eq!(note().as_deref(), Some("`clippy` is 🙂 clean."));
    }

    #[test]
    fn attach_team_frame_gives_each_agent_with_its_leader_turns_and_clocks() {
        use crate::testing::ready;
        let row = |id: &str, team: &str| child(id, team, AgentStatus::Completed);
        let mut later = row("b", "t1");
        later.turn_ids = Some(vec!["t1".into(), "t3".into()]);
        let gw = team_gateway(rows(vec![row("a", "t1"), later, row("c", "t2")]));
        let (agents, clocks) = ready(team_frame(&gw, "leader")).unwrap();
        let turns: Vec<_> = agents.iter().map(|a| json!(a.turn_ids)).collect();
        assert_eq!(turns, [json!(["t1"]), json!(["t1", "t3"]), json!(["t2"])]);
        assert_eq!(
            json!(clocks),
            json!([
                {"turn_id":"t1","worked_ms":30},
                {"turn_id":"t2","worked_ms":5,"busy_started_at":9},
            ])
        );
        // A subagent sees the members of its own team.
        let (agents, _) = ready(team_frame(&gw, "a")).unwrap();
        let ids: Vec<_> = agents.iter().map(|a| a.session_id.as_str()).collect();
        assert_eq!(ids, ["a", "b"]);
        // A session without a team gives empty lists.
        assert_eq!(ready(team_frame(&gw, "other")).unwrap(), (vec![], vec![]));
    }

    #[test]
    fn finish_stops_shells_for_each_terminal_child_but_not_the_leader() {
        use crate::{
            ports::BoxFuture,
            services::{ApiFuture, SessionHost, ShellHost, WorkAnswer, WorkCall},
            testing::ready,
        };
        #[derive(Default)]
        struct Released(Lock<Vec<String>>);
        impl SessionHost for Released {
            fn release_session(&self, id: String) -> BoxFuture<'_, ()> {
                self.0.lock().push(id);
                Box::pin(async {})
            }
        }
        #[derive(Default)]
        struct Shell(Lock<Vec<(String, WorkCall)>>);
        impl ShellHost for Shell {
            fn work<'a>(&'a self, session: String, call: WorkCall) -> ApiFuture<'a, WorkAnswer> {
                self.0.lock().push((session, call));
                Box::pin(async { Ok(WorkAnswer::Ended) })
            }
        }
        for status in AgentStatus::ALL.iter().filter(|s| s.is_terminal()) {
            let row = child("a", "t1", AgentStatus::Running);
            let store = rows(vec![row.clone()]);
            let shell = Arc::new(Shell::default());
            let released = Arc::new(Released::default());
            let gw = team_gateway_with(store, shell.clone(), released.clone());
            ready(finish(&gw, "leader", &row, AgentStatus::Completed)).unwrap();
            assert!(shell.0.lock().is_empty());
            assert!(released.0.lock().is_empty());
            ready(finish(&gw, "a", &row, *status)).unwrap();
            assert_eq!(*shell.0.lock(), vec![("a".into(), WorkCall::OwnerEnded)]);
            // The finished child gives back its extension workers too.
            assert_eq!(*released.0.lock(), vec!["a".to_owned()]);
        }
    }

    #[test]
    fn rate_limit_card_takes_precedence_over_other_failures() {
        let content = json!([
            {"type":"notice","id":"n","code":"provider_retry","message":"Retried"},
            {"type":"error","id":"e1","code":"provider_transport","message":"Transport failed"},
            {"type":"error","id":"e2","code":"provider_rate_limit","message":"429","provider":"backup",
                "title":"Provider rate-limited"},
        ]);
        let failure = |blocks: Value| {
            let blocks: Option<Vec<Block>> = serde_json::from_value(blocks).unwrap();
            json!(turn_failure(blocks.as_deref(), None))
        };
        assert_eq!(
            failure(content.clone()),
            json!({"code":"rate_limited","message":"Provider rate-limited"})
        );
        assert_eq!(
            failure(json!([content[1]])),
            json!({"code":"provider_failed","message":"Transport failed"})
        );
        assert_eq!(
            failure(json!([content[0]])),
            json!({"code":"turn_failed","message":"The child turn failed."})
        );
        assert_eq!(failure(Value::Null)["code"], "not_started");
    }
}

#[cfg(test)]
mod scheduler_tests;
