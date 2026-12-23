//! Managed work uses the same turn and Council ports as other sessions.

use crate::{
    ApiError, Gateway, council,
    services::ApiFuture,
    store::{ModelPin, SessionFacts},
    turns::{Call, Operation, Query},
};
use serde_json::{Map, Value, json};
use std::{
    cell::{Cell, RefCell},
    collections::{BTreeMap, BTreeSet},
    fmt,
    future::Future,
    pin::Pin,
    rc::Rc,
    task::{Context, Poll, Waker},
};
use vis_codec::{etag::sha256_hex, wire::canonical_json_str};
use vis_contract::refs::Ref;

#[derive(Clone, Debug)]
pub struct NewAgent {
    pub id: String,
    pub state_id: String,
    pub parent: String,
    pub turn: String,
    pub task: String,
    pub session_title: String,
    pub title: Option<String>,
    pub role: String,
    pub status: String,
    pub model: String,
    pub provider: String,
    pub budget: i64,
    pub inherited_turns: i64,
    pub files: Option<Value>,
    pub key: String,
    pub fingerprint: String,
    pub checkpoint: Value,
    pub created_at: i64,
    pub after: Option<Vec<i64>>,
}

/// The exact model input is supplied by the current turn owner, not the client.
#[derive(Clone, Debug)]
pub struct ParentContext {
    pub turn_id: String,
    pub activation_id: String,
    pub route: Option<ModelPin>,
    pub checkpoint: Option<ParentCheckpoint>,
}

/// The host can keep the exact sent input without converting it to JSON on each call.
#[derive(Clone)]
pub struct ParentCheckpoint(Rc<dyn Fn() -> Option<Value>>);

impl ParentCheckpoint {
    pub fn defer(project: impl Fn() -> Option<Value> + 'static) -> Self {
        Self(Rc::new(project))
    }

    fn project(&self) -> Option<Value> {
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
    entry: i64,
    sequence: i64,
    kind: &'static str,
    details: Value,
}

#[derive(Clone, Debug)]
struct Attempt {
    owner: String,
    child: String,
    started_at: u64,
    ended_at: Option<u64>,
    record: Option<Value>,
    detached: bool,
}

#[derive(Clone, Debug)]
struct Watch {
    since: i64,
    ready: Option<Value>,
    /// The Council group whose pings to the owner also end the watch.
    group: Option<String>,
    /// The owner had open children, so the end of the last one ends the watch.
    children: bool,
}

#[derive(Debug, Default)]
struct ChildProgress {
    leader: String,
    team: Value,
    note: Option<String>,
    activity: Option<String>,
    last_full: u64,
}

#[derive(Debug, Default)]
pub struct Team {
    progress: RefCell<BTreeMap<String, ChildProgress>>,
    epoch: RefCell<Option<String>>,
    sequence: Cell<i64>,
    requests: RefCell<BTreeMap<String, OpenRequest>>,
    watches: RefCell<BTreeMap<(String, String), Watch>>,
    stopping: RefCell<BTreeSet<String>>,
    advancing: RefCell<BTreeMap<String, bool>>,
    attempts: RefCell<BTreeMap<String, Attempt>>,
    generation: Cell<u64>,
    wakers: RefCell<Vec<Waker>>,
}

/// Resolves when a Council Task may have changed after `since`.
#[derive(Debug)]
pub struct Woken<'a> {
    team: &'a Team,
    since: u64,
}

impl Future for Woken<'_> {
    type Output = ();

    fn poll(self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<()> {
        if self.team.generation.get() != self.since {
            return Poll::Ready(());
        }
        let mut wakers = self.team.wakers.borrow_mut();
        if !wakers.iter().any(|waker| waker.will_wake(cx.waker())) {
            wakers.push(cx.waker().clone());
        }
        Poll::Pending
    }
}

impl Team {
    /// The change count that `woken` compares against.
    pub fn generation(&self) -> u64 {
        self.generation.get()
    }

    /// Wait until a Task, a watch or a child request changes after `since`.
    pub fn woken(&self, since: u64) -> Woken<'_> {
        Woken { team: self, since }
    }

    fn wake(&self) {
        self.generation.set(self.generation.get().wrapping_add(1));
        for waker in self.wakers.take() {
            waker.wake();
        }
    }

    /// A delivered question that a person can answer when the leader suspends.
    /// Whether a leader continued without the running attempt of this child session.
    pub fn is_detached(&self, child: &str) -> bool {
        self.attempts
            .borrow()
            .values()
            .any(|a| a.child == child && a.detached && a.record.is_none())
    }

    pub fn has_open_question(&self, parent: &str, through: i64) -> bool {
        self.requests.borrow().values().any(|request| {
            request.parent == parent && request.kind == "question" && request.entry <= through
        })
    }

    fn epoch(&self, gw: &Gateway) -> Result<String, ApiError> {
        if let Some(epoch) = self.epoch.borrow().as_ref() {
            return Ok(epoch.clone());
        }
        let epoch = council::call_id(gw)?;
        self.epoch.replace(Some(epoch.clone()));
        Ok(epoch)
    }

    fn batch(&self, epoch: &str, parent: &str, since: i64) -> (Value, bool) {
        let rows = self.requests.borrow();
        let mut rows: Vec<_> = rows
            .iter()
            .filter(|(_, r)| r.parent == parent && r.sequence > since)
            .collect();
        rows.sort_unstable_by_key(|(_, r)| r.sequence);
        let end = rows.last().map(|(_, r)| r.sequence).unwrap_or(since);
        let requests: Vec<_> = rows
            .into_iter()
            .map(|(child, r)| json!({"session_id":child,"entry_id":r.entry}))
            .collect();
        let any = !requests.is_empty();
        (
            json!({"cursor":format!("{epoch}:{parent}:{end}"),"requests":requests,"pings":[]}),
            any,
        )
    }

    pub async fn changed(
        &self,
        gw: &Gateway,
        session: &str,
        after: Option<&Value>,
    ) -> Result<Value, ApiError> {
        let epoch = self.epoch(gw)?;
        let since = council::position(&epoch, session, after)?;
        let id = self.new_watch(gw, session).await?;
        let children = has_open_children(gw, session).await?;
        let group = match council::group(gw, session, None).await {
            Ok(group) => Some(group),
            Err(error) if error.status == 404 => None,
            Err(error) => return Err(error),
        };
        let (mut batch, any) = self.batch(&epoch, session, since);
        let pings = take_pings(gw, session, group.as_deref()).await?;
        let any = any || !pings.is_empty();
        batch["pings"] = pings.into();
        let mut reply = json!({"id":id,"kind":"tool","name":format!("{id} council.changed()")});
        let ready = if any {
            reply["value"] = batch.clone();
            Some(batch)
        } else if !children && group.is_none() {
            // HTTP omits value when the watch settles without a request.
            Some(batch)
        } else {
            None
        };
        let watch = Watch {
            since,
            ready,
            group,
            children,
        };
        self.watches
            .borrow_mut()
            .insert((session.into(), id), watch);
        self.settle_watches(session, false);
        Ok(reply)
    }

    async fn new_watch(&self, gw: &Gateway, owner: &str) -> Result<String, ApiError> {
        let n = gw.services().store.agent_task_number(owner.into()).await?;
        let n = u64::try_from(n).map_err(|_| invalid("No watch id is available"))?;
        Ok(Ref::Watch(n).to_string())
    }

    pub fn open(&self, parent: &str, child: &str, entry: i64, kind: &'static str, details: Value) {
        let sequence = self.sequence.get().saturating_add(1);
        self.sequence.set(sequence);
        self.requests.borrow_mut().insert(
            child.into(),
            OpenRequest {
                parent: parent.into(),
                entry,
                sequence,
                kind,
                details,
            },
        );
        self.settle_watches(parent, false);
    }

    fn settle_watches(&self, parent: &str, children_ended: bool) {
        let epoch = self.epoch.borrow();
        let Some(epoch) = epoch.as_deref() else {
            return;
        };
        for ((owner, _), watch) in self.watches.borrow_mut().iter_mut() {
            if owner == parent && watch.ready.is_none() {
                let (batch, any) = self.batch(epoch, owner, watch.since);
                if any || children_ended {
                    watch.ready = Some(batch);
                }
            }
        }
        self.wake();
    }

    pub fn end_watches(&self, owner: &str) {
        self.watches
            .borrow_mut()
            .retain(|(session, _), _| session != owner);
        self.wake();
    }

    pub fn published(&self, entry: &Value) {
        if let Some(id) = entry["reply_to"].as_i64() {
            self.requests
                .borrow_mut()
                .retain(|_, request| request.entry != id);
        }
        // The pinged owner of an open watch takes the ping when it reads the watch.
        let pinged = entry["ping"].as_array().is_some_and(|ids| {
            self.watches.borrow().iter().any(|((owner, _), watch)| {
                watch.ready.is_none()
                    && watch.group.is_some()
                    && ids.iter().any(|id| id == owner.as_str())
            })
        });
        if pinged {
            self.wake();
        }
    }

    /// Track a new run of the child `id` (`a2`). A follow-up replaces its last run.
    fn new_attempt(&self, gw: &Gateway, owner: &str, child: &str, id: &str) {
        self.attempts.borrow_mut().insert(
            format!("{owner}:{id}"),
            Attempt {
                owner: owner.into(),
                child: child.into(),
                started_at: gw.ports().clock.wall_ms(),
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
    Timeline,
    Answer,
    Deny,
    Extend,
    Grant,
    Cancel,
    Record,
}

pub fn terminal(status: &Value) -> bool {
    matches!(
        status.as_str(),
        Some("completed" | "failed" | "cancelled" | "budget_limited" | "blocked")
    )
}

fn active(status: &Value) -> bool {
    matches!(status.as_str(), Some("queued" | "running"))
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

fn str_field<'a>(obj: &'a Value, key: &str) -> Option<&'a str> {
    obj[key].as_str().filter(|s| !s.is_empty())
}

fn needed<'a>(obj: &'a Value, key: &str) -> Result<&'a str, ApiError> {
    str_field(obj, key).ok_or_else(|| invalid(format!("Missing or invalid {key}")))
}

fn bounded<'a>(
    body: &'a Value,
    key: &str,
    max: usize,
    one_line: bool,
) -> Result<&'a str, ApiError> {
    let value = needed(body, key)?;
    if value.trim().is_empty()
        || value.chars().count() > max
        || one_line && value.contains(['\r', '\n'])
    {
        return Err(invalid(format!("Invalid subagent {key}")));
    }
    Ok(value)
}

fn allowed_fields(body: &Value, fields: &[&str]) -> Result<(), ApiError> {
    let obj = body
        .as_object()
        .ok_or_else(|| invalid("Expected an agents JSON object"))?;
    if obj.keys().any(|key| !fields.contains(&key.as_str())) {
        return Err(invalid("Invalid subagent request fields"));
    }
    Ok(())
}

pub fn valid_files(files: &Value) -> Result<(), ApiError> {
    allowed_fields(files, &["write", "read_only", "deny"])?;
    for list in files.as_object().into_iter().flat_map(Map::values) {
        if !list.as_array().is_some_and(|rules| {
            rules.len() <= 256
                && rules.iter().all(|r| {
                    r.as_str()
                        .is_some_and(|s| !s.trim().is_empty() && s.len() <= 4096)
                })
        }) {
            return Err(invalid("Invalid subagent file rules"));
        }
    }
    Ok(())
}

fn ordinal(value: &str) -> Option<u64> {
    match Ref::parse(value)? {
        Ref::Agent(n) => Some(n),
        _ => None,
    }
}

pub async fn resolve(gw: &Gateway, actor: &str, reference: &str) -> Result<String, ApiError> {
    let reference = vis_contract::refs::session_id(reference);
    let Some(n) = ordinal(reference) else {
        return Ok(reference.into());
    };
    let store = &gw.services().store;
    let me = store.agent_get(actor.into()).await?;
    let parent = me
        .as_ref()
        .and_then(|r| r["parent_id"].as_str())
        .unwrap_or(actor);
    let leader = me
        .as_ref()
        .and_then(|r| r["leader_id"].as_str())
        .unwrap_or(actor);
    let id = Ref::Agent(n).to_string();
    Ok(store
        .agent_list(leader.into())
        .await?
        .into_iter()
        .find(|row| row["id"] == id && row["parent_id"] == parent)
        .and_then(|r| r["session_id"].as_str().map(str::to_owned))
        .unwrap_or(id))
}

async fn controlled(
    gw: &Gateway,
    actor: &str,
    reference: &str,
    own: bool,
) -> Result<(String, Option<Value>), ApiError> {
    let sid = resolve(gw, actor, reference).await?;
    if ordinal(&sid).is_some() {
        return Err(invalid(format!(
            "No subagent has task id {reference}. Use the id from a child handle."
        )));
    }
    let row = gw.services().store.agent_get(sid.clone()).await?;
    if !(own && sid == actor
        || row
            .as_ref()
            .is_some_and(|r| r["parent_id"] == actor || r["leader_id"] == actor))
    {
        return Err(conflict(
            "not-owner",
            "This session does not own that subagent",
        ));
    }
    Ok((sid, row))
}

fn model_pair(value: &Value) -> Option<ModelPin> {
    Some(ModelPin {
        provider: str_field(value, "provider")?.into(),
        model: str_field(value, "model")?.into(),
    })
}

async fn validate_pair(gw: &Gateway, owner: &str, pair: ModelPin) -> Result<ModelPin, ApiError> {
    gw.services()
        .routing
        .validate_pin_scoped(pair, owner)
        .await
        .map_err(|_| invalid("Provider/model is not available on the shared router"))
}

fn fit_title(args: &mut Value) -> Result<(), ApiError> {
    if args.get("title").is_some() {
        let title = needed(args, "title")?;
        if title.trim().is_empty() || title.contains(['\r', '\n']) {
            return Err(invalid(
                "Give the subagent a non-empty, single-line title or omit it.",
            ));
        }
        // Only the display label is bounded. Preserve the full task.
        args["title"] = title.trim().chars().take(60).collect::<String>().into();
    }
    Ok(())
}

fn check_spawn(args: &mut Value, batch: bool) -> Result<(), ApiError> {
    const FIELDS: &[&str] = &[
        "task",
        "title",
        "role",
        "iteration_budget",
        "files",
        "after",
        "key",
    ];
    allowed_fields(
        args,
        if batch {
            FIELDS.get(..6).unwrap_or(FIELDS)
        } else {
            FIELDS
        },
    )?;
    council::safe_text(needed(args, "task")?, 65_536)?;
    if let Some(files) = args.get("files") {
        valid_files(files)?;
    }
    fit_title(args)?;
    if args.get("key").is_some() {
        bounded(args, "key", 256, false)?;
    }
    if args.get("iteration_budget").is_some()
        && args["iteration_budget"].as_i64().is_none_or(|n| n < 1)
    {
        return Err(invalid("Invalid subagent iteration_budget"));
    }
    if let Some(after) = args.get("after")
        && !after.as_array().is_some_and(|refs| {
            !refs.is_empty()
                && refs.len() <= 128
                && refs
                    .iter()
                    .all(|r| r.as_str().is_some_and(|s| !s.is_empty()))
                && refs
                    .iter()
                    .map(Value::to_string)
                    .collect::<BTreeSet<_>>()
                    .len()
                    == refs.len()
        })
    {
        return Err(invalid("Invalid subagent after"));
    }
    match args.get("role") {
        None => args["role"] = "implement".into(),
        Some(role) if matches!(role.as_str(), Some("research" | "implement" | "verify")) => (),
        Some(_) => return Err(invalid("Invalid subagent role")),
    }
    Ok(())
}

fn dependency_status(deps: &[&Value]) -> &'static str {
    if deps.iter().all(|row| row["status"] == "completed") {
        "queued"
    } else if deps
        .iter()
        .any(|row| row["status"] != "completed" && terminal(&row["status"]))
    {
        "blocked"
    } else {
        "waiting"
    }
}

async fn spawn(
    gw: &Gateway,
    parent: &SessionFacts,
    args: Value,
    batch: Option<(&str, usize)>,
) -> Result<Value, ApiError> {
    let sid = &parent.session.id;
    let store = &gw.services().store;
    if store.agent_get(sid.clone()).await?.is_some() {
        return Err(conflict(
            "not-allowed",
            "A subagent cannot start subagents. End your turn with an answer that asks your parent for them: name each part, its files and its done condition.",
        ));
    }
    let context = gw.services().turns.parent_context(sid);
    let fingerprint = sha256_hex(canonical_json_str(&args).as_bytes());
    let direct = str_field(&args, "key").map(|k| format!("key:sdk:{k}"));
    let key = direct.or_else(|| {
        context.as_ref().map(|c| match batch {
            Some((id, n)) => format!("{}:{id}:{n}", c.turn_id),
            None => format!("{}:{fingerprint}", c.turn_id),
        })
    });
    let children = store.agent_list(sid.clone()).await?;
    if let Some(previous) = key
        .as_ref()
        .and_then(|key| children.iter().find(|a| a["spawn_key"] == *key))
    {
        if previous["spawn_fingerprint"] == fingerprint {
            return Ok(previous.clone());
        }
        return Err(conflict(
            "idempotency-conflict",
            "The spawn key already names a different delegation",
        ));
    }
    let Some(context) = context else {
        return Err(conflict(
            "inactive-session",
            "Spawn requires an active parent with Council enabled",
        ));
    };
    // A new child starts at the top of `subagent_models`, not on the leader's last route.
    let pair = match configured_routes(gw, sid, "subagent_models")
        .await?
        .and_then(|r| r.into_iter().next())
    {
        Some(pair) => pair,
        None => match context.route.clone().or_else(|| {
            Some(ModelPin {
                provider: parent.session.provider.clone()?,
                model: parent.session.model.clone()?,
            })
        }) {
            Some(pair) => validate_pair(gw, sid, pair).await?,
            None => gw
                .services()
                .routing
                .default_model()
                .await
                .map_err(|_| invalid("Provider/model is not available on the shared router"))?,
        },
    };
    let checkpoint = context
        .checkpoint
        .and_then(|input| input.project())
        .ok_or_else(|| {
            conflict(
                "no-checkpoint",
                "Spawn requires the parent's complete model-input checkpoint",
            )
        })?;
    let mut deps = Vec::new();
    let mut after = Vec::new();
    for reference in args["after"]
        .as_array()
        .into_iter()
        .flatten()
        .filter_map(Value::as_str)
    {
        let id = resolve(gw, sid, reference).await?;
        let row = children
            .iter()
            .find(|r| r["session_id"] == id && r["parent_id"] == *sid)
            .ok_or_else(|| {
                invalid(format!(
                    "{reference} in after names no earlier task of this session."
                ))
            })?;
        after.push(
            row["id"]
                .as_str()
                .and_then(ordinal)
                .and_then(|n| i64::try_from(n).ok())
                .ok_or_else(|| {
                    invalid(format!(
                        "{reference} in after names no earlier task of this session."
                    ))
                })?,
        );
        deps.push(row);
    }
    let mut status = dependency_status(&deps);
    if status == "queued" && children.iter().filter(|r| active(&r["status"])).count() >= 8 {
        if batch.is_none() {
            return Err(conflict(
                "agent-limit",
                "The leader already has the maximum active subagents",
            ));
        }
        status = "waiting";
    }
    let at = gw.ports().clock.wall_ms().min(i64::MAX as u64) as i64;
    gw.services()
        .council
        .check_files(sid, None, args.get("files"))
        .await?;
    let task = needed(&args, "task")?;
    let child = council::call_id(gw)?;
    let row = store
        .agent_create(NewAgent {
            id: child.clone(),
            state_id: council::call_id(gw)?,
            parent: sid.clone(),
            turn: context.turn_id,
            task: task.into(),
            title: str_field(&args, "title").map(str::to_owned),
            session_title: str_field(&args, "title")
                .map(str::to_owned)
                .unwrap_or_else(|| task.chars().take(80).collect()),
            role: needed(&args, "role")?.into(),
            status: status.into(),
            model: pair.model,
            provider: pair.provider,
            budget: args["iteration_budget"].as_i64().unwrap_or(120),
            inherited_turns: 0,
            files: args.get("files").cloned(),
            key: key.unwrap_or_default(),
            fingerprint: fingerprint.clone(),
            checkpoint,
            created_at: at,
            after: (!after.is_empty()).then_some(after),
        })
        .await?;
    if row["spawn_fingerprint"] != fingerprint {
        return Err(conflict(
            "idempotency-conflict",
            "The spawn key already names a different delegation",
        ));
    }
    if str_field(&row, "session_id") != Some(child.as_str()) {
        return Ok(row);
    }
    if row["status"] == "queued" {
        return dispatch(gw, row, task, None).await;
    }
    changed_row(gw, &row).await?;
    Ok(row)
}

async fn dispatch(
    gw: &Gateway,
    row: Value,
    task: &str,
    files: Option<&Value>,
) -> Result<Value, ApiError> {
    if let Err(error) = delegate(gw, &row, task, files).await {
        let failed = fail_dispatch(gw, &row, error.message()).await?;
        advance_waiting(gw, needed(&failed, "leader_id")?).await?;
        return Ok(failed);
    }
    changed_row(gw, &row).await?;
    Ok(row)
}

pub(crate) async fn fail_dispatch(
    gw: &Gateway,
    row: &Value,
    message: &str,
) -> Result<Value, ApiError> {
    let message: String = message.chars().take(400).collect();
    let failed = gw
        .services()
        .store
        .agent_patch(
            needed(row, "session_id")?.into(),
            json!({"expected_status":"queued", "status":"failed", "result":message}),
        )
        .await?
        .ok_or_else(|| unknown("Unknown subagent of this session"))?;
    if failed.get("status").is_some_and(terminal) {
        settle_attempts(gw, &failed).await?;
    }
    changed_row(gw, &failed).await?;
    Ok(failed)
}

fn delegation_key(child: &str, row: &Value) -> String {
    let resumed = row.get("resumed_at").unwrap_or(&Value::Null);
    format!("agent-task:{child}:{resumed}")
}

async fn delegate(
    gw: &Gateway,
    row: &Value,
    task: &str,
    files: Option<&Value>,
) -> Result<(), ApiError> {
    let sid = needed(row, "parent_id")?;
    let child = needed(row, "session_id")?;
    let context = gw.services().turns.parent_context(sid).ok_or_else(|| {
        conflict(
            "inactive-session",
            "Spawn requires an active parent with Council enabled",
        )
    })?;
    if let Some(files) = files {
        gw.services()
            .store
            .agent_patch(child.into(), json!({"files":files}))
            .await?;
    }
    council::publish_task(
        gw,
        sid,
        Map::from_iter([
            ("content".into(), json!(task)),
            ("ping".into(), json!([child])),
            ("activation_id".into(), json!(context.activation_id)),
            ("idempotency_key".into(), json!(delegation_key(child, row))),
        ]),
    )
    .await?;
    Ok(())
}

pub(crate) async fn start_council_turn(
    gw: &Gateway,
    child: &str,
    entry: &Value,
) -> Result<bool, ApiError> {
    let Some(facts) = gw.services().store.session_get(child.into()).await? else {
        return Ok(false);
    };
    if facts.session.archived_at.is_some() {
        return Ok(false);
    }
    gw.services().turns.council_turn(facts, entry.clone()).await
}

/// A subagent as its leader sees it.
#[derive(Clone, Debug)]
pub struct TeamMember {
    pub session_id: String,
    pub leader_id: String,
    /// The leader turns in which it worked, oldest first.
    pub turns: Vec<String>,
}

/// The subagents in `tree` whose leader stays when the tree goes. Read before the delete.
pub(crate) async fn departing(gw: &Gateway, tree: &[String]) -> Result<Vec<TeamMember>, ApiError> {
    let mut members = gw.services().store.team_members(tree.to_vec()).await?;
    let tree: BTreeSet<_> = tree.iter().collect();
    members.retain(|member| !tree.contains(&member.leader_id));
    Ok(members)
}

/// Tell each leader that stays which subagents are gone: one event for each leader.
pub(crate) async fn departed(gw: &Gateway, members: Vec<TeamMember>) -> Result<(), ApiError> {
    let mut teams = BTreeMap::<String, (Vec<String>, BTreeSet<String>)>::new();
    for member in members {
        let (gone, turns) = teams.entry(member.leader_id).or_default();
        gone.push(member.session_id);
        turns.extend(member.turns);
    }
    for (leader, (gone, mut turns)) in teams {
        let rows = gw.services().store.agent_list(leader.clone()).await?;
        let summary = team_summary(&rows);
        {
            let mut children = gw.team().progress.borrow_mut();
            children.retain(|sid, _| !gone.contains(sid));
            for child in children.values_mut().filter(|child| child.leader == leader) {
                child.team = summary.clone();
            }
        }
        let mut clocks = gw.services().store.team_clocks(leader.clone()).await?;
        clocks.retain(|clock| {
            clock["turn_id"]
                .as_str()
                .is_some_and(|turn| turns.remove(turn))
        });
        // No subagent of these turns is left, so a client drops the old time.
        clocks.extend(
            turns
                .into_iter()
                .map(|turn| json!({"turn_id":turn,"worked_ms":0})),
        );
        let fields = Map::from_iter([
            ("team".into(), summary),
            ("agents".into(), json!([])),
            ("team_clocks".into(), Value::Array(clocks)),
            ("removed".into(), json!(gone)),
        ]);
        publish_team(gw, &leader, fields).await?;
    }
    Ok(())
}

fn team_summary(rows: &[Value]) -> Value {
    let count = rows.iter().filter(|r| active(&r["status"])).count();
    json!({"active":count,"total":rows.len()})
}

async fn publish_team(
    gw: &Gateway,
    leader: &str,
    fields: Map<String, Value>,
) -> Result<(), ApiError> {
    gw.services()
        .events
        .publish_view(
            Some(leader),
            vis_events::Kind::SessionTeamUpdated,
            gw.ports().clock.wall_ms(),
            fields,
            false,
        )
        .await
}

async fn changed_row(gw: &Gateway, row: &Value) -> Result<(), ApiError> {
    let leader = needed(row, "leader_id")?;
    let rows = gw.services().store.agent_list(leader.into()).await?;
    // Starting the worker can claim the first step before spawn returns.
    let row = rows
        .iter()
        .find(|r| r["session_id"] == row["session_id"])
        .unwrap_or(row);
    let child = agent_view(gw, row).await?;
    let turns = leader_turns(row);
    let clocks: Vec<_> = gw
        .services()
        .store
        .team_clocks(leader.into())
        .await?
        .into_iter()
        .filter(|c| {
            turns
                .as_array()
                .is_some_and(|ids| ids.contains(&c["turn_id"]))
        })
        .collect();
    let summary = team_summary(&rows);
    let sid = needed(row, "session_id")?;
    {
        let mut children = gw.team().progress.borrow_mut();
        if terminal(&row["status"]) {
            children.remove(sid);
        }
        for child in children.values_mut().filter(|child| child.leader == leader) {
            child.team = summary.clone();
        }
        if let Some(child) = children.get_mut(sid) {
            child.last_full = gw.ports().clock.monotonic_ms();
        }
    }
    let fields = Map::from_iter([
        ("team".into(), summary),
        ("agents".into(), json!([child])),
        ("team_clocks".into(), json!(clocks)),
    ]);
    publish_team(gw, leader, fields).await
}

/// Claiming the first iteration changes the persisted status and starts the clock.
pub async fn child_started(gw: &Gateway, row: &Value) -> Result<(), ApiError> {
    let sid = needed(row, "session_id")?;
    gw.team().progress.borrow_mut().insert(
        sid.into(),
        ChildProgress {
            leader: needed(row, "leader_id")?.into(),
            ..ChildProgress::default()
        },
    );
    changed_row(gw, row).await
}

pub fn progress_field(
    kind: vis_events::Kind,
    fields: &Map<String, Value>,
) -> Option<(&'static str, String)> {
    use vis_events::Kind;
    #[expect(
        clippy::wildcard_enum_match_arm,
        reason = "only prose and activity events supply progress"
    )]
    let (key, text) = match kind {
        // The driver publishes accepted progress prose in one delta before running its code.
        Kind::StepText
            if fields.get("field")?.as_str()? == "assistant_prose"
                && fields.get("offset")?.as_u64()? == 0 =>
        {
            ("note", fields.get("text")?.as_str()?.trim().to_owned())
        }
        Kind::StepUpdated if fields.get("step")?.get("status")? != "running" => (
            "note",
            fields
                .get("step")?
                .get("assistant_prose")?
                .as_str()?
                .trim()
                .to_owned(),
        ),
        Kind::BlockUpdated => {
            let rows = fields
                .get("block")?
                .get("activity")?
                .get("rows")?
                .as_array()?;
            let row = rows
                .iter()
                .rev()
                .find(|r| r["state"] == "running")
                .or(rows.last())?;
            let view = &row["presentation"];
            let line = ["headline", "summary"]
                .iter()
                .filter_map(|k| view[*k].as_str())
                .map(str::trim)
                .filter(|s| !s.is_empty())
                .collect::<Vec<_>>()
                .join(" ");
            ("activity", line)
        }
        _ => return None,
    };
    (!text.is_empty()).then(|| (key, text.chars().take(300).collect()))
}

impl Team {
    pub fn tracks_progress(&self, sid: &str) -> bool {
        self.progress.borrow().contains_key(sid)
    }
}

/// Keep each child's current hint available to both subscribers and a new attach.
pub async fn child_progress(
    gw: &Gateway,
    sid: &str,
    key: &str,
    text: String,
) -> Result<(), ApiError> {
    let (leader, summary, full) = {
        let mut children = gw.team().progress.borrow_mut();
        let Some(child) = children.get_mut(sid) else {
            return Ok(());
        };
        let slot = if key == "note" {
            &mut child.note
        } else {
            &mut child.activity
        };
        if slot.as_ref() == Some(&text) {
            return Ok(());
        }
        *slot = Some(text.clone());
        (
            child.leader.clone(),
            child.team.clone(),
            child.team.is_null()
                || gw
                    .ports()
                    .clock
                    .monotonic_ms()
                    .saturating_sub(child.last_full)
                    >= 30_000,
        )
    };
    if full {
        if let Some(row) = gw.services().store.agent_get(sid.into()).await? {
            changed_row(gw, &row).await?;
        }
        return Ok(());
    }
    gw.services()
        .events
        .publish_view(
            Some(&leader),
            vis_events::Kind::SessionTeamUpdated,
            gw.ports().clock.wall_ms(),
            Map::from_iter([
                ("team".into(), summary),
                ("agents".into(), json!([])),
                ("changes".into(), json!([{"session_id":sid,(key):text}])),
            ]),
            false,
        )
        .await
}

/// The leader turns in which the agent worked: `turn_ids`, else the turn that started it.
fn leader_turns(row: &Value) -> Value {
    row.get("turn_ids")
        .and_then(Value::as_array)
        .filter(|ids| !ids.is_empty())
        .map_or_else(
            || json!([row.get("team_id").cloned().unwrap_or_default()]),
            |ids| Value::Array(ids.clone()),
        )
}

/// The team rows and stored clocks of `sid` for the `session.detail` frame of an attach.
/// A leader gets each child that it started. A subagent gets each member of its team.
pub async fn team_frame(gw: &Gateway, sid: &str) -> Result<(Vec<Value>, Vec<Value>), ApiError> {
    let store = &gw.services().store;
    let (leader, rows) = match store.agent_get(sid.into()).await? {
        Some(own) => {
            let leader = needed(&own, "leader_id")?.to_owned();
            let rows = store.agent_list(leader.clone()).await?;
            let team = own.get("team_id").cloned();
            let rows = rows
                .into_iter()
                .filter(|row| row.get("team_id").cloned() == team);
            (leader, rows.collect::<Vec<_>>())
        }
        None => (sid.to_owned(), store.agent_list(sid.into()).await?),
    };
    if rows.is_empty() {
        return Ok((vec![], vec![]));
    }
    let mut agents = Vec::with_capacity(rows.len());
    let mut turns = BTreeSet::new();
    for row in &rows {
        let view = agent_view(gw, row).await?;
        for id in view
            .get("turn_ids")
            .and_then(Value::as_array)
            .into_iter()
            .flatten()
        {
            if let Some(id) = id.as_str() {
                turns.insert(id.to_owned());
            }
        }
        agents.push(view);
    }
    // A store without team clocks still gives the rows.
    let clocks = store
        .team_clocks(leader)
        .await
        .unwrap_or_default()
        .into_iter()
        .filter(|clock| {
            clock
                .get("turn_id")
                .and_then(Value::as_str)
                .is_some_and(|id| turns.contains(id))
        })
        .collect();
    Ok((agents, clocks))
}

async fn agent_view(gw: &Gateway, row: &Value) -> Result<Value, ApiError> {
    let mut out = row.as_object().cloned().unwrap_or_default();
    for key in ["spawn_key", "spawn_fingerprint", "started_at"] {
        out.remove(key);
    }
    out.insert("turn_ids".into(), leader_turns(row));
    let id = needed(row, "session_id")?;
    if let Some(progress) = gw.team().progress.borrow().get(id) {
        for (key, text) in [("note", &progress.note), ("activity", &progress.activity)] {
            if let Some(text) = text {
                out.insert(key.into(), json!(text));
            }
        }
    }
    if let Some(facts) = gw.services().store.session_get(id.into()).await? {
        if let Some(provider) = facts.session.provider {
            out.insert("provider".into(), provider.into());
        }
        if let Some(model) = facts.session.model {
            out.insert("model".into(), model.into());
        }
    }
    let pending = gw.services().events.awaiting_count(id);
    out.insert("pending_input".into(), (pending > 0).into());
    out.insert("pending_input_count".into(), pending.into());
    Ok(Value::Object(out))
}

fn priority_list(setting: &Value) -> &Value {
    static PRESETS: std::sync::LazyLock<Value> = std::sync::LazyLock::new(|| {
        serde_json::from_slice(&vis_codec::compression::embedded(include_bytes!(
            "model-presets.gen.json.zst"
        )))
        .unwrap_or_default()
    });
    if setting["mode"] == "custom" && setting["custom"].is_array() {
        &setting["custom"]
    } else {
        PRESETS
            .get(setting["preset"].as_str().unwrap_or("balanced"))
            .unwrap_or(&Value::Null)
    }
}

/// Resolve against one project catalog and its cached limits, never a request per model.
fn ordered_routes(
    setting: &Value,
    snapshot: &Value,
    ready: impl Fn(&str) -> bool,
) -> Vec<ModelPin> {
    let providers = snapshot["providers"].as_array().into_iter().flatten();
    let mut listed = Vec::new();
    let mut live = Vec::new();
    for pair in priority_list(setting)
        .as_array()
        .into_iter()
        .flatten()
        .filter_map(model_pair)
    {
        let Some(row) = providers.clone().find(|row| row["id"] == pair.provider) else {
            continue;
        };
        let status = &row["status"];
        if (status["is_authenticated"] == false && status["auth_state"] != "unverified")
            || !row["models"]
                .as_array()
                .is_some_and(|models| models.iter().any(|m| m == &pair.model))
        {
            continue;
        }
        if ready(&pair.provider) {
            live.push(pair.clone());
        }
        listed.push(pair);
    }
    if live.is_empty() { listed } else { live }
}

async fn configured_routes(
    gw: &Gateway,
    sid: &str,
    key: &str,
) -> Result<Option<Vec<ModelPin>>, ApiError> {
    let Some(setting) = crate::routes::settings::effective_setting(gw, Some(sid), key).await?
    else {
        return Ok(None);
    };
    if priority_list(&setting).as_array().is_none_or(Vec::is_empty) {
        return Ok(None);
    }
    let router = &gw.services().routing;
    let snapshot = router
        .snapshot_scoped(crate::services::Probe::None, sid)
        .await?;
    scoped_routes(gw, &setting, &snapshot, sid).await
}

/// The routes of a session in priority order. A provider that the router or the session's
/// project has blocked counts as unavailable (rule 6).
pub(crate) async fn scoped_routes(
    gw: &Gateway,
    setting: &Value,
    snapshot: &Value,
    sid: &str,
) -> Result<Option<Vec<ModelPin>>, ApiError> {
    let routing = &gw.services().routing;
    let blocked = routing.project_blocked(sid).await?;
    let routes = ordered_routes(setting, snapshot, |id| {
        !blocked.contains(id) && routing.route_available(id)
    });
    if routes.is_empty() && setting["mode"] == "custom" {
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
    pub routes: Vec<ModelPin>,
    pub account: Option<String>,
}

impl Sticky {
    /// The `model_priority` list. A named account comes first, then the same model on
    /// every account, so a spent account still falls back to the others (rule 2).
    pub fn priority(&self) -> Value {
        let mut list: Vec<Value> = self.routes.iter().map(|route| json!(route)).collect();
        if let (Some(account), Some(first)) = (&self.account, self.routes.first()) {
            list.insert(
                0,
                json!({"provider":first.provider,"account":account,"model":first.model}),
            );
        }
        Value::Array(list)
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
    let mut last = store.session_last_route(sid.into()).await?;
    if let Some((route, _)) = &last {
        keep_first(&mut routes, route);
    } else if let Some(leader) = leader {
        last = store.session_last_route(leader.into()).await?;
    }
    let account = last
        .filter(|(route, _)| routes.first() == Some(route))
        .and_then(|(route, account)| {
            account.filter(|id| gw.services().routing.account_available(&route.provider, id))
        });
    Ok(Some(Sticky { routes, account }))
}

/// Move `last` to the front and keep the order of the rest.
fn keep_first(routes: &mut [ModelPin], last: &ModelPin) {
    if let Some(at) = routes.iter().position(|route| route == last)
        && let Some(prefix) = routes.get_mut(..=at)
    {
        prefix.rotate_right(1);
    }
}

pub async fn subagent_routes(gw: &Gateway, sid: &str) -> Result<Option<Sticky>, ApiError> {
    let child = gw.services().store.agent_get(sid.into()).await?;
    let leader = child.as_ref().and_then(|row| {
        row["leader_id"]
            .as_str()
            .or_else(|| row["parent_id"].as_str())
    });
    sticky_routes(gw, sid, "subagent_models", leader).await
}

fn turn_failure(row: &Value, content: Option<&Value>, not_started: Option<&str>) -> Value {
    let Some(blocks) = content.and_then(Value::as_array) else {
        let message = not_started.unwrap_or("The child turn never started. Run the task again.");
        return json!({"code":"not_started","message":message});
    };
    if let Some(block) = blocks
        .iter()
        .find(|block| block["code"] == "provider_rate_limit")
        .or_else(|| {
            blocks.iter().find(|block| {
                str_field(block, "code").is_some_and(|code| code.starts_with("provider_"))
            })
        })
    {
        let limited = block["code"] == "provider_rate_limit";
        let message = str_field(block, "title")
            .or_else(|| str_field(block, "message"))
            .unwrap_or(if limited {
                "Provider rate-limited"
            } else {
                "Provider failed"
            });
        let mut failure =
            json!({"code":if limited {"rate_limited"} else {"provider_failed"},"message":message});
        if let Some(provider) = str_field(block, "provider").or_else(|| str_field(row, "provider"))
        {
            failure["provider"] = provider.into();
        }
        if let Some(model) = str_field(row, "model") {
            failure["model"] = model.into();
        }
        return failure;
    }
    let message = blocks
        .iter()
        .find(|block| block["type"] == "error")
        .and_then(|block| str_field(block, "message"))
        .unwrap_or("The child turn failed.");
    json!({"code":"turn_failed","message":message})
}

async fn record(gw: &Gateway, row: &Value) -> Result<Value, ApiError> {
    let sid = needed(row, "session_id")?;
    let mut result = Map::new();
    for key in [
        "answer",
        "question",
        "question_entry_id",
        "budget_request",
        "files_request",
        "notes",
        "messages",
        "step_ms",
        "elapsed_ms",
        "alerts",
        "warning",
        "error",
    ] {
        result.insert(key.into(), Value::Null);
    }
    for key in [
        "session_id",
        "id",
        "status",
        "after",
        "result",
        "outcome",
        "files",
        "iteration_budget",
        "iterations_used",
    ] {
        result.insert(key.into(), row[key].clone());
    }
    let store = &gw.services().store;
    let mut route = json!({"provider":row["provider"],"model":row["model"]});
    if let Some(facts) = store.session_get(sid.into()).await? {
        route = json!({"provider":facts.session.provider,"model":facts.session.model});
    }
    if terminal(&row["status"]) {
        let after = row["resumed_turns"]
            .as_i64()
            .unwrap_or_default()
            .max(row["inherited_turns"].as_i64().unwrap_or_default());
        let content = store.agent_answer(sid.into(), after).await?;
        result.insert(
            "answer".into(),
            json!(content.as_ref().and_then(answer_text)),
        );
        if row["role"] == "verify" && row["outcome"].is_null() {
            result.insert("warning".into(), "No verifier outcome.".into());
        }
        if row["status"] == "failed" {
            let mut failure = turn_failure(&route, content.as_ref(), str_field(row, "result"));
            if let Some(failure) = failure.as_object_mut() {
                failure.remove("provider");
                failure.remove("model");
            }
            result.insert("error".into(), failure);
        }
    }
    if let Some(open) = gw.team().requests.borrow().get(sid) {
        result.insert("status".into(), "asking".into());
        result.insert("question_entry_id".into(), open.entry.into());
        result.insert("question".into(), open.details["question"].clone());
        for (kind, key) in [("files", "files_request"), ("budget", "budget_request")] {
            if open.kind == kind {
                result.insert(key.into(), open.details[kind].clone());
            }
        }
    }
    if row["status"] == "blocked" {
        result.insert("error".into(),json!({"code":"dependency_failed","message":"This task never started: a task in its after did not complete."}));
    }
    Ok(Value::Object(result))
}

pub fn answer_text(value: &Value) -> Option<String> {
    let parts: Vec<_> = value
        .as_array()?
        .iter()
        .filter_map(|v| {
            if matches!(
                v["type"].as_str(),
                Some("text" | "answer" | "markdown" | "prose")
            ) {
                v["text"]
                    .as_str()
                    .or_else(|| v["content"].as_str())
                    .or_else(|| v["markdown"].as_str())
            } else {
                None
            }
        })
        .collect();
    (!parts.is_empty()).then(|| parts.join("\n"))
}

async fn timeline(gw: &Gateway, actor: &str, reference: &str) -> Result<Value, ApiError> {
    let child = resolve(gw, actor, reference).await?;
    let row = gw
        .services()
        .store
        .agent_get(child.clone())
        .await?
        .filter(|r| r["parent_id"] == actor || r["leader_id"] == actor)
        .ok_or_else(|| unknown("Unknown subagent of this session"))?;
    let created = row["created_at"].as_i64().unwrap_or_default();
    let mut items = gw
        .services()
        .store
        .agent_timeline(child.clone(), created.saturating_sub(1000))
        .await?;
    if terminal(&row["status"]) {
        let at = row["finished_at"]
            .as_i64()
            .or_else(|| items.last().and_then(|v| v["at"].as_i64()))
            .unwrap_or(created);
        let mut item = json!({"at":at,"kind":"finished","status":row["status"]});
        if !row["result"].is_null() {
            item["text"] = row["result"].clone();
        }
        if !row["outcome"].is_null() {
            item["outcome"] = row["outcome"].clone();
        }
        items.push(item);
    }
    Ok(json!({"session_id":child,"items":items}))
}

async fn reply_request(
    gw: &Gateway,
    actor: &str,
    child: &str,
    kind: Option<&str>,
    text: &str,
) -> Result<bool, ApiError> {
    let open = gw
        .team()
        .requests
        .borrow()
        .get(child)
        .cloned()
        .filter(|r| kind.is_none_or(|kind| r.kind == kind));
    let Some(open) = open else { return Ok(false) };
    let activation = gw
        .services()
        .turns
        .parent_context(actor)
        .map(|p| p.activation_id);
    council::publish(
        gw,
        actor,
        Map::from_iter([
            ("content".into(), text.into()),
            ("reply_to".into(), open.entry.into()),
            ("activation_id".into(), json!(activation)),
        ]),
        false,
        "host",
    )
    .await?;
    Ok(true)
}

/// Track a child that a Council ping resumed, as council.run tracks a new child.
pub(crate) async fn follow_up(gw: &Gateway, owner: &str, row: &Value) -> Result<Value, ApiError> {
    let child = needed(row, "session_id")?;
    let id = needed(row, "id")?;
    gw.team().new_attempt(gw, owner, child, id);
    announce_attempt(gw, owner, id).await?;
    Ok(json!({"id":id,"session_id":child}))
}

async fn run(gw: &Gateway, parent: &SessionFacts, args: Value) -> Result<Value, ApiError> {
    allowed_fields(&args, &["tasks"])?;
    let tasks = args["tasks"]
        .as_array()
        .filter(|tasks| !tasks.is_empty())
        .ok_or_else(|| {
            invalid(
                "Invalid subagent run arguments: tasks. Give a non-empty list of strings or \
                 {\"task\": ..., \"role\": \"research|implement|verify\"}. No subagent started.",
            )
        })?;
    let owner = &parent.session.id;
    let mut specs = Vec::with_capacity(tasks.len());
    for task in tasks {
        let mut spec = if task.is_string() {
            json!({"task":task})
        } else {
            task.clone()
        };
        check_spawn(&mut spec, true)?;
        specs.push(spec);
    }
    let batch = council::call_id(gw)?;
    let mut results = Vec::new();
    for (index, spec) in specs.into_iter().enumerate() {
        let row = spawn(gw, parent, spec, Some((&batch, index))).await?;
        results.push(follow_up(gw, owner, &row).await?);
    }
    Ok(Value::Array(results))
}

// The route and the guest host use one operation future.
#[inline(never)]
pub fn operation<'a>(
    gw: &'a Gateway,
    actor: &'a str,
    operation: Command,
    args: Value,
) -> ApiFuture<'a, Value> {
    Box::pin(async move {
        let store = &gw.services().store;
        let parent = store
            .session_get(actor.into())
            .await?
            .ok_or_else(|| unknown("Unknown session"))?;
        match operation {
            Command::Timeline => timeline(gw, actor, needed(&args, "session_id")?).await,
            Command::Run => run(gw, &parent, args).await,
            Command::Spawn => {
                let mut args = args;
                check_spawn(&mut args, false)?;
                agent_view(gw, &spawn(gw, &parent, args, None).await?).await
            }
            _ => control(gw, actor, operation, args).await,
        }
    })
}

async fn control(
    gw: &Gateway,
    actor: &str,
    operation: Command,
    args: Value,
) -> Result<Value, ApiError> {
    let fields: &[&str] = match operation {
        Command::Answer => &["session_id", "text"],
        Command::Deny => &["session_id", "reason"],
        Command::Extend => &["session_id", "iterations"],
        Command::Grant => &["session_id", "files"],
        _ => &["session_id"],
    };
    allowed_fields(&args, fields)?;
    let (id, row) = controlled(gw, actor, needed(&args, "session_id")?, false).await?;
    let mut row = row.ok_or_else(|| unknown("Unknown subagent of this session"))?;
    let store = &gw.services().store;
    match operation {
        Command::Answer => {
            let text = bounded(&args, "text", 8192, false)?;
            if !reply_request(gw, actor, &id, None, text).await? {
                return Err(invalid("That subagent has no open question"));
            }
        }
        Command::Deny => {
            let reason = bounded(&args, "reason", 2000, false)?.trim();
            let reason = if reason.ends_with(['.', '!', '?']) {
                reason.into()
            } else {
                format!("{reason}.")
            };
            let budget = format!(
                "Denied: {reason} Finish with the iterations that you have and report your state."
            );
            let files = format!("Denied: {reason} Continue without these files.");
            if !reply_request(gw, actor, &id, Some("budget"), &budget).await?
                && !reply_request(gw, actor, &id, Some("files"), &files).await?
            {
                return Err(invalid("That subagent has no open budget or file request"));
            }
        }
        Command::Extend => {
            let n = args["iterations"]
                .as_i64()
                .filter(|n| *n > 0)
                .ok_or_else(|| invalid("Invalid subagent iterations"))?;
            row = store
                .agent_extend(id.clone(), n)
                .await?
                .ok_or_else(|| conflict("budget-exceeded", "The subagent budget did not change"))?;
            changed_row(gw, &row).await?;
            reply_request(
                gw,
                actor,
                &id,
                Some("budget"),
                &format!(
                    "Granted {n} more iterations. New budget: {}.",
                    row["iteration_budget"]
                ),
            )
            .await?;
        }
        Command::Grant => {
            if row["parent_id"] != actor || gw.services().turns.parent_context(actor).is_none() {
                return Err(conflict(
                    "inactive-session",
                    "A file grant needs the parent's live session",
                ));
            }
            let files = &args["files"];
            valid_files(files)?;
            if !files
                .as_object()
                .into_iter()
                .flat_map(Map::values)
                .any(|v| v.as_array().is_some_and(|v| !v.is_empty()))
            {
                return Err(invalid(
                    "Give at least one write, read_only or deny rule in files.",
                ));
            }
            gw.services()
                .council
                .check_files(actor, Some(&id), Some(files))
                .await?;
            let mut merged = row["files"].as_object().cloned().unwrap_or_default();
            // With no write rules the child already has its parent's write access.
            let scoped = row["files"]["write"]
                .as_array()
                .is_some_and(|rules| !rules.is_empty());
            let mut added = Map::new();
            for key in ["write", "read_only", "deny"] {
                if key == "write" && !scoped {
                    continue;
                }
                let mut rules = merged
                    .get(key)
                    .and_then(Value::as_array)
                    .cloned()
                    .unwrap_or_default();
                let extra: Vec<_> = files[key]
                    .as_array()
                    .into_iter()
                    .flatten()
                    .filter(|rule| !rules.contains(rule))
                    .cloned()
                    .collect();
                if !extra.is_empty() {
                    rules.extend_from_slice(&extra);
                    merged.insert(key.into(), Value::Array(rules));
                    added.insert(key.into(), Value::Array(extra));
                }
            }
            if !added.is_empty() {
                row = store
                    .agent_patch(id.clone(), json!({"files":merged}))
                    .await?
                    .unwrap_or(row);
            }
            let delta = ["write", "read_only", "deny"]
                .into_iter()
                .filter_map(|k| {
                    Some(format!(
                        "{k} {}",
                        files[k]
                            .as_array()?
                            .iter()
                            .filter_map(Value::as_str)
                            .collect::<Vec<_>>()
                            .join(", ")
                    ))
                })
                .collect::<Vec<_>>()
                .join("; ");
            reply_request(
                gw,
                actor,
                &id,
                Some("files"),
                &if added.is_empty() {
                    format!("Already granted: {delta}.")
                } else {
                    format!("Granted: {delta}. Your sandbox restarts before your next block.")
                },
            )
            .await?;
            changed_row(gw, &row).await?;
        }
        Command::Cancel => return cancel_child(gw, id, row).await,
        _ => (),
    }
    Ok(json!([record(gw, &row).await?]))
}

/// Stop one child using its stored row, whether or not its attempt is in memory.
async fn cancel_child(gw: &Gateway, id: String, row: Value) -> Result<Value, ApiError> {
    if row.get("status").is_some_and(terminal) {
        return Ok(json!({"session_id":id,"status":row.get("status"),"cancelled":[]}));
    }
    let store = &gw.services().store;
    let row = store
        .agent_patch(id.clone(), json!({"status":"cancelled"}))
        .await?
        .ok_or_else(|| unknown("Unknown subagent of this session"))?;
    gw.team().requests.borrow_mut().remove(&id);
    let stopped = if let Some(session) = store.session_get(id.clone()).await? {
        gw.services()
            .turns
            .call(Call {
                op: Operation::CancelActiveChild,
                session,
                turn_id: String::new(),
                body: Value::Null,
                query: Query::default(),
            })
            .await
            .map(|_| ())
    } else {
        Ok(())
    };
    settle_attempts(gw, &row).await?;
    changed_row(gw, &row).await?;
    let leader = needed(&row, "leader_id")?;
    advance_waiting(gw, leader).await?;
    if !has_open_children(gw, leader).await? {
        gw.team().settle_watches(leader, true);
    }
    stopped?;
    Ok(json!({"session_id":id,"status":row.get("status"),"cancelled":[id]}))
}

async fn cancel_by_id(gw: &Gateway, actor: &str, args: Value) -> Result<Value, ApiError> {
    allowed_fields(&args, &["task"])?;
    let reference = bounded(&args, "task", 256, true)?;
    let (id, row) = controlled(gw, actor, reference, false).await?;
    let row = row
        .filter(|row| {
            ["leader_id", "parent_id"]
                .into_iter()
                .all(|key| row.get(key).and_then(Value::as_str) == Some(actor))
        })
        .ok_or_else(|| conflict("not-owner", "Only the leader can cancel this subagent"))?;
    cancel_child(gw, id, row).await
}

/// Budget text for the guest session context and the model projection.
pub fn budget_notice(limit: i64, used: i64) -> Option<String> {
    let left = limit.saturating_sub(used);
    if left <= 0 {
        Some("Your iteration budget is used. Your next response is your handoff. If the task needs more, call council.ask_budget(iterations, reason). Else do not call other tools: give your parent the done work, the changed files and the next step.".into())
    } else if left <= 5.max(limit / 5) {
        Some(format!(
            "{left} of {limit} iterations left. Finish the task, or call council.ask_budget(iterations, reason) for more. Before the budget ends, report the done work, the changed files and the next step."
        ))
    } else {
        None
    }
}

/// Stable role guidance. An adapter may add runtime-specific call examples.
pub fn role_guide(child: bool) -> &'static str {
    if child {
        "## Council: child
- Do only your task, solo. Parent history gives context, not permission.
- For gaps, read the parent's requests and answers by turn or keywords.
- Ask only the parent, once: council.ask for decisions, council.ask_budget for iterations, council.ask_files for access. Report unanswered blockers.
- Lead with the result. Follow the requested format or give checks and evidence."
    } else {
        "## Council: lead
- Delegate only on user request or for 2+ large independent tasks. Keep coupled and critical work.
- Assign research, implement or verify. Provide facts, paths and success criteria. Children inherit rules and recent dialogue, not tool output. Let reviewers judge the work independently.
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
    previous: &Value,
    status: &str,
) -> Result<(), ApiError> {
    let store = &gw.services().store;
    gw.team().requests.borrow_mut().remove(sid);
    gw.team().progress.borrow_mut().remove(sid);
    let Some(row) = store.agent_get(sid.into()).await? else {
        return Ok(());
    };
    let status = match row["status"].as_str() {
        Some(st @ ("cancelled" | "budget_limited")) => st,
        _ if status == "completed" && row["role"] == "verify" && row["outcome"].is_null() => {
            "failed"
        }
        _ => status,
    };
    if terminal(&json!(status)) {
        gw.services()
            .shell
            .work(sid.into(), crate::services::WorkCall::OwnerEnded)
            .await?;
        release_later(gw, sid);
    }
    // `turn_ids` names leader turns only, never a turn of the child.
    let mut change = json!({"status":status,"finished_at":gw.ports().clock.wall_ms()});
    if row["result"].is_null() {
        let after = previous["resumed_turns"].as_i64().unwrap_or_default();
        if let Some(answer) = store
            .agent_answer(sid.into(), after)
            .await?
            .as_ref()
            .and_then(answer_text)
            && let Some(line) = answer.lines().find(|line| !line.trim().is_empty())
        {
            change["result"] = json!(line.trim().chars().take(400).collect::<String>());
        }
    }
    let Some(row) = store.agent_patch(sid.into(), change).await? else {
        return Ok(());
    };
    settle_attempts(gw, &row).await?;
    changed_row(gw, &row).await?;
    advance_waiting(gw, needed(&row, "leader_id")?).await
}

/// Stop active attempts when the user stops a leader turn, not during shutdown.
#[inline(never)]
pub async fn stop_children(gw: &Gateway, leader: &str) -> Result<(), ApiError> {
    let stopping = &gw.team().stopping;
    if !stopping.borrow_mut().insert(leader.into()) {
        return Ok(());
    }
    struct Stop<'a>(&'a RefCell<BTreeSet<String>>, &'a str);
    impl Drop for Stop<'_> {
        fn drop(&mut self) {
            self.0.borrow_mut().remove(self.1);
        }
    }
    let _stop = Stop(stopping, leader);
    let rows = gw.services().store.agent_list(leader.into()).await?;
    let mut failure = None;
    for row in rows {
        if terminal(&row["status"]) || row["parent_id"] != leader {
            continue;
        }
        if let Err(error) = operation(
            gw,
            leader,
            Command::Cancel,
            json!({"session_id":row["session_id"]}),
        )
        .await
        {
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
        if str_field(&row, "status") != Some("queued") {
            continue;
        }
        let child = needed(&row, "session_id")?;
        let turns = |key| row.get(key).and_then(Value::as_i64).unwrap_or_default();
        let before = turns("resumed_turns").max(turns("inherited_turns"));
        let has_turn = store
            .session_get(child.into())
            .await?
            .is_some_and(|facts| facts.turn_count > before);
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
            .council_replay(leader.into(), delegation_key(child, &row))
            .await?
            && let Some(entry) = record.entry.get("entry_id").and_then(Value::as_i64)
        {
            store.council_unavailable(entry, child.into()).await?;
        }
    }
    Ok(())
}

/// Move waiting tasks into slots freed by completed or refused attempts.
pub async fn advance_waiting(gw: &Gateway, leader: &str) -> Result<(), ApiError> {
    struct Pass<'a>(&'a RefCell<BTreeMap<String, bool>>, &'a str);
    impl Drop for Pass<'_> {
        fn drop(&mut self) {
            self.0.borrow_mut().remove(self.1);
        }
    }

    let passes = &gw.team().advancing;
    {
        let mut passes = passes.borrow_mut();
        if let Some(recheck) = passes.get_mut(leader) {
            *recheck = true;
            return Ok(());
        }
        passes.insert(leader.into(), false);
    }
    let _pass = Pass(passes, leader);
    loop {
        if gw.team().stopping.borrow().contains(leader) {
            return Ok(());
        }
        promote_waiting(gw, leader).await?;
        if !passes
            .borrow_mut()
            .insert(leader.into(), false)
            .unwrap_or_default()
        {
            return Ok(());
        }
    }
}

async fn promote_waiting(gw: &Gateway, leader: &str) -> Result<(), ApiError> {
    let store = &gw.services().store;
    let mut slots = 8_usize;
    let mut rows = store.agent_list(leader.into()).await?;
    slots = slots.saturating_sub(rows.iter().filter(|row| active(&row["status"])).count());
    // The store returns newest first. Schedule earlier tasks first.
    rows.sort_by_key(|row| row["id"].as_str().and_then(ordinal).unwrap_or_default());
    for i in 0..rows.len() {
        let Some(row) = rows.get(i) else {
            break;
        };
        if row["status"] != "waiting" {
            continue;
        }
        let deps: Vec<_> = row["after"]
            .as_array()
            .into_iter()
            .flatten()
            .filter_map(|id| {
                rows.iter()
                    .find(|other| other["id"] == *id && other["parent_id"] == row["parent_id"])
            })
            .collect();
        let status = dependency_status(&deps);
        if status == "waiting"
            || status == "queued"
                && (slots == 0
                    || gw
                        .services()
                        .turns
                        .parent_context(needed(row, "parent_id")?)
                        .is_none())
        {
            continue;
        }
        let Some(next) = store
            .agent_patch(
                needed(row, "session_id")?.into(),
                json!({"expected_status":"waiting", "status":status}),
            )
            .await?
        else {
            continue;
        };
        let next = settle_promotion(gw, next).await?;
        if next.get("status").is_some_and(active) {
            slots = slots.saturating_sub(1);
        }
        if let Some(slot) = rows.get_mut(i) {
            *slot = next;
        }
    }
    Ok(())
}

async fn settle_promotion(gw: &Gateway, next: Value) -> Result<Value, ApiError> {
    match str_field(&next, "status") {
        Some("queued") => {
            let admission = async { delegate(gw, &next, needed(&next, "task")?, None).await }.await;
            if let Err(error) = admission {
                return fail_dispatch(gw, &next, error.message()).await;
            }
        }
        Some("blocked") => settle_attempts(gw, &next).await?,
        _ => (),
    }
    changed_row(gw, &next).await?;
    Ok(next)
}

/// Read Council data for the group of an admitted session worker.
pub async fn host_council_read(
    gw: &Gateway,
    sid: &str,
    name: &str,
    args: Value,
) -> Result<Value, ApiError> {
    if !matches!(
        name,
        "council.read" | "council.get" | "council.members" | "council.threads"
    ) {
        return Err(invalid("Give a Council read operation"));
    }
    let opts = args
        .as_object()
        .ok_or_else(|| invalid("Expected a Council argument object"))?;
    let gid = council::group(gw, sid, opts.get("group_id").and_then(Value::as_str)).await?;
    if name == "council.get" {
        council::fields(opts, &["entry_id", "group_id"])?;
        let id = council::bound(opts, "entry_id", 1, i64::MAX)?
            .ok_or_else(|| invalid("Missing entry_id"))?;
        return council::get(gw, &gid, id).await;
    }
    if name == "council.members" {
        council::fields(opts, &["group_id"])?;
        return Ok(json!(council::members(gw,&gid).await?.into_iter().map(|(m,f)| json!({"session_id":m.session_id,"title":f.session.title.unwrap_or_default(),"state":m.state})).collect::<Vec<_>>()));
    }
    let roots = name == "council.threads";
    council::fields(
        opts,
        if roots {
            &["after", "group_id", "limit"]
        } else {
            &["after", "thread_id", "group_id", "limit"]
        },
    )?;
    let after = council::bound(opts, "after", 0, i64::MAX)?.unwrap_or(0);
    let thread = council::bound(opts, "thread_id", 1, i64::MAX)?;
    let limit = council::bound(opts, "limit", 1, 50)?.unwrap_or(50);
    council::page(gw, gid, thread, roots, after, limit).await
}

/// Execute a guest Council call for a session verified by the runtime host.
/// The host, not guest arguments, supplies both the session and its activation.
pub async fn host_call(
    gw: &Gateway,
    sid: &str,
    activation: &str,
    name: &str,
    args: Value,
) -> Result<Value, ApiError> {
    host_call_observed(gw, sid, activation, name, args, &|_| {}).await
}

/// Expose only time spent in the admitted Council reply wait.
pub async fn host_call_observed(
    gw: &Gateway,
    sid: &str,
    activation: &str,
    name: &str,
    args: Value,
    waiting: &dyn Fn(bool),
) -> Result<Value, ApiError> {
    if !args.is_object() {
        return Err(invalid("Expected a Council argument object"));
    }
    require_activation(gw, sid, activation)?;
    let command = match name {
        "council.run" => Some(Command::Run),
        "council.answer" => Some(Command::Answer),
        "council.extend" => Some(Command::Extend),
        "council.grant" => Some(Command::Grant),
        "council.deny" => Some(Command::Deny),
        "council.record" => Some(Command::Record),
        _ => None,
    };
    if let Some(command) = command {
        return operation(gw, sid, command, args).await;
    }
    match name {
        "council.publish" => {
            let mut opts = args.as_object().cloned().unwrap_or_default();
            opts.insert("activation_id".into(), activation.into());
            council::publish(gw, sid, opts, false, "host").await
        }
        "council.read" | "council.get" | "council.members" | "council.threads" => {
            host_council_read(gw, sid, name, args).await
        }
        "council.cancel" => cancel_by_id(gw, sid, args).await,
        "council.changed" => {
            allowed_fields(&args, &["after"])?;
            gw.team().changed(gw, sid, args.get("after")).await
        }
        "council.ask" | "council.ask_budget" | "council.ask_files" => {
            ask(gw, sid, activation, name, args, waiting).await
        }
        "council.result" => report_result(gw, sid, &args).await,
        _ => Err(invalid("Unknown Council host call")),
    }
}

async fn report_result(gw: &Gateway, sid: &str, args: &Value) -> Result<Value, ApiError> {
    allowed_fields(args, &["text", "outcome"])?;
    let text = bounded(args, "text", 400, true)?;
    let store = &gw.services().store;
    let Some(row) = store.agent_get(sid.into()).await? else {
        return Err(invalid("Only a subagent can report a result"));
    };
    let mut patch = json!({"result":text});
    if let Some(outcome) = args.get("outcome") {
        if !matches!(outcome.as_str(), Some("passed" | "failed")) {
            return Err(invalid("Outcome must be passed or failed"));
        }
        patch["outcome"] = outcome.clone();
    }
    let row = store.agent_patch(sid.into(), patch).await?.unwrap_or(row);
    changed_row(gw, &row).await?;
    Ok(Value::Null)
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
fn timeout(args: &Value, key: &str, default: u64) -> Result<u64, ApiError> {
    args.get(key)
        .map(|v| {
            v.as_f64()
                .filter(|n| (1.0..=1800.0).contains(n))
                .and_then(|n| (1u32..=1800).find(|&s| f64::from(s) >= n).map(u64::from))
                .ok_or_else(|| invalid(format!("{key} must be a number of seconds from 1 to 1800")))
        })
        .transpose()
        .map(|n| n.unwrap_or(default))
}

async fn has_open_children(gw: &Gateway, actor: &str) -> Result<bool, ApiError> {
    Ok(gw
        .services()
        .store
        .agent_list(actor.into())
        .await?
        .iter()
        .any(|row| {
            row["parent_id"] == actor && (active(&row["status"]) || row["status"] == "waiting")
        }))
}

async fn ask(
    gw: &Gateway,
    sid: &str,
    activation: &str,
    name: &str,
    args: Value,
    waiting: &dyn Fn(bool),
) -> Result<Value, ApiError> {
    let store = &gw.services().store;
    let Some(child) = store.agent_get(sid.into()).await? else {
        return Err(invalid("Only a subagent can ask its parent"));
    };
    let parent = needed(&child, "parent_id")?;
    if gw.services().turns.parent_context(parent).is_none() {
        return Ok(Value::Null);
    }
    if gw.team().requests.borrow().contains_key(sid) {
        return Err(conflict(
            "pending-request",
            "The subagent already has an open request",
        ));
    }
    let seconds = timeout(&args, "reply_timeout", 600)?;
    let (kind, question, details) = match name {
        "council.ask_budget" => {
            allowed_fields(&args, &["iterations", "reason", "reply_timeout"])?;
            let n = args["iterations"]
                .as_i64()
                .filter(|n| *n > 0)
                .ok_or_else(|| invalid("iterations must be a positive integer"))?;
            let why = bounded(&args, "reason", 2000, false)?;
            (
                "budget",
                format!("Request for {n} more iterations: {why}"),
                json!({"budget":{"iterations":n,"reason":why}}),
            )
        }
        "council.ask_files" => {
            allowed_fields(&args, &["files", "reason", "reply_timeout"])?;
            valid_files(&args["files"])?;
            let why = bounded(&args, "reason", 2000, false)?;
            (
                "files",
                format!("Request for file access: {why}"),
                json!({"files":{"files":args["files"],"reason":why}}),
            )
        }
        _ => {
            allowed_fields(&args, &["question", "reply_timeout"])?;
            (
                "question",
                bounded(&args, "question", 8192, false)?.into(),
                json!({}),
            )
        }
    };
    let entry = council::publish(
        gw,
        sid,
        Map::from_iter([
            ("content".into(), json!(question)),
            ("ping".into(), json!([parent])),
            ("reply_required".into(), true.into()),
            ("activation_id".into(), activation.into()),
        ]),
        false,
        "host",
    )
    .await?;
    let id = entry["entry_id"]
        .as_i64()
        .ok_or_else(|| invalid("Missing Council entry ID"))?;
    let mut details = details;
    details["question"] = question.into();
    gw.team().open(parent, sid, id, kind, details);
    struct Close<'a>(&'a Team, &'a str, i64);
    impl Drop for Close<'_> {
        fn drop(&mut self) {
            self.0
                .requests
                .borrow_mut()
                .retain(|sid, req| sid != self.1 || req.entry != self.2);
        }
    }
    let _close = Close(gw.team(), sid, id);
    let clock = &gw.ports().clock;
    let deadline = clock.monotonic_ms().saturating_add(seconds * 1000);
    let reply = loop {
        if let Some(row) = store.agent_get(sid.into()).await?
            && row["status"] == "cancelled"
        {
            break Value::Null;
        }
        if let Some(entry) = store.council_get(id).await?
            && let Some(reply) = entry["replies"]
                .as_array()
                .into_iter()
                .flatten()
                .find(|r| r["session_id"] == parent)
                .and_then(|r| r["reply_entry_id"].as_i64())
        {
            store.council_deliver_reply(sid.into(), reply).await?;
            break store
                .council_get(reply)
                .await?
                .map(|e| e["content"].clone())
                .unwrap_or_default();
        }
        let turns = &gw.services().turns;
        if (turns.parent_context(parent).is_none() && !turns.waits_for_person(parent))
            || clock.monotonic_ms() >= deadline
        {
            break Value::Null;
        }
        waiting(true);
        clock.sleep(50).await;
        waiting(false);
    };
    if kind == "budget" {
        let before = child["iteration_budget"].as_i64().unwrap_or_default();
        let budget = store
            .agent_get(sid.into())
            .await?
            .and_then(|v| v["iteration_budget"].as_i64())
            .unwrap_or(before);
        Ok(json!({"granted":budget.saturating_sub(before),"iteration_budget":budget,"reply":reply}))
    } else if kind == "files" {
        let saved = store.agent_get(sid.into()).await?;
        let files = saved
            .as_ref()
            .map(|row| &row["files"])
            .unwrap_or(&Value::Null);
        let missing: Vec<_> = args["files"]["write"]
            .as_array()
            .into_iter()
            .flatten()
            .filter(|rule| {
                !files["write"]
                    .as_array()
                    .is_some_and(|granted| granted.contains(rule))
            })
            .collect();
        Ok(
            json!({"granted":!reply.is_null() && &child["files"] != files && missing.is_empty(),"files":files,"missing":missing,"reply":reply}),
        )
    } else {
        Ok(reply)
    }
}

fn attempt_task(id: &str, a: &Attempt) -> Value {
    let state = match a.record.as_ref().and_then(|r| r["status"].as_str()) {
        None => "running",
        Some("cancelled") => "cancelled",
        Some(_) => "done",
    };
    let mut task = json!({"id":id,"session_id":a.owner,"kind":"subagent","name":format!("{id} council.run()"),"state":state,"origin":{},"started_at":a.started_at,"view_ids":[],"detached":a.detached});
    if let Some(at) = a.ended_at {
        task["ended_at"] = at.into();
    }
    task
}

async fn announce_attempt(gw: &Gateway, owner: &str, id: &str) -> Result<(), ApiError> {
    let entry = gw
        .team()
        .attempts
        .borrow()
        .get(&format!("{owner}:{id}"))
        .cloned();
    if let Some(a) = entry {
        task_event(
            gw,
            owner,
            vis_events::Kind::TaskStarted,
            attempt_task(id, &a),
        )
        .await?;
        let current = gw.services().store.agent_get(a.child).await?;
        if let Some(current) = current.filter(|r| terminal(&r["status"])) {
            settle_attempts(gw, &current).await?;
        }
    }
    Ok(())
}

async fn task_event(
    gw: &Gateway,
    owner: &str,
    kind: vis_events::Kind,
    task: Value,
) -> Result<(), ApiError> {
    gw.services()
        .events
        .publish_view(
            Some(owner),
            kind,
            gw.ports().clock.wall_ms(),
            Map::from_iter([("task".into(), task)]),
            false,
        )
        .await
}

async fn settle_attempts(gw: &Gateway, row: &Value) -> Result<(), ApiError> {
    let child = needed(row, "session_id")?;
    if !gw
        .team()
        .attempts
        .borrow()
        .values()
        .any(|a| a.child == child && a.record.is_none())
    {
        return Ok(());
    }
    let rec = record(gw, row).await?;
    let events = {
        let mut attempts = gw.team().attempts.borrow_mut();
        attempts
            .iter_mut()
            .filter(|(_, a)| a.child == child && a.record.is_none())
            .filter_map(|(key, a)| {
                a.record = Some(rec.clone());
                a.ended_at = Some(gw.ports().clock.wall_ms());
                Some((a.owner.clone(), attempt_task(key.rsplit_once(':')?.1, a)))
            })
            .collect::<Vec<_>>()
    };
    gw.team().wake();
    for (owner, task) in events {
        task_event(gw, &owner, vis_events::Kind::TaskEnded, task).await?;
    }
    Ok(())
}

async fn ready_watch(gw: &Gateway, sid: &str, id: &str) -> Result<Option<Value>, ApiError> {
    let key = (sid.into(), id.into());
    let Some(watch) = gw.team().watches.borrow().get(&key).cloned() else {
        return Err(invalid("No task has that id"));
    };
    if watch.ready.is_some() {
        return Ok(watch.ready);
    }
    let pings = take_pings(gw, sid, watch.group.as_deref()).await?;
    if pings.is_empty()
        && (has_open_children(gw, sid).await? || (!watch.children && watch.group.is_some()))
    {
        return Ok(None);
    }
    let (mut batch, _) = gw.team().batch(&gw.team().epoch(gw)?, sid, watch.since);
    let mut watches = gw.team().watches.borrow_mut();
    let w = watches
        .get_mut(&key)
        .ok_or_else(|| invalid("No task has that id"))?;
    match &mut w.ready {
        // Another read settled the watch meanwhile: keep the pings this read took.
        Some(ready) if ready.is_object() => {
            if let Some(list) = ready["pings"].as_array_mut() {
                list.extend(pings);
            }
        }
        Some(_) => {}
        None => {
            batch["pings"] = pings.into();
            w.ready = Some(batch);
        }
    }
    Ok(w.ready.clone())
}

/// Take the pings that wait for `sid` in `group`, as delivered to its running turn.
async fn take_pings(gw: &Gateway, sid: &str, group: Option<&str>) -> Result<Vec<Value>, ApiError> {
    let Some(group) = group else {
        return Ok(Vec::new());
    };
    let turn = gw
        .services()
        .turns
        .parent_context(sid)
        .map(|context| context.turn_id);
    let at = i64::try_from(gw.ports().clock.wall_ms()).unwrap_or(i64::MAX);
    Ok(gw
        .services()
        .store
        .council_take_pings(sid.into(), group.into(), turn, at)
        .await?)
}

/// The leader turn, as `tN`, whose cancellation ended Task `id` of `sid`.
/// A guest loses its handles with a cancelled turn; this names why.
pub async fn cancelled_turn(gw: &Gateway, sid: &str, id: &str) -> Result<Option<String>, ApiError> {
    let child = gw
        .team()
        .attempts
        .borrow()
        .get(&format!("{sid}:{id}"))
        .map(|a| a.child.clone());
    let Some(child) = child else {
        return Ok(None);
    };
    let store = &gw.services().store;
    let Some(row) = store.agent_get(child).await? else {
        return Ok(None);
    };
    let text = |key: &str| row.get(key).and_then(Value::as_str);
    if text("status") != Some("cancelled") || text("leader_id") != Some(sid) {
        return Ok(None);
    }
    let turns = leader_turns(&row);
    let Some(turn) = turns.as_array().and_then(|ids| ids.last()).cloned() else {
        return Ok(None);
    };
    Ok(store
        .session_turns(sid.into())
        .await?
        .iter()
        .find(|row| row["id"] == turn)
        .and_then(|row| row["position"].as_i64())
        .and_then(|n| u64::try_from(n).ok())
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
    if let Some(watch) = gw
        .team()
        .watches
        .borrow_mut()
        .get_mut(&(sid.into(), id.into()))
    {
        let cancelled = watch.ready.is_none();
        if cancelled {
            watch.ready = Some(Value::Null);
        }
        gw.team().wake();
        return Ok(cancelled);
    }
    let attempt = gw
        .team()
        .attempts
        .borrow()
        .get(&format!("{sid}:{id}"))
        .cloned()
        .ok_or_else(|| invalid("No subagent task has that id"))?;
    if attempt.record.is_some() {
        return Ok(false);
    }
    let result = operation(
        gw,
        sid,
        Command::Cancel,
        json!({"session_id":attempt.child}),
    )
    .await?;
    Ok(result
        .get("cancelled")
        .and_then(Value::as_array)
        .is_some_and(|ids| !ids.is_empty()))
}

/// Read an attempt or a watch from the active guest without parking the worker.
pub async fn guest_task(
    gw: &Gateway,
    sid: &str,
    activation: &str,
    id: &str,
    mode: GuestTask,
) -> Result<Value, ApiError> {
    require_activation(gw, sid, activation)?;
    let Some(a) = gw
        .team()
        .attempts
        .borrow()
        .get(&format!("{sid}:{id}"))
        .cloned()
    else {
        return if gw
            .team()
            .watches
            .borrow()
            .contains_key(&(sid.into(), id.into()))
        {
            Ok(match ready_watch(gw, sid, id).await? {
                Some(Value::Null) => json!({"state":"cancelled"}),
                Some(batch) if mode == GuestTask::Inspect => {
                    json!({"state":"done","value":batch,"snapshot":batch})
                }
                Some(batch) => json!({"state":"done","value":batch}),
                None => json!({"state":"running"}),
            })
        } else {
            Ok(json!({"state":"missing"}))
        };
    };
    if let Some(value) = a.record {
        return Ok(inspected(mode, guest_outcome(value.clone()), value));
    }
    let Some(row) = gw.services().store.agent_get(a.child.clone()).await? else {
        return Ok(json!({"state":"missing"}));
    };
    if mode == GuestTask::Inspect {
        let value = record(gw, &row).await?;
        let state = if terminal(&row["status"]) {
            guest_outcome(value.clone())
        } else {
            json!({"state":"running"})
        };
        Ok(inspected(mode, state, value))
    } else if terminal(&row["status"]) {
        Ok(guest_outcome(record(gw, &row).await?))
    } else if mode == GuestTask::Await && gw.team().requests.borrow().contains_key(&a.child) {
        if let Some(a) = gw
            .team()
            .attempts
            .borrow_mut()
            .get_mut(&format!("{sid}:{id}"))
        {
            a.detached = true;
        }
        Ok(json!({"state":"detached"}))
    } else {
        Ok(json!({"state":"running"}))
    }
}

fn inspected(mode: GuestTask, mut state: Value, record: Value) -> Value {
    if mode == GuestTask::Inspect
        && let Some(fields) = state.as_object_mut()
    {
        fields.insert("snapshot".into(), record);
    }
    state
}

fn guest_outcome(record: Value) -> Value {
    if record["status"] == "cancelled" {
        json!({"state":"cancelled"})
    } else {
        json!({"state":"done","value":record})
    }
}

pub(crate) async fn task_status(
    gw: &Gateway,
    owner: &str,
    id: &str,
    include_record: bool,
) -> Result<Option<Value>, ApiError> {
    let a = gw
        .team()
        .attempts
        .borrow()
        .get(&format!("{owner}:{id}"))
        .cloned();
    let Some(a) = a else {
        return Ok(None);
    };
    let Some(row) = gw.services().store.agent_get(a.child.clone()).await? else {
        return Ok(None);
    };
    let mut reply = json!({"task":attempt_task(id,&a)});
    if include_record {
        reply["record"] = match a.record {
            Some(saved) => saved,
            None => record(gw, &row).await?,
        };
    }
    Ok(Some(reply))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_sticky_account_leads_and_keeps_the_same_model_on_the_other_accounts() {
        let pin = |provider: &str, model: &str| ModelPin {
            provider: provider.into(),
            model: model.into(),
        };
        let mut sticky = Sticky {
            routes: vec![pin("p", "astra"), pin("q", "opus")],
            account: Some("b".into()),
        };
        assert_eq!(
            sticky.priority(),
            json!([{"provider":"p","account":"b","model":"astra"},
                {"provider":"p","model":"astra"},{"provider":"q","model":"opus"}])
        );
        sticky.account = None;
        assert_eq!(
            sticky.priority(),
            json!([{"provider":"p","model":"astra"},{"provider":"q","model":"opus"}])
        );
    }

    #[test]
    fn long_subagent_titles_do_not_reject_the_batch_or_shorten_the_task() {
        let task = "Verify the changes on both hosts. ".repeat(10);
        for batch in [false, true] {
            let mut args = json!({"task": task, "title": "Ł".repeat(65)});
            check_spawn(&mut args, batch).unwrap();
            assert_eq!(args["task"], task);
            assert_eq!(args["title"].as_str().unwrap().chars().count(), 60);
            for invalid in [json!(" "), json!("two\nlines"), json!(42)] {
                args["title"] = invalid;
                assert!(check_spawn(&mut args, batch).is_err());
            }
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
        team.attempts
            .borrow_mut()
            .insert("leader:a1".into(), attempt);
        assert!(!team.is_detached("child"));
        team.attempts
            .borrow_mut()
            .get_mut("leader:a1")
            .unwrap()
            .detached = true;
        assert!(team.is_detached("child"));
        assert!(!team.is_detached("leader"));
        let row = attempt_task("a1", &team.attempts.borrow()["leader:a1"]);
        assert_eq!(row["detached"], true);
        team.attempts
            .borrow_mut()
            .get_mut("leader:a1")
            .unwrap()
            .record = Some(json!({"status":"done"}));
        assert!(!team.is_detached("child"));
    }

    #[test]
    fn parent_checkpoint_projects_only_when_requested() {
        let reads = Rc::new(Cell::new(0));
        let tracked = reads.clone();
        let checkpoint = ParentCheckpoint::defer(move || {
            tracked.set(tracked.get() + 1);
            Some(json!([{"role":"user","parts":[{"text":"Keep this input"}]}]))
        });
        let snapshot = checkpoint.clone();
        assert_eq!(reads.get(), 0);
        assert_eq!(snapshot.project().unwrap()[0]["role"], "user");
        assert_eq!(reads.get(), 1);
    }

    #[test]
    fn only_a_delivered_and_unanswered_child_question_can_suspend_the_leader() {
        let team = Team::default();
        team.open("leader", "child", 7, "question", json!({}));
        team.open("leader", "sibling", 6, "budget", json!({}));
        assert!(!team.has_open_question("leader", 6));
        assert!(!team.has_open_question("other", 8));
        assert!(team.has_open_question("leader", 7));
        team.published(&json!({"reply_to":7}));
        assert!(!team.has_open_question("leader", 8));
    }

    #[test]
    fn finished_dependency_does_not_block_an_unfinished_sibling() {
        let completed = json!({"status":"completed"});
        let running = json!({"status":"running"});
        let failed = json!({"status":"failed"});
        assert_eq!(dependency_status(&[&completed]), "queued");
        assert_eq!(dependency_status(&[&completed, &running]), "waiting");
        assert_eq!(
            dependency_status(&[&completed, &running, &failed]),
            "blocked"
        );
    }

    #[test]
    fn ready_watch_keeps_the_request_after_reply_and_is_scoped_to_owner() {
        let team = Team::default();
        team.epoch.replace(Some("epoch".into()));
        for owner in ["leader", "other"] {
            team.watches.borrow_mut().insert(
                (owner.into(), "w1".into()),
                Watch {
                    since: 0,
                    ready: None,
                    group: None,
                    children: true,
                },
            );
        }
        team.open("leader", "child", 7, "question", json!({}));
        team.published(&json!({"reply_to":7}));
        let watches = team.watches.borrow();
        assert_eq!(
            watches[&("leader".into(), "w1".into())].ready,
            Some(
                json!({"cursor":"epoch:leader:1","requests":[{"session_id":"child","entry_id":7}],"pings":[]})
            )
        );
        assert!(watches[&("other".into(), "w1".into())].ready.is_none());
        drop(watches);
        team.end_watches("leader");
        assert_eq!(team.watches.borrow().len(), 1);
    }

    #[test]
    fn recommended_anthropic_routes_prefer_current_models_and_keep_older_catalogs() {
        for provider in ["anthropic", "anthropic-coding-plan"] {
            for (preset, family) in [
                ("quality", "opus"),
                ("balanced", "sonnet"),
                ("cost", "sonnet"),
            ] {
                let setting = json!({"mode":"recommended","preset":preset});
                let current = format!("claude-{family}-5-6");
                let previous = format!("claude-{family}-5-5");
                for models in [
                    vec![previous.clone(), current.clone()],
                    vec![previous.clone()],
                ] {
                    let fleet = json!({"providers":[{"id":provider,"models":models}]});
                    let routes = ordered_routes(&setting, &fleet, |_| true);
                    assert_eq!(routes[0].model, *models.last().unwrap());
                    assert_eq!(routes.len(), models.len());
                }
            }
        }
    }

    #[test]
    fn priority_uses_the_project_catalog_and_skips_exhausted_providers() {
        let fleet = json!({"providers":[
            {"id":"openai-codex","models":["gpt-6-luna","gpt-6.2-sol","gpt-6.3-astra"]},
            {"id":"other","models":["local"],"limits":{"dynamic":{"limits":[{"presentation":{"is_exhausted":true}}]}}}
        ]});
        for (preset, model) in [
            ("quality", "gpt-6.3-astra"),
            ("balanced", "gpt-6.2-sol"),
            ("cost", "gpt-6-luna"),
        ] {
            let setting = json!({"mode":"recommended", "preset":preset,"custom":[]});
            assert_eq!(ordered_routes(&setting, &fleet, |_| true)[0].model, model);
        }
        let custom = json!({"mode":"custom","preset":"balanced","custom":[
            {"provider":"other","model":"missing"}, {"provider":"other","model":"local"},
            {"provider":"openai-codex","model":"gpt-6-luna"}]});
        let routes = ordered_routes(&custom, &fleet, |id| id != "other");
        assert_eq!(routes.len(), 1);
        assert_eq!(routes[0].model, "gpt-6-luna");
        assert_eq!(ordered_routes(&custom, &fleet, |_| false)[0].model, "local");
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
        use std::{collections::BTreeSet, rc::Rc};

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
                clock: Rc::new(ManualClock::default()),
                random: Rc::new(CountedIds::default()),
                spawner: Rc::new(InlineSpawner),
            },
            Readiness::Ready,
            Services {
                routing: Rc::new(Fleet),
                ..Services::default()
            },
        );
        let fleet = json!({"providers":[
            {"id":"project","models":["m"]},
            {"id":"machine","models":["n"]}
        ]});
        let setting = json!({"mode":"custom","preset":"balanced","custom":[
            {"provider":"project","model":"m"}, {"provider":"machine","model":"n"}]});
        let first = |sid| {
            ready(scoped_routes(&gw, &setting, &fleet, sid))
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
        use std::rc::Rc;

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
                clock: Rc::new(ManualClock::default()),
                random: Rc::new(CountedIds::default()),
                spawner: Rc::new(InlineSpawner),
            },
            Readiness::Ready,
            Services {
                routing: Rc::new(Fleet),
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

    fn team_gateway(store: Rc<dyn crate::store::Store>) -> Gateway {
        team_gateway_with_shell(store, crate::services::Services::default().shell)
    }

    fn team_gateway_with_shell(
        store: Rc<dyn crate::store::Store>,
        shell: Rc<dyn crate::services::ShellHost>,
    ) -> Gateway {
        team_gateway_with(store, shell, crate::services::Services::default().sessions)
    }

    fn team_gateway_with(
        store: Rc<dyn crate::store::Store>,
        shell: Rc<dyn crate::services::ShellHost>,
        sessions: Rc<dyn crate::services::SessionHost>,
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
                clock: Rc::new(ManualClock::default()),
                random: Rc::new(CountedIds::default()),
                spawner: Rc::new(InlineSpawner),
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

    struct Rows(RefCell<Vec<Value>>);
    impl crate::store::Store for Rows {
        fn session_get(
            &self,
            _: String,
        ) -> crate::store::StoreFuture<'_, Option<crate::store::SessionFacts>> {
            Box::pin(async { Ok(None) })
        }
        fn agent_get(&self, id: String) -> crate::store::StoreFuture<'_, Option<Value>> {
            let row = self
                .0
                .borrow()
                .iter()
                .find(|r| r["session_id"] == id)
                .cloned();
            Box::pin(async move { Ok(row) })
        }
        fn agent_list(&self, leader: String) -> crate::store::StoreFuture<'_, Vec<Value>> {
            let rows = self
                .0
                .borrow()
                .iter()
                .filter(|r| r["leader_id"] == leader)
                .cloned()
                .collect();
            Box::pin(async move { Ok(rows) })
        }
        fn team_clocks(&self, _: String) -> crate::store::StoreFuture<'_, Vec<Value>> {
            Box::pin(async {
                Ok(vec![
                    json!({"turn_id":"t1","worked_ms":30}),
                    json!({"turn_id":"t2","worked_ms":5,"busy_started_at":9}),
                    json!({"turn_id":"gone","worked_ms":1}),
                ])
            })
        }
        fn agent_answer(&self, _: String, _: i64) -> crate::store::StoreFuture<'_, Option<Value>> {
            Box::pin(async { Ok(None) })
        }
        fn agent_patch(
            &self,
            id: String,
            patch: Value,
        ) -> crate::store::StoreFuture<'_, Option<Value>> {
            self.0
                .borrow_mut()
                .push(json!({"patched":id,"patch":patch}));
            Box::pin(async { Ok(None) })
        }
    }

    #[test]
    fn only_a_leader_can_cancel_a_child_by_id() {
        let store = Rc::new(Rows(RefCell::new(vec![json!({
            "id":"a1", "session_id":"child", "parent_id":"leader",
            "leader_id":"leader", "status":"queued"
        })])));
        let gw = team_gateway(store.clone());
        for (actor, args, status) in [
            ("child", json!({"task":"child"}), 409),
            ("peer", json!({"task":"child"}), 409),
            ("leader", json!({}), 400),
            ("leader", json!({"task":""}), 400),
        ] {
            let error = crate::testing::ready(cancel_by_id(&gw, actor, args)).unwrap_err();
            assert_eq!(error.status, status);
        }
        assert_eq!(store.0.borrow().len(), 1);
    }

    #[test]
    fn child_notes_and_activity_reach_the_leader_and_survive_reattach() {
        use crate::testing::ready;
        use vis_events::Kind;
        let row = json!({"session_id":"a","leader_id":"leader","team_id":"t1","status":"running"});
        let gw = team_gateway(Rc::new(Rows(RefCell::new(vec![row.clone()]))));
        ready(child_started(&gw, &row)).unwrap();
        let hub = gw.services().events.hub();
        let start = hub.head("leader").unwrap();
        let event = |kind, payload: Value| progress_field(kind, payload.as_object().unwrap());
        assert_eq!(
            event(
                Kind::StepText,
                json!({"field":"thinking","text":"private","offset":0})
            ),
            None
        );
        for (kind, fields) in [
            (
                Kind::StepText,
                json!({"field":"assistant_prose","offset":0,"text":"Checking workers."}),
            ),
            (
                Kind::BlockUpdated,
                json!({"block":{"activity":{"rows":[{"presentation":{"headline":"Reading","summary":"src.rs"},"state":"running"}]}}}),
            ),
        ] {
            let (field, text) = event(kind, fields).unwrap();
            ready(child_progress(&gw, "a", field, text.clone())).unwrap();
            ready(child_progress(&gw, "a", field, text)).unwrap();
        }
        assert_eq!(hub.head("leader"), Some(start + 2));
        let (agents, clocks) = ready(team_frame(&gw, "leader")).unwrap();
        assert_eq!(agents[0]["note"], "Checking workers.");
        assert_eq!(agents[0]["activity"], "Reading src.rs");
        assert_eq!(clocks[0]["turn_id"], "t1");
    }

    #[test]
    fn attach_team_frame_gives_each_agent_with_its_leader_turns_and_clocks() {
        use crate::testing::ready;
        let row = |id: &str, team: &str, turns: Value| {
            json!({"session_id":id,"parent_id":"leader","leader_id":"leader","team_id":team,
                "task":"check","status":"completed","iteration_budget":4,"iterations_used":1,
                "spawn_key":"k","spawn_fingerprint":"f","turn_ids":turns})
        };
        let store = Rc::new(Rows(RefCell::new(vec![
            row("a", "t1", Value::Null),
            row("b", "t1", json!(["t1", "t3"])),
            row("c", "t2", Value::Null),
        ])));
        let gw = team_gateway(store);
        let (agents, clocks) = ready(team_frame(&gw, "leader")).unwrap();
        let turns: Vec<_> = agents.iter().map(|a| a["turn_ids"].clone()).collect();
        assert_eq!(turns, [json!(["t1"]), json!(["t1", "t3"]), json!(["t2"])]);
        assert!(agents.iter().all(|a| a.get("spawn_key").is_none()));
        assert_eq!(
            clocks,
            [
                json!({"turn_id":"t1","worked_ms":30}),
                json!({"turn_id":"t2","worked_ms":5,"busy_started_at":9}),
            ]
        );
        // A subagent sees the members of its own team.
        let (agents, _) = ready(team_frame(&gw, "a")).unwrap();
        let ids: Vec<_> = agents.iter().map(|a| a["session_id"].clone()).collect();
        assert_eq!(ids, [json!("a"), json!("b")]);
        // A session without a team gives empty lists.
        assert_eq!(ready(team_frame(&gw, "other")).unwrap(), (vec![], vec![]));
    }

    #[test]
    fn finish_stops_shells_for_each_terminal_child_but_not_the_leader() {
        use crate::{
            ports::LocalBoxFuture,
            services::{ApiFuture, SessionHost, ShellHost, WorkCall},
            testing::ready,
        };
        #[derive(Default)]
        struct Released(RefCell<Vec<String>>);
        impl SessionHost for Released {
            fn release_session(&self, id: String) -> LocalBoxFuture<'_, ()> {
                self.0.borrow_mut().push(id);
                Box::pin(async {})
            }
        }
        #[derive(Default)]
        struct Shell(RefCell<Vec<(String, WorkCall)>>);
        impl ShellHost for Shell {
            fn work<'a>(&'a self, session: String, call: WorkCall) -> ApiFuture<'a, Value> {
                self.0.borrow_mut().push((session, call));
                Box::pin(async { Ok(json!({})) })
            }
        }
        for status in [
            "completed",
            "failed",
            "cancelled",
            "budget_limited",
            "blocked",
        ] {
            let store = Rc::new(Rows(RefCell::new(vec![json!({
                "session_id":"a","leader_id":"leader","status":"running"
            })])));
            let shell = Rc::new(Shell::default());
            let released = Rc::new(Released::default());
            let gw = team_gateway_with(store, shell.clone(), released.clone());
            ready(finish(&gw, "leader", &json!({}), "completed")).unwrap();
            assert!(shell.0.borrow().is_empty());
            assert!(released.0.borrow().is_empty());
            ready(finish(&gw, "a", &json!({}), status)).unwrap();
            assert_eq!(*shell.0.borrow(), vec![("a".into(), WorkCall::OwnerEnded)]);
            // The finished child gives back its extension workers too.
            assert_eq!(*released.0.borrow(), vec!["a".to_owned()]);
        }
    }

    #[test]
    fn finish_keeps_the_leader_turns_of_the_agent() {
        use crate::testing::ready;
        let store = Rc::new(Rows(RefCell::new(vec![json!({
            "session_id":"a","leader_id":"leader","team_id":"t1","status":"running",
            "turn_ids":["t1","t3"],"result":null
        })])));
        let gw = team_gateway(store.clone());
        ready(finish(&gw, "a", &json!({}), "completed")).unwrap();
        let rows = store.0.borrow();
        let patch = &rows.last().unwrap()["patch"];
        assert_eq!(patch["status"], "completed");
        assert!(patch.get("turn_ids").is_none(), "{patch}");
    }

    #[test]
    fn rate_limit_card_takes_precedence_over_other_failures() {
        let route = json!({"provider":"primary","model":"model"});
        let content = json!([
            {"type":"error","code":"provider_transport","message":"Transport failed"},
            {"type":"error","code":"provider_rate_limit","provider":"backup","title":"Provider rate-limited"},
        ]);
        assert_eq!(
            turn_failure(&route, Some(&content), None),
            json!({"code":"rate_limited","message":"Provider rate-limited","provider":"backup","model":"model"})
        );
    }
}

#[cfg(test)]
mod scheduler_tests;
