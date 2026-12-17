//! Council entries are stored before they can wake or notify a session.

use crate::{ApiError, Gateway, secrets::Origin, services::ApiFuture, store::SessionFacts};
use serde::Serialize;
use serde_json::{Map, Value, json};
use vis_codec::{etag::sha256_hex, wire::canonical_json_str};

#[derive(Clone, Debug, Serialize)]
pub struct Recipient {
    pub session_id: String,
    /// The recipient has an active turn in this group now.
    pub active: bool,
}

#[derive(Clone, Debug)]
pub struct Publication {
    pub group_id: String,
    pub author_session_id: String,
    pub activation_id: String,
    pub source: &'static str,
    pub source_ref: Option<Value>,
    pub thread_id: Option<i64>,
    pub reply_required: bool,
    pub reply_to: Option<i64>,
    pub title: Option<String>,
    pub content: String,
    pub created_at: u64,
    pub idempotency_key: String,
    pub fingerprint: String,
    pub recipients: Vec<Recipient>,
    pub infer_reply: bool,
}

#[derive(Clone, Debug)]
pub struct Replay {
    pub fingerprint: String,
    pub entry: Value,
    pub inserted: bool,
}

#[derive(Clone, Debug)]
pub struct Member {
    pub session_id: String,
    pub activation_id: String,
    pub state: &'static str,
}

/// The runtime owns active sessions, child controls and turn scheduling.
pub trait Host {
    fn members(&self) -> Vec<Member> {
        Vec::new()
    }

    fn check_files<'a>(
        &'a self,
        _actor: &'a str,
        _child: Option<&'a str>,
        files: Option<&'a Value>,
    ) -> ApiFuture<'a, ()> {
        Box::pin(async move {
            if files.is_some_and(|files| {
                files.as_object().is_some_and(|rules| {
                    rules
                        .values()
                        .any(|rules| rules.as_array().is_some_and(|rules| !rules.is_empty()))
                })
            }) {
                return Err(ApiError::new(
                    409,
                    "unavailable",
                    "Subagent file grants require the gateway policy runtime",
                ));
            }
            Ok(())
        })
    }

    fn source(&self, _session: &str) -> Option<Value> {
        None
    }

    fn before_publish<'a>(
        &'a self,
        _session: &'a str,
        _recipients: &'a [Recipient],
        _files: Option<&'a Value>,
    ) -> ApiFuture<'a, ()> {
        Box::pin(async { Ok(()) })
    }

    fn inserted<'a>(&'a self, _entry: &'a Value) -> ApiFuture<'a, ()> {
        Box::pin(async { Ok(()) })
    }
}

pub(crate) struct Offline;
impl Host for Offline {}

pub fn position(epoch: &str, session: &str, after: Option<&Value>) -> Result<i64, ApiError> {
    let Some(after) = after.filter(|v| !v.is_null()) else {
        return Ok(0);
    };
    if let Some(text) = after.as_str() {
        let mut fields = text.split(':');
        if let (Some(key), Some(owner), Some(at), None) =
            (fields.next(), fields.next(), fields.next(), fields.next())
            && crate::routes::common::valid_uuid(key)
            && owner == session
            && let Ok(at) = at.parse::<i64>()
            && at >= 0
        {
            return Ok(if key == epoch { at } else { 0 });
        }
    }
    Err(invalid(
        "after must be a cursor from council.changed for this session",
    ))
}

fn error(status: u16, kind: &'static str, text: impl Into<String>) -> ApiError {
    ApiError::new(status, kind, text)
}

pub(crate) fn invalid(text: impl Into<String>) -> ApiError {
    error(400, "invalid-request", text)
}

pub(crate) fn field_error(fields: &[&str], field: &str, check: &str) -> ApiError {
    let detail = if check == "additionalProperties" {
        format!(
            "request additionalProperties false; supported fields: {}",
            fields.join(", ")
        )
    } else {
        format!("{field} {check}")
    };
    invalid(format!("Invalid Council request fields: {detail}"))
}

pub(crate) fn fields(opts: &Map<String, Value>, names: &[&str]) -> Result<(), ApiError> {
    if opts.keys().any(|name| !names.contains(&name.as_str())) {
        return Err(field_error(names, "request", "additionalProperties"));
    }
    if let Some(id) = opts.get("group_id") {
        nonempty(id, "group_id")?;
    }
    Ok(())
}

fn nonempty<'a>(value: &'a Value, field: &str) -> Result<&'a str, ApiError> {
    let text = value
        .as_str()
        .ok_or_else(|| field_error(&[], field, "type \"string\""))?;
    if text.is_empty() {
        return Err(field_error(&[], field, "minLength 1"));
    }
    Ok(text)
}

pub(crate) fn bound(
    opts: &Map<String, Value>,
    name: &str,
    min: i64,
    max: i64,
) -> Result<Option<i64>, ApiError> {
    let Some(value) = opts.get(name) else {
        return Ok(None);
    };
    let value = value
        .as_i64()
        .ok_or_else(|| field_error(&[], name, "type \"integer\""))?;
    if value < min {
        return Err(field_error(&[], name, &format!("minimum {min}")));
    }
    if value > max {
        return Err(field_error(&[], name, &format!("maximum {max}")));
    }
    Ok(Some(value))
}

async fn session_group(gw: &Gateway, facts: &SessionFacts) -> Result<Option<String>, ApiError> {
    let session = &facts.session;
    if let Some(gid) = session.group_id.as_ref().or(session.project_id.as_ref()) {
        return Ok(Some(gid.clone()));
    }
    let Some(root) = facts.root.as_ref().filter(|r| !r.is_empty()) else {
        return Ok(None);
    };
    if let Some(project) = gw
        .services()
        .store
        .project_by_root(session.owner_id.clone(), root.clone())
        .await?
    {
        return Ok(Some(project.id));
    }
    let key = canonical_json_str(&json!([
        session.owner_id.as_deref().unwrap_or("local"),
        root
    ]));
    // A stored group ID. Keep the prefix, or saved Council groups lose their members.
    Ok(Some(format!("workspace:{}", sha256_hex(key.as_bytes()))))
}

pub async fn group(gw: &Gateway, sid: &str, requested: Option<&str>) -> Result<String, ApiError> {
    let missing = || {
        error(
            404,
            "group-not-found",
            "Council requires a persisted session with a project or session root",
        )
    };
    let facts = gw
        .services()
        .store
        .session_scope(sid.into())
        .await?
        .ok_or_else(missing)?;
    let gid = session_group(gw, &facts).await?.ok_or_else(missing)?;
    if requested.is_some_and(|id| id != gid) {
        return Err(error(
            404,
            "group-not-found",
            "Council group is not available to this session",
        ));
    }
    Ok(gid)
}

pub fn snapshot(gw: &Gateway) -> Vec<Member> {
    let mut members = gw.services().turns.council_members();
    members.extend(gw.services().council.members());
    members.sort_unstable_by(|a, b| a.session_id.cmp(&b.session_id));
    members.dedup_by(|a, b| a.session_id == b.session_id);
    members
}

pub async fn members(gw: &Gateway, gid: &str) -> Result<Vec<(Member, SessionFacts)>, ApiError> {
    let members = snapshot(gw);

    let mut out = Vec::new();
    for member in members {
        if let Some(facts) = gw
            .services()
            .store
            .session_get(member.session_id.clone())
            .await?
            && session_group(gw, &facts).await?.as_deref() == Some(gid)
        {
            out.push((member, facts));
        }
    }
    Ok(out)
}

/// Candidate sessions that changed paths in the workspace of this session.
/// Only sessions of the same owner in the same Council group are named.
pub async fn owners(gw: &Gateway, sid: &str, opts: &Map<String, Value>) -> Result<Value, ApiError> {
    fields(opts, &["group_id", "paths", "revision"])?;
    let gid = group(gw, sid, opts.get("group_id").and_then(Value::as_str)).await?;
    let paths = owner_paths(opts)?;
    let revision = owner_revision(opts)?;
    let store = &gw.services().store;
    let facts = store
        .session_scope(sid.into())
        .await?
        .ok_or_else(|| error(404, "group-not-found", "Unknown session"))?;
    let root = facts
        .root
        .clone()
        .filter(|r| !r.is_empty())
        .ok_or_else(|| {
            error(
                409,
                "no-workspace",
                "council.owners needs a session with a workspace folder",
            )
        })?;
    let review = gw.services().review.clone().ok_or_else(|| {
        error(
            409,
            "unavailable",
            "Review journals are not available in this gateway",
        )
    })?;
    let mut sessions = Vec::new();
    for other in store.session_list(Default::default()).await? {
        if other.session.owner_id != facts.session.owner_id {
            continue;
        }
        let Some(other_root) = other.root.clone().filter(|r| !r.is_empty()) else {
            continue;
        };
        if session_group(gw, &other).await?.as_deref() == Some(gid.as_str()) {
            sessions.push((other.session.id, other_root));
        }
    }
    review.owners(root, sessions, paths, revision).await
}

/// The `paths` option of `council.owners`: 1 to 256 workspace paths, or none.
fn owner_paths(opts: &Map<String, Value>) -> Result<Option<Vec<String>>, ApiError> {
    let Some(value) = opts.get("paths").filter(|v| !v.is_null()) else {
        return Ok(None);
    };
    let items = value
        .as_array()
        .ok_or_else(|| field_error(&[], "paths", "type \"array\""))?;
    if items.is_empty() || items.len() > 256 {
        return Err(invalid("paths takes 1 to 256 workspace paths"));
    }
    items
        .iter()
        .map(|item| nonempty(item, "paths").map(str::to_owned))
        .collect::<Result<Vec<_>, _>>()
        .map(Some)
}

/// The `revision` option of `council.owners`, refused when it looks like a Git flag.
fn owner_revision(opts: &Map<String, Value>) -> Result<Option<String>, ApiError> {
    let revision = opts
        .get("revision")
        .filter(|v| !v.is_null())
        .map(|v| nonempty(v, "revision"))
        .transpose()?;
    if revision.is_some_and(|rev| rev.starts_with('-') || rev.len() > 256) {
        return Err(invalid(
            "revision must be a Git revision, such as HEAD or a commit",
        ));
    }
    Ok(revision.map(str::to_owned))
}

/// The sessions to ping for `ping={"paths": [...]}`: other owners, not own subagents.
async fn path_targets(
    gw: &Gateway,
    sid: &str,
    ping: &Map<String, Value>,
    group_id: Option<&Value>,
) -> Result<Vec<String>, ApiError> {
    if ping.keys().any(|key| key != "paths") || !ping.contains_key("paths") {
        return Err(invalid(
            "ping takes \"all\", a list of session ids, or {\"paths\": [path, ...]}",
        ));
    }
    let mut query = Map::from_iter([("paths".to_owned(), ping["paths"].clone())]);
    if let Some(gid) = group_id {
        query.insert("group_id".into(), gid.clone());
    }
    let rows = owners(gw, sid, &query).await?;
    let mut targets = Vec::new();
    for id in rows
        .as_array()
        .into_iter()
        .flatten()
        .filter_map(|row| row["session_id"].as_str())
        .filter(|id| *id != sid)
    {
        let child = gw
            .services()
            .store
            .agent_get(id.into())
            .await?
            .is_some_and(|row| row["parent_id"] == sid || row["leader_id"] == sid);
        if !child && !targets.iter().any(|t| t == id) {
            targets.push(id.to_owned());
        }
    }
    if targets.is_empty() {
        return Err(error(
            409,
            "invalid-recipient",
            "No other session in this Council group changed these paths. Name the sessions to ping: ping=[session_id, ...].",
        ));
    }
    Ok(targets)
}

pub async fn get(gw: &Gateway, gid: &str, id: i64) -> Result<Value, ApiError> {
    gw.services()
        .store
        .council_get(id)
        .await?
        .filter(|e| e["group_id"] == gid)
        .ok_or_else(|| {
            error(
                404,
                "entry-not-found",
                "Council entry not found in this group",
            )
        })
}

async fn root(gw: &Gateway, gid: &str, thread: Option<i64>) -> Result<(), ApiError> {
    if let Some(id) = thread {
        let entry = gw
            .services()
            .store
            .council_get(id)
            .await?
            .filter(|e| e["group_id"] == gid)
            .ok_or_else(|| {
                error(
                    400,
                    "invalid-thread",
                    "Council thread must identify a root in this group",
                )
            })?;
        if entry["thread_id"] != id {
            let thread = &entry["thread_id"];
            return Err(error(
                400,
                "invalid-thread",
                format!(
                    "Council entry_id={id} is a reply in thread_id={thread}. Use thread_id={thread} to read or continue this thread."
                ),
            ));
        }
    }
    Ok(())
}

pub async fn page(
    gw: &Gateway,
    gid: String,
    thread: Option<i64>,
    roots: bool,
    after: i64,
    limit: i64,
) -> Result<Value, ApiError> {
    root(gw, &gid, thread).await?;
    let rows = gw
        .services()
        .store
        .council_page(gid, thread, roots, after, limit + 1)
        .await?;
    Ok(bounded(
        rows,
        after,
        limit as usize,
        if roots { "thread_id" } else { "entry_id" },
    ))
}

fn bounded(rows: Vec<Value>, mut after: i64, limit: usize, key: &str) -> Value {
    let mut entries = Vec::new();
    let mut used = 0;
    let total = rows.len();
    for row in rows.into_iter().take(limit) {
        let next = row[key].as_i64().unwrap_or(after);
        let size = used + usize::from(!entries.is_empty()) + row.to_string().len();
        if size
            + json!({"entries":[],"after":next,"has_more":false})
                .to_string()
                .len()
            > 262_144
        {
            break;
        }
        entries.push(row);
        used = size;
        after = next;
    }
    json!({"has_more": entries.len() < total, "entries": entries, "after": after})
}

/// `ping="all"`: active top-level sessions, and for a child also its own team.
async fn everyone(
    gw: &Gateway,
    sid: &str,
    members: &[(Member, SessionFacts)],
) -> Result<Vec<String>, ApiError> {
    let store = &gw.services().store;
    let author = store.agent_get(sid.into()).await?;
    let mut out = Vec::new();
    for (member, _) in members.iter().filter(|(m, _)| m.session_id != sid) {
        let same = |me: &Value, row: &Value, key: &str| me.get(key) == row.get(key);
        let keep = store
            .agent_get(member.session_id.clone())
            .await?
            .is_none_or(|row| {
                author
                    .as_ref()
                    .is_some_and(|me| same(me, &row, "leader_id") && same(me, &row, "team_id"))
            });
        if keep {
            out.push(member.session_id.clone());
        }
    }
    Ok(out)
}

pub(crate) fn safe_text(text: &str, limit: usize) -> Result<&str, ApiError> {
    if text.trim().is_empty()
        || text.len() > limit
        || text
            .bytes()
            .any(|b| matches!(b, 0..=8 | 11..=12 | 14..=31 | 127))
    {
        return Err(invalid(
            "Council text is empty, contains controls or exceeds its UTF-8 byte limit",
        ));
    }
    Ok(text)
}

fn clip(text: &str, n: usize) -> &str {
    text.get(..text.floor_char_boundary(n)).unwrap_or(text)
}

pub(crate) fn unmark(text: &str) -> &str {
    const PREFIX: &str = "vis_session_id#";
    let text = text.trim();
    text.get(..PREFIX.len())
        .filter(|p| p.eq_ignore_ascii_case(PREFIX))
        .and_then(|_| text.get(PREFIX.len()..))
        .unwrap_or(text)
}

fn replay(record: Replay, fingerprint: &str) -> Result<Value, ApiError> {
    if record.fingerprint != fingerprint {
        return Err(error(
            409,
            "idempotency-conflict",
            "Idempotency key already names a different Council request",
        ));
    }
    Ok(record.entry)
}

pub fn call_id(gw: &Gateway) -> Result<String, ApiError> {
    gw.ports()
        .random
        .uuid()
        .ok_or_else(|| error(503, "random-unavailable", "Random data is unavailable."))
}

fn resumable(row: &Value, leader_active: bool) -> bool {
    !matches!(row["status"].as_str(), Some("waiting" | "blocked"))
        && row["iterations_used"].as_i64() < row["iteration_budget"].as_i64()
        && (row["status"] != "cancelled" || leader_active)
}

fn can_wake(
    author: &str,
    author_row: Option<&Value>,
    target: &str,
    target_row: Option<&Value>,
    leader_active: bool,
    reply: bool,
) -> bool {
    let target_ready = target_row.is_some_and(|row| resumable(row, leader_active));
    if reply && target_row.is_some_and(|row| row["status"] == "cancelled") {
        return false;
    }
    if author_row.is_none() && target_row.is_none() {
        return author != target;
    }
    if target_ready && target_row.is_some_and(|row| row["leader_id"] == author) {
        return true;
    }
    author_row.is_some_and(|from| {
        from["status"] != "cancelled"
            && (((from["leader_id"] == target || from["parent_id"] == target)
                && (target_row.is_none() || target_ready))
                || (resumable(from, false)
                    && target_ready
                    && target_row.is_some_and(|to| {
                        from["leader_id"] == to["leader_id"] && from["team_id"] == to["team_id"]
                    })))
    })
}

fn dispatch_refused() -> ApiError {
    error(
        409,
        "inactive-session",
        "Council could not start a child turn. Run the task again.",
    )
}

async fn dispatched(
    gw: &Gateway,
    entry: &Value,
    files: Option<&Value>,
    task: bool,
) -> Result<Vec<Value>, ApiError> {
    let snapshot = snapshot(gw);
    let mut tasks = Vec::new();
    let store = &gw.services().store;
    let id = entry["entry_id"].as_i64().unwrap_or_default();
    let required = entry["reply_required"] == true;
    let author = entry["author_session_id"].as_str().unwrap_or_default();
    let author_row = store.agent_get(author.into()).await?;
    for recipient in entry["ping"]
        .as_array()
        .into_iter()
        .flatten()
        .filter_map(Value::as_str)
    {
        if snapshot.iter().any(|m| m.session_id == recipient) {
            continue;
        }
        let reply = entry.get("reply_to").is_some_and(|reply| !reply.is_null());
        let (allowed, resumed) =
            prepare_recipient(gw, author, author_row.as_ref(), recipient, reply).await?;
        let files = files.filter(|_| {
            resumed
                .as_ref()
                .and_then(|row| row.get("parent_id"))
                .and_then(Value::as_str)
                == Some(author)
        });
        let admission = if allowed {
            admit_recipient(gw, recipient, entry, files).await
        } else {
            Ok(false)
        };
        if matches!(admission, Ok(true)) {
            if let Some(row) = resumed.filter(|row| row["parent_id"] == author) {
                tasks.push(crate::agents::follow_up(gw, author, &row).await?);
            }
            continue;
        }
        // A plain ping waits for the recipient's next turn, also behind a paused queue.
        let skipped = if required || task || resumed.is_some() {
            store.council_unavailable(id, recipient.into()).await
        } else {
            Ok(())
        };
        if let Some(row) = resumed {
            let failure = admission
                .as_ref()
                .err()
                .cloned()
                .unwrap_or_else(dispatch_refused);
            fail_resumed_recipient(gw, &row, &failure).await?;
        }
        admission?;
        skipped?;
        if task {
            return Err(dispatch_refused());
        }
    }
    Ok(tasks)
}

async fn prepare_recipient(
    gw: &Gateway,
    author: &str,
    author_row: Option<&Value>,
    recipient: &str,
    reply: bool,
) -> Result<(bool, Option<Value>), ApiError> {
    let store = &gw.services().store;
    let child = store.agent_get(recipient.into()).await?;
    let leader_active = child
        .as_ref()
        .and_then(|row| row.get("leader_id"))
        .and_then(Value::as_str)
        .is_some_and(|leader| gw.services().turns.parent_context(leader).is_some());
    let allowed = can_wake(
        author,
        author_row,
        recipient,
        child.as_ref(),
        leader_active,
        reply,
    );
    if !allowed
        || !child
            .as_ref()
            .and_then(|row| row.get("status"))
            .is_some_and(crate::agents::terminal)
    {
        return Ok((allowed, None));
    }
    let turns = store
        .session_get(recipient.into())
        .await?
        .map(|f| f.turn_count)
        .unwrap_or_default();
    let at = gw.ports().clock.wall_ms().min(i64::MAX as u64) as i64;
    let resumed = store.agent_resume(recipient.into(), turns, at).await?;
    Ok((resumed.is_some(), resumed))
}

async fn admit_recipient(
    gw: &Gateway,
    recipient: &str,
    entry: &Value,
    files: Option<&Value>,
) -> Result<bool, ApiError> {
    if let Some(files) = files {
        gw.services()
            .store
            .agent_patch(recipient.into(), json!({"files":files}))
            .await?;
    }
    crate::agents::start_council_turn(gw, recipient, entry).await
}

async fn fail_resumed_recipient(
    gw: &Gateway,
    row: &Value,
    failure: &ApiError,
) -> Result<(), ApiError> {
    crate::agents::fail_dispatch(gw, row, failure.message()).await?;
    if let Some(leader) = row.get("leader_id").and_then(Value::as_str) {
        crate::agents::advance_waiting(gw, leader).await?;
    }
    Ok(())
}

fn follow_up_refusal(row: &Value, leader_active: bool) -> Option<ApiError> {
    let label = row["id"].as_str().unwrap_or("child");
    let refusal = |message| error(409, "invalid-recipient", message);
    match row["status"].as_str() {
        Some("queued" | "running") => return None,
        Some("waiting") => {
            let after = row["after"]
                .as_array()
                .into_iter()
                .flatten()
                .filter_map(Value::as_str)
                .collect::<Vec<_>>()
                .join(", ");
            return Some(refusal(format!(
                "Subagent {label} waits for {after}. It starts by itself when they complete."
            )));
        }
        Some("blocked") => {
            return Some(refusal(format!(
                "Subagent {label} never started: a task in its after did not complete. Ping that task with a fix, and {label} starts when it completes. Or cancel it."
            )));
        }
        Some("cancelled") if !leader_active => return Some(refusal(
            "A cancelled subagent takes a follow-up task only during a running turn of its leader"
                .into(),
        )),
        _ => (),
    }
    (row["iterations_used"].as_i64() >= row["iteration_budget"].as_i64()).then(|| error(409, "budget-exceeded", "The subagent has no iterations left. Call council.extend(session_id, iterations) first."))
}

pub async fn publish(
    gw: &Gateway,
    sid: &str,
    opts: Map<String, Value>,
    wake: bool,
    source: &'static str,
) -> Result<Value, ApiError> {
    publish_future(gw, sid, opts, wake, source, None, false).await
}

pub(crate) async fn publish_task(
    gw: &Gateway,
    sid: &str,
    opts: Map<String, Value>,
) -> Result<Value, ApiError> {
    publish_future(gw, sid, opts, false, "host", None, true).await
}

/// Publish with the source of the active guest block, verified by the host.
pub async fn publish_from_host(
    gw: &Gateway,
    sid: &str,
    activation: &str,
    mut opts: Map<String, Value>,
    source_ref: Value,
) -> Result<Value, ApiError> {
    opts.insert("activation_id".into(), activation.into());
    publish_future(gw, sid, opts, false, "host", Some(source_ref), false).await
}

// Share one poll function with HTTP routes and host callbacks.
#[inline(never)]
fn publish_future<'a>(
    gw: &'a Gateway,
    sid: &'a str,
    opts: Map<String, Value>,
    wake: bool,
    source: &'static str,
    source_ref: Option<Value>,
    task: bool,
) -> ApiFuture<'a, Value> {
    Box::pin(publish_inner(gw, sid, opts, wake, source, source_ref, task))
}

async fn publish_inner(
    gw: &Gateway,
    sid: &str,
    mut opts: Map<String, Value>,
    wake: bool,
    source: &'static str,
    source_ref: Option<Value>,
    task: bool,
) -> Result<Value, ApiError> {
    const WAKE: &[&str] = &[
        "content",
        "group_id",
        "idempotency_key",
        "thread_id",
        "title",
    ];
    const PUBLISH: &[&str] = &[
        "activation_id",
        "content",
        "files",
        "group_id",
        "idempotency_key",
        "ping",
        "reply_required",
        "reply_to",
        "thread_id",
        "title",
    ];
    if !wake && (opts.contains_key("thread_id") || opts.contains_key("reply_to")) {
        opts.remove("title");
    }
    fields(&opts, if wake { WAKE } else { PUBLISH })?;
    let content = opts
        .get("content")
        .ok_or_else(|| field_error(&[], "request", "required [\"content\"]"))?;
    let content = nonempty(content, "content")?;
    let title = opts
        .get("title")
        .map(|v| nonempty(v, "title"))
        .transpose()?;
    let key = opts
        .get("idempotency_key")
        .map(|v| nonempty(v, "idempotency_key"))
        .transpose()?;
    let activation = if wake {
        Some("council-self-wake")
    } else {
        opts.get("activation_id")
            .filter(|v| !v.is_null())
            .map(|v| nonempty(v, "activation_id"))
            .transpose()?
    };
    let explicit_thread = bound(&opts, "thread_id", 1, i64::MAX)?;
    let reply_to = bound(&opts, "reply_to", 1, i64::MAX)?;
    let required = opts
        .get("reply_required")
        .map(|v| {
            v.as_bool()
                .ok_or_else(|| field_error(&[], "reply_required", "type \"boolean\""))
        })
        .transpose()?
        .unwrap_or(false);
    let mut targets = Vec::new();
    let all = opts.get("ping").is_some_and(|v| v == "all");
    if wake {
        targets.push(sid.to_string());
    } else if let Some(ping) = opts.get("ping").and_then(Value::as_object) {
        targets = path_targets(gw, sid, ping, opts.get("group_id")).await?;
    } else if let Some(ping) = opts.get("ping").filter(|_| !all) {
        for id in ping
            .as_array()
            .ok_or_else(|| field_error(&[], "ping", "oneOf"))?
        {
            targets.push(crate::agents::resolve(gw, sid, nonempty(id, "ping")?).await?);
        }
    }
    if all && required {
        const ALL: &str = "ping=\"all\" cannot require a reply. Name the sessions that must answer: ping=[session_id, ...].";
        return Err(invalid(ALL).public(ALL));
    }
    let gid = group(gw, sid, opts.get("group_id").and_then(Value::as_str)).await?;
    // Mask with the author's vault before anything is stored or shown to a recipient.
    let content = gw.secrets_mask(sid, content, Origin::Tool).await?;
    let content = safe_text(&content, 65_536)?;
    let mut thread = explicit_thread;
    if let Some(id) = reply_to {
        let request = gw
            .services()
            .store
            .council_get(id)
            .await?
            .filter(|e| e["group_id"] == gid);
        let from = request
            .as_ref()
            .and_then(|e| e["author_session_id"].as_str())
            .unwrap_or_default();
        thread = request.as_ref().and_then(|e| e["thread_id"].as_i64());
        if request.as_ref().is_none_or(|e| {
            !e["reply_to"].is_null()
                || !e["ping"]
                    .as_array()
                    .is_some_and(|ids| ids.iter().any(|id| id == sid))
        }) || required
            || explicit_thread.is_some_and(|id| Some(id) != thread)
            || (opts.contains_key("ping") && (all || targets != [from]))
        {
            let hint = thread
                .map(|n| {
                    format!(". To add to thread {n}, publish with thread_id={n} and no reply_to")
                })
                .unwrap_or_default();
            return Err(error(
                400,
                "invalid-reply",
                format!("Reply must answer a request addressed to this session{hint}"),
            ));
        }
        targets = vec![from.into()];
    }
    let title = match title.filter(|_| thread.is_none()) {
        Some(text) => Some(gw.secrets_mask(sid, text.trim(), Origin::Tool).await?),
        None => None,
    };
    let title = title.as_deref().map(|t| safe_text(t, 256)).transpose()?;
    if title.is_some_and(|text| text.contains(['\r', '\n', '\t'])) {
        return Err(invalid("title must be a single line without tabs"));
    }
    targets.sort_unstable();
    targets.dedup();
    let key = match key {
        Some(key) => safe_text(key, 256)?.into(),
        None => call_id(gw)?,
    };
    let selector = if all { json!("all") } else { json!(targets) };
    let fingerprint = sha256_hex(
        canonical_json_str(&json!([
            gid, activation, content, thread, title, selector, required, reply_to
        ]))
        .as_bytes(),
    );
    let store = &gw.services().store;
    if let Some(record) = store.council_replay(sid.into(), key.clone()).await? {
        let entry = replay(record, &fingerprint)?;
        return if task {
            Err(dispatch_refused())
        } else {
            Ok(entry)
        };
    }
    let members = members(gw, &gid).await?;
    if !wake
        && !members
            .iter()
            .any(|(m, _)| m.session_id == sid && Some(m.activation_id.as_str()) == activation)
    {
        return Err(error(
            409,
            "inactive-session",
            "Council author is not in this active execution",
        ));
    }
    if all {
        targets = everyone(gw, sid, &members).await?;
    }
    if required && targets.is_empty() {
        return Err(invalid("reply_required needs at least one ping recipient"));
    }
    if targets.len() > 256 {
        return Err(error(
            409,
            "invalid-recipient",
            "Too many Council ping recipients",
        ));
    }
    let infer_reply =
        thread.is_some() && reply_to.is_none() && !required && targets.is_empty() && !all;
    let mut recipients = Vec::with_capacity(targets.len());
    for session_id in targets {
        if !wake && session_id == sid {
            return Err(error(
                409,
                "invalid-recipient",
                "A ping cannot name its own session. Ping another session in this group.",
            ));
        }
        let member = members.iter().find(|(row, _)| row.session_id == session_id);
        let active = if member.is_some() {
            true
        } else {
            let facts = store.session_get(session_id.clone()).await?.ok_or_else(|| error(409, "invalid-recipient", format!("Ping recipient {session_id} is not a known session. Use council.members() to get the session ids of this group.")))?;
            let target = session_group(gw, &facts).await?;
            if target.as_deref() != Some(&gid) {
                let target = target.as_deref().unwrap_or("none");
                return Err(error(
                    409,
                    "invalid-recipient",
                    format!(
                        "Ping recipient {session_id} is in Council group {target}, not in this group {gid}. Move it into the project or session group of this session, then ping it again. To read its history without an answer, use read_session(id)."
                    ),
                ));
            }
            if reply_to.is_none()
                && let Some(row) = store.agent_get(session_id.clone()).await?
                && (row["parent_id"] == sid || row["leader_id"] == sid)
            {
                let leader_active = row["leader_id"]
                    .as_str()
                    .is_some_and(|leader| gw.services().turns.parent_context(leader).is_some());
                if let Some(refusal) = follow_up_refusal(&row, leader_active) {
                    return Err(refusal);
                }
            }
            false
        };
        recipients.push(Recipient { session_id, active });
    }
    let host = &gw.services().council;
    if let Some(files) = opts.get("files") {
        crate::agents::valid_files(files)?;
        let [recipient] = recipients.as_slice() else {
            return Err(invalid(
                "files needs exactly one recipient: an idle subagent of this session, in ping or as the author of the reply_to entry",
            ));
        };
        let child = store
            .agent_get(recipient.session_id.clone())
            .await?
            .filter(|r| r["parent_id"] == sid);
        let Some(child) = child else {
            return Err(invalid(
                "files needs exactly one recipient: an idle subagent of this session, in ping or as the author of the reply_to entry",
            ));
        };
        if recipient.active
            || matches!(
                child.get("status").and_then(Value::as_str),
                Some("queued" | "running")
            )
        {
            return Err(invalid(
                "The subagent still runs. Give it more files with council.grant.",
            ));
        }
        host.check_files(sid, Some(&recipient.session_id), Some(files))
            .await?;
    }
    host.before_publish(sid, &recipients, opts.get("files"))
        .await?;
    root(gw, &gid, thread).await?;
    let title = if thread.is_none() {
        Some(
            title
                .unwrap_or_else(|| {
                    clip(
                        content
                            .lines()
                            .map(str::trim)
                            .find(|line| !line.is_empty())
                            .unwrap_or(content),
                        256,
                    )
                })
                .to_string(),
        )
    } else {
        None
    };
    let record = store
        .council_insert(Publication {
            group_id: gid,
            author_session_id: sid.into(),
            activation_id: activation.unwrap_or_default().into(),
            source,
            source_ref: if wake {
                None
            } else {
                source_ref
                    .or_else(|| {
                        activation.and_then(|id| gw.services().turns.council_source(sid, id))
                    })
                    .or_else(|| host.source(sid))
            },
            thread_id: thread,
            reply_required: required,
            reply_to,
            title,
            content: content.into(),
            created_at: gw.ports().clock.wall_ms(),
            idempotency_key: key,
            fingerprint: fingerprint.clone(),
            recipients,
            infer_reply,
        })
        .await?;
    let inserted = record.inserted;
    let mut entry = replay(record, &fingerprint)?;
    let mut tasks = Vec::new();
    if inserted {
        gw.team().published(&entry);
        host.inserted(&entry).await?;
        tasks = dispatched(gw, &entry, opts.get("files"), task).await?;
    } else if task {
        return Err(dispatch_refused());
    }
    if inserted && required {
        entry = store
            .council_get(entry["entry_id"].as_i64().unwrap_or_default())
            .await?
            .unwrap_or(entry);
    }
    if !tasks.is_empty() {
        entry["tasks"] = tasks.into();
    }
    Ok(entry)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn idle_wake_respects_managed_team_and_budget() {
        let mut child = json!({"status":"completed","parent_id":"leader","leader_id":"leader","team_id":"first","iterations_used":1,"iteration_budget":3});
        assert!(can_wake("leader", None, "child", Some(&child), true, false));
        assert!(!can_wake("peer", None, "child", Some(&child), false, false));
        assert!(can_wake(
            "child",
            Some(&child),
            "leader",
            None,
            false,
            false
        ));
        child["iteration_budget"] = 1.into();
        assert!(!can_wake(
            "leader",
            None,
            "child",
            Some(&child),
            true,
            false
        ));
        assert_eq!(
            follow_up_refusal(&child, true).unwrap().envelope()["error"]["type"],
            "budget-exceeded"
        );
        child["iteration_budget"] = 3.into();
        child["status"] = "cancelled".into();
        assert!(!can_wake("leader", None, "child", Some(&child), true, true));
        assert!(!can_wake(
            "leader",
            None,
            "child",
            Some(&child),
            false,
            false
        ));
        assert!(can_wake("leader", None, "child", Some(&child), true, false));
    }
}
