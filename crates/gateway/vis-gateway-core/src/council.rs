//! Council entries are stored before they can wake or notify a session.

pub mod artifact;

use crate::{
    ApiError, Gateway, agents::is_own, secrets::Origin, services::ApiFuture, store::SessionFacts,
    views::Sent,
};
use serde::{Deserialize, Serialize, de::DeserializeOwned};
use serde_json::{Map, Value};
use vis_codec::{etag::sha256_hex, wire::canonical_json_str};
use vis_contract::{
    agents::{Agent, AgentStatus},
    council::{
        CouncilBinding, CouncilEntry, CouncilEntryPage, CouncilMember, CouncilMemberState,
        CouncilOrigin, CouncilReplay, CouncilSource, CouncilTask, CouncilThreadPage,
        NewCouncilEntry,
    },
};

/// A session with a turn that can read pings now.
#[derive(Clone, Debug)]
pub struct Member {
    pub session_id: String,
    pub activation_id: String,
    pub state: CouncilMemberState,
}

/// The sessions that a message pings.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Ping {
    /// `"all"`: each active session of the Space.
    All,
    Sessions(Vec<String>),
}

/// What a message is for.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Purpose {
    #[default]
    Talk,
    /// The session wakes itself. It needs no active turn.
    Wake,
    /// The host starts a child with it. A child that does not start is an error.
    Task,
}

/// A message to publish.
#[derive(Clone, Debug)]
pub struct Message {
    pub purpose: Purpose,
    pub source: CouncilSource,
    /// The guest block that publishes it, when the host verified that block.
    pub source_ref: Option<CouncilOrigin>,
    pub activation_id: Option<String>,
    pub content: String,
    pub title: Option<String>,
    pub space_id: Option<String>,
    pub thread_id: Option<u64>,
    pub reply_to: Option<u64>,
    pub reply_required: bool,
    pub ping: Option<Ping>,
    pub idempotency_key: Option<String>,
}

impl Message {
    /// A message of the host for the turn `activation_id`.
    #[must_use]
    pub const fn new(content: String, activation_id: Option<String>) -> Self {
        Self {
            purpose: Purpose::Talk,
            source: CouncilSource::Host,
            source_ref: None,
            activation_id,
            content,
            title: None,
            space_id: None,
            thread_id: None,
            reply_to: None,
            reply_required: false,
            ping: None,
            idempotency_key: None,
        }
    }

    /// Read the fields that a client or a guest sent.
    ///
    /// # Errors
    /// Names the first field that breaks the contract.
    pub fn read(opts: Map<String, Value>, purpose: Purpose) -> Result<Self, ApiError> {
        const WAKE: &[&str] = &[
            "content",
            "space_id",
            "idempotency_key",
            "thread_id",
            "title",
        ];
        const PUBLISH: &[&str] = &[
            "activation_id",
            "content",
            "space_id",
            "idempotency_key",
            "ping",
            "reply_required",
            "reply_to",
            "thread_id",
            "title",
        ];
        let is_wake = purpose == Purpose::Wake;
        let mut sent: SentMessage = sent(opts, if is_wake { WAKE } else { PUBLISH })?;
        // An answer has the title of its thread.
        if !is_wake && !(sent.thread_id.is_absent() && sent.reply_to.is_absent()) {
            sent.title = Sent::Absent;
        }
        let space_id = text(sent.space_id, "space_id")?;
        let content = text(sent.content, "content")?
            .ok_or_else(|| field_error(&[], "request", "required [\"content\"]"))?;
        let title = text(sent.title, "title")?;
        let idempotency_key = text(sent.idempotency_key, "idempotency_key")?;
        let activation_id = match sent.activation_id {
            _ if is_wake => Some("council-self-wake".into()),
            Sent::Null => None,
            id @ (Sent::Absent | Sent::Wrong | Sent::Value(_)) => text(id, "activation_id")?,
        };
        Ok(Self {
            purpose,
            title,
            idempotency_key,
            space_id,
            thread_id: whole(&sent.thread_id, "thread_id", 1, u64::MAX)?,
            reply_to: whole(&sent.reply_to, "reply_to", 1, u64::MAX)?,
            reply_required: match sent.reply_required {
                Sent::Absent => false,
                Sent::Value(is_required) => is_required,
                Sent::Null | Sent::Wrong => {
                    return Err(field_error(&[], "reply_required", "type \"boolean\""));
                }
            },
            ping: sent.ping.read()?,
            ..Self::new(content, activation_id)
        })
    }
}

/// The fields of a message as its author sent them.
#[derive(Default, Deserialize)]
#[serde(default)]
struct SentMessage {
    activation_id: Sent<String>,
    content: Sent<String>,
    space_id: Sent<String>,
    idempotency_key: Sent<String>,
    ping: Sent<SentPing>,
    reply_required: Sent<bool>,
    reply_to: Sent<i64>,
    thread_id: Sent<i64>,
    title: Sent<String>,
}

#[derive(Deserialize)]
#[serde(untagged)]
enum SentPing {
    Word(String),
    Sessions(Vec<Sent<String>>),
}

impl Sent<SentPing> {
    fn read(self) -> Result<Option<Ping>, ApiError> {
        match self {
            Self::Absent => Ok(None),
            Self::Value(SentPing::Word(word)) if word == "all" => Ok(Some(Ping::All)),
            Self::Value(SentPing::Sessions(ids)) => {
                let ids = ids
                    .into_iter()
                    .filter_map(|id| text(id, "ping").transpose());
                Ok(Some(Ping::Sessions(ids.collect::<Result<_, _>>()?)))
            }
            Self::Value(SentPing::Word(_)) | Self::Null | Self::Wrong => {
                Err(field_error(&[], "ping", "oneOf"))
            }
        }
    }
}

/// What a caller asks of a Council log, as it sent it.
#[derive(Debug, Default, Deserialize)]
#[serde(default)]
pub(crate) struct ReadRequest {
    pub space_id: Sent<String>,
    pub entry_id: Sent<i64>,
    pub thread_id: Sent<i64>,
    pub after: Sent<i64>,
    pub limit: Sent<i64>,
}

/// The parts of a Council log that a caller can read.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum ReadKind {
    Entry,
    Entries,
    Members,
    Threads,
}

/// The answer to a read of a Council log.
#[derive(Debug, Serialize)]
#[serde(untagged)]
pub enum ReadAnswer {
    Entry(Box<CouncilEntry>),
    Entries(CouncilEntryPage),
    Members(Vec<CouncilMember>),
    Threads(CouncilThreadPage),
}

/// Read a part of the log of one Space. The caller has the fields of `kind` only.
pub(crate) async fn read(
    gw: &Gateway,
    sid: &str,
    kind: ReadKind,
    request: ReadRequest,
) -> Result<ReadAnswer, ApiError> {
    let asked = text(request.space_id, "space_id")?;
    let entry = whole(&request.entry_id, "entry_id", 1, u64::MAX)?;
    let thread = whole(&request.thread_id, "thread_id", 1, u64::MAX)?;
    let after = whole(&request.after, "after", 0, u64::MAX)?.unwrap_or_default();
    let limit = whole(&request.limit, "limit", 1, 50)?.unwrap_or(50);
    if kind == ReadKind::Threads && thread.is_some() {
        return Err(invalid("threads does not accept thread_id"));
    }
    let gid = space(gw, sid, asked.as_deref(), entry.or(thread)).await?;
    Ok(match kind {
        ReadKind::Entry => {
            let id = entry.ok_or_else(|| invalid("Missing entry_id"))?;
            ReadAnswer::Entry(Box::new(get(gw, &gid, id).await?))
        }
        ReadKind::Entries => ReadAnswer::Entries(entries(gw, gid, thread, after, limit).await?),
        ReadKind::Members => ReadAnswer::Members(member_rows(gw, &gid).await?),
        ReadKind::Threads => ReadAnswer::Threads(threads(gw, gid, after, limit).await?),
    })
}

/// The place of the cursor `after` in the requests of `session`. A cursor of an earlier gateway starts again.
pub(crate) fn position(epoch: &str, session: &str, after: &Sent<String>) -> Result<i64, ApiError> {
    if after.is_empty() {
        return Ok(0);
    }
    if let Some(text) = after.value() {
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

/// The fields of a request that can have the fields `names`.
pub(crate) fn sent<T: DeserializeOwned>(
    opts: Map<String, Value>,
    names: &[&str],
) -> Result<T, ApiError> {
    if opts.keys().any(|name| !names.contains(&name.as_str())) {
        return Err(unknown_field(names));
    }
    T::deserialize(opts).map_err(|_| invalid("Expected a Council JSON object"))
}

pub(crate) fn unknown_field(names: &[&str]) -> ApiError {
    field_error(names, "request", "additionalProperties")
}

pub(crate) fn text(field: Sent<String>, name: &str) -> Result<Option<String>, ApiError> {
    match field {
        Sent::Absent => Ok(None),
        Sent::Null | Sent::Wrong => Err(field_error(&[], name, "type \"string\"")),
        Sent::Value(text) if text.is_empty() => Err(field_error(&[], name, "minLength 1")),
        Sent::Value(text) => Ok(Some(text)),
    }
}

fn whole(field: &Sent<i64>, name: &str, min: u64, max: u64) -> Result<Option<u64>, ApiError> {
    let value = match field {
        Sent::Absent => return Ok(None),
        Sent::Null | Sent::Wrong => return Err(field_error(&[], name, "type \"integer\"")),
        Sent::Value(value) => u64::try_from(*value).ok(),
    };
    let value = value
        .filter(|value| *value >= min)
        .ok_or_else(|| field_error(&[], name, &format!("minimum {min}")))?;
    if value > max {
        return Err(field_error(&[], name, &format!("maximum {max}")));
    }
    Ok(Some(value))
}

fn local_space(id: &str) -> Option<String> {
    vis_codec::id::SharedSpaceId::parse(id)
        .is_none()
        .then(|| id.to_owned())
}

/// The private log of a session and its subagents. No Space member can read it.
fn team_scope(leader: &str) -> String {
    format!("session:{leader}")
}

/// The Council logs that a session can use.
#[derive(Debug)]
pub struct Scopes {
    /// A subagent has no Space: its log is the one of its leader.
    pub spaces: Vec<String>,
    pub team: String,
    pub is_child: bool,
    /// Old logs of the project and the root. They take no new entries.
    legacy: Vec<String>,
}

impl Scopes {
    fn writes(&self, gid: &str) -> bool {
        self.team == gid || self.spaces.iter().any(|id| id == gid)
    }

    fn reads(&self, gid: &str) -> bool {
        self.writes(gid) || self.legacy.iter().any(|id| id == gid)
    }

    pub fn active(&self) -> Vec<String> {
        let mut out = self.spaces.clone();
        out.push(self.team.clone());
        out
    }
}

async fn scopes_of(gw: &Gateway, facts: &SessionFacts) -> Result<Scopes, ApiError> {
    let session = &facts.session;
    let store = &gw.services().store;
    if let Some(row) = store.agent_get(session.id.clone()).await? {
        return Ok(Scopes {
            spaces: Vec::new(),
            team: team_scope(row.leader_id.as_str()),
            is_child: true,
            legacy: Vec::new(),
        });
    }
    let mut legacy: Vec<String> = session.project_id.iter().cloned().collect();
    if let Some(root) = facts.root.as_ref().filter(|r| !r.is_empty()) {
        let key = canonical_json_str(&(session.owner_id.as_deref().unwrap_or("local"), root));
        legacy.push(format!("workspace:{}", sha256_hex(key.as_bytes())));
    }
    let local = |ids: Vec<String>| ids.iter().filter_map(|id| local_space(id)).collect();
    Ok(Scopes {
        spaces: local(session.space_ids.clone()),
        team: team_scope(&session.id),
        is_child: false,
        legacy: local(legacy),
    })
}

pub async fn scopes(gw: &Gateway, sid: &str) -> Result<Scopes, ApiError> {
    let facts = gw
        .services()
        .store
        .session_get(sid.into())
        .await?
        .ok_or_else(|| error(404, "space-not-found", "Council requires a saved session"))?;
    scopes_of(gw, &facts).await
}

fn unavailable() -> ApiError {
    error(
        404,
        "space-not-found",
        "This Space is not available to the session",
    )
}

/// The one Space of the session. Vis never guesses between several.
async fn only_space(gw: &Gateway, scopes: &Scopes) -> Result<String, ApiError> {
    if scopes.is_child {
        return Ok(scopes.team.clone());
    }
    match scopes.spaces.as_slice() {
        [] => Err(error(
            409,
            "no-space",
            "This session is in no Space, so it has no Council. Add it to a Space first. Subagents work without one.",
        )),
        [id] => Ok(id.clone()),
        many => {
            let mut names = Vec::with_capacity(many.len());
            for id in many {
                let space = gw.services().store.space_get(id.clone()).await?;
                names.push(format!(
                    "{} ({id})",
                    space.map(|g| g.name).unwrap_or_default()
                ));
            }
            Err(error(
                409,
                "space-required",
                format!(
                    "This session is in several Spaces. Pass space_id with one of: {}.",
                    names.join(", ")
                ),
            ))
        }
    }
}

/// The log to read: the named one, the one of the entry, or the only Space.
pub async fn space(
    gw: &Gateway,
    sid: &str,
    requested: Option<&str>,
    entry: Option<u64>,
) -> Result<String, ApiError> {
    let scopes = scopes(gw, sid).await?;
    if let Some(gid) = requested {
        return scopes
            .reads(gid)
            .then(|| gid.to_owned())
            .ok_or_else(unavailable);
    }
    if let Some(gid) = entry_space(gw, entry).await?
        && scopes.reads(&gid)
    {
        return Ok(gid);
    }
    only_space(gw, &scopes).await
}

async fn entry_space(gw: &Gateway, entry: Option<u64>) -> Result<Option<String>, ApiError> {
    let Some(id) = entry else { return Ok(None) };
    let entry = gw.services().store.council_get(id).await?;
    Ok(entry.and_then(|entry| entry.space_id))
}

/// The log of a new entry. A thread keeps its log. A message only to own
/// subagents goes to the team log.
async fn publish_space(
    gw: &Gateway,
    sid: &str,
    requested: Option<&str>,
    entry: Option<u64>,
    targets: &[String],
) -> Result<String, ApiError> {
    let scopes = scopes(gw, sid).await?;
    let gid = entry_space(gw, entry)
        .await?
        .or_else(|| requested.map(str::to_owned));
    if let Some(gid) = gid {
        if requested.is_some_and(|id| id != gid) || !scopes.writes(&gid) {
            return Err(unavailable());
        }
        return Ok(gid);
    }
    let mut own = !targets.is_empty();
    for id in targets {
        let store = &gw.services().store;
        own = own
            && store
                .agent_get(id.clone())
                .await?
                .is_some_and(|row| is_own(&row, sid));
    }
    if own {
        return Ok(scopes.team);
    }
    only_space(gw, &scopes).await
}

pub fn snapshot(gw: &Gateway) -> Vec<Member> {
    let mut members = gw.services().turns.council_members();
    members.sort_unstable_by(|a, b| a.session_id.cmp(&b.session_id));
    members.dedup_by(|a, b| a.session_id == b.session_id);
    members
}

async fn members(gw: &Gateway, gid: &str) -> Result<Vec<(Member, SessionFacts)>, ApiError> {
    let mut out = Vec::new();
    for member in snapshot(gw) {
        if let Some(facts) = gw
            .services()
            .store
            .session_get(member.session_id.clone())
            .await?
            && scopes_of(gw, &facts).await?.writes(gid)
        {
            out.push((member, facts));
        }
    }
    Ok(out)
}

/// The active sessions of a log, as the clients and the guests see them.
pub async fn member_rows(gw: &Gateway, gid: &str) -> Result<Vec<CouncilMember>, ApiError> {
    let rows = members(gw, gid).await?.into_iter();
    Ok(rows
        .map(|(member, facts)| CouncilMember {
            session_id: member.session_id.into(),
            title: facts.session.title.unwrap_or_default(),
            state: member.state,
        })
        .collect())
}

/// The Spaces of a session and its active turn.
pub async fn binding(gw: &Gateway, sid: &str) -> Result<CouncilBinding, ApiError> {
    let member = snapshot(gw).into_iter().find(|m| m.session_id == sid);
    Ok(CouncilBinding {
        space_ids: scopes(gw, sid).await?.spaces,
        activation_id: member.map(|member| member.activation_id),
    })
}

async fn entry_in(gw: &Gateway, gid: &str, id: u64) -> Result<Option<CouncilEntry>, ApiError> {
    let entry = gw.services().store.council_get(id).await?;
    Ok(entry.filter(|entry| entry.space_id.as_deref() == Some(gid)))
}

pub async fn get(gw: &Gateway, gid: &str, id: u64) -> Result<CouncilEntry, ApiError> {
    entry_in(gw, gid, id).await?.ok_or_else(|| {
        error(
            404,
            "entry-not-found",
            "Council entry not found in this Space",
        )
    })
}

/// Check that `thread` names the root of a thread of this log.
async fn root(gw: &Gateway, gid: &str, thread: Option<u64>) -> Result<(), ApiError> {
    let Some(id) = thread else {
        return Ok(());
    };
    let entry = entry_in(gw, gid, id).await?.ok_or_else(|| {
        error(
            400,
            "invalid-thread",
            "Council thread must identify a root in this Space",
        )
    })?;
    let thread = entry.thread_id;
    if thread != id {
        return Err(error(
            400,
            "invalid-thread",
            format!(
                "Council entry_id={id} is a reply in thread_id={thread}. Use thread_id={thread} to read or continue this thread."
            ),
        ));
    }
    Ok(())
}

/// The entries of a log after an entry, oldest first.
pub async fn entries(
    gw: &Gateway,
    gid: String,
    thread: Option<u64>,
    after: u64,
    limit: u64,
) -> Result<CouncilEntryPage, ApiError> {
    root(gw, &gid, thread).await?;
    let store = &gw.services().store;
    let rows = store
        .council_page(gid, thread, after, limit.saturating_add(1))
        .await?;
    let (entries, after, has_more) = bounded(rows, after, limit, |entry| entry.entry_id);
    Ok(CouncilEntryPage {
        entries,
        after,
        has_more,
    })
}

/// The roots of the threads of a log after a thread, oldest first.
pub async fn threads(
    gw: &Gateway,
    gid: String,
    after: u64,
    limit: u64,
) -> Result<CouncilThreadPage, ApiError> {
    let store = &gw.services().store;
    let rows = store
        .council_threads(gid, after, limit.saturating_add(1))
        .await?;
    let (entries, after, has_more) = bounded(rows, after, limit, |thread| thread.thread_id);
    Ok(CouncilThreadPage {
        entries,
        after,
        has_more,
    })
}

/// The rows that fit in one reply, the cursor after them, and whether more rows follow.
fn bounded<T: Serialize>(
    rows: Vec<T>,
    mut after: u64,
    limit: u64,
    cursor: impl Fn(&T) -> u64,
) -> (Vec<T>, u64, bool) {
    const MAX_BYTES: usize = 262_144;
    const FRAME: usize = r#"{"entries":[],"after":,"has_more":false}"#.len();
    let limit = usize::try_from(limit).unwrap_or(usize::MAX);
    let mut entries = Vec::new();
    let mut used: usize = 0;
    let total = rows.len();
    for row in rows.into_iter().take(limit) {
        let next = cursor(&row);
        let text = vis_codec::json::to_string(&row).map_or(MAX_BYTES, |text| text.len());
        let size = used
            .saturating_add(usize::from(!entries.is_empty()))
            .saturating_add(text);
        let frame = FRAME.saturating_add(next.to_string().len());
        if size.saturating_add(frame) > MAX_BYTES {
            break;
        }
        entries.push(row);
        used = size;
        after = next;
    }
    let has_more = entries.len() < total;
    (entries, after, has_more)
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
        let row = store.agent_get(member.session_id.clone()).await?;
        if row.is_none_or(|row| author.as_ref().is_some_and(|me| same_team(me, &row))) {
            out.push(member.session_id.clone());
        }
    }
    Ok(out)
}

/// The children that one leader started in one turn are a team.
fn same_team(one: &Agent, other: &Agent) -> bool {
    one.leader_id == other.leader_id && one.team_id == other.team_id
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

fn replay(record: CouncilReplay, fingerprint: &str) -> Result<CouncilEntry, ApiError> {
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

fn resumable(row: &Agent, leader_active: bool) -> bool {
    match row.status {
        AgentStatus::Waiting | AgentStatus::Blocked => false,
        AgentStatus::Cancelled => leader_active,
        AgentStatus::Queued
        | AgentStatus::Running
        | AgentStatus::Completed
        | AgentStatus::Failed => true,
    }
}

fn can_wake(
    author: &str,
    author_row: Option<&Agent>,
    target: &str,
    target_row: Option<&Agent>,
    leader_active: bool,
    reply: bool,
) -> bool {
    let is_cancelled = |row: &Agent| row.status == AgentStatus::Cancelled;
    if reply && target_row.is_some_and(is_cancelled) {
        return false;
    }
    let ready = target_row.filter(|row| resumable(row, leader_active));
    let Some(from) = author_row else {
        return match target_row {
            None => author != target,
            Some(_) => ready.is_some_and(|row| row.leader_id.as_str() == author),
        };
    };
    if ready.is_some_and(|row| row.leader_id.as_str() == author) {
        return true;
    }
    let to_own_leader = is_own(from, target) && (target_row.is_none() || ready.is_some());
    let to_own_team = resumable(from, false) && ready.is_some_and(|to| same_team(from, to));
    !is_cancelled(from) && (to_own_leader || to_own_team)
}

fn dispatch_refused() -> ApiError {
    error(
        409,
        "inactive-session",
        "Council could not start a child turn. Run the task again.",
    )
}

/// Start the pinged sessions without a turn. Gives a Task for each own child that continues.
async fn dispatched(
    gw: &Gateway,
    entry: &CouncilEntry,
    task: bool,
) -> Result<Vec<CouncilTask>, ApiError> {
    let snapshot = snapshot(gw);
    let mut tasks = Vec::new();
    let store = &gw.services().store;
    let required = entry.reply_required == Some(true);
    let author = entry.author_session_id.as_str();
    let author_row = store.agent_get(author.into()).await?;
    for recipient in &entry.ping {
        if snapshot.iter().any(|m| m.session_id == *recipient) {
            continue;
        }
        let reply = entry.reply_to.is_some();
        let (allowed, resumed) =
            prepare_recipient(gw, author, author_row.as_ref(), recipient, reply).await?;
        let admission = if allowed {
            crate::agents::start_council_turn(gw, recipient, entry).await
        } else {
            Ok(false)
        };
        if matches!(admission, Ok(true)) {
            if let Some(row) = resumed.filter(|row| row.parent_id.as_str() == author) {
                tasks.push(crate::agents::follow_up(gw, author, &row).await?.into());
            }
            continue;
        }
        // A plain ping waits for the recipient's next turn, also behind a paused queue.
        let skipped = if required || task || resumed.is_some() {
            store
                .council_unavailable(entry.entry_id, recipient.clone())
                .await
        } else {
            Ok(())
        };
        if let Some(row) = resumed {
            let failure = admission
                .as_ref()
                .err()
                .cloned()
                .unwrap_or_else(dispatch_refused);
            crate::agents::fail_dispatch(gw, &row, failure.message()).await?;
            crate::agents::advance_waiting(gw, row.leader_id.as_str()).await?;
        }
        admission?;
        skipped?;
        if task {
            return Err(dispatch_refused());
        }
    }
    Ok(tasks)
}

fn is_leader_active(gw: &Gateway, row: &Agent) -> bool {
    let turns = &gw.services().turns;
    turns.parent_context(row.leader_id.as_str()).is_some()
}

async fn prepare_recipient(
    gw: &Gateway,
    author: &str,
    author_row: Option<&Agent>,
    recipient: &str,
    reply: bool,
) -> Result<(bool, Option<Agent>), ApiError> {
    let store = &gw.services().store;
    let child = store.agent_get(recipient.into()).await?;
    let child = child.as_ref();
    let leader_active = child.is_some_and(|row| is_leader_active(gw, row));
    let allowed = can_wake(author, author_row, recipient, child, leader_active, reply);
    if !allowed || !child.is_some_and(|row| row.status.is_terminal()) {
        return Ok((allowed, None));
    }
    let facts = store.session_get(recipient.into()).await?;
    let turns = facts.and_then(|facts| u64::try_from(facts.turn_count).ok());
    let at = gw.ports().clock.wall_ms();
    let resumed = store
        .agent_resume(recipient.into(), turns.unwrap_or_default(), at)
        .await?;
    Ok((resumed.is_some(), resumed))
}

/// Why this child takes no follow-up task now.
fn follow_up_refusal(row: &Agent, leader_active: bool) -> Option<ApiError> {
    let label = row.id.map_or_else(|| "child".into(), |id| id.to_string());
    let message = match row.status {
        AgentStatus::Waiting => {
            let after = row.after.iter().flatten().map(ToString::to_string);
            let after = after.collect::<Vec<_>>().join(", ");
            format!("Subagent {label} waits for {after}. It starts by itself when they complete.")
        }
        AgentStatus::Blocked => format!(
            "Subagent {label} never started: a task in its after did not complete. Run its task again with council.run."
        ),
        AgentStatus::Cancelled if !leader_active => {
            "A cancelled subagent takes a follow-up task only during a running turn of its leader"
                .into()
        }
        AgentStatus::Queued
        | AgentStatus::Running
        | AgentStatus::Completed
        | AgentStatus::Failed
        | AgentStatus::Cancelled => return None,
    };
    Some(error(409, "invalid-recipient", message))
}

/// The thread and the author of the request that a reply answers.
async fn answered(
    gw: &Gateway,
    sid: &str,
    gid: &str,
    message: &Message,
    targets: &[String],
) -> Result<Option<(u64, String)>, ApiError> {
    let Some(id) = message.reply_to else {
        return Ok(None);
    };
    let request = entry_in(gw, gid, id).await?;
    let thread = request.as_ref().map(|request| request.thread_id);
    let open = request.filter(|request| {
        let from = request.author_session_id.as_str();
        let answers_author = match &message.ping {
            None => true,
            Some(Ping::All) => false,
            Some(Ping::Sessions(_)) => targets == [from],
        };
        request.reply_to.is_none()
            && request.ping.iter().any(|id| id == sid)
            && !message.reply_required
            && message.thread_id.is_none_or(|id| Some(id) == thread)
            && answers_author
    });
    let Some(request) = open else {
        let hint = thread
            .map(|n| format!(". To add to thread {n}, publish with thread_id={n} and no reply_to"))
            .unwrap_or_default();
        return Err(error(
            400,
            "invalid-reply",
            format!("Reply must answer a request addressed to this session{hint}"),
        ));
    };
    Ok(Some((
        request.thread_id,
        request.author_session_id.to_string(),
    )))
}

/// Check that the author can ping this session in this log.
async fn check_recipient(
    gw: &Gateway,
    sid: &str,
    gid: &str,
    message: &Message,
    recipient: &str,
) -> Result<(), ApiError> {
    let store = &gw.services().store;
    let refusal = |message: String| error(409, "invalid-recipient", message);
    let facts = store
        .session_get(recipient.into())
        .await?
        .ok_or_else(|| refusal(format!("Ping recipient {recipient} is not a known session. Use council.members() to get the session ids of this Space.")))?;
    let child = store.agent_get(recipient.into()).await?;
    if !scopes_of(gw, &facts).await?.writes(gid) {
        return Err(refusal(format!(
            "Ping recipient {recipient} is not in this Space ({gid}). Add it to the Space, then ping it again. To read its history without an answer, use read_session(id)."
        )));
    }
    child
        .filter(|row| message.reply_to.is_none() && is_own(row, sid))
        .and_then(|row| follow_up_refusal(&row, is_leader_active(gw, &row)))
        .map_or(Ok(()), Err)
}

/// The title of a new thread without one: the first line of its text.
fn first_title(content: &str) -> &str {
    let mut lines = content.lines().map(str::trim);
    clip(lines.find(|line| !line.is_empty()).unwrap_or(content), 256)
}

/// The pinged sessions in the fingerprint of a message.
#[derive(Serialize)]
#[serde(untagged)]
enum Selector<'a> {
    All(&'static str),
    Named(&'a [String]),
}

/// Store a message, then start the pinged sessions that have no turn.
// Share one poll function with HTTP routes and host callbacks.
#[inline(never)]
pub fn publish<'a>(gw: &'a Gateway, sid: &'a str, message: Message) -> ApiFuture<'a, CouncilEntry> {
    Box::pin(publish_inner(gw, sid, message))
}

// Share one poll function with HTTP routes and host callbacks.
async fn publish_inner(
    gw: &Gateway,
    sid: &str,
    mut message: Message,
) -> Result<CouncilEntry, ApiError> {
    let store = &gw.services().store;
    let is_wake = message.purpose == Purpose::Wake;
    let is_task = message.purpose == Purpose::Task;
    let all = message.ping == Some(Ping::All);
    let required = message.reply_required;
    let mut targets = Vec::new();
    if is_wake {
        targets.push(sid.to_owned());
    } else if let Some(Ping::Sessions(ids)) = &message.ping {
        for id in ids {
            targets.push(crate::agents::resolve(gw, sid, id).await?);
        }
    }
    if all && required {
        const ALL: &str = "ping=\"all\" cannot require a reply. Name the sessions that must answer: ping=[session_id, ...].";
        return Err(invalid(ALL).public(ALL));
    }
    let named = message.reply_to.or(message.thread_id);
    let gid = publish_space(gw, sid, message.space_id.as_deref(), named, &targets).await?;
    // Mask with the author's vault before anything is stored or shown to a recipient.
    let content = gw.secrets_mask(sid, &message.content, Origin::Tool).await?;
    let content = safe_text(&content, 65_536)?;
    let mut thread = message.thread_id;
    if let Some((id, author)) = answered(gw, sid, &gid, &message, &targets).await? {
        thread = Some(id);
        targets = vec![author];
    }
    let title = match message.title.take().filter(|_| thread.is_none()) {
        Some(text) => Some(gw.secrets_mask(sid, text.trim(), Origin::Tool).await?),
        None => None,
    };
    let title = title.as_deref().map(|t| safe_text(t, 256)).transpose()?;
    if title.is_some_and(|text| text.contains(['\r', '\n', '\t'])) {
        return Err(invalid("title must be a single line without tabs"));
    }
    targets.sort_unstable();
    targets.dedup();
    let key = match message.idempotency_key.take() {
        Some(key) => safe_text(&key, 256)?.to_owned(),
        None => call_id(gw)?,
    };
    let activation = message.activation_id.as_deref();
    let reply_to = message.reply_to;
    let selector = if all {
        Selector::All("all")
    } else {
        Selector::Named(&targets)
    };
    let fingerprint = sha256_hex(
        canonical_json_str(&(
            &gid, activation, content, &thread, title, selector, required, reply_to,
        ))
        .as_bytes(),
    );
    if let Some(record) = store.council_replay(sid.into(), key.clone()).await? {
        let entry = replay(record, &fingerprint)?;
        return if is_task {
            Err(dispatch_refused())
        } else {
            Ok(entry)
        };
    }
    let members = members(gw, &gid).await?;
    if !is_wake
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
    for id in &targets {
        if !is_wake && id == sid {
            return Err(error(
                409,
                "invalid-recipient",
                "A ping cannot name its own session. Ping another session in this Space.",
            ));
        }
        if !members.iter().any(|(member, _)| member.session_id == *id) {
            check_recipient(gw, sid, &gid, &message, id).await?;
        }
    }
    root(gw, &gid, thread).await?;
    let title = thread
        .is_none()
        .then(|| title.unwrap_or_else(|| first_title(content)).to_owned());
    let turns = &gw.services().turns;
    let source_ref = if is_wake {
        None
    } else {
        let given = message.source_ref.take();
        given.or_else(|| activation.and_then(|id| turns.council_source(sid, id)))
    };
    let record = store
        .council_insert(
            NewCouncilEntry {
                space_id: gid,
                author_session_id: sid.into(),
                activation_id: activation.unwrap_or_default().into(),
                source: message.source,
                source_ref,
                thread_id: thread,
                reply_required: required,
                reply_to,
                title,
                content: content.into(),
                created_at: gw.ports().clock.wall_ms(),
                idempotency_key: key,
                fingerprint: fingerprint.clone(),
            },
            targets,
            infer_reply,
        )
        .await?;
    let inserted = record.inserted;
    let mut entry = replay(record, &fingerprint)?;
    if !inserted {
        return if is_task {
            Err(dispatch_refused())
        } else {
            Ok(entry)
        };
    }
    gw.team().published(&entry);
    let tasks = dispatched(gw, &entry, is_task).await?;
    if required {
        entry = store.council_get(entry.entry_id).await?.unwrap_or(entry);
    }
    entry.tasks = (!tasks.is_empty()).then_some(tasks);
    Ok(entry)
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_contract::ids::AgentRef;

    fn child(status: AgentStatus) -> Agent {
        let leader = || "leader".into();
        let mut row = Agent::new(
            "child".into(),
            leader(),
            leader(),
            "first".into(),
            "Check".into(),
            "check".into(),
            status,
        );
        row.iterations_used = 3;
        row
    }

    #[test]
    fn a_blocked_child_is_told_to_run_again() {
        let mut row = child(AgentStatus::Blocked);
        row.after = AgentRef::new(1).map(|id| vec![id]);
        let text = follow_up_refusal(&row, true).unwrap().message().to_owned();
        assert!(text.contains("council.run"), "{text}");
        assert!(
            !text.contains("starts when") && !text.contains("cancel"),
            "{text}"
        );
    }

    #[test]
    fn idle_wake_respects_the_managed_team() {
        let mut child = child(AgentStatus::Completed);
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
        assert!(follow_up_refusal(&child, true).is_none());
        child.status = AgentStatus::Cancelled;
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
