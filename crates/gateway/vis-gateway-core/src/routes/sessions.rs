mod alert;
mod create;
pub(super) mod snapshot;
mod usage;
mod view;
mod working_tree;

pub(crate) use usage::session_usage;
use view::open_session;
pub(super) use view::{SessionView, for_reader, soul};

use super::events::Notice;
use super::{common::*, extensions, models, projects, spaces, transcripts, views};
use crate::{
    ApiError, Gateway, Header, Method, Param, Params, QueryKey, Request, Response,
    services::{ApiFuture, PromptOptions},
    store::{ArchiveFilter, SessionFacts, SessionLookup, SessionPatch, Space},
};
use serde::Serialize;
use serde_json::Value;
use std::{
    borrow::Cow,
    collections::{BTreeMap, BTreeSet},
};
use vis_config::BuiltIn;
use vis_contract::{
    event::NoticeLevel,
    projects::ProjectOverview,
    runtime::RuntimeList,
    sessions::{
        AttachCursor, BlockRequest, SessionArchive, SessionArchiveRequest, SessionBlock,
        SessionEdit, SessionListSpaces, SessionMarkRead, SessionOrder, SessionRead, SessionSection,
        ShelfRest,
    },
};

pub(super) const ROUTES: super::Area = &[
    (Method::Get, "/v1/sessions", list),
    (Method::Get, "/v1/runtimes", runtimes),
    (Method::Get, "/v1/sessions/:sid/alert", alert::route),
    (Method::Post, "/v1/sessions/:sid/run", run_block),
    (Method::Get, "/v1/sessions/:sid/snapshot", snapshot::export),
    (
        Method::Post,
        "/v1/sessions/actions/import",
        snapshot::import,
    ),
    (Method::Post, "/v1/sessions", create::create),
    (Method::Get, "/v1/sessions/actions/search", search),
    (Method::Post, "/v1/sessions/actions/archive", bulk_archive),
    (Method::Get, "/v1/sessions/:sid/usage", usage::usage),
    (
        Method::Get,
        "/v1/sessions/:sid/forks",
        transcripts::fork_points,
    ),
    (Method::Post, "/v1/sessions/:sid/forks", transcripts::fork),
    (Method::Get, "/v1/sessions/:sid", get),
    (Method::Patch, "/v1/sessions/:sid", patch),
    (Method::Delete, "/v1/sessions/:sid", delete),
    (Method::Get, "/v1/sessions/:sid/context", context),
    (Method::Get, "/v1/sessions/:sid/prompt", prompt),
    (Method::Post, "/v1/sessions/:sid/release", release),
    (Method::Put, "/v1/sessions/:sid/read", read),
];

pub(crate) async fn lookup(g: &Gateway, id: &str) -> Result<Option<SessionFacts>, ApiError> {
    if !valid_uuid(id) {
        return Ok(None);
    }
    Ok(g.services()
        .store
        .session_get(id.to_ascii_lowercase())
        .await?)
}

/// An owner-only route cannot use a member's session as authority.
pub(super) async fn local_record(g: &Gateway, id: &str) -> Result<SessionFacts, ApiError> {
    // Council child sessions can have non-UUID IDs.
    let key = if valid_uuid(id) {
        id.to_ascii_lowercase()
    } else {
        id.to_owned()
    };
    g.services()
        .store
        .session_record(key)
        .await?
        .filter(|s| !s.is_member())
        .ok_or_else(|| not_found("session", id))
}

/// A session of another owner looks like a missing one.
pub(crate) async fn check_owner(
    g: &Gateway,
    params: Params<'_>,
    owner: &str,
) -> Result<(), ApiError> {
    let id = path_id(params, Param::Sid);
    let store = &g.services().store;
    // Only the owner of the row is read. The facts of a foreign session stay unread.
    let is_own = valid_uuid(&id)
        && store
            .session_is_owned(id.to_ascii_lowercase(), owner.into())
            .await?;
    if is_own {
        Ok(())
    } else {
        Err(not_found("session", &id))
    }
}

/// Tell each extension of a new session which of its parameter names were renamed.
pub(super) async fn warn_names(
    g: &Gateway,
    sid: &str,
    warnings: Vec<(String, String)>,
) -> Result<(), ApiError> {
    for (extension, text) in warnings {
        let notice = Notice {
            title: Some("Extension parameter name".into()),
            ..Notice::new(text, NoticeLevel::Warn)
        };
        g.extension_notice(&extension, Some(sid), notice).await?;
    }
    Ok(())
}

/// Start the file index of a new session root. The work runs in the
/// background, so the reply does not wait for it.
fn prewarm(g: &Gateway, s: &SessionFacts) {
    if s.root.is_none() {
        return;
    }
    let files = g.services().files.clone();
    let session = s.session.id.clone();
    g.ports().spawner.spawn(Box::pin(async move {
        files.prewarm(session).await;
    }));
}

fn runtimes<'a>(g: &'a Gateway, request: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let payload = RuntimeList {
            runtimes: g.services().sessions.runtimes().await?,
        };
        let mut response = validated(request, &payload)?;
        response
            .headers
            .insert(Header::CacheControl, "private, max-age=1, must-revalidate");
        response.headers.insert(
            Header::Vary,
            "Authorization, X-Vis-Gateway-Secret, X-Vis-Protocol, X-Vis-Client-Id",
        );
        Ok(response)
    })
}

/// Authority for one direct block. Only request admission can produce it.
/// The binding identifies a credential; it never contains the credential itself.
pub struct VerifiedBlock {
    instance: std::sync::Weak<()>,
    live: std::sync::Weak<()>,
    gateway: String,
    subject: String,
    client: String,
    credential_id: String,
    session: String,
    activation: String,
}

impl VerifiedBlock {
    /// Check the exact gateway instance and the scope of a still-running request.
    pub fn check_scope(
        &self,
        gateway: &Gateway,
        session: &str,
        activation: &str,
    ) -> Result<(), ApiError> {
        if self
            .instance
            .ptr_eq(&std::sync::Arc::downgrade(&gateway.block_instance))
            && self.live.strong_count() != 0
            && self.session == session
            && self.activation == activation
        {
            Ok(())
        } else {
            Err(ApiError::new(
                403,
                "permission-denied",
                "The verified block scope is not current.",
            ))
        }
    }

    pub fn gateway(&self) -> &str {
        &self.gateway
    }
    pub fn subject(&self) -> &str {
        &self.subject
    }
    pub fn client(&self) -> &str {
        &self.client
    }
    pub fn credential_id(&self) -> &str {
        &self.credential_id
    }
    pub fn session(&self) -> &str {
        &self.session
    }
    pub fn activation(&self) -> &str {
        &self.activation
    }
}

impl std::fmt::Debug for VerifiedBlock {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("VerifiedBlock(..)")
    }
}

async fn block_session(g: &Gateway, id: &str, verified: bool) -> Result<SessionFacts, ApiError> {
    let facts = lookup(g, id)
        .await?
        .ok_or_else(|| not_found("session", id))?;
    if verified && facts.session.id != id.to_ascii_lowercase() {
        return Err(crate::unauthorized());
    }
    if is_shelved(g, &facts).await? {
        return Err(
            ApiError::new(409, "session-archived", "session is archived")
                .detail(|error| error.session_id = Some(id.into())),
        );
    }
    Ok(facts)
}

fn run_block<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, Param::Sid);
        let actor: Option<(String, String, String, String)> = match &r.admission {
            #[cfg(test)]
            Some(crate::Admission::Actor(actor)) if actor.owns(&id.to_ascii_lowercase()) => {
                Some(actor.binding_fields())
            }
            Some(
                crate::Admission::Private
                | crate::Admission::Host
                | crate::Admission::Gateway { .. },
            ) => None,
            _ => return Err(crate::unauthorized()),
        };
        let host = &g.services().sessions;
        if actor.is_some() && !host.supports_verified_blocks() {
            return Err(crate::services::verified_blocks_unavailable());
        }
        let BlockRequest { code } = r.body().await?;
        let facts = block_session(g, &id, actor.is_some()).await?;
        if code.trim().is_empty() {
            return Err(invalid("code must be a non-blank string"));
        }
        let activation = g
            .ports()
            .random
            .uuid()
            .ok_or_else(|| ApiError::new(500, "internal-error", "Cannot make a block ID."))?;
        let turns = g.services().turns.as_ref();
        let sid = facts.session.id.clone();
        turns.begin_block(&sid, &activation, facts.project_epoch);
        let _held = BlockHold {
            turns,
            sid: &sid,
            activation: &activation,
        };
        let (result, is_error) = if let Some((gateway, subject, client, credential_id)) = actor {
            let live = std::sync::Arc::new(());
            let authority = VerifiedBlock {
                instance: std::sync::Arc::downgrade(&g.block_instance),
                live: std::sync::Arc::downgrade(&live),
                gateway,
                subject,
                client,
                credential_id,
                session: sid.clone(),
                activation: activation.clone(),
            };
            let result = host.run_verified_block(authority, facts, code).await;
            drop(live);
            result?
        } else {
            host.run_block(facts, activation.clone(), code).await?
        };
        answer(200, SessionBlock { result, is_error })
    })
}

/// Releases a direct block's activation, also when the request is dropped.
struct BlockHold<'a> {
    turns: &'a dyn crate::turns::Turns,
    sid: &'a str,
    activation: &'a str,
}

impl Drop for BlockHold<'_> {
    fn drop(&mut self) {
        self.turns.end_block(self.sid, self.activation);
    }
}

fn get<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let include = OpenSections::parse(req)?;
        // The other sections show models, accounts and extensions of the host.
        if req.member().is_some() && !include.fits_member() {
            return Err(crate::member_closed());
        }
        create::check_sections(req, &include)?;
        let id = path_id(p, Param::Sid);
        if !valid_uuid(&id) {
            return Err(not_found("session", &id));
        }
        let attach = snapshot_cursor(g, Some(&id.to_ascii_lowercase()), &include)?;
        let s = lookup(g, &id)
            .await?
            .ok_or_else(|| not_found("session", &id))?;
        answer(200, open_session(g, req, &s, &include, attach).await?)
    })
}

#[derive(Default)]
struct OpenSections(Vec<SessionSection>);

impl OpenSections {
    fn parse(req: &Request) -> Result<Self, ApiError> {
        req.query_words(QueryKey::Include).map(Self)
    }

    fn has(&self, section: SessionSection) -> bool {
        self.0.contains(&section)
    }

    /// A member can read these two also with routes of their own.
    fn fits_member(&self) -> bool {
        let open = [SessionSection::Queued, SessionSection::Transcript];
        self.0.iter().all(|section| open.contains(section))
    }
}

fn snapshot_cursor(
    g: &Gateway,
    sid: Option<&str>,
    include: &OpenSections,
) -> Result<Option<AttachCursor>, ApiError> {
    if include.0.is_empty() {
        return Ok(None);
    }
    let fresh = g
        .ports()
        .random
        .uuid()
        .ok_or_else(|| ApiError::new(500, "internal-error", "Cannot generate event epoch"))?;
    let epoch = g.events().snapshot_epoch(fresh.into());
    // Capture before reads. Creation receipts keep the original facts.
    let hub = g.events();
    let cursor = sid.map_or(0, |sid| hub.cursor(sid));
    Ok(Some(AttachCursor {
        epoch: epoch.to_string(),
        cursor,
    }))
}

enum Change {
    Record(SessionPatch),
    Root(String),
}

/// The first field that is there is the change.
fn change(edit: SessionEdit) -> Result<Change, ApiError> {
    let filled = |text: String| Some(text).filter(|text| !text.trim().is_empty());
    let patch = if let Some(is_favorite) = edit.is_favorite {
        SessionPatch::Favorite(is_favorite)
    } else if let Some(archived) = edit.archived {
        SessionPatch::Archive(archived)
    } else if let Some(project) = edit.project_id.given() {
        let project = project.map(|id| {
            let is_id = valid_uuid(&id);
            let id = is_id.then(|| id.to_ascii_lowercase());
            id.ok_or_else(|| invalid("project_id must be a project id or null"))
        });
        SessionPatch::Project(project.transpose()?)
    } else if let Some(root) = edit.root {
        let root = filled(root).ok_or_else(|| invalid("root must be a non-blank string"))?;
        return Ok(Change::Root(root.trim().to_owned()));
    } else {
        let title = edit.title.and_then(filled);
        SessionPatch::Title(title.ok_or_else(|| {
            let message = "title must be a non-blank string";
            invalid(message).public(message)
        })?)
    };
    Ok(Change::Record(patch))
}

fn patch<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let raw = path_id(p, Param::Sid);
        let edit: SessionEdit = req.body().await?;
        let unknown = || not_found("session", &raw);
        if !valid_uuid(&raw) {
            return Err(unknown());
        }
        let id = raw.to_ascii_lowercase();
        let record = g.services().store.session_record(id.clone()).await?;
        let record = record.ok_or_else(unknown)?;
        let updated = match change(edit)? {
            Change::Root(root) => {
                req.check_host_folder(Some(&root)).await?;
                // The record is enough: a session must be able to leave a folder that it
                // cannot open any more. The store checks the new folder.
                working_tree::change_root(g, record, &root).await?
            }
            Change::Record(patch) => patch_record(g, id, patch).await?.ok_or_else(unknown)?,
        };
        answer(200, soul(g, &updated))
    })
}

/// Change the stored record, tell the clients and release what an archived session holds.
async fn patch_record(
    g: &Gateway,
    id: String,
    patch: SessionPatch,
) -> Result<Option<SessionFacts>, ApiError> {
    let events = &g.services().events;
    let is_title = matches!(patch, SessionPatch::Title(_));
    let is_archiving = matches!(patch, SessionPatch::Archive(true));
    if is_archiving && events.working(&id) {
        return Err(busy(&id));
    }
    let Some(updated) = g.services().store.session_patch(id, patch).await? else {
        return Ok(None);
    };
    let session = &updated.session;
    if is_title && let Some(title) = session.title.as_deref() {
        events.renamed(&session.id, title).await;
    }
    if is_archiving {
        release_held(g, session.id.clone()).await;
    }
    Ok(Some(updated))
}

fn delete<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, Param::Sid);
        if valid_uuid(&id) {
            delete_tree(g, id.to_ascii_lowercase()).await?;
        }
        Ok(Response::empty(204))
    })
}

/// Stop what a session holds in the host: extension workers, MCP clients,
/// the sandbox and shells. Its next turn starts them again.
pub(super) async fn release_held(g: &Gateway, id: String) {
    g.services().mcp.release_session(&id).await;
    g.services().sessions.release_session(id).await;
}

/// Also forget the client extensions of a deleted session.
pub(crate) async fn release_deleted(g: &Gateway, id: String) {
    g.services().client_extensions.detach_session(&id);
    release_held(g, id).await;
}

pub(super) async fn delete_tree(g: &Gateway, id: String) -> Result<(), ApiError> {
    let store = &g.services().store;
    let tree = store.session_delete_scope(vec![id.clone()]).await?;
    let departing = crate::agents::departing(g, &tree).await?;
    let _fence = g.events().attach_delete_fence(&tree);
    remove_tree(g, id).await?;
    crate::agents::departed(g, departing).await
}

/// The caller holds the delete fence of the tree and tells each leader that stays.
pub(super) async fn remove_tree(g: &Gateway, id: String) -> Result<(), ApiError> {
    let tree = g
        .services()
        .store
        .session_delete_scope(vec![id.clone()])
        .await?;
    g.services().events.deleting(&tree).await;
    let deleted = g.services().store.session_delete(id).await?;
    g.services().events.deleted(&deleted).await;
    for id in deleted {
        // The store deleted the secrets of the session with it.
        g.secrets().lock().unload(&id);
        release_deleted(g, id).await;
    }
    Ok(())
}

fn release<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, Param::Sid);
        if valid_uuid(&id) && !g.services().events.working(&id) {
            release_held(g, id).await;
        }
        Ok(Response::empty(204))
    })
}

fn context<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, Param::Sid);
        if valid_uuid(&id)
            && let Some(data) = g
                .services()
                .store
                .session_context(id.to_ascii_lowercase())
                .await?
        {
            return answer(200, data);
        }
        Err(not_found("session", &id))
    })
}

fn prompt<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, Param::Sid);
        if !valid_uuid(&id) {
            return Err(not_found("session", &id));
        }
        let interactive = req.query_flag(QueryKey::Interactive)?;
        let audience = req.query_word(QueryKey::Audience)?;
        let s = lookup(g, &id)
            .await?
            .ok_or_else(|| not_found("session", &id))?;
        let opts = PromptOptions {
            runtime: req.query_owned(QueryKey::Runtime),
            audience,
            interactive,
        };
        let reply = g
            .services()
            .sessions
            .prompt(s, opts)
            .await?
            .ok_or_else(|| not_found("session", &id))?;
        let mut response = Response::bytes(200, "application/json", reply.json.to_vec());
        let timing = format!(
            "build;dur={}.{:03}",
            reply.micros / 1000,
            reply.micros % 1000
        );
        response.headers.insert(Header::ServerTiming, timing);
        Ok(response)
    })
}

fn read<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, Param::Sid);
        let SessionMarkRead { seen_answers } = req.body().await?;
        let s = lookup(g, &id)
            .await?
            .ok_or_else(|| not_found("session", &id))?;
        let seen = seen_answers.map_or(s.answer_count, |seen| seen.max(0));
        let id = s.session.id;
        let held = g
            .services()
            .store
            .session_mark_read("local".into(), id.clone(), seen)
            .await?
            .unwrap_or(0);
        answer(
            200,
            SessionRead {
                session_id: id.into(),
                reader: "local".into(),
                seen_answers: held,
                is_unread: s.answer_count > held,
            },
        )
    })
}

// Plugin drafts have durable history by ID, outside chat navigation and search.
const PLUGIN_DRAFT_CHANNEL: &str = "plugin-draft";

pub(super) fn listed(g: &Gateway, s: &SessionFacts, dirty: &BTreeSet<String>) -> bool {
    if s.session.channel == PLUGIN_DRAFT_CHANNEL {
        return false;
    }
    s.session
        .title
        .as_ref()
        .is_some_and(|s| !s.trim().is_empty())
        || s.turn_count > 0
        || s.session.favorite_rank.is_some()
        || g.services().events.working(&s.session.id)
        || dirty.contains(&s.session.id)
}

pub(super) fn ids(req: &Request, key: QueryKey) -> BTreeSet<String> {
    req.query_str(key)
        .unwrap_or_default()
        .split(',')
        .map(str::trim)
        .filter(|s| valid_uuid(s))
        .map(str::to_ascii_lowercase)
        .collect()
}

/// The list position of a session: band, key, name, id.
type Rank<'a> = (i64, i64, String, &'a str);

/// How lists sort. Only `Recent` moves rows when work happens.
async fn order(g: &Gateway) -> SessionOrder {
    let configuration = &g.services().configuration;
    let order = configuration.machine_setting(BuiltIn::SessionOrder).await;
    let order = order.as_ref().and_then(Value::as_str);
    order
        .and_then(SessionOrder::from_wire)
        .unwrap_or(SessionOrder::Recent)
}

/// `<band>:<key>:<id>`, and `:<name>` after it when the list sorts by name.
fn cursor(input: &str) -> Option<Rank<'_>> {
    let mut parts = input.splitn(4, ':');
    let band = parts.next()?.parse().ok()?;
    let key = parts.next()?.parse().ok()?;
    let id = parts.next().filter(|s| !s.is_empty())?;
    Some((band, key, parts.next().unwrap_or_default().to_owned(), id))
}

fn cursor_text((band, key, name, id): &Rank<'_>) -> String {
    if name.is_empty() {
        format!("{band}:{key}:{id}")
    } else {
        format!("{band}:{key}:{id}:{name}")
    }
}

/// Key and name of a session that is not starred.
fn sort_key(s: &SessionFacts, order: SessionOrder) -> (i64, String) {
    match order {
        SessionOrder::Recent => (s.last_activity_ms.wrapping_neg(), String::new()),
        SessionOrder::Created => (s.session.created_at.wrapping_neg(), String::new()),
        SessionOrder::Name => {
            let title = s.session.title.as_deref().unwrap_or_default().trim();
            (i64::from(title.is_empty()), title.to_lowercase())
        }
    }
}

/// The place of a session in a list. Take it once for each reply: a turn on another thread can
/// change it. A sort whose keys change panics, and a cursor with a new place skips sessions.
fn rank<'a>(
    g: &Gateway,
    s: &'a SessionFacts,
    dirty: &BTreeSet<String>,
    order: SessionOrder,
) -> Rank<'a> {
    let id = s.session.id.as_str();
    if let Some(at) = s.session.favorite_rank {
        return (0, at, String::new(), id);
    }
    // Drafts and running sessions come first only in recency order. Elsewhere they would jump.
    let band = if order != SessionOrder::Recent {
        3
    } else if dirty.contains(id) {
        1
    } else if g.services().events.working(id) {
        2
    } else {
        3
    };
    let (key, name) = sort_key(s, order);
    (band, key, name, id)
}

// LIVE takes the place of NEW until the turn settles. Keep the read mark intact.
pub(super) fn unread_answers(s: &SessionFacts, marks: &BTreeMap<String, i64>, live: bool) -> i64 {
    if live {
        return 0;
    }
    marks
        .get(&s.session.id)
        .map_or(0, |mark| (s.answer_count - mark).max(0))
}

fn rows<'a>(
    g: &Gateway,
    req: &Request,
    facts: &[&'a SessionFacts],
    marks: &BTreeMap<String, i64>,
) -> Vec<SessionView<'a>> {
    let row = |facts: &&'a SessionFacts| {
        let mut row = for_reader(g, facts, req.member());
        let unread = unread_answers(facts, marks, row.live);
        row.unread_answers = Some(unread);
        row.is_unread = Some(unread > 0);
        row
    };
    facts.iter().map(row).collect()
}

/// One page of the session list.
#[derive(Serialize)]
struct SessionPage<'a> {
    sessions: Vec<SessionView<'a>>,
    awaiting: Vec<SessionView<'a>>,
    total: usize,
    limit: Option<i64>,
    next_cursor: Option<String>,
    has_more: bool,
    order: SessionOrder,
    #[serde(skip_serializing_if = "Option::is_none")]
    space_sessions: Option<Vec<SessionView<'a>>>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    space_sessions_rest: Vec<ShelfRest>,
    #[serde(skip_serializing_if = "Option::is_none")]
    overview: Option<ProjectOverview>,
    #[serde(skip_serializing_if = "Option::is_none")]
    spaces: Option<Vec<Space>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    space_page: Option<spaces::Page>,
}

/// The sessions that match a search, best page first.
#[derive(Serialize)]
struct FoundSessions<'a> {
    query: String,
    sessions: Vec<SessionView<'a>>,
    total: usize,
    limit: usize,
    next_cursor: Option<String>,
    has_more: bool,
    order: SessionOrder,
}

impl SessionPage<'_> {
    /// Set each time of the page. The page for its tag has none: the clock alone gives no new page.
    fn set_time(&mut self, now: Option<u64>) {
        let kept = self.space_sessions.iter_mut().flatten();
        for row in self
            .sessions
            .iter_mut()
            .chain(&mut self.awaiting)
            .chain(kept)
        {
            row.server_time_ms = now;
        }
        if let Some(overview) = &mut self.overview {
            let now = now.map(|now| i64::try_from(now).unwrap_or(i64::MAX));
            overview.server_time_ms = now.unwrap_or_default();
        }
    }
}

fn shelf_counts(
    g: &Gateway,
    facts: &[&SessionFacts],
    marks: &BTreeMap<String, i64>,
    archived_spaces: &BTreeSet<String>,
) -> Vec<ShelfRest> {
    let mut order = Vec::new();
    let mut spaces = BTreeMap::<&str, [u64; 5]>::new();
    for s in facts {
        let live = g.services().events.current_turn(&s.session.id).is_some();
        let mut own = [1, 0, 0, 0, 0];
        if !is_archived(s, archived_spaces) {
            if g.services().events.awaiting(&s.session.id) {
                own[2] = 1;
            } else if live {
                own[1] = 1;
            }
            if unread_answers(s, marks, live) > 0 {
                if s.was_failed || s.was_interrupted {
                    own[4] = 1;
                } else {
                    own[3] = 1;
                }
            }
        }
        for id in &s.session.space_ids {
            let counts = spaces.entry(id).or_insert_with(|| {
                order.push(id.as_str());
                [0; 5]
            });
            for (count, n) in counts.iter_mut().zip(own) {
                *count += n;
            }
        }
    }
    let counts = |id: &str| {
        let [sessions, live, awaiting, unread, stopped] =
            spaces.get(id).copied().unwrap_or_default();
        ShelfRest {
            space_id: id.into(),
            sessions,
            live,
            awaiting,
            unread,
            stopped,
        }
    };
    order.into_iter().map(counts).collect()
}

/// The id of the project in a folder. It is empty when no project has that folder.
async fn project_at(
    g: &Gateway,
    req: &Request,
    owner: Option<String>,
    root: &str,
) -> Result<String, ApiError> {
    // A member asks nothing about the disk of the gateway.
    let root = if owner.is_some() {
        root.to_owned()
    } else {
        req.check_host_folder(Some(root.trim())).await?;
        g.services()
            .sessions
            .canonical_root(root.to_owned())
            .await?
    };
    let id = g.services().store.project_id_by_root(owner, root).await?;
    Ok(id.unwrap_or_default())
}

fn list<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let archive = archived(req)?;
        let owner = req.member().map(str::to_owned);
        let empty = req.query_flag(QueryKey::IncludeEmpty)? == Some(true);
        let after = req.query_raw(QueryKey::After).filter(|s| !s.is_empty());
        let at = after.as_deref().and_then(cursor);
        let limit_raw = req.query_raw(QueryKey::Limit);
        let limit = limit_raw
            .as_deref()
            .and_then(|s| s.trim().parse::<i64>().ok());
        if (after.is_some() && at.is_none()) || (limit_raw.is_some() && limit.is_none()) {
            return Err(ApiError::new(
                400,
                "invalid-window",
                "limit must be an integer and after must be a <band>:<key>:<id> cursor",
            ));
        }
        let shelf_raw = req.query_raw(QueryKey::ShelfLimit);
        let shelf = shelf_raw
            .as_deref()
            .and_then(|s| s.trim().parse::<usize>().ok());
        if shelf_raw.is_some() && shelf.is_none() {
            return Err(ApiError::new(
                400,
                "invalid-window",
                "shelf_limit must be a non-negative integer",
            ));
        }
        let dirty = ids(req, QueryKey::Dirty);
        let wanted = ids(req, QueryKey::Ids);
        let root = req.query_raw(QueryKey::Root);
        let project = req.query_raw(QueryKey::ProjectId);
        let space = req.query_owned(QueryKey::SpaceId);
        let prefix = req.query_str(QueryKey::IdPrefix);
        let beside = req.query_word(QueryKey::Spaces)?;
        let aside = beside == Some(SessionListSpaces::Aside);
        let project_cut = root.is_some() || project.is_some();
        let pid = match (&project, &root) {
            (Some(id), _) => (!id.trim().is_empty()).then(|| id.trim().to_owned()),
            (None, Some(root)) if !root.is_empty() => {
                Some(project_at(g, req, owner.clone(), root).await?)
            }
            _ => None,
        };
        let space_limit = req.query_number(QueryKey::SpaceLimit)?;
        let space_offset = req.query_number(QueryKey::SpaceOffset)?;
        let wall = if aside && (space_limit.is_some() || after.is_none()) {
            Some(
                spaces::page(
                    g,
                    owner.as_deref(),
                    None,
                    archive,
                    space_limit,
                    space_offset,
                )
                .await?,
            )
        } else {
            None
        };
        let mut limit = limit.or_else(|| {
            (!(project_cut || space.is_some() || prefix.is_some() || !wanted.is_empty()))
                .then_some(20)
        });
        limit = limit.map(|n| n.max(0));
        let lookup = SessionLookup {
            owner: owner.clone(),
            ..Default::default()
        };
        let all = g.services().store.session_list(lookup).await?;
        let reader = owner.as_deref().unwrap_or("local");
        let archived_spaces: BTreeSet<_> = if archive != ArchiveFilter::Include || shelf.is_some() {
            archive_spaces(g, owner.as_deref()).await?
        } else {
            BTreeSet::new()
        };
        // The order is a setting of the gateway owner.
        let order = match &owner {
            Some(_) => SessionOrder::Recent,
            None => order(g).await,
        };
        let mut ranked: Vec<_> = all
            .iter()
            .filter(|s| {
                let r = &s.session;
                let is_archived = is_archived(s, &archived_spaces);
                ((empty && r.channel != PLUGIN_DRAFT_CHANNEL) || listed(g, s, &dirty))
                    && (!project_cut || r.project_id == pid)
                    && space.as_ref().is_none_or(|id| r.space_ids.contains(id))
                    && prefix
                        .as_ref()
                        .is_none_or(|prefix| r.id.starts_with(&**prefix))
                    && (wanted.is_empty() || wanted.contains(&r.id))
                    && match archive {
                        ArchiveFilter::Include => true,
                        ArchiveFilter::Exclude => !is_archived,
                        ArchiveFilter::Only => is_archived,
                    }
            })
            .map(|s| (rank(g, s, &dirty, order), s))
            .collect();
        ranked.sort_by(|(a, _), (b, _)| a.cmp(b));
        let awaiting: Vec<_> = ranked
            .iter()
            .map(|(_, s)| *s)
            .filter(|s| g.services().events.awaiting(&s.session.id))
            .collect();
        let mut shelved = Vec::new();
        let mut unshelved = Vec::new();
        if aside {
            let mut shown = BTreeMap::<&str, usize>::new();
            for (_, s) in &ranked {
                let on_page = |id: &str| {
                    space_limit.is_none()
                        || wall
                            .as_ref()
                            .is_none_or(|page| page.spaces.iter().any(|space| space.id == id))
                };
                let ids: Vec<&str> = s
                    .session
                    .space_ids
                    .iter()
                    .map(String::as_str)
                    .filter(|id| on_page(id))
                    .collect();
                if ids.is_empty() {
                    continue;
                }
                // One row serves every Space of the session, so one Space with room is enough.
                let has_room = shelf.is_none_or(|cap| {
                    ids.iter()
                        .any(|id| shown.get(id).copied().unwrap_or_default() < cap)
                });
                if has_room {
                    shelved.push(*s);
                    for id in ids {
                        *shown.entry(id).or_default() += 1;
                    }
                } else {
                    unshelved.push(*s);
                }
            }
            ranked.retain(|(_, s)| s.session.space_ids.is_empty());
        }
        let total = ranked.len();
        if let Some(at) = at {
            ranked.retain(|(rank, _)| *rank > at);
        }
        let cap = limit.and_then(|n| usize::try_from(n).ok());
        let more = cap.is_some_and(|n| ranked.len() > n);
        if let Some(n) = cap {
            ranked.truncate(n);
        }
        let next = ranked
            .last()
            .filter(|_| more)
            .map(|(rank, _)| cursor_text(rank));
        let candidates: Vec<_> = ranked.into_iter().map(|(_, s)| s).collect();
        let marks = g.services().store.session_read_marks(reader.into()).await?;
        let is_head = after.is_none();
        let mut page = SessionPage {
            sessions: rows(g, req, &candidates, &marks),
            awaiting: rows(g, req, &awaiting, &marks),
            total,
            limit,
            next_cursor: next,
            has_more: more,
            order,
            space_sessions: None,
            space_sessions_rest: Vec::new(),
            overview: None,
            spaces: None,
            space_page: None,
        };
        if is_head {
            if aside {
                page.space_sessions = Some(rows(g, req, &shelved, &marks));
                page.space_sessions_rest = shelf_counts(g, &unshelved, &marks, &archived_spaces);
            }
            page.overview = Some(projects::overview(g, owner.as_deref(), &all, &dirty).await?);
            if !project_cut
                && space.is_none()
                && wanted.is_empty()
                && prefix.is_none()
                && archive == ArchiveFilter::Exclude
            {
                page.spaces =
                    Some(spaces::visible(g, owner.as_deref(), None, ArchiveFilter::Exclude).await?);
            }
            page.space_page = wall;
        }
        let visible = candidates
            .iter()
            .chain(&awaiting)
            .chain(shelved.iter().filter(|_| is_head))
            .chain(&unshelved)
            .copied();
        seed_first_sight(g, reader, visible, &marks).await;
        page.set_time(None);
        let tag = tag_of(&page)?;
        page.set_time(Some(g.ports().clock.wall_ms()));
        Ok(tagged(req, tag, || Response::json(200, &page)))
    })
}

async fn project_roots(
    g: &Gateway,
    scope: Option<&str>,
) -> Result<Option<BTreeSet<String>>, ApiError> {
    let Some(root) = scope else {
        return Ok(None);
    };
    if root.is_empty() {
        return Ok(Some(BTreeSet::new()));
    }
    let store = &g.services().store;
    // The list hides a folder that the gateway owner must not open.
    let named = store.project_id_by_root(None, root.to_owned()).await?;
    let projects = store.project_list(None, ArchiveFilter::Include).await?;
    Ok(Some(
        projects
            .into_iter()
            .filter(|p| p.root.as_deref() == Some(root))
            .map(|p| p.id)
            .chain(named)
            .collect(),
    ))
}

fn matches_root(
    facts: &SessionFacts,
    scope: Option<&str>,
    roots: &Option<BTreeSet<String>>,
) -> bool {
    match (scope, roots) {
        (None, _) => true,
        (Some(""), _) => facts.session.project_id.is_none(),
        (_, Some(ids)) => facts
            .session
            .project_id
            .as_ref()
            .is_some_and(|id| ids.contains(id)),
        _ => false,
    }
}

/// Without `owner` only the gateway owner's Spaces.
pub(super) async fn archive_spaces(
    g: &Gateway,
    owner: Option<&str>,
) -> Result<BTreeSet<String>, ApiError> {
    Ok(g.services()
        .store
        .space_list(owner.map(str::to_owned), ArchiveFilter::Only)
        .await?
        .into_iter()
        .map(|space| space.id)
        .collect())
}

/// A session leaves with its Spaces only when all of them are archived.
pub(super) fn is_archived(s: &SessionFacts, spaces: &BTreeSet<String>) -> bool {
    let ids = &s.session.space_ids;
    s.session.archived_at.is_some() || (!ids.is_empty() && ids.iter().all(|id| spaces.contains(id)))
}

/// `is_archived` for one session.
pub(super) async fn is_shelved(g: &Gateway, s: &SessionFacts) -> Result<bool, ApiError> {
    if s.session.archived_at.is_some() || s.session.space_ids.is_empty() {
        return Ok(s.session.archived_at.is_some());
    }
    Ok(is_archived(
        s,
        &archive_spaces(g, s.session.owner_id.as_deref()).await?,
    ))
}

fn recent(s: &SessionFacts, order: SessionOrder) -> Rank<'_> {
    let (key, name) = sort_key(s, order);
    (0, key, name, &s.session.id)
}

fn search<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let archive = archived(req)?;
        let bad = || {
            ApiError::new(
                400,
                "invalid-window",
                "limit must be an integer and after must be a <band>:<key>:<id> cursor",
            )
        };
        let limit = req
            .query_raw(QueryKey::Limit)
            .map(|s| s.trim().parse::<i64>().map_err(|_| bad()))
            .transpose()?
            .unwrap_or(50)
            .clamp(1, 1000) as usize;
        let after = req.query_raw(QueryKey::After).filter(|s| !s.is_empty());
        let at = after
            .as_deref()
            .map(|s| cursor(s).ok_or_else(bad))
            .transpose()?;
        let root = req.query_raw(QueryKey::Root);
        let roots = project_roots(g, root.as_deref()).await?;
        let project = req.query_raw(QueryKey::ProjectId).filter(|s| !s.is_empty());
        let spaces = req
            .query_raw(QueryKey::SpaceIds)
            .map(|_| ids(req, QueryKey::SpaceIds));
        let dirty = ids(req, QueryKey::Dirty);
        let query = req.query_raw(QueryKey::Q).unwrap_or_default().into_owned();
        let channel = req
            .query_raw(QueryKey::Channel)
            .filter(|s| s != "all")
            .map(Cow::into_owned);
        let all = g
            .services()
            .store
            .session_list(SessionLookup {
                channel: channel.clone(),
                ..Default::default()
            })
            .await?;
        let archived_spaces = if archive == ArchiveFilter::Include {
            BTreeSet::new()
        } else {
            archive_spaces(g, None).await?
        };
        let mut candidates: Vec<_> = all
            .iter()
            .filter(|s| {
                matches_root(s, root.as_deref(), &roots)
                    && project
                        .as_ref()
                        .is_none_or(|id| s.session.project_id.as_deref() == Some(id))
                    && spaces
                        .as_ref()
                        .is_none_or(|ids| s.session.space_ids.iter().any(|id| ids.contains(id)))
            })
            .collect();
        let mut hits = if query.trim().is_empty() {
            None
        } else {
            let scope = (root.is_some() || project.is_some() || spaces.is_some())
                .then(|| candidates.iter().map(|s| s.session.id.clone()).collect());
            Some(
                g.services()
                    .store
                    .session_search(channel, query.clone(), scope)
                    .await?,
            )
        };
        candidates.retain(|s| {
            listed(g, s, &dirty)
                && match archive {
                    ArchiveFilter::Include => true,
                    ArchiveFilter::Only => is_archived(s, &archived_spaces),
                    ArchiveFilter::Exclude => !is_archived(s, &archived_spaces),
                }
                && hits
                    .as_ref()
                    .is_none_or(|hits| hits.contains_key(&s.session.id))
        });
        let total = candidates.len();
        let order = order(g).await;
        if let Some(at) = &at {
            candidates.retain(|s| recent(s, order) > *at);
        }
        candidates.sort_unstable_by_key(|s| recent(s, order));
        let more = candidates.len() > limit;
        candidates.truncate(limit);
        let next = candidates
            .last()
            .filter(|_| more)
            .map(|s| cursor_text(&recent(s, order)));
        let marks = g
            .services()
            .store
            .session_read_marks("local".into())
            .await?;
        let mut listed = rows(g, req, &candidates, &marks);
        if let Some(hits) = &mut hits {
            for (row, facts) in listed.iter_mut().zip(&candidates) {
                row.found = hits.remove(&facts.session.id);
            }
        }
        seed_first_sight(g, "local", candidates, &marks).await;
        answer(
            200,
            FoundSessions {
                query,
                sessions: listed,
                total,
                limit,
                next_cursor: next,
                has_more: more,
                order,
            },
        )
    })
}

fn bulk_archive<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let input: SessionArchiveRequest = req.body().await?;
        let is_loose = input.loose.unwrap_or_default();
        let is_dry_run = input.dry_run.unwrap_or_default();
        // An empty root names the sessions of no project.
        let root = input.root.as_deref();
        let project = input.project_id.as_deref().filter(|id| !id.is_empty());
        let ids = input.ids.map(BTreeSet::from_iter);
        if root.is_none() && project.is_none() && ids.is_none() {
            return Err(ApiError::new(
                400,
                "invalid-scope",
                "name the sessions with root, project_id or ids",
            ));
        }
        let roots = project_roots(g, root).await?;
        let archived_spaces = archive_spaces(g, None).await?;
        let all = g.services().store.session_list(Default::default()).await?;
        let dirty = BTreeSet::new();
        let mut active: Vec<_> = all
            .iter()
            .filter(|s| {
                listed(g, s, &dirty)
                    && !is_archived(s, &archived_spaces)
                    && matches_root(s, root, &roots)
                    && project.is_none_or(|p| s.session.project_id.as_deref() == Some(p))
                    && (!is_loose || s.session.space_ids.is_empty())
                    && ids.as_ref().is_none_or(|ids| ids.contains(&s.session.id))
            })
            .collect();
        active.sort_by_cached_key(|s| rank(g, s, &dirty, SessionOrder::Recent));
        let (archived, working) = archive_idle(g, active, is_dry_run).await?;
        answer(
            200,
            SessionArchive {
                archived,
                working,
                dry_run: Some(is_dry_run),
            },
        )
    })
}

/// Archive the sessions that do not work now, and release what they hold.
/// A dry run only sorts them.
async fn archive_idle(
    g: &Gateway,
    sessions: Vec<&SessionFacts>,
    dry: bool,
) -> Result<(Vec<String>, Vec<String>), ApiError> {
    let mut working = Vec::new();
    let mut archived = Vec::new();
    for s in sessions {
        let id = &s.session.id;
        if g.services().events.working(id) {
            working.push(id.clone());
        } else if dry {
            archived.push(id.clone());
        } else if g
            .services()
            .store
            .session_patch(id.clone(), SessionPatch::Archive(true))
            .await?
            .is_some()
        {
            release_held(g, id.clone()).await;
            archived.push(id.clone());
        }
    }
    Ok((archived, working))
}

async fn seed_first_sight<'a>(
    g: &Gateway,
    reader: &str,
    rows: impl IntoIterator<Item = &'a SessionFacts>,
    marks: &BTreeMap<String, i64>,
) {
    let fresh: BTreeMap<_, _> = rows
        .into_iter()
        .filter(|s| !marks.contains_key(&s.session.id))
        .map(|s| (s.session.id.clone(), s.answer_count))
        .collect();
    if !fresh.is_empty() {
        let _ = g
            .services()
            .store
            .session_seed_read_marks(reader.into(), fresh)
            .await;
    }
}

/// Use the same activation and project fences as a direct block. No source is evaluated.
pub(super) fn session_tool<'a>(
    g: &'a Gateway,
    r: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    use crate::{extensions::client, rules::Shape};
    use vis_contract::extensions::{
        BrowserEngine, BrowserMethod, ClientCall, ClientCallError, ClientCallResult,
        ClientCallResultFailure, ClientCallResultSuccess, SessionToolRequest,
    };
    Box::pin(async move {
        if !matches!(
            r.admission,
            Some(
                crate::Admission::Private
                    | crate::Admission::Host
                    | crate::Admission::Gateway { .. }
            )
        ) || r.member().is_some()
            || r.agent_session().is_some()
        {
            return Err(crate::unauthorized());
        }
        let facts = block_session(g, &path_id(p, Param::Sid), false).await?;
        if !matches!(facts.session.owner_id.as_deref(), None | Some("local")) {
            return Err(crate::unauthorized());
        }
        let call: SessionToolRequest = r.checked(Shape::SessionToolRequest).await?;
        let sid = &facts.session.id;
        let registry = &g.services().client_extensions;
        let id = g
            .ports()
            .random
            .uuid()
            .ok_or_else(|| ApiError::new(500, "internal-error", "Cannot make a tool ID."))?;
        if let Some(method) = call
            .name
            .strip_prefix("browser.")
            .and_then(BrowserMethod::from_wire)
        {
            if matches!(method, BrowserMethod::Start | BrowserMethod::Stop) {
                if !call.args.is_empty() {
                    return Err(invalid("Browser lifecycle calls take named options."));
                }
                #[derive(serde::Deserialize)]
                #[serde(deny_unknown_fields)]
                struct Options {
                    engine: Option<BrowserEngine>,
                }
                let Options { engine } = serde_json::from_value(Value::Object(call.kwargs))
                    .map_err(|_| invalid("Invalid browser options."))?;
                let host = &g.services().extensions;
                let names = host.names(&facts).await?;
                if g.services().events.working(sid) {
                    return Err(client::public(
                        409,
                        "client_extension_busy",
                        "Browser binding cannot change during a turn.",
                    ));
                }
                if method == BrowserMethod::Start {
                    let browser = host.browser(sid, engine.unwrap_or(BrowserEngine::Webkit))?;
                    registry.start_browser(sid, browser, &names)?;
                } else {
                    if engine.is_some() {
                        return Err(invalid("Stop takes no arguments."));
                    }
                    registry.stop_browser(sid).await?;
                }
                return answer(
                    200,
                    ClientCallResult::Success(ClientCallResultSuccess::new(None)),
                );
            }
            if let Some(browser) = registry.binding(sid).and_then(|b| registry.browser(&b)) {
                let specs = registry.declarations(sid);
                let symbol = specs
                    .iter()
                    .flat_map(|x| &x.symbols)
                    .find(|s| s.name == call.name)
                    .ok_or_else(|| invalid("Unknown browser tool."))?;
                let mut kwargs = call.kwargs;
                if call.args.len() > symbol.params.len() {
                    return Err(invalid("Too many arguments."));
                }
                for (key, value) in symbol.params.iter().zip(call.args) {
                    if kwargs.insert(key.clone(), value).is_some() {
                        return Err(invalid("Duplicate argument."));
                    }
                }
                return answer(
                    200,
                    browser
                        .execute(ClientCall {
                            id,
                            name: call.name,
                            args: Vec::new(),
                            kwargs,
                        })
                        .await?,
                );
            }
            if registry.binding(sid).is_none() {
                return Err(client::public(
                    409,
                    "browser_inactive",
                    "Start this session's background browser first.",
                ));
            }
        }
        let turns = g.services().turns.as_ref();
        let sid = sid.clone();
        turns.begin_block(&sid, &id, facts.project_epoch);
        let _held = BlockHold {
            turns,
            sid: &sid,
            activation: &id,
        };
        let result = match g
            .services()
            .sessions
            .run_tool(facts, id.clone(), call)
            .await
        {
            Ok(value) => ClientCallResult::Success(ClientCallResultSuccess::new(Some(value))),
            Err(error) if error.kind() == "tool-failed" => {
                ClientCallResult::Failure(ClientCallResultFailure::new(ClientCallError {
                    r#type: "ToolError".into(),
                    message: error.message().chars().take(8192).collect(),
                }))
            }
            Err(error) => return Err(error),
        };
        answer(200, result)
    })
}
