mod alert;
pub(super) mod snapshot;
mod working_tree;

use super::{common::*, groups, projects};
use crate::{
    ApiError, Gateway, Method, Params, Request, Response,
    extensions::{Names, client},
    services::{ApiFuture, PromptOptions},
    store::{
        Archive, ModelPin, NewSession, SessionCreation, SessionFacts, SessionLookup, SessionPatch,
        SettingOwner,
    },
};
use serde_json::{Value, json};
use std::collections::{BTreeMap, BTreeSet};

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
    (Method::Post, "/v1/sessions", create),
    (Method::Get, "/v1/sessions/actions/search", search),
    (Method::Post, "/v1/sessions/actions/archive", bulk_archive),
    (Method::Get, "/v1/sessions/:sid/usage", usage),
    (
        Method::Get,
        "/v1/sessions/:sid/forks",
        super::transcripts::fork_points,
    ),
    (
        Method::Post,
        "/v1/sessions/:sid/forks",
        super::transcripts::fork,
    ),
    (Method::Get, "/v1/sessions/:sid", get),
    (Method::Patch, "/v1/sessions/:sid", patch),
    (Method::Delete, "/v1/sessions/:sid", delete),
    (Method::Get, "/v1/sessions/:sid/context", context),
    (Method::Get, "/v1/sessions/:sid/prompt", prompt),
    (Method::Get, "/v1/sessions/:sid/vc", working_tree::vc),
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

pub(super) fn soul(g: &Gateway, facts: &SessionFacts) -> Value {
    let s = &facts.session;
    let sid = &s.id;
    let events = &g.services().events;
    let current = events.current_turn(sid);
    let awaiting = events.awaiting_count(sid);
    let now = g.ports().clock.wall_ms();
    let mut payload = json!({"id":sid, "runtime_id":s.runtime_id, "channel":s.channel,
        "agent_name":"Vis", "title":s.title, "goal":s.goal, "model":s.model, "created_at":s.created_at,
        "project_id":s.project_id, "project_name":s.project_name, "project_position":s.project_position,
        "group_id":s.group_id, "favorite_rank":s.favorite_rank, "archived_at":s.archived_at, "origin":s.origin,
        "status":if current.is_some() { "running" } else { "idle" }, "live": current.is_some(),
        "is_awaiting_input":awaiting > 0, "awaiting_input_count":awaiting, "current_turn_id":current,
        "turn_count":facts.turn_count, "answer_count":facts.answer_count, "was_interrupted":facts.was_interrupted,
        "was_failed":facts.was_failed, "team":facts.team,
        "agent":{"role":"leader","session_id":sid,"leader_id":sid,"interactive":crate::store::context::interactive(&s.channel,false)},
        "server_time_ms":now});
    if let Some(model) = &s.model_pref {
        payload["model_pref"] = model.clone();
    }
    if let Some(root) = &facts.root {
        payload["root"] = json!(root);
    }
    if let Some(turn) = current
        .as_deref()
        .and_then(|id| events.running_turn(sid, id))
    {
        if let Some(request) = turn["request"].as_str() {
            payload["running_request"] =
                json!(turn["council"]["content"].as_str().unwrap_or(request));
            payload["running_request_kind"] =
                json!(turn["request_kind"].as_str().unwrap_or("user"));
            payload["running_council"] = turn["council"].clone();
        }
        for (src, dst) in [
            ("position", "running_position"),
            ("created_at", "running_created_at"),
            ("started_at", "running_started_at"),
        ] {
            if let Some(n) = turn[src].as_u64() {
                payload[dst] = json!(n);
            }
        }
    }
    if facts.turn_count > 0 {
        payload["modified_at"] = json!(facts.last_activity_ms);
    }
    payload
}

/// Tell each extension of a new session which of its parameter names were renamed.
pub(super) async fn warn_names(
    g: &Gateway,
    sid: &str,
    warnings: Vec<(String, String)>,
) -> Result<(), ApiError> {
    for (extension, text) in warnings {
        g.extension_notice(
            &extension,
            Some(sid),
            json!({"text": text, "level": "warn", "title": "Extension parameter name"}),
        )
        .await?;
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
        let payload = json!({"runtimes": g.services().sessions.runtimes().await?});
        let mut response = validated(request, &payload, &payload);
        response
            .headers
            .insert("cache-control", "private, max-age=1, must-revalidate");
        response.headers.insert(
            "vary",
            "Authorization, X-Vis-Gateway-Secret, X-Vis-Protocol, X-Vis-Client-Id",
        );
        Ok(response)
    })
}

/// Authority for one direct block. Only request admission can produce it.
/// The binding identifies a credential; it never contains the credential itself.
pub struct VerifiedBlock {
    instance: std::rc::Weak<()>,
    live: std::rc::Weak<()>,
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
            .ptr_eq(&std::rc::Rc::downgrade(&gateway.block_instance))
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
    let store = &g.services().store;
    let archived = if let Some(group) = &facts.session.group_id {
        store
            .group_get(group.clone())
            .await?
            .is_some_and(|group| group.archived_at.is_some())
    } else {
        false
    };
    if facts.session.archived_at.is_some() || archived {
        return Err(
            ApiError::new(409, "session-archived", "session is archived").extra("session_id", id),
        );
    }
    Ok(facts)
}

fn run_block<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, "sid");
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
        let body = r.body_json().await?;
        let facts = block_session(g, &id, actor.is_some()).await?;
        let code = body["code"]
            .as_str()
            .filter(|s| !s.trim().is_empty())
            .ok_or_else(|| invalid("code must be a non-blank string"))?;
        let activation = g
            .ports()
            .random
            .uuid()
            .ok_or_else(|| ApiError::new(500, "internal-error", "Cannot make a block ID."))?;
        let turns = g.services().turns.as_ref();
        let sid = facts.session.id.clone();
        turns.begin_block(&sid, &activation);
        let _held = BlockHold {
            turns,
            sid: &sid,
            activation: &activation,
        };
        let (result, is_error) = if let Some((gateway, subject, client, credential_id)) = actor {
            let live = std::rc::Rc::new(());
            let authority = VerifiedBlock {
                instance: std::rc::Rc::downgrade(&g.block_instance),
                live: std::rc::Rc::downgrade(&live),
                gateway,
                subject,
                client,
                credential_id,
                session: sid.clone(),
                activation: activation.clone(),
            };
            let result = host
                .run_verified_block(authority, facts, code.to_owned())
                .await;
            drop(live);
            result?
        } else {
            host.run_block(facts, activation.clone(), code.to_owned())
                .await?
        };
        answer(200, json!({"result":result,"is_error":is_error}))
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
        let id = path_id(p, "sid");
        if !valid_uuid(&id) {
            return Err(not_found("session", &id));
        }
        let attach = snapshot_cursor(g, Some(&id.to_ascii_lowercase()), &include).await?;
        let s = lookup(g, &id)
            .await?
            .ok_or_else(|| not_found("session", &id))?;
        answer(200, open_session(g, req, &s, &include, attach).await?)
    })
}

#[derive(Default)]
struct OpenSections(BTreeSet<String>);

impl OpenSections {
    fn parse(req: &Request) -> Result<Self, ApiError> {
        let Some(raw) = req.query_raw("include") else {
            return Ok(Self::default());
        };
        let sections = raw
            .split(',')
            .map(str::trim)
            .map(str::to_owned)
            .collect::<BTreeSet<_>>();
        if sections.iter().any(|key| {
            !matches!(
                key.as_str(),
                "queued"
                    | "resume"
                    | "transcript"
                    | "live_views"
                    | "input_views"
                    | "model"
                    | "slashes"
                    | "keybindings"
            )
        }) {
            return Err(invalid("Unknown session include section"));
        }
        Ok(Self(sections))
    }

    fn has(&self, key: &str) -> bool {
        self.0.contains(key)
    }
}

async fn snapshot_cursor(
    g: &Gateway,
    sid: Option<&str>,
    include: &OpenSections,
) -> Result<Option<Value>, ApiError> {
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
    let cursor = match sid {
        Some(sid) => g.services().events.snapshot_cursor(sid).await?,
        None => 0,
    };
    Ok(Some(json!({"epoch":&*epoch,"cursor":cursor})))
}

fn queue_sections(
    g: &Gateway,
    s: &SessionFacts,
    include: &OpenSections,
    attach: Option<Value>,
) -> serde_json::Map<String, Value> {
    let mut fields = serde_json::Map::new();
    if let Some(attach) = attach {
        fields.insert("attach".into(), attach);
    }
    if include.has("queued") || include.has("resume") {
        let sid = &s.session.id;
        let events = &g.services().events;
        let queued = events.queued(sid);
        let paused = events.queue_paused(sid);
        if include.has("resume") {
            let cursor = fields.get("attach").and_then(|row| row.get("cursor"));
            let running = events.running_client(sid);
            let resume = json!({"root":s.root,"cursor":cursor,"queued_turns":queued,"running_client_id":running,"queue_paused":paused});
            fields.insert("resume".into(), resume);
        }
        if include.has("queued") {
            fields.insert("queued_turns".into(), json!(queued));
            fields.insert("queue_paused".into(), json!(paused));
        }
    }
    fields
}

async fn open_session(
    g: &Gateway,
    req: &Request,
    s: &SessionFacts,
    include: &OpenSections,
    attach: Option<Value>,
) -> Result<Value, ApiError> {
    let sid = &s.session.id;
    let mut payload = soul(g, s);
    let mut fields = queue_sections(g, s, include, attach);
    agent_context(g, &mut payload).await?;
    if include.has("transcript") {
        let page = super::transcripts::transcript_page(g, req, sid, Some(20)).await?;
        fields.insert("transcript".into(), page);
    }
    if include.has("live_views") {
        let views = super::views::live_list(g, req, Some(sid)).await?;
        fields.insert("live_views".into(), views);
    }
    if include.has("model") {
        super::models::model_snapshot(g, s, req.method == "POST", &mut fields).await?;
    }
    if include.has("slashes") {
        let channel = super::extensions::slash_channel(req)?;
        let slashes = crate::turns::slashes::catalog(g, s, channel).await?;
        fields.insert("slashes".into(), slashes);
    }
    if include.has("keybindings") {
        let keys = g.services().extensions.keybindings(s).await?;
        fields.insert("keybindings".into(), json!({"keybindings":keys}));
    }
    if include.has("input_views") {
        fields.insert(
            "input_views".into(),
            json!({"requests":g.views().inputs(sid)}),
        );
    }
    if let Some(object) = payload.as_object_mut() {
        object.append(&mut fields);
    }
    Ok(payload)
}

/// A child session names its parent, leader and team, so its header leads back.
async fn agent_context(g: &Gateway, payload: &mut Value) -> Result<(), ApiError> {
    let Some(sid) = payload["id"].as_str().map(str::to_owned) else {
        return Ok(());
    };
    let Some(child) = g.services().store.agent_get(sid).await? else {
        return Ok(());
    };
    let agent = &mut payload["agent"];
    agent["role"] = json!("subagent");
    agent["interactive"] = json!(false);
    for key in [
        "parent_id",
        "leader_id",
        "team_id",
        "task",
        "iteration_budget",
        "iterations_used",
        "status",
    ] {
        if let Some(value) = child.get(key).filter(|v| !v.is_null()) {
            agent[key] = value.clone();
        }
    }
    Ok(())
}

fn list_of(value: &Value, message: &'static str) -> Result<Option<Vec<String>>, ApiError> {
    if value.is_null() {
        return Ok(None);
    }
    value
        .as_array()
        .and_then(|values| {
            values
                .iter()
                .map(|value| value.as_str().map(str::to_owned))
                .collect()
        })
        .map(Some)
        .ok_or_else(|| invalid(message))
}

fn create_error(message: &'static str) -> ApiError {
    invalid(message).public(message)
}

fn runtime_id(value: &Value) -> Result<Option<String>, ApiError> {
    // The source uses its default for false and null.
    if matches!(value, Value::Null | Value::Bool(false)) {
        return Ok(None);
    }
    if let Some(id) = value.as_str()
        && id.len() <= 40
        && let Some((first, rest)) = id.as_bytes().split_first()
        && first.is_ascii_lowercase()
        && rest
            .iter()
            .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit() || *b == b'-')
    {
        return Ok(Some(id.to_owned()));
    }
    // Do not echo structured input or text that can carry a credential assignment.
    let shown = match value {
        Value::Bool(_) | Value::Number(_) => value.to_string(),
        Value::String(s)
            if s.len() <= 80
                && s.bytes()
                    .all(|b| b.is_ascii_alphanumeric() || b"-_. /".contains(&b)) =>
        {
            // The wire error quotes the ID with the JSON writer, which escapes `/`.
            value.to_string().replace('/', "\\/")
        }
        _ => "[REDACTED]".to_owned(),
    };
    let message = format!(
        "Invalid runtime ID: {shown}. Use 1 to 40 lowercase letters, digits or hyphens. Start with a letter."
    );
    Err(ApiError::new(400, "invalid-runtime", "Invalid runtime ID").public(message))
}

fn create<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let include = OpenSections::parse(req)?;
        if include.has("slashes") {
            super::extensions::slash_channel(req)?;
        }
        if include.has("transcript") {
            super::transcripts::transcript_window(req, Some(20))?;
        }
        if include.has("live_views") {
            super::views::live_filters(req, true)?;
        }
        let b = req.body_json().await?;
        if b.get("is_child").is_some_and(|v| !v.is_boolean()) {
            return Err(create_error("is_child must be a boolean"));
        }
        if b["is_child"] == Value::Bool(true) {
            return Err(create_error(
                "is_child needs the bound session of an extension",
            ));
        }
        let group = text(&b["group_id"]);
        if !b["group_id"].is_null() && !b["group_id"].is_string() {
            return Err(create_error("group_id must be a session group id"));
        }
        let project = match &b["project_id"] {
            Value::Null => None,
            Value::String(id) if valid_uuid(id) => Some(id.to_ascii_lowercase()),
            Value::String(_)
            | Value::Bool(_)
            | Value::Number(_)
            | Value::Array(_)
            | Value::Object(_) => return Err(create_error("project_id must be a project id")),
        };
        if let Some(id) = &project
            && g.services().store.project_get(id.clone()).await?.is_none()
        {
            return Err(not_found("project", id));
        }
        if let Some(id) = &group {
            if !valid_uuid(id) {
                return Err(create_error("group_id must be a session group id"));
            }
            let found = g
                .services()
                .store
                .group_get(id.to_ascii_lowercase())
                .await?
                .ok_or_else(|| not_found("group", id))?;
            if project.as_ref().is_some_and(|id| id != &found.project_id) {
                return Err(create_error("group_id must belong to project_id"));
            }
        }
        let sources = list_of(
            &b["sources"],
            "sources must be a list of global and project",
        )?;
        if let Some(sources) = &sources {
            let mut unknown: Vec<_> = sources
                .iter()
                .filter(|source| !matches!(source.as_str(), "project" | "global"))
                .collect();
            unknown.sort();
            unknown.dedup();
            if !unknown.is_empty() {
                let names: Vec<_> = unknown.iter().map(|name| name.as_str()).collect();
                return Err(ApiError::new(
                    400,
                    "config/unknown-source",
                    format!(
                        "Unknown configuration source: {}. Use global or project.",
                        names.join(", ")
                    ),
                )
                .extra("sources", json!(names)));
            }
        }
        let extensions = list_of(
            &b["extensions"],
            "extensions must be a list of extension names",
        )?;
        let tools = list_of(&b["tools"], "tools must be a list of tool names")?;
        let raw_provider = &b["provider"];
        let raw_model = &b["model"];
        if [raw_provider, raw_model]
            .into_iter()
            .any(|v| !(v.is_null() || v.is_string()))
        {
            return Err(create_error("provider and model must be text"));
        }
        let pin = match (text(raw_provider), text(raw_model)) {
            (Some(p), Some(m)) => Some(
                g.services()
                    .routing
                    .validate_pin(ModelPin {
                        provider: p.trim().into(),
                        model: m.trim().into(),
                    })
                    .await?,
            ),
            _ if raw_provider.is_null() && raw_model.is_null() => None,
            _ => return Err(create_error("provider and model must be given together")),
        };
        let account = match &pin {
            Some(pin) => {
                super::models::pin_account(g, None, &pin.provider, field(&b, "account")).await?
            }
            None if field(&b, "account").is_null() => None,
            None => return Err(create_error("account needs a provider and a model")),
        };
        let key = b["idempotency_key"]
            .as_str()
            .filter(|s| (1..=200).contains(&s.encode_utf16().count()))
            .map(str::to_owned);
        if !b["idempotency_key"].is_null() && key.is_none() {
            return Err(create_error(
                "idempotency_key must be a string of 1 to 200 characters",
            ));
        }
        let client_extensions = b.get("client_extensions").cloned();
        let registration = if let Some(wire) = client_extensions.as_ref() {
            if key.is_some() {
                return Err(create_error("client_extensions cannot use idempotency_key"));
            }
            let Some(owner) = req
                .headers
                .get("x-vis-client-id")
                .filter(|_| g.has_named_lease(req))
                .map(str::to_owned)
            else {
                return Err(client::owner_error("A live client lease is required"));
            };
            Some((
                owner,
                client::Manifest::check(wire.clone(), &Names::default())?,
            ))
        } else {
            None
        };
        let key = key.filter(|key| !key.trim().is_empty());
        let replay = match &key {
            Some(key) => {
                g.services()
                    .store
                    .session_create_replay(key.clone())
                    .await?
            }
            None => None,
        };
        let SessionCreation { facts: s, is_new } = if let Some(replay) = replay {
            SessionCreation {
                facts: replay,
                is_new: false,
            }
        } else {
            let root = if b["root"].is_null() {
                None
            } else {
                let raw = b["root"]
                    .as_str()
                    .map_or_else(|| b["root"].to_string(), str::to_owned);
                Some(g.services().sessions.session_root(raw).await?)
            };
            let runtime_id = runtime_id(&b["runtime_id"])?;
            let mut input = g
                .services()
                .sessions
                .prepare(NewSession {
                    model_pref: pin.clone(),
                    root,
                    project_id: project,
                    group_id: group.map(|id| id.to_ascii_lowercase()),
                    channel: Some(b["channel"].as_str().unwrap_or("api").to_owned()),
                    title: b["title"].as_str().map(str::to_owned),
                    runtime_id,
                    external_id: b["external_id"].as_str().map(str::to_owned),
                    idempotency_key: key,
                    sources,
                    extensions,
                    tools,
                    client_extensions,
                    ..Default::default()
                })
                .await?;
            if input.model.is_none() {
                input.model = Some(g.services().routing.default_model().await?);
            }
            if registration.is_some() && !g.has_named_lease(req) {
                return Err(client::owner_error("A live client lease is required"));
            }
            g.services().store.session_create(input).await?
        };
        if is_new {
            if let Some((owner, manifest)) = registration.filter(|_| g.has_named_lease(req)) {
                let warnings = manifest.warnings();
                g.services()
                    .client_extensions
                    .attach_new(s.session.id.clone(), owner, manifest);
                warn_names(g, &s.session.id, warnings).await?;
            }
            g.services().events.created(&s);
            g.services().sessions.warm_prompt(&s);
            prewarm(g, &s);
        }
        let mut s = s;
        if let Some(pin) = pin {
            g.services()
                .store
                .session_pin_model(s.session.id.clone(), pin.clone(), account.clone())
                .await?;
            s.session.model_pref = Some(with_account(json!(pin), account));
        }
        let session = &s.session;
        let payload = if include.0.is_empty() {
            json!({"id":session.id, "channel":session.channel, "runtime_id":session.runtime_id,
                "title":session.title,"goal":session.goal,"external_id":session.external_id,
                "project_id":session.project_id,"group_id":session.group_id,"origin":session.origin})
        } else {
            let attach = snapshot_cursor(g, None, &include).await?;
            let mut payload = open_session(g, req, &s, &include, attach).await?;
            payload["external_id"] = json!(session.external_id);
            payload
        };
        Ok(Response::json(201, &payload))
    })
}

fn patch<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let raw = path_id(p, "sid");
        let b = req.body_json().await?;
        let s = lookup(g, &raw)
            .await?
            .ok_or_else(|| not_found("session", &raw))?;
        let id = s.session.id.clone();
        let update = if b.get("runtime_id").is_some() {
            const MESSAGE: &str = "A session's runtime cannot change";
            return Err(ApiError::new(400, "immutable-runtime", MESSAGE).public(MESSAGE));
        } else if let Some(v) = b.get("is_favorite") {
            SessionPatch::Favorite(truthy(v))
        } else if let Some(v) = b.get("archived") {
            let archiving = truthy(v);
            if archiving && g.services().events.working(&id) {
                return Err(busy(&id));
            }
            SessionPatch::Archive(archiving)
        } else if let Some(v) = b.get("project_id") {
            SessionPatch::Project(
                v.as_str()
                    .filter(|id| valid_uuid(id))
                    .map(str::to_ascii_lowercase),
            )
        } else if let Some(v) = b.get("root") {
            let path = v
                .as_str()
                .map(str::trim)
                .filter(|path| !path.is_empty())
                .ok_or_else(|| invalid("root must be a non-blank string"))?;
            let updated = working_tree::change_root(g, s, path).await?;
            return Ok(Response::json(200, &soul(g, &updated)));
        } else if let Some(v) = b.get("tools") {
            if s.session.archived_at.is_some() {
                return Err(ApiError::new(
                    409,
                    "session-archived",
                    "this session is archived and read-only - unarchive it to keep working",
                )
                .extra("session_id", id));
            }
            let tools = list_of(v, "tools must be a list of tool names")?
                .ok_or_else(|| invalid("tools must be a list of tool names"))?;
            g.services().sessions.set_tools(id, tools).await?;
            let updated = lookup(g, &raw)
                .await?
                .ok_or_else(|| not_found("session", &raw))?;
            return Ok(Response::json(200, &soul(g, &updated)));
        } else {
            SessionPatch::Title(text(&b["title"]).ok_or_else(|| {
                let message = "title must be a non-blank string";
                invalid(message).public(message)
            })?)
        };
        let is_title = matches!(update, SessionPatch::Title(_));
        let archiving = matches!(update, SessionPatch::Archive(true));
        let updated = g
            .services()
            .store
            .session_patch(id, update)
            .await?
            .ok_or_else(|| not_found("session", &raw))?;
        if is_title && let Some(title) = updated.session.title.as_deref() {
            g.services()
                .events
                .renamed(&updated.session.id, title)
                .await;
        }
        if archiving {
            release_held(g, updated.session.id.clone()).await;
        }
        Ok(Response::json(200, &soul(g, &updated)))
    })
}

fn delete<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, "sid");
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
pub(super) async fn release_deleted(g: &Gateway, id: String) {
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
    let deleted = g.services().store.session_delete(id).await?;
    g.services().events.deleted(&deleted).await;
    for id in deleted {
        // The store deleted the secrets of the session with it.
        g.secrets().borrow_mut().unload(&id);
        release_deleted(g, id).await;
    }
    Ok(())
}

fn release<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, "sid");
        if valid_uuid(&id) && !g.services().events.working(&id) {
            release_held(g, id).await;
        }
        Ok(Response::empty(204))
    })
}

fn context<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, "sid");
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
        let id = path_id(p, "sid");
        if !valid_uuid(&id) {
            return Err(not_found("session", &id));
        }
        let interactive = match req.query_raw("interactive").as_deref() {
            Some("true") => Some(true),
            Some("false") => Some(false),
            None => None,
            Some(_) => {
                return Err(ApiError::new(
                    400,
                    "invalid-query",
                    "interactive must be true or false",
                ));
            }
        };
        let s = lookup(g, &id)
            .await?
            .ok_or_else(|| not_found("session", &id))?;
        let opts = PromptOptions {
            runtime: req.query_str("runtime"),
            audience: req.query_str("audience"),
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
        response.headers.insert("server-timing", timing);
        Ok(response)
    })
}

fn read<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, "sid");
        let b = req.body_json().await?;
        let s = lookup(g, &id)
            .await?
            .ok_or_else(|| not_found("session", &id))?;
        let raw = &b["seen_answers"];
        let seen = if raw.is_null() {
            s.answer_count
        } else if let Some(n) = raw.as_i64() {
            n.max(0)
        } else if let Some(n) = raw.as_f64() {
            (n as i64).max(0)
        } else {
            raw.as_str()
                .map(str::trim)
                .filter(|s| s.bytes().all(|b| b.is_ascii_digit()))
                .and_then(|s| s.parse().ok())
                .ok_or_else(|| invalid("seen_answers must be a whole number of answers"))?
        };
        let id = s.session.id;
        let held = g
            .services()
            .store
            .session_mark_read("local".into(), id.clone(), seen)
            .await?
            .unwrap_or(0);
        answer(
            200,
            json!({"session_id":id,"reader":"local","seen_answers":held,"is_unread":s.answer_count > held}),
        )
    })
}

pub(super) fn listed(g: &Gateway, s: &SessionFacts, dirty: &BTreeSet<String>) -> bool {
    s.session
        .title
        .as_ref()
        .is_some_and(|s| !s.trim().is_empty())
        || s.turn_count > 0
        || s.session.favorite_rank.is_some()
        || g.services().events.working(&s.session.id)
        || dirty.contains(&s.session.id)
}

pub(super) fn ids(req: &Request, name: &str) -> BTreeSet<String> {
    req.query_str(name)
        .unwrap_or_default()
        .split(',')
        .map(str::trim)
        .filter(|s| valid_uuid(s))
        .map(str::to_ascii_lowercase)
        .collect()
}

/// The list position of a session: band, key, name, id.
type Rank<'a> = (i64, i64, String, &'a str);

/// How the `session_order` setting sorts lists. Only `Recent` moves rows when work happens.
#[derive(Clone, Copy, PartialEq)]
enum Order {
    Recent,
    Created,
    Name,
}

impl Order {
    /// The setting value, sent with each list so clients sort a cached page the same way.
    fn name(self) -> &'static str {
        match self {
            Order::Recent => "recent",
            Order::Created => "created",
            Order::Name => "name",
        }
    }
}

async fn order(g: &Gateway) -> Order {
    let settings = g.services().store.settings_read(SettingOwner::Global).await;
    match settings
        .as_ref()
        .ok()
        .and_then(|row| row.get("session_order"))
        .and_then(Value::as_str)
    {
        Some("created") => Order::Created,
        Some("name") => Order::Name,
        _ => Order::Recent,
    }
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
fn sort_key(s: &SessionFacts, order: Order) -> (i64, String) {
    match order {
        Order::Recent => (s.last_activity_ms.wrapping_neg(), String::new()),
        Order::Created => (s.session.created_at.wrapping_neg(), String::new()),
        Order::Name => {
            let title = s.session.title.as_deref().unwrap_or_default().trim();
            (i64::from(title.is_empty()), title.to_lowercase())
        }
    }
}

fn rank<'a>(g: &Gateway, s: &'a SessionFacts, dirty: &BTreeSet<String>, order: Order) -> Rank<'a> {
    let id = s.session.id.as_str();
    if let Some(at) = s.session.favorite_rank {
        return (0, at, String::new(), id);
    }
    // Drafts and running sessions come first only in recency order. Elsewhere they would jump.
    let band = if order != Order::Recent {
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

fn rows(g: &Gateway, facts: &[&SessionFacts], marks: &BTreeMap<String, i64>) -> Vec<Value> {
    facts
        .iter()
        .map(|s| {
            let mut row = soul(g, s);
            let live = row.get("live").and_then(Value::as_bool) == Some(true);
            let unread = unread_answers(s, marks, live);
            row["unread_answers"] = json!(unread);
            row["is_unread"] = json!(unread > 0);
            row
        })
        .collect()
}

fn shelf_counts(
    g: &Gateway,
    facts: &[&SessionFacts],
    marks: &BTreeMap<String, i64>,
    archived_groups: &BTreeSet<String>,
) -> Vec<Value> {
    let mut order = Vec::new();
    let mut groups = BTreeMap::<&str, [usize; 5]>::new();
    for s in facts {
        let Some(id) = s.session.group_id.as_deref() else {
            continue;
        };
        let counts = groups.entry(id).or_insert_with(|| {
            order.push(id);
            [0; 5]
        });
        counts[0] += 1;
        if s.session.archived_at.is_some() || archived_groups.contains(id) {
            continue;
        }
        let live = g.services().events.current_turn(&s.session.id).is_some();
        if g.services().events.awaiting(&s.session.id) {
            counts[2] += 1;
        } else if live {
            counts[1] += 1;
        }
        if unread_answers(s, marks, live) > 0 {
            let slot = if s.was_failed || s.was_interrupted {
                4
            } else {
                3
            };
            if let Some(count) = counts.get_mut(slot) {
                *count += 1;
            }
        }
    }
    order.into_iter().map(|id| {
        let [sessions, live, awaiting, unread, stopped] = groups.get(id).copied().unwrap_or_default();
        json!({"group_id":id,"sessions":sessions,"live":live,"awaiting":awaiting,"unread":unread,"stopped":stopped})
    }).collect()
}

fn list<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let archive = archived(req)?;
        let empty = req
            .query_str("include_empty")
            .map(|s| s.to_ascii_lowercase());
        if !matches!(empty.as_deref(), None | Some("true" | "false")) {
            return Err(invalid("include_empty must be true or false"));
        }
        let after = req.query_raw("after").filter(|s| !s.is_empty());
        let at = after.as_deref().and_then(cursor);
        let limit_raw = req.query_raw("limit");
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
        let shelf_raw = req.query_raw("shelf_limit");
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
        let dirty = ids(req, "dirty");
        let wanted = ids(req, "ids");
        let root = req.query_raw("root");
        let project = req.query_str("project_id");
        let group = req.query_str("group_id");
        let prefix = req.query_str("id_prefix");
        let grouped = req.query_str("grouped");
        let aside = grouped.as_deref() == Some("aside");
        let project_cut = root.is_some() || project.is_some();
        let pid = if let Some(p) = &project {
            Some(p.clone())
        } else if let Some(raw) = &root {
            if raw.is_empty() {
                None
            } else {
                let root = g.services().sessions.canonical_root(raw.clone()).await?;
                Some(
                    g.services()
                        .store
                        .project_by_root(None, root)
                        .await?
                        .map(|p| p.id)
                        .unwrap_or_default(),
                )
            }
        } else {
            None
        };
        let group_limit = req.query_str("group_limit").and_then(|s| s.parse().ok());
        let group_offset = req.query_str("group_offset").and_then(|s| s.parse().ok());
        let wall = if aside && project_cut && (group_limit.is_some() || after.is_none()) {
            Some(
                groups::page(
                    g,
                    pid.clone().filter(|s| valid_uuid(s)),
                    archive,
                    group_limit,
                    group_offset,
                )
                .await?,
            )
        } else {
            None
        };
        let mut limit = limit.or_else(|| {
            (!(project_cut || group.is_some() || prefix.is_some() || !wanted.is_empty()))
                .then_some(20)
        });
        limit = limit.map(|n| n.max(0));
        let all = g.services().store.session_list(Default::default()).await?;
        let archived_groups: BTreeSet<_> = if archive != Archive::Include || shelf.is_some() {
            g.services()
                .store
                .group_list(None, Archive::Only)
                .await?
                .into_iter()
                .map(|g| g.id)
                .collect()
        } else {
            BTreeSet::new()
        };
        let mut candidates: Vec<_> = all
            .iter()
            .filter(|s| {
                let r = &s.session;
                let is_archived = r.archived_at.is_some()
                    || r.group_id
                        .as_ref()
                        .is_some_and(|id| archived_groups.contains(id));
                (empty.as_deref() == Some("true") || listed(g, s, &dirty))
                    && (!project_cut || r.project_id == pid)
                    && group
                        .as_ref()
                        .is_none_or(|id| r.group_id.as_ref() == Some(id))
                    && prefix
                        .as_ref()
                        .is_none_or(|prefix| r.id.starts_with(prefix))
                    && (wanted.is_empty() || wanted.contains(&r.id))
                    && match archive {
                        Archive::Include => true,
                        Archive::Exclude => !is_archived,
                        Archive::Only => is_archived,
                    }
            })
            .collect();
        let order = order(g).await;
        candidates.sort_unstable_by_key(|s| rank(g, s, &dirty, order));
        let awaiting: Vec<_> = candidates
            .iter()
            .copied()
            .filter(|s| g.services().events.awaiting(&s.session.id))
            .collect();
        let mut shelved = Vec::new();
        let mut unshelved = Vec::new();
        if aside {
            let mut shown = BTreeMap::<&str, usize>::new();
            for s in &candidates {
                if let Some(id) = s.session.group_id.as_deref() {
                    if group_limit.is_some()
                        && wall.as_ref().is_some_and(|w| {
                            !w["groups"].as_array().is_some_and(|rows| {
                                rows.iter().any(|r| r["id"].as_str() == Some(id))
                            })
                        })
                    {
                        continue;
                    }
                    let n = shown.entry(id).or_default();
                    if shelf.is_none_or(|cap| *n < cap) {
                        shelved.push(*s);
                        *n += 1;
                    } else {
                        unshelved.push(*s);
                    }
                }
            }
            candidates.retain(|s| s.session.group_id.is_none());
        }
        let total = candidates.len();
        if let Some(at) = at {
            candidates.retain(|s| rank(g, s, &dirty, order) > at);
        }
        let more = limit.is_some_and(|n| candidates.len() > n as usize);
        if let Some(n) = limit {
            candidates.truncate(n as usize);
        }
        let next = if more {
            candidates
                .last()
                .map(|s| cursor_text(&rank(g, s, &dirty, order)))
        } else {
            None
        };
        let marks = g
            .services()
            .store
            .session_read_marks("local".into())
            .await?;
        let mut payload = json!({"sessions":rows(g,&candidates,&marks),"awaiting":rows(g,&awaiting,&marks),"root":root,"total":total,"limit":limit,"after":after,"next_cursor":next,"has_more":more,"order":order.name()});
        if aside && after.is_none() {
            payload["grouped"] = json!(rows(g, &shelved, &marks));
            if !unshelved.is_empty() {
                payload["grouped_rest"] =
                    json!(shelf_counts(g, &unshelved, &marks, &archived_groups));
            }
        }
        if after.is_none() {
            payload["overview"] = projects::overview(g, &all, &dirty).await?;
            if !project_cut
                && group.is_none()
                && wanted.is_empty()
                && prefix.is_none()
                && archive == Archive::Exclude
            {
                payload["session_groups"] = json!(
                    g.services()
                        .store
                        .group_list(None, Archive::Exclude)
                        .await?
                );
            }
            if let Some(wall) = wall {
                payload["session_group_page"] = wall;
            }
        }
        let visible = candidates
            .iter()
            .chain(&awaiting)
            .chain(shelved.iter().filter(|_| after.is_none()))
            .chain(&unshelved)
            .copied();
        seed_first_sight(g, visible, &marks).await;
        let stable = |key: &str| {
            payload[key]
                .as_array()
                .into_iter()
                .flatten()
                .map(|row| {
                    let mut row = row.clone();
                    if let Some(map) = row.as_object_mut() {
                        map.remove("server_time_ms");
                    }
                    row
                })
                .collect::<Vec<_>>()
        };
        let mut overview = payload["overview"].clone();
        if let Some(map) = overview.as_object_mut() {
            map.remove("server_time_ms");
        }
        let parts = json!([
            total,
            limit,
            root,
            after,
            stable("sessions"),
            stable("awaiting"),
            stable("grouped"),
            overview,
            payload["session_groups"],
            payload["session_group_page"]
        ]);
        Ok(validated(req, &payload, &parts))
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
    let projects = g
        .services()
        .store
        .project_list(None, Archive::Include)
        .await?;
    Ok(Some(
        projects
            .into_iter()
            .filter(|p| p.root.as_deref() == Some(root))
            .map(|p| p.id)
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

async fn archive_groups(g: &Gateway) -> Result<BTreeSet<String>, ApiError> {
    Ok(g.services()
        .store
        .group_list(None, Archive::Only)
        .await?
        .into_iter()
        .map(|group| group.id)
        .collect())
}

fn is_archived(s: &SessionFacts, groups: &BTreeSet<String>) -> bool {
    s.session.archived_at.is_some()
        || s.session
            .group_id
            .as_ref()
            .is_some_and(|id| groups.contains(id))
}

fn recent(s: &SessionFacts, order: Order) -> Rank<'_> {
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
            .query_raw("limit")
            .map(|s| s.trim().parse::<i64>().map_err(|_| bad()))
            .transpose()?
            .unwrap_or(50)
            .clamp(1, 1000) as usize;
        let after = req.query_raw("after").filter(|s| !s.is_empty());
        let at = after
            .as_deref()
            .map(|s| cursor(s).ok_or_else(bad))
            .transpose()?;
        let root = req.query_raw("root");
        let roots = project_roots(g, root.as_deref()).await?;
        let project = req.query_raw("project_id").filter(|s| !s.is_empty());
        let groups = req.query_raw("group_ids").map(|_| ids(req, "group_ids"));
        let dirty = ids(req, "dirty");
        let query = req.query_raw("q").unwrap_or_default();
        let channel = req.query_raw("channel").filter(|s| s != "all");
        let all = g
            .services()
            .store
            .session_list(SessionLookup {
                channel: channel.clone(),
            })
            .await?;
        let archived_groups = if archive == Archive::Include {
            BTreeSet::new()
        } else {
            archive_groups(g).await?
        };
        let mut candidates: Vec<_> = all
            .iter()
            .filter(|s| {
                matches_root(s, root.as_deref(), &roots)
                    && project
                        .as_ref()
                        .is_none_or(|id| s.session.project_id.as_ref() == Some(id))
                    && groups.as_ref().is_none_or(|ids| {
                        s.session
                            .group_id
                            .as_ref()
                            .is_some_and(|id| ids.contains(id))
                    })
            })
            .collect();
        let mut hits = if query.trim().is_empty() {
            None
        } else {
            let scope = (root.is_some() || project.is_some() || groups.is_some())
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
                    Archive::Include => true,
                    Archive::Only => is_archived(s, &archived_groups),
                    Archive::Exclude => !is_archived(s, &archived_groups),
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
        let mut listed = rows(g, &candidates, &marks);
        if let Some(hits) = &mut hits {
            for (row, facts) in listed.iter_mut().zip(&candidates) {
                row["match"] = hits.remove(&facts.session.id).unwrap_or_default();
            }
        }
        seed_first_sight(g, candidates, &marks).await;
        answer(
            200,
            json!({"query":query,"sessions":listed,
            "total":total,"limit":limit,"next_cursor":next,"has_more":more,"order":order.name()}),
        )
    })
}

fn bulk_archive<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let body = req.body_json().await?;
        if !body.is_object() {
            return Err(ApiError::new(
                400,
                "invalid-body",
                "the body must be a JSON object",
            ));
        }
        let root = body.get("root").map(|v| v.as_str().unwrap_or_default());
        let project = body["project_id"].as_str().filter(|s| !s.is_empty());
        let ids = list_of(&body["ids"], "ids must be a list of session ids")
            .map_err(|_| ApiError::new(400, "invalid-ids", "ids must be a list of session ids"))?
            .map(|ids| ids.into_iter().collect::<BTreeSet<_>>());
        if root.is_none() && project.is_none() && ids.is_none() {
            return Err(ApiError::new(
                400,
                "invalid-scope",
                "name the sessions with root, project_id or ids",
            ));
        }
        let dry = body["dry_run"].as_bool() == Some(true);
        let loose = body["loose"].as_bool() == Some(true);
        let roots = project_roots(g, root).await?;
        let archived_groups = archive_groups(g).await?;
        let all = g.services().store.session_list(Default::default()).await?;
        let dirty = BTreeSet::new();
        let mut active: Vec<_> = all
            .iter()
            .filter(|s| {
                listed(g, s, &dirty)
                    && !is_archived(s, &archived_groups)
                    && matches_root(s, root, &roots)
                    && project.is_none_or(|p| s.session.project_id.as_deref() == Some(p))
                    && (!loose || s.session.group_id.is_none())
                    && ids.as_ref().is_none_or(|ids| ids.contains(&s.session.id))
            })
            .collect();
        active.sort_unstable_by_key(|s| rank(g, s, &dirty, Order::Recent));
        let (archived, working) = archive_idle(g, active, dry).await?;
        answer(
            200,
            json!({"archived":archived,"working":working,"dry_run":dry}),
        )
    })
}

/// Archive the sessions that do not work now, and release what they hold.
/// A dry run only sorts them.
async fn archive_idle<'a>(
    g: &Gateway,
    sessions: Vec<&'a SessionFacts>,
    dry: bool,
) -> Result<(Vec<&'a String>, Vec<&'a String>), ApiError> {
    let mut working = Vec::new();
    let mut archived = Vec::new();
    for s in sessions {
        let id = &s.session.id;
        if g.services().events.working(id) {
            working.push(id);
        } else if dry {
            archived.push(id);
        } else if g
            .services()
            .store
            .session_patch(id.clone(), SessionPatch::Archive(true))
            .await?
            .is_some()
        {
            release_held(g, id.clone()).await;
            archived.push(id);
        }
    }
    Ok((archived, working))
}

async fn seed_first_sight<'a>(
    g: &Gateway,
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
            .session_seed_read_marks("local".into(), fresh)
            .await;
    }
}

fn usage<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, "sid");
        if !valid_uuid(&id) {
            return Err(not_found("session", &id));
        }
        answer(200, session_usage(g, &id).await?)
    })
}

pub(crate) async fn session_usage(g: &Gateway, id: &str) -> Result<Value, ApiError> {
    let usage = g
        .services()
        .store
        .session_usage(id.to_ascii_lowercase())
        .await?
        .map(usage_metrics);
    Ok(json!({"usage":usage}))
}
pub(super) fn cache_metrics(mut usage: Value) -> Value {
    let count = |key| usage[key].as_i64().unwrap_or_default();
    let input = count("input_tokens");
    let ready = count("prompt_cache_reusable_tokens");
    let read = count("input_cache_read_tokens");
    let reused = count("prompt_cache_reused_tokens");
    let estimated = count("prompt_cache_estimated_sample_count");
    usage["reusable_prefix_estimated"] = json!(estimated > 0);
    let percent = |a, b| ((100.0 * a as f64 / b as f64).round() as i64).min(100);
    if input > 0 {
        usage["cache_read_share_percent"] = json!(percent(read, input));
    }
    if ready > 0 {
        usage["reusable_prefix_coverage_percent"] = json!(percent(reused, ready));
    }
    usage
}

pub(super) fn usage_metrics(usage: Value) -> Value {
    let mut usage = cache_metrics(usage);
    if let Some(health) = usage.get_mut("health") {
        health_metrics(health);
    }
    usage
}

/// Scale the local breakdown so its rows add up to the reported input. Each
/// row ends at the rounded-down share of the running total, so rows keep their
/// shares and the last one ends at the input.
fn split_reported(rows: &mut [Value], input: u64) {
    let tokens = |row: &Value| {
        row.get("tokens")
            .and_then(Value::as_u64)
            .unwrap_or_default()
    };
    let total = rows
        .iter()
        .map(|row| u128::from(tokens(row)))
        .fold(0, u128::saturating_add);
    let (mut seen, mut given) = (0_u128, 0_u64);
    for row in rows.iter_mut().filter(|_| input > 0) {
        seen = seen.saturating_add(u128::from(tokens(row)));
        let Some(upto) = seen.saturating_mul(u128::from(input)).checked_div(total) else {
            return;
        };
        let upto = u64::try_from(upto).unwrap_or(u64::MAX);
        if let Some(map) = row.as_object_mut() {
            map.insert("tokens".into(), json!(upto.saturating_sub(given)));
        }
        given = upto;
    }
}

fn health_metrics(health: &mut Value) {
    // The cache status belongs to turn utilization, not to request health.
    if let Some(map) = health.as_object_mut() {
        map.remove("prompt_cache");
    }
    let input = health
        .get("last_request_tokens")
        .and_then(Value::as_u64)
        .unwrap_or_default();
    crate::store::context::budget_metrics(health, input);
    for key in [
        "estimated_input_tokens",
        "estimate_difference_tokens",
        "estimate_difference_percent",
    ] {
        if let Some(map) = health.as_object_mut() {
            map.remove(key);
        }
    }
    if let Some(rows) = health.get_mut("breakdown").and_then(Value::as_array_mut) {
        split_reported(rows, input);
    }
    if let Some(roots) = health["roots"].as_array() {
        let len = roots.len();
        let ready = roots
            .iter()
            .filter(|root| root["guidance"]["status"] == "available")
            .count();
        health["root_count"] = json!(len);
        health["estimated_root_count"] = json!(ready);
    }
}

#[cfg(test)]
mod usage_tests {
    use super::*;

    struct Child;
    impl crate::store::Store for Child {
        fn agent_get(&self, id: String) -> crate::store::StoreFuture<'_, Option<Value>> {
            let row = (id == "child").then(|| {
                json!({"session_id":"child","parent_id":"lead","leader_id":"lead",
                       "team_id":"t1","status":"completed","iteration_budget":8,"files":null})
            });
            Box::pin(async move { Ok(row) })
        }
    }

    fn gateway() -> Gateway {
        use crate::{
            Config, Ports,
            ports::Readiness,
            services::Services,
            testing::{CountedIds, InlineSpawner, ManualClock},
        };
        use std::rc::Rc;
        Gateway::with_services(
            Config::default(),
            Ports {
                clock: Rc::new(ManualClock::default()),
                random: Rc::new(CountedIds::default()),
                spawner: Rc::new(InlineSpawner),
            },
            Readiness::Ready,
            Services {
                store: Rc::new(Child),
                ..Services::default()
            },
        )
    }

    #[test]
    fn a_child_session_names_its_parent() {
        let g = gateway();
        let mut child = json!({"id":"child","agent":{"role":"leader","session_id":"child","leader_id":"child"}});
        crate::testing::ready(agent_context(&g, &mut child)).unwrap();
        assert_eq!(child["agent"]["role"], "subagent");
        assert_eq!(child["agent"]["interactive"], false);
        assert_eq!(child["agent"]["parent_id"], "lead");
        assert_eq!(child["agent"]["leader_id"], "lead");
        assert_eq!(child["agent"]["team_id"], "t1");
        assert!(child["agent"].get("files").is_none());
        let mut leader =
            json!({"id":"lead","agent":{"role":"leader","session_id":"lead","leader_id":"lead"}});
        crate::testing::ready(agent_context(&g, &mut leader)).unwrap();
        assert_eq!(leader["agent"]["role"], "leader");
        assert!(leader["agent"].get("parent_id").is_none());
    }

    #[test]
    fn usage_health_has_roots_and_no_cache_status() {
        let usage = usage_metrics(json!({"health":{
            "last_request_tokens":30,"budget_tokens":100,"reminder_tokens":75,
            "model_input_limit":200,"prompt_cache":{"kind":"provider-prompt-cache"},
            "roots":[{"path":"/a","guidance":{"status":"missing"}},
                     {"path":"/b","guidance":{"status":"available","tokens":3}}]}}));
        let health = &usage["health"];
        assert!(health.get("prompt_cache").is_none());
        assert_eq!(health["root_count"], 2);
        assert_eq!(health["estimated_root_count"], 1);
    }

    #[test]
    fn logical_breakdown_matches_the_reported_shares_seen_by_clients() {
        let fixture: Value = serde_json::from_str(include_str!(
            "../../../../../contract/fixtures/session-health.json"
        ))
        .unwrap();
        let case = fixture["cases"]
            .as_array()
            .unwrap()
            .iter()
            .find(|row| row["name"] == "logical message sources")
            .unwrap();
        let usage = usage_metrics(json!({"health": case["recorded_health"]}));
        assert_eq!(usage["health"]["breakdown"], case["health"]["breakdown"]);
    }

    #[test]
    fn usage_health_splits_the_reported_input_by_the_local_shares() {
        let usage = usage_metrics(json!({"health":{
            "last_request_tokens":100,"budget_tokens":1000,
            "estimated_input_tokens":60,"estimate_difference_tokens":-40,
            "breakdown":[{"label":"System","tokens":10},{"label":"Messages","tokens":20},
                         {"label":"Tools","tokens":30}]}}));
        let health = &usage["health"];
        let split: Vec<_> = health["breakdown"]
            .as_array()
            .unwrap()
            .iter()
            .map(|row| row["tokens"].as_u64().unwrap())
            .collect();
        assert_eq!(split, [16, 34, 50]);
        assert!(health.get("estimated_input_tokens").is_none());
        assert!(health.get("estimate_difference_tokens").is_none());
    }
}
