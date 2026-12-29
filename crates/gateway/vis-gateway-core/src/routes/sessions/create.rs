//! Create a session.

use super::{
    super::common::*, OpenSections, extensions, fields, list_of, models, open_session, prewarm,
    snapshot_cursor, spaces, transcripts, views, warn_names,
};
use crate::{
    ApiError, Gateway, Params, Request, Response,
    extensions::client,
    services::ApiFuture,
    store::{ArchiveFilter, ModelPin, NewSession, SessionCreation, StoreError},
};
use serde::Deserialize;
use serde_json::Value;
use vis_contract::{
    nullable::Nullable,
    open::or_default,
    projects::Project,
    sessions::{ModelPref, SessionCreated},
};

fn create_error(message: &'static str) -> ApiError {
    invalid(message).public(message)
}

/// The body as the client sent it. `CreateRequest::read` checks each field.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Body {
    is_child: Nullable<Value>,
    space_ids: Value,
    project_id: Value,
    sources: Value,
    extensions: Value,
    provider: Value,
    model: Value,
    account: Value,
    idempotency_key: Value,
    client_extensions: Nullable<Value>,
    root: Value,
    runtime_id: Value,
    #[serde(deserialize_with = "or_default")]
    channel: Option<String>,
    #[serde(deserialize_with = "or_default")]
    title: Option<String>,
    #[serde(deserialize_with = "or_default")]
    external_id: Option<String>,
}

/// A request whose fields are right on their own.
struct CreateRequest {
    /// The owner row of a member. `None` is the owner of the gateway.
    owner: Option<String>,
    project_id: Option<String>,
    space_ids: Vec<String>,
    sources: Option<Vec<String>>,
    extensions: Option<Vec<String>>,
    pin: Option<ModelPin>,
    /// The provider of the pin decides if it is right.
    account: Value,
    key: Option<String>,
    client_extensions: Option<Value>,
    root: Option<String>,
    /// A retry keeps the first runtime, so only a new session checks it.
    runtime_id: Value,
    channel: String,
    title: Option<String>,
    external_id: Option<String>,
}

impl CreateRequest {
    fn read(body: Value) -> Result<Self, ApiError> {
        let body: Body = fields(body);
        match body.is_child {
            Nullable::Absent | Nullable::Value(Value::Bool(false)) => {}
            Nullable::Value(Value::Bool(true)) => {
                return Err(create_error(
                    "is_child needs the bound session of an extension",
                ));
            }
            Nullable::Null | Nullable::Value(_) => {
                return Err(create_error("is_child must be a boolean"));
            }
        }
        let space_ids = list_of(&body.space_ids, "space_ids must be a list of Space ids")?;
        let project_id = match &body.project_id {
            Value::Null => None,
            id => Some(
                id.as_str()
                    .filter(|id| valid_uuid(id))
                    .map(str::to_ascii_lowercase)
                    .ok_or_else(|| create_error("project_id must be a project id"))?,
            ),
        };
        let extensions = "extensions must be a list of extension names";
        let sources = sources(&body.sources)?;
        let extensions = list_of(&body.extensions, extensions)?;
        let pin = pin(&body.provider, &body.model)?;
        if pin.is_none() && !body.account.is_null() {
            return Err(create_error("account needs a provider and a model"));
        }
        let client_extensions = body
            .client_extensions
            .given()
            .map(Option::unwrap_or_default);
        let key = key(&body.idempotency_key)?;
        if key.is_some() && client_extensions.is_some() {
            return Err(create_error("client_extensions cannot use idempotency_key"));
        }
        Ok(Self {
            owner: None,
            project_id,
            space_ids: space_ids.unwrap_or_default(),
            sources,
            extensions,
            pin,
            account: body.account,
            key: key.filter(|key| !key.trim().is_empty()),
            client_extensions,
            root: match body.root {
                Value::Null => None,
                Value::String(root) => Some(root),
                other => Some(other.to_string()),
            },
            runtime_id: body.runtime_id,
            channel: body.channel.unwrap_or_else(|| "api".into()),
            title: body.title,
            external_id: body.external_id,
        })
    }

    /// The request of a member. It names an own project and a title, nothing that
    /// reaches the machine, the accounts or the extensions of the gateway owner.
    async fn of_member(mut self, g: &Gateway, owner: &str) -> Result<Self, ApiError> {
        let is_plain = self.root.is_none()
            && self.pin.is_none()
            && self.sources.is_none()
            && self.extensions.is_none()
            && self.client_extensions.is_none()
            && self.external_id.is_none()
            && self.runtime_id.is_null()
            && self.space_ids.is_empty()
            && matches!(self.channel.as_str(), "api" | "web");
        if !is_plain {
            return Err(crate::member_closed());
        }
        if self
            .title
            .as_ref()
            .is_some_and(|title| title.encode_utf16().count() > 200)
        {
            return Err(create_error("title must have at most 200 characters"));
        }
        let mut own = g
            .services()
            .store
            .project_list(Some(owner.to_owned()), ArchiveFilter::Exclude)
            .await?;
        if let Some(id) = &self.project_id {
            own.retain(|project| project.id == *id);
            if own.is_empty() {
                return Err(not_found("project", id));
            }
        }
        let [project] = own.as_slice() else {
            return Err(create_error("project_id must name one of your projects"));
        };
        self.project_id = Some(project.id.clone());
        self.owner = Some(owner.to_owned());
        Ok(self)
    }

    /// The project that the request names, by its id or by its stored folder.
    async fn known_project(&self, g: &Gateway, req: &Request) -> Result<Option<Project>, ApiError> {
        let store = &g.services().store;
        let owner = self.owner.as_deref().unwrap_or("local");
        let id = match (&self.project_id, &self.root) {
            (Some(id), _) => Some(id.clone()),
            // Older clients send the project's path instead of its id. This lookup
            // compares stored text and does not resolve any filesystem aliases.
            (None, Some(root)) if req.is_remote_host() => {
                store
                    .project_id_by_root(Some(owner.into()), root.clone())
                    .await?
            }
            _ => None,
        };
        let Some(id) = id else { return Ok(None) };
        let project = store.project_get(id.clone()).await?;
        let project = project.filter(|project| project.owner_id == owner);
        if project.is_none() && self.project_id.is_some() {
            return Err(not_found("project", &id));
        }
        Ok(project)
    }

    /// Resolve a known project without treating its stored folder as a new host input.
    async fn place(&mut self, g: &Gateway, req: &Request) -> Result<Option<String>, ApiError> {
        let mut stored_root = None;
        if let Some(project) = self.known_project(g, req).await? {
            if self.root.is_none() && project.root.is_none() {
                return Err(create_error("A session in a project needs a folder."));
            }
            if req.is_remote_host()
                && self.owner.is_none()
                && (self.root.is_none() || self.root == project.root)
            {
                stored_root = project.root;
                self.project_id.get_or_insert(project.id);
            }
        }
        if stored_root.is_none() && (self.root.is_some() || self.project_id.is_none()) {
            req.check_host_folder(self.root.as_deref().map(str::trim))
                .await?;
        }
        for id in &mut self.space_ids {
            *id = spaces::existing(g, id).await?;
        }
        Ok(stored_root)
    }

    /// The model that the client pins, with its account.
    async fn model(&mut self, g: &Gateway) -> Result<Option<ModelPref>, ApiError> {
        let Some(pin) = self.pin.take() else {
            return Ok(None);
        };
        let pin = g.services().routing.validate_pin(pin).await?;
        let account = models::pin_account(g, None, &pin.provider, &self.account).await?;
        self.pin = Some(pin.clone());
        Ok(Some(ModelPref {
            provider: pin.provider,
            model: pin.model,
            account,
        }))
    }

    async fn session(
        self,
        g: &Gateway,
        stored_root: Option<String>,
        client_extensions: Option<client::Manifest>,
    ) -> Result<NewSession, ApiError> {
        let root = match (&stored_root, self.root) {
            (Some(root), _) => Some(root.clone()),
            (None, Some(root)) => Some(g.services().sessions.session_root(root).await?),
            (None, None) => None,
        };
        let project_id = self.project_id.clone();
        let new = NewSession {
            owner: self.owner,
            model_pref: self.pin,
            root,
            project_id: self.project_id,
            space_ids: self.space_ids,
            channel: Some(self.channel),
            title: self.title,
            runtime_id: runtime_id(&self.runtime_id)?,
            external_id: self.external_id,
            idempotency_key: self.key,
            sources: self.sources,
            extensions: self.extensions,
            client_extensions,
            ..NewSession::default()
        };
        let is_member = new.is_member();
        // The cause can name files and settings of the gateway owner. The host logs it.
        let prepared = g.services().sessions.prepare(new).await;
        let mut new = prepared.map_err(|error| {
            if is_member {
                ApiError::new(
                    503,
                    "session-unavailable",
                    "The gateway cannot start a session now. Ask its owner.",
                )
            } else {
                error
            }
        })?;
        if stored_root.is_some() {
            if new.root != stored_root || new.project_id != project_id {
                return Err(project_changed());
            }
            new.require_project_root = true;
        }
        if new.model.is_none() {
            // Without a reachable provider the first turn picks the model.
            new.model = match g.services().routing.default_model().await {
                Ok(model) => Some(model),
                Err(error) if is_member || error.is_no_provider() => None,
                Err(error) => return Err(error),
            };
        }
        Ok(new)
    }
}

fn project_changed() -> ApiError {
    ApiError::new(
        409,
        "session/project-changed",
        "The project folder changed. Try again.",
    )
}

fn sources(value: &Value) -> Result<Option<Vec<String>>, ApiError> {
    let sources = list_of(value, "sources must be a list of global and project")?;
    let mut unknown: Vec<_> = sources
        .iter()
        .flatten()
        .map(String::as_str)
        .filter(|source| !matches!(*source, "project" | "global"))
        .collect();
    unknown.sort_unstable();
    unknown.dedup();
    if unknown.is_empty() {
        return Ok(sources);
    }
    let message = format!(
        "Unknown configuration source: {}. Use global or project.",
        unknown.join(", ")
    );
    Err(ApiError::new(400, "config/unknown-source", message).extra("sources", unknown))
}

fn pin(provider: &Value, model: &Value) -> Result<Option<ModelPin>, ApiError> {
    let is_text = |value: &Value| value.is_null() || value.is_string();
    if !(is_text(provider) && is_text(model)) {
        return Err(create_error("provider and model must be text"));
    }
    match (text(provider), text(model)) {
        (Some(provider), Some(model)) => Ok(Some(ModelPin {
            provider: provider.trim().into(),
            model: model.trim().into(),
        })),
        _ if provider.is_null() && model.is_null() => Ok(None),
        _ => Err(create_error("provider and model must be given together")),
    }
}

fn key(value: &Value) -> Result<Option<String>, ApiError> {
    if value.is_null() {
        return Ok(None);
    }
    let fits = |key: &&str| (1..=200).contains(&key.encode_utf16().count());
    let key = value
        .as_str()
        .filter(fits)
        .ok_or_else(|| create_error("idempotency_key must be a string of 1 to 200 characters"))?;
    Ok(Some(key.to_owned()))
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
            value.to_string()
        }
        _ => "[REDACTED]".to_owned(),
    };
    let message = format!(
        "Invalid runtime ID: {shown}. Use 1 to 40 lowercase letters, digits or hyphens. Start with a letter."
    );
    Err(ApiError::new(400, "invalid-runtime", "Invalid runtime ID").public(message))
}

fn lease_error() -> ApiError {
    client::owner_error("A live client lease is required")
}

/// The client that registers its extensions with the session, and what it registers.
fn registration(
    g: &Gateway,
    req: &Request,
    wire: Option<Value>,
) -> Result<Option<(String, client::Manifest)>, ApiError> {
    let Some(wire) = wire else {
        return Ok(None);
    };
    let owner = req.headers.get("x-vis-client-id");
    let owner = owner
        .filter(|_| g.has_named_lease(req))
        .ok_or_else(lease_error)?;
    let manifest = client::Manifest::check(wire)?;
    Ok(Some((owner.to_owned(), manifest)))
}

fn check_sections(req: &Request, include: &OpenSections) -> Result<(), ApiError> {
    if include.has("slashes") {
        extensions::slash_channel(req)?;
    }
    if include.has("transcript") {
        transcripts::transcript_window(req, Some(20))?;
    }
    if include.has("live_views") {
        views::live_filters(req, true)?;
    }
    Ok(())
}

pub(super) fn create<'a>(
    g: &'a Gateway,
    req: &'a Request,
    _: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let include = OpenSections::parse(req)?;
        if req.member().is_some() && !include.0.is_empty() {
            return Err(crate::member_closed());
        }
        check_sections(req, &include)?;
        let mut input = CreateRequest::read(req.body_json().await?)?;
        if let Some(owner) = req.member() {
            input = input.of_member(g, owner).await?;
        }
        let store = &g.services().store;
        // The session of a repeated request can have left its first project.
        let replay = match &input.key {
            Some(key) => {
                store
                    .session_create_replay(input.owner.clone(), key.clone())
                    .await?
            }
            None => None,
        };
        let stored_root = if replay.is_none() {
            input.place(g, req).await?
        } else {
            None
        };
        let model = input.model(g).await?;
        let registration = registration(g, req, input.client_extensions.take())?;
        let created = if let Some(facts) = replay {
            SessionCreation {
                facts,
                is_new: false,
            }
        } else {
            let manifest = registration.as_ref().map(|(_, manifest)| manifest.clone());
            let new = input.session(g, stored_root, manifest).await?;
            if registration.is_some() && !g.has_named_lease(req) {
                return Err(lease_error());
            }
            let is_member = new.is_member();
            let require_project_root = new.require_project_root;
            match store.session_create(new).await {
                Err(StoreError::Conflict) if require_project_root => return Err(project_changed()),
                // The store refuses one more session of a member.
                Err(StoreError::Conflict) if is_member => {
                    return Err(ApiError::new(
                        409,
                        "member/session-limit",
                        "You have too many sessions.",
                    ));
                }
                created => created?,
            }
        };
        if created.is_new {
            start(g, req, &created, registration).await?;
        }
        let mut facts = created.facts;
        let sid = &facts.session.id;
        if let Some(pref) = model {
            store.session_pin_model(sid.clone(), pref.clone()).await?;
            facts.session.model_pref = Some(pref);
        }
        if !include.0.is_empty() {
            let attach = snapshot_cursor(g, None, &include)?;
            let external = facts.session.external_id.take();
            let mut open = open_session(g, req, &facts, &include, attach).await?;
            open.external_id = external.into();
            return answer(201, open);
        }
        let session = facts.session;
        answer(
            201,
            SessionCreated {
                runtime_id: Some(session.runtime_id),
                id: session.id,
                channel: session.channel,
                title: session.title,
                goal: session.goal,
                external_id: session.external_id,
                space_ids: session.space_ids,
                origin: session.origin,
                project_id: session.project_id.into(),
            },
        )
    })
}

/// Announce a new session and prepare what its first turn needs.
async fn start(
    g: &Gateway,
    req: &Request,
    created: &SessionCreation,
    registration: Option<(String, client::Manifest)>,
) -> Result<(), ApiError> {
    let services = g.services();
    let facts = &created.facts;
    let sid = &facts.session.id;
    if let Some((owner, manifest)) = registration.filter(|_| g.has_named_lease(req)) {
        let warnings = manifest.warnings();
        services
            .client_extensions
            .attach_new(sid.clone(), owner, manifest);
        warn_names(g, sid, warnings).await?;
    }
    services.events.created(facts);
    // The host reads nothing ahead in the folder of a member.
    if !facts.is_member() {
        services.sessions.warm_prompt(facts);
        prewarm(g, facts);
    }
    Ok(())
}
