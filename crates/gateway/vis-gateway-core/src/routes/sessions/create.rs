//! Create a session.

use super::{
    super::common::*, OpenSections, extensions, models, open_session, prewarm, snapshot_cursor,
    spaces, transcripts, views, warn_names,
};
use crate::{
    ApiError, Gateway, Header, Params, Request, Response,
    extensions::client,
    services::ApiFuture,
    store::{ArchiveFilter, ModelPin, NewSession, SessionCreation, StoreError},
    views::nonblank,
};
use std::borrow::Cow;
use vis_contract::{
    extensions::ExtensionLayer,
    nullable::Nullable,
    open::Any,
    projects::Project,
    sessions::{ModelPref, SessionCreate, SessionCreated, SessionSection},
};

fn create_error(message: &'static str) -> ApiError {
    invalid(message).public(message)
}

/// A request whose fields are right on their own.
struct CreateRequest {
    /// The owner row of a member. `None` is the owner of the gateway.
    owner: Option<String>,
    project_id: Option<String>,
    space_ids: Vec<String>,
    sources: Option<Vec<ExtensionLayer>>,
    extensions: Option<Vec<String>>,
    pin: Option<ModelPin>,
    /// The provider of the pin decides if it is right.
    account: Option<String>,
    key: Option<String>,
    client_extensions: Option<Any>,
    root: Option<String>,
    /// A retry keeps the first runtime, so only a new session checks it.
    runtime_id: Option<String>,
    channel: String,
    title: Option<String>,
}

fn pin(provider: Nullable<String>, model: Nullable<String>) -> Result<Option<ModelPin>, ApiError> {
    if provider.value().is_none() && model.value().is_none() {
        return Ok(None);
    }
    let filled = |text: Nullable<String>| {
        let text = text.into_value()?;
        nonblank(&text).map(str::to_owned)
    };
    let pin = filled(provider).zip(filled(model));
    let (provider, model) =
        pin.ok_or_else(|| create_error("provider and model must be given together"))?;
    Ok(Some(ModelPin { provider, model }))
}

fn check_runtime(id: &str) -> Result<(), ApiError> {
    let is_id = id.len() <= 40
        && id.starts_with(|first: char| first.is_ascii_lowercase())
        && id
            .bytes()
            .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit() || b == b'-');
    if is_id {
        return Ok(());
    }
    // Do not echo text that can carry a credential assignment.
    let is_plain = |b: u8| b.is_ascii_alphanumeric() || b"-_. /".contains(&b);
    let shown = if id.len() <= 80 && id.bytes().all(is_plain) {
        Cow::Owned(format!("\"{id}\""))
    } else {
        Cow::Borrowed("[REDACTED]")
    };
    let message = format!(
        "Invalid runtime ID: {shown}. Use 1 to 40 lowercase letters, digits or hyphens. Start with a letter."
    );
    Err(ApiError::new(400, "invalid-runtime", "Invalid runtime ID").public(message))
}

impl CreateRequest {
    fn read(body: SessionCreate) -> Result<Self, ApiError> {
        if body.is_child == Some(true) {
            return Err(create_error(
                "is_child needs the bound session of an extension",
            ));
        }
        let project_id = body.project_id.into_value().map(|id| {
            let id = valid_uuid(&id).then(|| id.to_ascii_lowercase());
            id.ok_or_else(|| create_error("project_id must be a project id"))
        });
        let pin = pin(body.provider, body.model)?;
        let account = body.account.into_value();
        if pin.is_none() && account.is_some() {
            return Err(create_error("account needs a provider and a model"));
        }
        let key = body.idempotency_key;
        let fits = |key: &String| (1..=200).contains(&key.encode_utf16().count());
        if !key.as_ref().is_none_or(fits) {
            return Err(create_error(
                "idempotency_key must be a string of 1 to 200 characters",
            ));
        }
        if key.is_some() && !body.client_extensions.is_absent() {
            return Err(create_error("client_extensions cannot use idempotency_key"));
        }
        Ok(Self {
            owner: None,
            project_id: project_id.transpose()?,
            space_ids: body.space_ids.into_value().unwrap_or_default(),
            sources: body.sources.into_value(),
            extensions: body.extensions.into_value(),
            pin,
            account,
            key: key.filter(|key| !key.trim().is_empty()),
            client_extensions: body
                .client_extensions
                .given()
                .map(Option::unwrap_or_default),
            root: body.root,
            runtime_id: body.runtime_id,
            channel: body.channel.unwrap_or_else(|| "api".into()),
            title: body.title,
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
            && self.runtime_id.is_none()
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
            // A client can name a project by its folder. This lookup compares stored
            // text and does not resolve any filesystem aliases.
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
        let account = models::pin_account(g, None, &pin.provider, self.account.take()).await?;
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
        if let Some(id) = &self.runtime_id {
            check_runtime(id)?;
        }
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
            runtime_id: self.runtime_id,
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

fn lease_error() -> ApiError {
    client::owner_error("A live client lease is required")
}

/// The client that registers its extensions with the session, and what it registers.
fn registration(
    g: &Gateway,
    req: &Request,
    wire: Option<Any>,
) -> Result<Option<(String, client::Manifest)>, ApiError> {
    let Some(wire) = wire else {
        return Ok(None);
    };
    let owner = req.headers.get(Header::ClientId);
    let owner = owner
        .filter(|_| g.has_named_lease(req))
        .ok_or_else(lease_error)?;
    let manifest = client::Manifest::check(wire)?;
    Ok(Some((owner.to_owned(), manifest)))
}

/// Refuse a wrong word for a section, also for one that the client did not ask for.
pub(super) fn check_sections(req: &Request, include: &OpenSections) -> Result<(), ApiError> {
    extensions::slash_channel(req)?;
    transcripts::attachments_form(req)?;
    views::live_filters(req, true)?;
    if include.has(SessionSection::Transcript) {
        transcripts::transcript_window(req, Some(20))?;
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
        let mut input = CreateRequest::read(req.body().await?)?;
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
