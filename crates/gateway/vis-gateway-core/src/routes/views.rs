//! Global and session view routes. Resolve the scope before using any View state.

use super::{
    common::{Empty, answer, not_found, path_id, valid_uuid},
    events::{self, no_caller, nonnegative_sdk_query},
};
use crate::{
    ApiError, Gateway, Handler, Header, Method, Param, Params, QueryKey, Request, Response,
    events::ViewReader,
    rules::Shape,
    services::ApiFuture,
    views::{
        Answer, Command, Ending, EntryRef, Envelope, Exact, Form, FormOpening, Listed, Opening,
        Owner, Patch, PatchBody, Reply, Sent, ViewAnswer, ViewRegistry, empty_page, fields,
        invalid_patch, invalid_view, log_page_size,
    },
};
use serde::{
    Serialize,
    de::{DeserializeOwned, IgnoredAny},
};
use serde_json::{Value, json};
use std::sync::Arc;
use vis_contract::foreign;
use vis_contract::view::{
    AppScope, InputCreated, Placement, SubmissionStep, ViewClose, ViewOpened, ViewReply,
    ViewValidation, ViewWatch,
};

pub(super) const ROUTES: &[(Method, &str, Handler)] = &[
    (Method::Get, "/v1/views/live", list),
    (Method::Post, "/v1/views/live", launch),
    (Method::Delete, "/v1/views/live/:view-id", close),
    (Method::Get, "/v1/views/live/:view-id", read),
    (Method::Patch, "/v1/views/live/:view-id", patch),
    (Method::Post, "/v1/views/live/:view-id/actions", action),
    (Method::Post, "/v1/views/live/:view-id/archive", archive),
    (Method::Post, "/v1/views/live/:view-id/close", end),
    (Method::Get, "/v1/views/live/:view-id/events", events::view),
    (Method::Post, "/v1/views/live/:view-id/reply", reply),
    (Method::Get, "/v1/views/live/:view-id/state", state),
    (
        Method::Post,
        "/v1/views/live/:view-id/submission",
        submission,
    ),
    (Method::Post, "/v1/views/live/:view-id/validated", validated),
    (Method::Post, "/v1/views/live/:view-id/watch", watch),
    (
        Method::Delete,
        "/v1/views/live/:view-id/watch/:watch-id",
        unwatch,
    ),
    (
        Method::Get,
        "/v1/views/live/:view-id/watch/:watch-id",
        watch_result,
    ),
    (Method::Post, "/v1/sessions/:sid/views/launch", launch),
    (
        Method::Post,
        "/v1/sessions/:sid/views/:view-id/actions",
        action,
    ),
    (Method::Post, "/v1/sessions/:sid/views/input", open_input),
    (
        Method::Delete,
        "/v1/sessions/:sid/views/input/:view-id",
        cancel_input,
    ),
    (
        Method::Get,
        "/v1/sessions/:sid/views/input/:view-id",
        read_input,
    ),
    (Method::Post, "/v1/sessions/:sid/views/live", open),
    (
        Method::Delete,
        "/v1/sessions/:sid/views/live/:view-id",
        close,
    ),
    (Method::Get, "/v1/sessions/:sid/views/live/:view-id", read),
    (
        Method::Patch,
        "/v1/sessions/:sid/views/live/:view-id",
        patch,
    ),
    (
        Method::Post,
        "/v1/sessions/:sid/views/live/:view-id/archive",
        archive,
    ),
    (
        Method::Post,
        "/v1/sessions/:sid/views/live/:view-id/close",
        end,
    ),
    (
        Method::Get,
        "/v1/sessions/:sid/views/live/:view-id/events",
        events::view,
    ),
    (
        Method::Get,
        "/v1/sessions/:sid/views/live/:view-id/log",
        log,
    ),
    (
        Method::Post,
        "/v1/sessions/:sid/views/live/:view-id/reply",
        reply,
    ),
    (
        Method::Get,
        "/v1/sessions/:sid/views/live/:view-id/state",
        state,
    ),
    (
        Method::Post,
        "/v1/sessions/:sid/views/live/:view-id/submission",
        submission,
    ),
    (
        Method::Post,
        "/v1/sessions/:sid/views/live/:view-id/validated",
        validated,
    ),
    (
        Method::Post,
        "/v1/sessions/:sid/views/live/:view-id/watch",
        watch,
    ),
    (
        Method::Delete,
        "/v1/sessions/:sid/views/live/:view-id/watch/:watch-id",
        unwatch,
    ),
    (
        Method::Get,
        "/v1/sessions/:sid/views/live/:view-id/watch/:watch-id",
        watch_result,
    ),
];

fn public(status: u16, code: &'static str, text: &str) -> ApiError {
    ApiError::new(status, code, text).public(text)
}
fn bad(text: &str) -> ApiError {
    public(400, "invalid-request", text)
}
fn unknown_owner() -> ApiError {
    public(404, "view-not-found", "No such view for this caller.")
}
fn unknown_view(id: &str) -> ApiError {
    public(404, "view-not-found", "no such open View")
        .detail(|error| error.view_id = Some(id.into()))
}
fn sdk_session_not_found() -> ApiError {
    public(404, "session-not-found", "No such session.")
}
fn caller(gw: &Gateway, req: &Request) -> Result<Owner, ApiError> {
    req.headers
        .get(Header::ClientId)
        .filter(|_| gw.has_named_lease(req))
        .map(|id| Owner::Lease(id.to_owned()))
        .ok_or_else(no_caller)
}

fn scope(p: Params<'_>) -> Result<Option<String>, ApiError> {
    if p.get(Param::Sid).is_none() {
        return Ok(None);
    }
    let raw = path_id(p, Param::Sid);
    if valid_uuid(&raw) {
        Ok(Some(raw.to_ascii_lowercase()))
    } else {
        Err(not_found("session", &raw))
    }
}

async fn sdk_scope(gw: &Gateway, p: Params<'_>) -> Result<Option<String>, ApiError> {
    let sid = scope(p).map_err(|_| sdk_session_not_found())?;
    if let Some(sid) = &sid
        && gw
            .services()
            .store
            .session_get(sid.clone())
            .await?
            .is_none()
    {
        return Err(sdk_session_not_found());
    }
    Ok(sid)
}

pub(super) async fn owned_reader(
    gw: &Gateway,
    req: &Request,
    p: Params<'_>,
) -> Result<Arc<dyn ViewReader>, ApiError> {
    let owner = caller(gw, req)?;
    let sid = sdk_scope(gw, p).await?;
    let entry = gw
        .views()
        .load(gw, sid.as_deref(), &path_id(p, Param::ViewId))
        .await?
        .filter(|e| e.is_owned(&owner))
        .ok_or_else(unknown_owner)?;
    Ok(ViewRegistry::reader(gw, entry))
}

pub(super) fn list<'a>(
    gw: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let sid = scope(p)?;
        answer(200, live_list(gw, req, sid.as_deref()).await?)
    })
}

/// The open views of a session, or the global views.
#[derive(Debug, Serialize)]
pub(super) struct LiveViews {
    views: Vec<Listed>,
}

pub(super) async fn live_list(
    gw: &Gateway,
    req: &Request,
    sid: Option<&str>,
) -> Result<LiveViews, ApiError> {
    let (placement, archived, summary) = live_filters(req, sid.is_some())?;
    let views = gw.views().list(gw, sid, placement, archived, summary);
    let views = views.await?;
    Ok(LiveViews { views })
}

pub(super) fn live_filters(
    req: &Request,
    has_session: bool,
) -> Result<(Option<Placement>, bool, bool), ApiError> {
    let placement = if has_session {
        req.query_word(QueryKey::Placement)?
    } else {
        None
    };
    let archived = req.query_flag(QueryKey::Archived)? == Some(true);
    let summary = req.query_flag(QueryKey::Summary)? == Some(true);
    Ok((placement, archived, summary))
}

async fn readable(gw: &Gateway, p: Params<'_>, action: bool) -> Result<EntryRef, ApiError> {
    let sid = scope(p)?;
    let id = path_id(p, Param::ViewId);
    if !(valid_uuid(&id) || (action && sid.is_some())) {
        return Err(unknown_view(&id));
    }
    let key = if action && sid.is_some() {
        id.clone()
    } else {
        id.to_ascii_lowercase()
    };
    gw.views()
        .load(gw, sid.as_deref(), &key)
        .await?
        .filter(|e| e.is_open() || e.is_app())
        .ok_or_else(|| unknown_view(&id))
}

pub(super) fn read<'a>(
    gw: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let entry = readable(gw, p, false).await?;
        let since = match req.query_str(QueryKey::Since) {
            None => None,
            Some(s) if (1..=18).contains(&s.len()) && s.bytes().all(|b| b.is_ascii_digit()) => {
                s.parse::<u64>().ok()
            }
            _ => return Err(bad("since must be a whole number from 0")),
        };
        let mut read = entry.answer(since);
        if let Answer::View(view) = &mut read {
            gw.views().show(gw, &mut [view]).await;
        }
        answer(200, read)
    })
}

pub(super) fn action<'a>(
    gw: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, Param::ViewId);
        let form = scope(p)?.and_then(|sid| gw.views().open_form_of(&sid, &id));
        if let Some(form) = form {
            let body = req.body_json().await?;
            return answer(200, gw.views().answer_form(gw, &form, body).await?);
        }
        let entry = readable(gw, p, true).await?;
        let body = req.body_json().await?;
        answer(200, gw.views().action(gw, &entry, body).await?)
    })
}

fn log<'a>(gw: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let sid = scope(p)?;
        let id = path_id(p, Param::ViewId);
        if !valid_uuid(&id) {
            return Err(unknown_view(&id));
        }
        let node = req
            .query_str(QueryKey::Node)
            .filter(|s| !s.trim().is_empty())
            .ok_or_else(|| bad("node must name a log node"))?;
        let max = log_page_size();
        let limit = req
            .query_number::<i64>(QueryKey::Limit)?
            .unwrap_or(max)
            .clamp(1, max) as u64;
        let from = req
            .query_number::<i64>(QueryKey::From)?
            .unwrap_or(0)
            .max(0)
            .min(i64::MAX - limit as i64) as u64;
        let query = req.query_str(QueryKey::Query).unwrap_or_default();
        let row = gw
            .views()
            .load(gw, sid.as_deref(), &id.to_ascii_lowercase())
            .await?;
        let page = match row {
            Some(entry) => entry.log(&node, from, limit, &query),
            None => empty_page(&node, from, limit, &query),
        };
        answer(200, page)
    })
}

fn open_input<'a>(gw: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let owner = caller(gw, req)?;
        let opening: FormOpening = fields(req.body_json().await?);
        if !opening.is_strict() {
            return Err(bad(ARGUMENTS));
        }
        let sid = sdk_scope(gw, p).await?.ok_or_else(sdk_session_not_found)?;
        let form = gw.views().open_form(gw, &sid, owner, opening, None).await?;
        answer(
            201,
            InputCreated {
                request_id: form.id().into(),
            },
        )
    })
}

async fn owned_form(gw: &Gateway, req: &Request, p: Params<'_>) -> Result<Arc<Form>, ApiError> {
    let owner = caller(gw, req)?;
    let sid = sdk_scope(gw, p).await?.ok_or_else(sdk_session_not_found)?;
    gw.views()
        .owned_form(&sid, &path_id(p, Param::ViewId), &owner)
        .ok_or_else(unknown_owner)
}

/// The answer to an input form. It is null while the form waits.
#[derive(Serialize)]
struct Given<T> {
    answer: Option<T>,
}

fn read_input<'a>(gw: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let form = owned_form(gw, req, p).await?;
        let given = gw.views().form_answer(gw, &form, wait_ms(req)?).await;
        answer(200, Given { answer: given })
    })
}

fn cancel_input<'a>(gw: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let form = owned_form(gw, req, p).await?;
        gw.views().interrupt_form(gw, &form).await?;
        answer(200, Empty {})
    })
}

fn wait_ms(req: &Request) -> Result<u64, ApiError> {
    Ok(nonnegative_sdk_query(req, QueryKey::WaitMs)?.min(30_000))
}

const ARGUMENTS: &str = "Check the SDK request arguments.";

/// The body of an SDK request. It has only the keys of its type.
fn exact<T: Serialize + DeserializeOwned>(body: Value) -> Result<T, ApiError> {
    let body = body.is_object().then(|| serde_json::from_value(body));
    match body {
        Some(Ok(Exact(body))) => Ok(body),
        Some(Err(_)) | None => Err(bad(ARGUMENTS)),
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Op {
    Open,
    Patch,
    Close,
    End,
    State,
    Reply,
    Submission,
    Archive,
    Validated,
    Watch,
    Unwatch,
    WatchResult,
}

impl Op {
    /// The command in an SDK request. `None` opens a view.
    async fn read(self, req: &Request, p: Params<'_>) -> Result<Option<Command>, ApiError> {
        let body = req.body_json();
        Ok(Some(match self {
            Self::Open => return Ok(None),
            Self::Patch => {
                let body: PatchBody = fields(body.await?);
                if !body.is_strict() {
                    return Err(bad(ARGUMENTS));
                }
                Command::Patch(Patch::read(body).map_err(|_| bad(ARGUMENTS))?)
            }
            Self::Close => Command::Close(Ending::try_from(ViewClose::default())?),
            Self::End => Command::Close(exact::<ViewClose>(body.await?)?.try_into()?),
            Self::State => Command::State,
            Self::Archive => Command::Archive,
            Self::Reply => {
                let reply: ViewReply = exact(body.await?)?;
                let anchor = reply.anchor.as_ref();
                if anchor.is_some_and(|anchor| !Shape::Anchor.fits(&json!(anchor))) {
                    return Err(bad(ARGUMENTS));
                }
                Command::Reply(Reply::from(reply))
            }
            Self::Submission => Command::Submission(exact::<SubmissionStep>(body.await?)?),
            Self::Validated => {
                let verdict: ViewValidation = exact(body.await?)?;
                if verdict.request_id.is_empty() {
                    return Err(bad(ARGUMENTS));
                }
                Command::Validated(verdict)
            }
            Self::Watch => {
                let since: ViewWatch = exact(body.await?)?;
                if [since.after, since.after_seq]
                    .iter()
                    .any(|n| !is_number(*n))
                {
                    return Err(bad(ARGUMENTS));
                }
                Command::Watch(since)
            }
            Self::Unwatch | Self::WatchResult => {
                let is_cancelled = self == Self::Unwatch;
                Command::WatchResult {
                    id: path_id(p, Param::WatchId),
                    wait_ms: if is_cancelled { 0 } else { wait_ms(req)? },
                    is_cancelled,
                }
            }
        }))
    }
}

/// The contract has signed numbers.
fn is_number(n: u64) -> bool {
    i64::try_from(n).is_ok()
}

async fn producer(
    gw: &Gateway,
    req: &Request,
    p: Params<'_>,
    op: Op,
) -> Result<Response, ApiError> {
    let owner = caller(gw, req)?;
    let command = op.read(req, p).await;
    let Some(command) = command.map_err(ApiError::sdk_view_refusal)? else {
        let body = req.body_json().await?;
        return open_sdk(gw, owner, p, body).await;
    };
    let sid = sdk_scope(gw, p).await?;
    let entry = gw
        .views()
        .load(gw, sid.as_deref(), &path_id(p, Param::ViewId))
        .await?
        .filter(|e| e.is_owned(&owner))
        .ok_or_else(unknown_owner)?;
    let done = gw.views().run(gw, entry, command).await;
    Ok(Response::json(
        200,
        &done.map_err(ApiError::sdk_view_refusal)?,
    ))
}

async fn open_sdk(
    gw: &Gateway,
    owner: Owner,
    p: Params<'_>,
    body: Value,
) -> Result<Response, ApiError> {
    let opening = Opening::read(body).filter(Opening::is_strict);
    let mut opening = opening.ok_or_else(|| bad(ARGUMENTS))?;
    let sid = sdk_scope(gw, p).await?;
    opening.place_for_sdk(sid.is_some());
    if opening.key.is_empty() {
        opening.key = crate::views::id(gw)?.into();
    }
    let opened = gw
        .views()
        .open_live(gw, sid.as_deref(), owner, opening)
        .await;
    let status = if sid.is_none() { 201 } else { 200 };
    Ok(Response::json(
        status,
        &opened.map_err(ApiError::sdk_view_refusal)?,
    ))
}

macro_rules! route {
    ($name:ident,$op:ident) => {
        pub(super) fn $name<'a>(
            gw: &'a Gateway,
            req: &'a Request,
            p: Params<'a>,
        ) -> ApiFuture<'a, Response> {
            Box::pin(producer(gw, req, p, Op::$op))
        }
    };
}
route!(open, Open);
route!(patch, Patch);
route!(close, Close);
route!(end, End);
route!(state, State);
route!(reply, Reply);
route!(submission, Submission);
route!(archive, Archive);
route!(validated, Validated);
route!(watch, Watch);
route!(unwatch, Unwatch);
route!(watch_result, WatchResult);

fn door_refused(status: u16, text: &str) -> ApiError {
    public(status, "vis/view-app-door-refused", text)
}

/// `^[a-z0-9][a-z0-9._-]{0,63}$`
fn is_owner_name(name: &str) -> bool {
    let is_word = |byte: u8| byte.is_ascii_lowercase() || byte.is_ascii_digit();
    let is_part = |byte: u8| is_word(byte) || b"._-".contains(&byte);
    (1..=64).contains(&name.len())
        && name.bytes().next().is_some_and(is_word)
        && name.bytes().all(is_part)
}

fn launch<'a>(gw: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    /// The body of an app that opens or runs a view through the gateway.
    #[derive(Default, serde::Deserialize)]
    #[serde(default)]
    struct Door {
        owner: Sent<String>,
        envelope: Sent<Value>,
    }
    /// A body with an envelope is for the door. Another one opens an app of the SDK.
    #[derive(Default, serde::Deserialize)]
    #[serde(default)]
    struct Kind {
        #[serde(deserialize_with = "foreign::present")]
        envelope: Option<IgnoredAny>,
    }
    Box::pin(async move {
        let body = req.body_json().await?;
        let sid = scope(p)?;
        if let Some(id) = &sid
            && gw.services().store.session_get(id.clone()).await?.is_none()
        {
            return Err(not_found("session", id));
        }
        let Kind { envelope } = foreign::view(&body);
        if sid.is_none() && envelope.is_none() {
            return open_sdk(gw, caller(gw, req)?, p, body).await;
        }
        if sid.is_none() && req.is_owned_stdio() {
            return Err(public(
                403,
                "permission-denied",
                "The host uses a live producer request",
            ));
        }
        let door: Door = fields(body);
        let envelope = door.envelope.into_value().filter(Value::is_object);
        let envelope = envelope
            .ok_or_else(|| bad("the body must be {\"owner\": name, \"envelope\": {...}}"))?;
        let owner = door.owner.into_value().filter(|name| is_owner_name(name));
        let owner = owner.ok_or_else(|| {
            door_refused(400, "owner must match [a-z0-9][a-z0-9._-]{0,63}: a lowercase letter or digit, then up to 63 of a-z 0-9 . _ -")
        })?;
        let owner = Owner::AppDoor(owner);
        let envelope: Envelope = fields(envelope);
        let verb = envelope.op.text().unwrap_or("open").to_owned();
        if verb == "open" {
            return answer(200, open_app(gw, sid.as_deref(), owner, envelope).await?);
        }
        let done = run_app(gw, sid.as_deref(), &owner, &verb, envelope).await?;
        answer(200, done)
    })
}

async fn open_app(
    gw: &Gateway,
    sid: Option<&str>,
    owner: Owner,
    envelope: Envelope,
) -> Result<ViewOpened, ApiError> {
    let opening = Opening::read(envelope.view).filter(Opening::is_app);
    let mut opening = opening.ok_or_else(|| {
        invalid_view("the gateway app door opens only apps: placement \"attachment\"")
    })?;
    if opening.session_id.text().is_some_and(|id| sid != Some(id)) {
        return Err(door_refused(403, "The caller does not own this app."));
    }
    if sid.is_some() && opening.is_global() {
        let text = "open a global app through POST /v1/views/live";
        return Err(door_refused(400, text));
    }
    if sid.is_none() {
        opening.scope = Sent::Value(AppScope::Global);
    }
    opening.validators = envelope.validators;
    gw.views().open_live(gw, sid, owner, opening).await
}

async fn run_app(
    gw: &Gateway,
    sid: Option<&str>,
    owner: &Owner,
    verb: &str,
    envelope: Envelope,
) -> Result<ViewAnswer, ApiError> {
    let id = envelope.view_id.text().map(str::to_owned).ok_or_else(|| {
        invalid_patch(format!(
            "a live {verb} names no view_id — pass the id `open` answered"
        ))
    })?;
    let entry = gw.views().load(gw, sid, &id).await?;
    let entry = entry
        .filter(|entry| entry.is_app())
        .ok_or_else(|| invalid_patch(format!("a live {verb} needs an app — {id} is no app")))?;
    if !entry.is_owned(owner) {
        return Err(door_refused(403, "The caller does not own this app."));
    }
    let wait_ms = envelope.timeout_ms.value().copied().unwrap_or_default();
    let is_short = wait_ms <= 30_000;
    let command = match verb {
        "watch" => {
            let (after, after_seq) = (envelope.after.value(), envelope.after_seq.value());
            let since = after.zip(after_seq);
            let (after, after_seq) = since.ok_or_else(|| {
                invalid_patch("watch after and after_seq must be nonnegative integers")
            })?;
            Some(Command::Watch(ViewWatch {
                after: *after,
                after_seq: *after_seq,
            }))
        }
        "watch_result" | "unwatch" => {
            if !is_short {
                return Err(invalid_patch("watch_result timeout_ms must be 0..30000"));
            }
            Some(Command::WatchResult {
                id: envelope.watch_id.into_value().unwrap_or_default(),
                wait_ms,
                is_cancelled: verb == "unwatch",
            })
        }
        "events" => {
            if !is_short {
                let text = "events timeout_ms must be at most 30000 on the gateway app door";
                return Err(door_refused(400, text));
            }
            let after = envelope.after.value().copied().unwrap_or_default();
            let is_public = envelope.public_only.value() == Some(&true);
            let reader = ViewRegistry::reader(gw, entry);
            let mut page = reader.read(after, wait_ms, is_public).await?;
            page.view_id = Some(id);
            return Ok(ViewAnswer::Events(page.into()));
        }
        _ => envelope.command(verb)?,
    };
    let command = command.ok_or_else(|| {
        let text = format!("unknown live view op {verb:?}");
        ApiError::new(400, "vis/view-unknown-live-op", text)
    })?;
    gw.views().run(gw, entry, command).await
}
