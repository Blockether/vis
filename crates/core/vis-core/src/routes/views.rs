//! Session View routes. Resolve the scope before using any View state.

use super::{
    common::{not_found, path_id, valid_uuid},
    events::{self, no_caller, nonnegative_sdk_query},
};
use crate::{
    ApiError, Gateway, Handler, Method, Params, Request, Response,
    events::ViewReader,
    services::ApiFuture,
    views::{
        EntryRef, Owner, invalid, invalid_patch, invalid_view, log_page_size, matches_view,
        nonblank, term,
    },
};
use serde_json::{Value, json};
use std::rc::Rc;

pub(super) const ROUTES: &[(Method, &str, Handler)] = &[
    (
        Method::Post,
        "/v1/sessions/:sid/views/:view-id/actions",
        action,
    ),
    (Method::Get, "/v1/sessions/:sid/views/input", list_input),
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
    (Method::Get, "/v1/sessions/:sid/views/live", list),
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
    public(404, "view-not-found", "no such open View").extra("view_id", id)
}
fn sdk_session_not_found() -> ApiError {
    public(404, "session-not-found", "No such session.")
}
fn caller(gw: &Gateway, req: &Request) -> Result<Owner, ApiError> {
    req.headers
        .get("x-vis-client-id")
        .filter(|_| gw.has_named_lease(req))
        .map(|id| Owner::Lease(id.to_owned()))
        .ok_or_else(no_caller)
}

fn scope(p: &Params<'_>) -> Result<Option<String>, ApiError> {
    if p.get("sid").is_none() {
        return Ok(None);
    }
    let raw = path_id(p.clone(), "sid");
    if valid_uuid(&raw) {
        Ok(Some(raw.to_ascii_lowercase()))
    } else {
        Err(not_found("session", &raw))
    }
}

async fn sdk_scope(gw: &Gateway, p: &Params<'_>) -> Result<Option<String>, ApiError> {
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
) -> Result<Rc<dyn ViewReader>, ApiError> {
    let owner = caller(gw, req)?;
    let sid = sdk_scope(gw, &p).await?;
    let entry = gw
        .views()
        .load(gw, sid.as_deref(), &path_id(p.clone(), "view-id"))
        .await?
        .filter(|e| !e.is_input() && e.is_owned(&owner))
        .ok_or_else(unknown_owner)?;
    Ok(gw.views().reader(entry, gw.ports().clock.clone()))
}

fn list_flag(req: &Request, name: &str) -> Result<bool, ApiError> {
    match req.query_str(name).as_deref() {
        None | Some("false") => Ok(false),
        Some("true") => Ok(true),
        _ => Err(bad(&format!("{name} must be true or false"))),
    }
}

pub(super) fn list<'a>(
    gw: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let placement = p.get("sid").and_then(|_| req.query_str("placement"));
        if placement.as_ref().is_some_and(|s| !term("placement", s)) {
            return Err(bad("placement must be one of attachment, inline, panel"));
        }
        let archived = list_flag(req, "archived")?;
        let summary = list_flag(req, "summary")?;
        let sid = scope(&p)?;
        let rows = gw
            .views()
            .list(gw, sid.as_deref(), placement.as_deref(), archived, summary)
            .await?;
        Ok(Response::json(200, &json!({"views":rows})))
    })
}

async fn readable(gw: &Gateway, p: Params<'_>, action: bool) -> Result<EntryRef, ApiError> {
    let sid = scope(&p)?;
    let id = path_id(p.clone(), "view-id");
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
        .filter(|e| {
            if e.is_input() {
                action && e.is_open()
            } else {
                e.is_open() || e.is_app()
            }
        })
        .ok_or_else(|| unknown_view(&id))
}

pub(super) fn read<'a>(
    gw: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let entry = readable(gw, p, false).await?;
        let since = match req.query_str("since") {
            None => None,
            Some(s) if (1..=18).contains(&s.len()) && s.bytes().all(|b| b.is_ascii_digit()) => {
                s.parse::<u64>().ok()
            }
            _ => return Err(bad("since must be a whole number from 0")),
        };
        let mut answer = entry.answer(since);
        if let Some(view) = answer.get_mut("view") {
            *view = gw.views().shown_one(gw, view.take()).await;
        }
        Ok(Response::json(200, &answer))
    })
}

pub(super) fn action<'a>(
    gw: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let entry = readable(gw, p, true).await?;
        let body = req.body_json().await?;
        Ok(Response::json(
            200,
            &gw.views().action(gw, &entry, body).await?,
        ))
    })
}

fn log<'a>(gw: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let sid = scope(&p)?;
        let id = path_id(p.clone(), "view-id");
        if !valid_uuid(&id) {
            return Err(unknown_view(&id));
        }
        let node = req
            .query_str("node")
            .filter(|s| !s.trim().is_empty())
            .ok_or_else(|| bad("node must name a log node"))?;
        let max = log_page_size();
        let limit = req.query::<i64>("limit").unwrap_or(max).clamp(1, max) as u64;
        let from = req
            .query::<i64>("from")
            .unwrap_or(0)
            .max(0)
            .min(i64::MAX - limit as i64) as u64;
        let query = req.query_str("query").unwrap_or_default();
        let row = gw
            .views()
            .load(gw, sid.as_deref(), &id.to_ascii_lowercase())
            .await?;
        let out = row.map_or_else(|| {
            let mut out = json!({"node_id":node,"from":from,"matched":0,"total":0,"lines":[],"line_numbers":[]});
            if !query.is_empty() { out["page_offsets"] = json!([(from > 0).then(||from.saturating_sub(limit)),Value::Null]); }
            out
        },|v| v.log(&node,from,limit,&query));
        Ok(Response::json(200, &out))
    })
}

fn list_input<'a>(gw: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let sid = scope(&p)?.ok_or_else(sdk_session_not_found)?;
        Ok(Response::json(
            200,
            &json!({"requests":gw.views().inputs(&sid)}),
        ))
    })
}

fn open_input<'a>(gw: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let owner = caller(gw, req)?;
        let body = req.body_json().await?;
        if !open_fields(&body)
            || !keys(
                &body,
                &[
                    "title",
                    "description",
                    "nodes",
                    "submit_label",
                    "cancel_label",
                    "is_cancellable",
                    "timeout_ms",
                ],
            )
            || !optional(&body, "is_cancellable", Value::is_boolean)
            || !optional(&body, "timeout_ms", number)
            || ["description", "submit_label", "cancel_label"]
                .iter()
                .any(|k| !optional(&body, k, |v| nonblank(v).is_some()))
        {
            return Err(bad("Check the SDK request arguments."));
        }
        let sid = sdk_scope(gw, &p).await?.ok_or_else(sdk_session_not_found)?;
        Ok(Response::json(
            201,
            &gw.views().open_input(gw, &sid, owner, body).await?,
        ))
    })
}

async fn input_receipt(gw: &Gateway, req: &Request, p: Params<'_>) -> Result<EntryRef, ApiError> {
    let owner = caller(gw, req)?;
    let sid = sdk_scope(gw, &p).await?.ok_or_else(sdk_session_not_found)?;
    gw.views()
        .input_owned(&sid, &path_id(p.clone(), "view-id"), &owner)
        .ok_or_else(unknown_owner)
}

fn read_input<'a>(gw: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let entry = input_receipt(gw, req, p).await?;
        Ok(Response::json(
            200,
            &gw.views().input_answer(gw, &entry, wait_ms(req)?).await?,
        ))
    })
}

fn cancel_input<'a>(gw: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let entry = input_receipt(gw, req, p).await?;
        Ok(Response::json(
            200,
            &gw.views().cancel_input(gw, &entry).await?,
        ))
    })
}

fn wait_ms(req: &Request) -> Result<u64, ApiError> {
    Ok(nonnegative_sdk_query(req, "wait_ms")?.min(30_000))
}
fn string(v: &Value) -> bool {
    v.is_string()
}
fn number(v: &Value) -> bool {
    v.as_u64().is_some_and(|n| n <= i64::MAX as u64)
}
fn objects(v: &Value) -> bool {
    v.as_array()
        .is_some_and(|a| !a.is_empty() && a.iter().all(Value::is_object))
}
fn open_fields(b: &Value) -> bool {
    b["title"].as_str().is_some_and(|s| !s.is_empty()) && objects(&b["nodes"])
}
fn keys(b: &Value, allowed: &[&str]) -> bool {
    b.as_object()
        .is_some_and(|b| b.keys().all(|k| allowed.contains(&k.as_str())))
}
fn optional(b: &Value, k: &str, test: impl FnOnce(&Value) -> bool) -> bool {
    b.get(k).is_none_or(test)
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
    fn needs_body(self) -> bool {
        matches!(
            self,
            Self::Open
                | Self::Patch
                | Self::End
                | Self::Reply
                | Self::Submission
                | Self::Validated
                | Self::Watch
        )
    }

    fn valid(self, b: &Value) -> bool {
        let validators = optional(b, "validators", |v| {
            v.as_array().is_some_and(|list| {
                list.len() <= 64
                    && list
                        .iter()
                        .all(|v| v.as_str().is_some_and(|s| !s.is_empty()))
            })
        });
        match self {
            Self::Open => {
                open_fields(b)
                    && validators
                    && optional(b, "key", |v| {
                        v.is_null() || v.as_str().is_some_and(|s| !s.is_empty())
                    })
                    && optional(b, "placement", |v| {
                        matches!(v.as_str(), Some("session" | "global" | "attachment"))
                    })
            }
            Self::Patch => {
                validators
                    && ((keys(b, &["nodes", "validators"]) && objects(&b["nodes"]))
                        || (keys(b, &["ops", "validators"])
                            && b["ops"].as_array().is_some_and(|a| {
                                !a.is_empty()
                                    && a.iter().all(|v| {
                                        matches_view("live_op", v)
                                            || (v["op"] == "add-node"
                                                && v["node_spec"].is_object()
                                                && keys(v, &["op", "node_spec", "after"])
                                                && optional(v, "after", |v| {
                                                    v.is_null() || nonblank(v).is_some()
                                                }))
                                    })
                            })))
            }
            Self::End => {
                keys(
                    b,
                    &[
                        "reason",
                        "summary",
                        "error",
                        "artifact_id",
                        "model_result",
                        "selection_snapshots",
                    ],
                ) && b.as_object().is_some_and(|m| {
                    m.iter().all(|(k, v)| {
                        if k == "selection_snapshots" {
                            v.is_object()
                        } else {
                            string(v)
                        }
                    })
                })
            }
            Self::Reply => {
                keys(
                    b,
                    &[
                        "node_id",
                        "body",
                        "thread_id",
                        "item_id",
                        "submission_id",
                        "anchor",
                    ],
                ) && string(&b["node_id"])
                    && string(&b["body"])
                    && b.as_object().is_some_and(|m| {
                        m.iter().all(|(k, v)| {
                            if k == "anchor" {
                                matches_view("anchor", v)
                            } else {
                                string(v)
                            }
                        })
                    })
            }
            Self::Submission => {
                keys(b, &["submission_id", "status", "note"])
                    && string(&b["submission_id"])
                    && b["status"]
                        .as_str()
                        .is_some_and(|s| term("submission_status", s))
                    && optional(b, "note", string)
            }
            Self::Validated => {
                keys(b, &["request_id", "errors"])
                    && b["request_id"].as_str().is_some_and(|s| !s.is_empty())
                    && b["errors"]
                        .as_object()
                        .is_some_and(|m| m.values().all(string))
            }
            Self::Watch => {
                keys(b, &["after", "after_seq"]) && number(&b["after"]) && number(&b["after_seq"])
            }
            _ => true,
        }
    }
}

async fn producer(
    gw: &Gateway,
    req: &Request,
    p: Params<'_>,
    op: Op,
    body: Option<Value>,
) -> Result<Response, ApiError> {
    let owner = caller(gw, req)?;
    let mut body = if let Some(body) = body {
        body
    } else if op.needs_body() {
        req.body_json().await?
    } else {
        json!({})
    };
    if !op.valid(&body) {
        return Err(bad("Check the SDK request arguments."));
    }
    let sid = sdk_scope(gw, &p).await?;
    if op == Op::Open {
        let validators = json!({"validators":body["validators"]});
        let fields = body
            .as_object_mut()
            .ok_or_else(|| bad("Check the SDK request arguments."))?;
        for k in [
            "session_id",
            "scope",
            "channel_id",
            "channel_ids",
            "validators",
        ] {
            fields.shift_remove(k);
        }
        if sid.is_none() {
            fields.insert("placement".into(), json!("attachment"));
            fields.insert("scope".into(), json!("global"));
        } else if fields.get("placement").is_none_or(|v| v == "session") {
            fields.insert("placement".into(), json!("panel"));
        }
        if fields.get("key").is_none_or(Value::is_null) {
            fields.insert("key".into(), json!(crate::views::id(gw)?));
        }
        let answer = gw
            .views()
            .open_live(gw, sid.as_deref(), owner, body, &validators)
            .await
            .map_err(ApiError::sdk_view_refusal)?;
        return Ok(Response::json(
            if sid.is_none() { 201 } else { 200 },
            &answer,
        ));
    }
    let entry = gw
        .views()
        .load(gw, sid.as_deref(), &path_id(p.clone(), "view-id"))
        .await?
        .filter(|e| !e.is_input() && e.is_owned(&owner))
        .ok_or_else(unknown_owner)?;
    let id = path_id(p, "watch-id");
    let answer = operation(gw, req, entry, op, body, &id)
        .await
        .map_err(ApiError::sdk_view_refusal)?;
    Ok(Response::json(200, &answer))
}

async fn operation(
    gw: &Gateway,
    req: &Request,
    entry: EntryRef,
    op: Op,
    body: Value,
    id: &str,
) -> Result<Value, ApiError> {
    let state = gw.views();
    match op {
        // The producer handles Open before it loads an entry.
        Op::Open => Err(bad("Check the SDK request arguments.")),
        Op::Patch => state.patch(gw, &entry, body).await,
        Op::Close | Op::End => state.close(gw, &entry, &body, false).await,
        Op::State => Ok(entry.state()),
        Op::Reply => state.reply(gw, &entry, &body).await,
        Op::Submission => state.submission(gw, &entry, &body).await,
        Op::Archive => state.archive(gw, &entry).await,
        Op::Validated => state.validate(gw, &entry, &body),
        Op::Watch => {
            let (Some(after), Some(after_seq)) =
                (body["after"].as_u64(), body["after_seq"].as_u64())
            else {
                return Err(invalid_patch(
                    "watch after and after_seq must be nonnegative integers",
                ));
            };
            state.watch(gw, entry, after, after_seq)
        }
        Op::Unwatch | Op::WatchResult => {
            let ms = if op == Op::Unwatch { 0 } else { wait_ms(req)? };
            Ok(state
                .watch_result(gw, &entry, id, ms, op == Op::Unwatch)
                .await)
        }
    }
}

macro_rules! route {
    ($name:ident,$op:ident) => {
        pub(super) fn $name<'a>(
            gw: &'a Gateway,
            req: &'a Request,
            p: Params<'a>,
        ) -> ApiFuture<'a, Response> {
            Box::pin(producer(gw, req, p, Op::$op, None))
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

pub(super) fn app_door<'a>(
    gw: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let body = req.body_json().await?;
        let sid = scope(&p)?;
        if let Some(id) = &sid
            && gw.services().store.session_get(id.clone()).await?.is_none()
        {
            return Err(not_found("session", id));
        }
        if sid.is_none() && body.get("envelope").is_none() {
            return producer(gw, req, p, Op::Open, Some(body)).await;
        }
        if sid.is_none() && req.is_owned_stdio() {
            return Err(public(
                403,
                "permission-denied",
                "The host uses a live producer request",
            ));
        }
        let envelope = &body["envelope"];
        if !envelope.is_object() {
            return Err(bad(
                "the body must be {\"owner\": name, \"envelope\": {...}}",
            ));
        }
        let owner = body["owner"].as_str().filter(|s| {
            (1..=64).contains(&s.len()) && s.bytes().enumerate().all(|(i,b)| b.is_ascii_lowercase() || b.is_ascii_digit() || (i > 0 && b"._-".contains(&b)))
        }).ok_or_else(|| invalid("vis/view-app-door-refused","owner must match [a-z0-9][a-z0-9._-]{0,63}: a lowercase letter or digit, then up to 63 of a-z 0-9 . _ -"))?;
        let owner = Owner::AppDoor(owner.to_owned());
        let verb = nonblank(&envelope["op"]).unwrap_or("open");
        let answer = if verb == "open" {
            let mut view = envelope["view"].clone();
            if view["placement"] != "attachment" {
                return Err(invalid_view(
                    "the gateway app door opens only apps: placement \"attachment\"",
                ));
            }
            if nonblank(&view["session_id"]).is_some_and(|id| sid.as_deref() != Some(id)) {
                return Err(public(
                    403,
                    "vis/view-app-door-refused",
                    "The caller does not own this app.",
                ));
            }
            if sid.is_some() && view["scope"] == "global" {
                return Err(invalid(
                    "vis/view-app-door-refused",
                    "open a global app through POST /v1/apps",
                ));
            }
            if sid.is_none() {
                view["scope"] = json!("global");
            }
            gw.views()
                .open_live(gw, sid.as_deref(), owner, view, envelope)
                .await?
        } else {
            let id = nonblank(&envelope["view_id"]).ok_or_else(|| {
                invalid_patch(format!(
                    "a live {verb} names no view_id — pass the id `open` answered"
                ))
            })?;
            let entry = gw.views().load(gw, sid.as_deref(), id).await?;
            let entry = if let Some(entry) = entry.filter(|e| e.is_app()) {
                entry
            } else {
                return Err(invalid_patch(format!(
                    "a live {verb} needs an app — {id} is no app"
                )));
            };
            if !entry.is_owned(&owner) {
                return Err(public(
                    403,
                    "vis/view-app-door-refused",
                    "The caller does not own this app.",
                ));
            }
            let (op, body) = match verb {
                "patch" => {
                    let mut patch = if let Some(nodes) = envelope.get("nodes") {
                        json!({"nodes":nodes})
                    } else {
                        envelope["patch"].clone()
                    };
                    if let Some(v) = envelope.get("validators")
                        && patch.is_object()
                    {
                        patch["validators"] = v.clone();
                    }
                    (Op::Patch, patch)
                }
                "close" => (
                    Op::End,
                    envelope.get("ending").cloned().unwrap_or(json!({})),
                ),
                "state" => (Op::State, json!({})),
                "watch" => (Op::Watch, envelope.clone()),
                "watch_result" | "unwatch" => {
                    let ms = envelope["timeout_ms"].as_u64().unwrap_or(0);
                    if ms > 30_000 {
                        return Err(invalid_patch("watch_result timeout_ms must be 0..30000"));
                    }
                    let watch = envelope["watch_id"].as_str().unwrap_or_default();
                    let answer = gw
                        .views()
                        .watch_result(gw, &entry, watch, ms, verb == "unwatch")
                        .await;
                    return Ok(Response::json(200, &answer));
                }
                "validated" => (Op::Validated, envelope.clone()),
                "archive" => (Op::Archive, json!({})),
                "reply" => (Op::Reply, envelope.clone()),
                "submission" => (Op::Submission, envelope.clone()),
                "events" => {
                    let ms = envelope["timeout_ms"].as_u64().unwrap_or(0);
                    if ms > 30_000 {
                        return Err(invalid(
                            "vis/view-app-door-refused",
                            "events timeout_ms must be at most 30000 on the gateway app door",
                        ));
                    }
                    let after = envelope["after"].as_u64().unwrap_or(0);
                    let reader = gw.views().reader(entry, gw.ports().clock.clone());
                    let mut page = reader
                        .read(after, ms, envelope["public_only"] == true)
                        .await?;
                    page["view_id"] = json!(id);
                    return Ok(Response::json(200, &page));
                }
                _ => {
                    return Err(ApiError::new(
                        400,
                        "vis/view-unknown-live-op",
                        format!("unknown live view op {verb:?}"),
                    ));
                }
            };
            operation(gw, req, entry, op, body, "").await?
        };
        Ok(Response::json(200, &answer))
    })
}
