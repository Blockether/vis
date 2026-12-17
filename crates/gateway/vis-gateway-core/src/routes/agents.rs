//! Council and managed subagent requests for one session.

use super::common::{not_found, path_id, valid_uuid};
use crate::{
    ApiError, Gateway, Handler, Method, Params, Request, Response,
    agents::{self, Command},
    council,
    services::ApiFuture,
};
use serde_json::{Map, Value, json};

pub(super) const ROUTES: &[(Method, &str, Handler)] = &[
    (Method::Get, "/v1/sessions/:sid/council", council_get),
    (Method::Post, "/v1/sessions/:sid/council/changed", changed),
    (
        Method::Get,
        "/v1/sessions/:sid/council/entries",
        council_get,
    ),
    (Method::Post, "/v1/sessions/:sid/council/entries", publish),
    (Method::Post, "/v1/sessions/:sid/council/owners", owners),
    (
        Method::Get,
        "/v1/sessions/:sid/council/entries/:entry-id",
        council_get,
    ),
    (
        Method::Get,
        "/v1/sessions/:sid/council/members",
        council_get,
    ),
    (
        Method::Get,
        "/v1/sessions/:sid/council/threads",
        council_get,
    ),
    (Method::Post, "/v1/sessions/:sid/council/wake", publish),
    (Method::Post, "/v1/sessions/:sid/agents", subagents),
    (
        Method::Get,
        "/v1/sessions/:sid/agents/:child-id/timeline",
        subagents,
    ),
    (Method::Post, "/v1/sessions/:sid/agents/answer", subagents),
    (Method::Post, "/v1/sessions/:sid/agents/deny", subagents),
    (Method::Post, "/v1/sessions/:sid/agents/extend", subagents),
    (Method::Post, "/v1/sessions/:sid/agents/grant", subagents),
    (Method::Post, "/v1/sessions/:sid/agents/run", subagents),
];

fn integer(value: &str) -> Result<Value, ApiError> {
    value
        .parse::<i64>()
        .map(Value::from)
        .map_err(|_| council::invalid("Council identifiers and cursors must be integers"))
}

fn query(request: &Request) -> Result<Map<String, Value>, ApiError> {
    let mut opts = Map::new();
    if let Some(q) = request.raw_query.as_deref() {
        for (key, value) in q
            .split('&')
            .filter(|p| !p.is_empty())
            .map(|p| p.split_once('=').unwrap_or((p, "")))
        {
            let key = crate::http::decode(key, true).unwrap_or_else(|| key.into());
            let value = crate::http::decode(value, true).unwrap_or_else(|| value.into());
            let value = if matches!(key.as_str(), "after" | "thread_id" | "limit") {
                integer(&value)?
            } else {
                value.into()
            };
            opts.insert(key, value);
        }
    }
    Ok(opts)
}

fn council_get<'a>(
    gw: &'a Gateway,
    request: &'a Request,
    params: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let entry = params.get("entry-id");
        let sid = path_id(params, "sid");
        let mut opts = query(request)?;
        let kind = request.path.rsplit('/').next().unwrap_or_default();
        if let Some(entry) = entry {
            opts.insert(
                "entry_id".into(),
                integer(&crate::http::decode(entry, false).unwrap_or_else(|| entry.into()))?,
            );
            council::fields(&opts, &["entry_id", "group_id"])?;
            let id = council::bound(&opts, "entry_id", 1, i64::MAX)?.unwrap_or_default();
            let gid =
                council::group(gw, &sid, opts.get("group_id").and_then(Value::as_str)).await?;
            return Ok(Response::json(200, &council::get(gw, &gid, id).await?));
        }
        let value = match kind {
            "entries" | "threads" => {
                council::fields(&opts, &["after", "group_id", "limit", "thread_id"])?;
                let thread = council::bound(&opts, "thread_id", 1, i64::MAX)?;
                let after = council::bound(&opts, "after", 0, i64::MAX)?.unwrap_or_default();
                let limit = council::bound(&opts, "limit", 1, 50)?.unwrap_or(50);
                let roots = kind == "threads";
                if roots && thread.is_some() {
                    return Err(council::invalid("threads does not accept thread_id"));
                }
                let gid =
                    council::group(gw, &sid, opts.get("group_id").and_then(Value::as_str)).await?;
                council::page(gw, gid, thread, roots, after, limit).await?
            }
            _ => {
                council::fields(&opts, &["group_id"])?;
                let gid =
                    council::group(gw, &sid, opts.get("group_id").and_then(Value::as_str)).await?;
                if kind == "members" {
                    Value::Array(council::members(gw, &gid).await?.into_iter().map(|(m, facts)| json!({"session_id":m.session_id,"title":facts.session.title.unwrap_or_default(),"state":m.state})).collect())
                } else {
                    let activation = council::snapshot(gw)
                        .into_iter()
                        .find(|m| m.session_id == sid)
                        .map(|m| m.activation_id);
                    json!({"default_group_id":gid,"activation_id":activation})
                }
            }
        };
        Ok(Response::json(200, &value))
    })
}

fn publish<'a>(
    gw: &'a Gateway,
    request: &'a Request,
    params: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let sid = path_id(params, "sid");
        let Value::Object(mut opts) = request.body_json().await.unwrap_or_default() else {
            return Err(council::invalid("Expected a Council JSON object"));
        };
        for field in ["after", "thread_id", "limit"] {
            if let Some(value) = opts.get_mut(field)
                && let Some(text) = value.as_str()
            {
                *value = integer(text)?;
            }
        }
        let value =
            council::publish(gw, &sid, opts, request.path.ends_with("/wake"), "sdk").await?;
        Ok(Response::json(200, &value))
    })
}

fn owners<'a>(
    gw: &'a Gateway,
    request: &'a Request,
    params: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let sid = path_id(params, "sid");
        let Value::Object(opts) = request.body_json().await.unwrap_or_default() else {
            return Err(council::invalid("Expected a Council owners object"));
        };
        Ok(Response::json(
            200,
            &council::owners(gw, &sid, &opts).await?,
        ))
    })
}

fn changed<'a>(
    gw: &'a Gateway,
    request: &'a Request,
    params: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let sid = path_id(params, "sid");
        if !valid_uuid(&sid)
            || gw
                .services()
                .store
                .session_get(sid.clone())
                .await?
                .is_none()
        {
            return Err(not_found("session", &sid));
        }
        let Value::Object(opts) = request.body_json().await.unwrap_or_default() else {
            return Err(council::invalid("Expected a Council cursor object"));
        };
        if opts.keys().any(|key| key != "after") {
            return Err(council::invalid("Expected a Council cursor object"));
        }
        Ok(Response::json(
            200,
            &gw.team().changed(gw, &sid, opts.get("after")).await?,
        ))
    })
}

fn subagents<'a>(
    gw: &'a Gateway,
    request: &'a Request,
    params: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let child = path_id(params.clone(), "child-id");
        let sid = path_id(params, "sid");
        let command = match request.path.rsplit('/').next().unwrap_or_default() {
            "timeline" => Command::Timeline,
            "answer" => Command::Answer,
            "deny" => Command::Deny,
            "grant" => Command::Grant,
            "extend" => Command::Extend,
            "run" => Command::Run,
            _ => Command::Spawn,
        };
        let args = if command == Command::Timeline {
            json!({"session_id":child})
        } else {
            request.body_json().await?
        };
        if !args.is_object() {
            return Err(council::invalid("Expected an agents JSON object"));
        }
        Ok(Response::json(
            200,
            &agents::operation(gw, &sid, command, args).await?,
        ))
    })
}
