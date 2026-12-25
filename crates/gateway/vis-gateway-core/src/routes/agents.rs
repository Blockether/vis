//! Council and managed subagent requests for one session.

use super::common::{answer, not_found, path_id, valid_uuid};
use crate::{
    ApiError, Gateway, Handler, Method, Params, Request, Response,
    agents::{self, Command},
    council::{self, Message, Purpose},
    services::ApiFuture,
};
use serde_json::{Map, Value, json};
use vis_contract::council::CouncilSource;

pub(super) const ROUTES: &[(Method, &str, Handler)] = &[
    (Method::Get, "/v1/sessions/:sid/council", council_get),
    (Method::Post, "/v1/sessions/:sid/council/changed", changed),
    (
        Method::Get,
        "/v1/sessions/:sid/council/entries",
        council_get,
    ),
    (Method::Post, "/v1/sessions/:sid/council/entries", publish),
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

/// The Council read that the path names. A path of one entry has its own branch.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum CouncilRead {
    Binding,
    Entries,
    Members,
    Threads,
}

impl CouncilRead {
    fn read(path: &str) -> Self {
        match path.rsplit('/').next() {
            Some("entries") => Self::Entries,
            Some("members") => Self::Members,
            Some("threads") => Self::Threads,
            _ => Self::Binding,
        }
    }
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
        let kind = CouncilRead::read(&request.path);
        if let Some(entry) = entry {
            opts.insert(
                "entry_id".into(),
                integer(&crate::http::decode(entry, false).unwrap_or_else(|| entry.into()))?,
            );
            council::fields(&opts, &["entry_id", "space_id"])?;
            let id = council::bound(&opts, "entry_id", 1, u64::MAX)?.unwrap_or_default();
            let asked = opts.get("space_id").and_then(Value::as_str);
            let gid = council::space(gw, &sid, asked, Some(id)).await?;
            return answer(200, council::get(gw, &gid, id).await?);
        }
        match kind {
            CouncilRead::Entries | CouncilRead::Threads => {
                council::fields(&opts, &["after", "space_id", "limit", "thread_id"])?;
                let thread = council::bound(&opts, "thread_id", 1, u64::MAX)?;
                let after = council::bound(&opts, "after", 0, u64::MAX)?.unwrap_or_default();
                let limit = council::bound(&opts, "limit", 1, 50)?.unwrap_or(50);
                let roots = kind == CouncilRead::Threads;
                if roots && thread.is_some() {
                    return Err(council::invalid("threads does not accept thread_id"));
                }
                let asked = opts.get("space_id").and_then(Value::as_str);
                let gid = council::space(gw, &sid, asked, thread).await?;
                if roots {
                    answer(200, council::threads(gw, gid, after, limit).await?)
                } else {
                    let page = council::entries(gw, gid, thread, after, limit).await?;
                    answer(200, page)
                }
            }
            CouncilRead::Binding | CouncilRead::Members => {
                council::fields(&opts, &["space_id"])?;
                let asked = opts.get("space_id").and_then(Value::as_str);
                if kind == CouncilRead::Members {
                    let gid = council::space(gw, &sid, asked, None).await?;
                    answer(200, council::member_rows(gw, &gid).await?)
                } else {
                    answer(200, council::binding(gw, &sid).await?)
                }
            }
        }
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
        let purpose = if request.path.ends_with("/wake") {
            Purpose::Wake
        } else {
            Purpose::Talk
        };
        let mut message = Message::read(opts, purpose)?;
        message.source = CouncilSource::Sdk;
        answer(200, council::publish(gw, &sid, message).await?)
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
        answer(200, gw.team().changed(gw, &sid, opts.get("after")).await?)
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_council_path_names_its_read() {
        for (path, read) in [
            ("/v1/sessions/s/council", CouncilRead::Binding),
            ("/v1/sessions/s/council/entries", CouncilRead::Entries),
            ("/v1/sessions/s/council/members", CouncilRead::Members),
            ("/v1/sessions/s/council/threads", CouncilRead::Threads),
        ] {
            assert_eq!(CouncilRead::read(path), read, "{path}");
        }
    }
}
