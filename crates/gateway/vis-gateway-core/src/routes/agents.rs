//! Council and managed subagent requests for one session.

use super::common::{answer, not_found, path_id, valid_uuid};
use crate::{
    ApiError, Gateway, Handler, Method, Param, Params, QueryKey, Request, Response,
    agents::{self, Command},
    council::{self, Message, Purpose, ReadKind, ReadRequest},
    services::ApiFuture,
    views::Sent,
};
use serde::Deserialize;
use serde_json::Value;
use std::borrow::Cow;
use vis_contract::council::CouncilSource;

pub(super) const ROUTES: &[(Method, &str, Handler)] = &[
    (Method::Get, "/v1/sessions/:sid/council", binding),
    (Method::Post, "/v1/sessions/:sid/council/changed", changed),
    (Method::Get, "/v1/sessions/:sid/council/entries", entries),
    (Method::Post, "/v1/sessions/:sid/council/entries", publish),
    (
        Method::Get,
        "/v1/sessions/:sid/council/entries/:entry-id",
        entry,
    ),
    (Method::Get, "/v1/sessions/:sid/council/members", members),
    (Method::Get, "/v1/sessions/:sid/council/threads", threads),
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

fn integer(value: &str) -> Result<i64, ApiError> {
    value
        .parse()
        .map_err(|_| council::invalid("Council identifiers and cursors must be integers"))
}

/// The fields of a read in the query of its request. It can have the fields `keys`.
fn query(request: &Request, keys: &[QueryKey]) -> Result<ReadRequest, ApiError> {
    let mut read = ReadRequest::default();
    let pairs = request.raw_query.as_deref().unwrap_or_default().split('&');
    for pair in pairs.filter(|pair| !pair.is_empty()) {
        let (key, value) = pair.split_once('=').unwrap_or((pair, ""));
        let key = crate::http::decode(key, true).unwrap_or(Cow::Borrowed(key));
        let value = crate::http::decode(value, true).unwrap_or(Cow::Borrowed(value));
        match QueryKey::of(&key).filter(|key| keys.contains(key)) {
            Some(QueryKey::After) => read.after = integer(&value)?.into(),
            Some(QueryKey::ThreadId) => read.thread_id = integer(&value)?.into(),
            Some(QueryKey::Limit) => read.limit = integer(&value)?.into(),
            Some(QueryKey::SpaceId) => read.space_id = value.into_owned().into(),
            _ => {
                let names: Vec<_> = keys.iter().map(|key| key.name()).collect();
                return Err(council::unknown_field(&names));
            }
        }
    }
    Ok(read)
}

fn binding<'a>(
    gw: &'a Gateway,
    request: &'a Request,
    params: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        council::text(query(request, &[QueryKey::SpaceId])?.space_id, "space_id")?;
        answer(
            200,
            council::binding(gw, &path_id(params, Param::Sid)).await?,
        )
    })
}

fn entry<'a>(gw: &'a Gateway, request: &'a Request, params: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let mut read = query(request, &[QueryKey::SpaceId])?;
        read.entry_id = integer(&path_id(params, Param::EntryId))?.into();
        let sid = path_id(params, Param::Sid);
        answer(200, council::read(gw, &sid, ReadKind::Entry, read).await?)
    })
}

fn members<'a>(
    gw: &'a Gateway,
    request: &'a Request,
    params: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let read = query(request, &[QueryKey::SpaceId])?;
        let sid = path_id(params, Param::Sid);
        answer(200, council::read(gw, &sid, ReadKind::Members, read).await?)
    })
}

const PAGE: &[QueryKey] = &[
    QueryKey::After,
    QueryKey::SpaceId,
    QueryKey::Limit,
    QueryKey::ThreadId,
];

fn entries<'a>(
    gw: &'a Gateway,
    request: &'a Request,
    params: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let read = query(request, PAGE)?;
        let sid = path_id(params, Param::Sid);
        answer(200, council::read(gw, &sid, ReadKind::Entries, read).await?)
    })
}

fn threads<'a>(
    gw: &'a Gateway,
    request: &'a Request,
    params: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let read = query(request, PAGE)?;
        let sid = path_id(params, Param::Sid);
        answer(200, council::read(gw, &sid, ReadKind::Threads, read).await?)
    })
}

fn publish<'a>(
    gw: &'a Gateway,
    request: &'a Request,
    params: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let sid = path_id(params, Param::Sid);
        let Value::Object(mut opts) = request.body_json().await? else {
            return Err(council::invalid("Expected a Council JSON object"));
        };
        for field in ["after", "thread_id", "limit"] {
            if let Some(value) = opts.get_mut(field)
                && let Some(text) = value.as_str()
            {
                *value = integer(text)?.into();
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
    #[derive(Default, Deserialize)]
    #[serde(default, deny_unknown_fields)]
    struct Cursor {
        after: Sent<String>,
    }
    Box::pin(async move {
        let sid = path_id(params, Param::Sid);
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
        let body = request.body_json().await?;
        let cursor = Some(body).filter(Value::is_object);
        let cursor = cursor.and_then(|body| Cursor::deserialize(body).ok());
        let Cursor { after } =
            cursor.ok_or_else(|| council::invalid("Expected a Council cursor object"))?;
        answer(200, gw.team().changed(gw, &sid, after).await?)
    })
}

fn subagents<'a>(
    gw: &'a Gateway,
    request: &'a Request,
    params: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let child = path_id(params, Param::ChildId);
        let sid = path_id(params, Param::Sid);
        let command = match request.path.rsplit('/').next().unwrap_or_default() {
            "timeline" => return answer(200, agents::timeline(gw, &sid, &child).await?),
            "answer" => Command::Answer,
            "run" => Command::Run,
            _ => Command::Spawn,
        };
        let Value::Object(args) = request.body_json().await? else {
            return Err(council::invalid("Expected an agents JSON object"));
        };
        answer(200, agents::operation(gw, &sid, command, args).await?)
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_council_query_has_only_the_fields_of_its_read() {
        let read = |raw: &str| {
            let mut request = Request::new("GET", "/v1/sessions/s/council/entries");
            request.raw_query = Some(raw.into());
            query(&request, PAGE).map_err(|error| error.message().to_owned())
        };
        let page = read("after=3&&space_id=a%20b&limit=2").unwrap();
        assert_eq!(page.after.value(), Some(&3));
        assert_eq!(page.limit.value(), Some(&2));
        assert_eq!(page.space_id.text(), Some("a b"));
        assert!(page.thread_id.is_absent());
        assert_eq!(
            read("after=x").unwrap_err(),
            "Council identifiers and cursors must be integers"
        );
        assert!(read("entry_id=1").unwrap_err().ends_with(
            "additionalProperties false; supported fields: after, space_id, limit, thread_id"
        ));
    }
}
