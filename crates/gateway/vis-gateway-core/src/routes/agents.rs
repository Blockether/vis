//! Council and managed subagent requests for one session.

use super::{
    common::{answer, path_id},
    sessions,
};
use crate::{
    Gateway, Handler, Method, Param, Params, QueryKey, Request, Response,
    agents::{self, Command},
    council::{self, Message, ReadRequest},
    http::arguments,
    rules::Shape,
    services::ApiFuture,
};
use serde::Serialize;
use std::borrow::Cow;
use vis_contract::{
    council::{CouncilSource, CouncilSpaceRequest, CouncilWatch},
    open::{self, Any, Object},
};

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

/// The fields of a read in the query of its request.
fn query(request: &Request) -> Object {
    let mut fields = Object::new();
    let pairs = request.raw_query.as_deref().unwrap_or_default().split('&');
    for pair in pairs.filter(|pair| !pair.is_empty()) {
        let (key, value) = pair.split_once('=').unwrap_or((pair, ""));
        let key = crate::http::decode(key, true).unwrap_or(Cow::Borrowed(key));
        let value = crate::http::decode(value, true).unwrap_or(Cow::Borrowed(value));
        let value = match QueryKey::of(&key) {
            Some(QueryKey::After | QueryKey::Limit | QueryKey::ThreadId) => {
                whole(&value).map_or_else(|| value.as_ref().into(), Any::from)
            }
            _ => value.as_ref().into(),
        };
        fields.insert(key.into_owned(), value);
    }
    fields
}

fn whole(text: &str) -> Option<i64> {
    text.parse().ok()
}

/// The Space log is reached through an owned session, not just its ID.
async fn council_session(gw: &Gateway, params: Params<'_>) -> Result<String, crate::ApiError> {
    let id = path_id(params, Param::Sid);
    Ok(sessions::local_record(gw, &id).await?.session.id)
}

fn binding<'a>(
    gw: &'a Gateway,
    request: &'a Request,
    params: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let _: CouncilSpaceRequest = arguments(&query(request), Shape::CouncilSpaceRequest)?;
        let sid = council_session(gw, params).await?;
        answer(200, council::binding(gw, &sid).await?)
    })
}

/// The entry that the path names. The rules refuse one that is not a number.
#[derive(Serialize)]
struct EntryPath {
    entry_id: Any,
}

fn entry<'a>(gw: &'a Gateway, request: &'a Request, params: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(params, Param::EntryId);
        let mut fields = query(request);
        let entry_id = whole(&id).map_or_else(|| id.into(), Any::from);
        open::write_fields(&mut fields, EntryPath { entry_id });
        let read = ReadRequest::Entry(arguments(&fields, Shape::CouncilGetRequest)?);
        let sid = council_session(gw, params).await?;
        answer(200, council::read(gw, &sid, read).await?)
    })
}

fn members<'a>(
    gw: &'a Gateway,
    request: &'a Request,
    params: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let read = arguments(&query(request), Shape::CouncilSpaceRequest)?;
        let sid = council_session(gw, params).await?;
        answer(
            200,
            council::read(gw, &sid, ReadRequest::Members(read)).await?,
        )
    })
}

fn entries<'a>(
    gw: &'a Gateway,
    request: &'a Request,
    params: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let read = arguments(&query(request), Shape::CouncilPageRequest)?;
        let sid = council_session(gw, params).await?;
        answer(
            200,
            council::read(gw, &sid, ReadRequest::Entries(read)).await?,
        )
    })
}

fn threads<'a>(
    gw: &'a Gateway,
    request: &'a Request,
    params: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let read = arguments(&query(request), Shape::CouncilThreadsRequest)?;
        let sid = council_session(gw, params).await?;
        answer(
            200,
            council::read(gw, &sid, ReadRequest::Threads(read)).await?,
        )
    })
}

fn publish<'a>(
    gw: &'a Gateway,
    request: &'a Request,
    params: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let message = if request.path.ends_with("/wake") {
            Message::wake(request.checked(Shape::CouncilWake).await?)
        } else {
            Message::talk(request.checked(Shape::CouncilPublish).await?)
        };
        let message = Message {
            source: CouncilSource::Sdk,
            ..message
        };
        let sid = council_session(gw, params).await?;
        answer(200, council::publish(gw, &sid, message).await?)
    })
}

fn changed<'a>(
    gw: &'a Gateway,
    request: &'a Request,
    params: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let sid = council_session(gw, params).await?;
        let CouncilWatch { after } = request.body().await?;
        answer(
            200,
            gw.team()
                .changed(gw, &sid, after.value().map(String::as_str))
                .await?,
        )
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
        let action = request.path.rsplit('/').next().unwrap_or_default();
        if action == "timeline" {
            return answer(200, agents::timeline(gw, &sid, &child).await?);
        }
        let args = request.body().await?;
        let command = match action {
            "answer" => Command::answer(&args)?,
            "run" => Command::run(&args)?,
            _ => Command::spawn(&args)?,
        };
        answer(200, agents::operation(gw, &sid, command).await?)
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_contract::council::CouncilThreadsRequest;

    #[test]
    fn a_council_query_has_only_the_fields_of_its_read() {
        let read = |raw: &str| {
            let mut request = Request::new("GET", "/v1/sessions/s/council/threads");
            request.raw_query = Some(raw.into());
            arguments::<CouncilThreadsRequest>(&query(&request), Shape::CouncilThreadsRequest)
                .map_err(|error| error.message().to_owned())
        };
        let page = read("after=3&&space_id=a%20b&limit=2").unwrap();
        assert_eq!((page.after, page.limit), (Some(3), Some(2)));
        assert_eq!(page.space_id.as_deref(), Some("a b"));
        for (raw, refusal) in [
            ("after=x", "after must be a whole number of at least 0."),
            (
                "limit=51",
                "limit: the number is greater than the maximum 50.",
            ),
            ("thread_id=1", "thread_id is not a known field."),
        ] {
            assert_eq!(read(raw).unwrap_err(), refusal);
        }
    }
}
