//! Session history over HTTP: the same index and text handles as `read_session`,
//! and the trajectory export.
use super::*;
use crate::QueryKey;
use crate::history::Query;
use std::borrow::Cow;

fn bad(message: impl Into<String>) -> ApiError {
    ApiError::new(400, "invalid-request", message)
}

/// Decoded query pairs; a key without a value is an empty string.
fn pairs(req: &Request) -> impl Iterator<Item = (Option<QueryKey>, Cow<'_, str>)> {
    req.raw_query
        .as_deref()
        .unwrap_or_default()
        .split('&')
        .filter(|s| !s.is_empty())
        .filter_map(|pair| {
            let (key, value) = pair.split_once('=').unwrap_or((pair, ""));
            Some((
                QueryKey::of(&crate::http::decode(key, true)?),
                crate::http::decode(value, true)?,
            ))
        })
}

fn number(key: &str, value: &str) -> Result<i64, ApiError> {
    value
        .trim()
        .parse()
        .map_err(|_| bad(format!("{key} must be a turn number.")))
}

fn query(req: &Request) -> Result<Query, ApiError> {
    let mut query = Query::default();
    for (key, value) in pairs(req) {
        match key {
            Some(QueryKey::Turn) => query.turn = Some(number("turn", &value)?),
            Some(QueryKey::FromTurn) => query.from_turn = Some(number("from_turn", &value)?),
            Some(QueryKey::ToTurn) => query.to_turn = Some(number("to_turn", &value)?),
            Some(QueryKey::Search) => query.search = Some(value.into_owned()),
            _ => return Err(bad("history takes turn, from_turn, to_turn and search.")),
        }
    }
    Ok(query)
}

/// `GET /v1/sessions/:sid/history`: the index, or the matches of `search`.
pub(super) fn history<'a>(
    g: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let sid = path_id(p, Param::Sid);
        let query = query(req)?;
        answer(200, crate::history::read(g, &sid, None, &query).await?)
    })
}

/// `GET /v1/sessions/:sid/history/text`: one part of a text handle of this session.
pub(super) fn text<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let sid = path_id(p, Param::Sid);
        let (mut reference, mut from) = (None, 0);
        for (key, value) in pairs(req) {
            match key {
                Some(QueryKey::Ref) => reference = Some(value),
                Some(QueryKey::From) => {
                    from = value
                        .trim()
                        .parse()
                        .map_err(|_| bad("from must be a whole number."))?;
                }
                _ => return Err(bad("history/text takes ref and from.")),
            }
        }
        let reference = reference.ok_or_else(|| bad("Pass the ref of a text handle."))?;
        // A handle names no session: the path does.
        answer(
            200,
            crate::history::read_text(g, &sid, &sid, &reference, from).await?,
        )
    })
}

pub(super) fn trajectory<'a>(
    g: &'a Gateway,
    _: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let raw = path_id(p, Param::Sid);
        let facts = sessions::lookup(g, &raw)
            .await?
            .ok_or_else(|| not_found("session", &raw))?;
        let svc = g.services().snapshots.as_ref().ok_or_else(|| {
            ApiError::new(503, "store-unavailable", "Session export is not available.")
        })?;
        let limit = sessions::snapshot::size_limit(g).await;
        let value = svc
            .trajectory(
                facts.session.id,
                limit,
                g.config.version.clone().unwrap_or_else(|| "dev".into()),
                g.config.token.clone(),
            )
            .await?
            .ok_or_else(|| not_found("session", &raw))?;
        let bytes = canonical_json_str(&value).into_bytes();
        crate::snapshot::trajectory::check_size(bytes.len(), limit)?;
        Ok(Response::bytes(200, "application/json", bytes))
    })
}
