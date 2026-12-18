//! Session history over HTTP: the same index and text handles as `read_session`,
//! and the trajectory export.
use super::*;
use crate::history::{Address, Query};

fn bad(message: impl Into<String>) -> ApiError {
    ApiError::new(400, "invalid-request", message)
}

/// Decoded query pairs; a key without a value is an empty string.
fn pairs(req: &Request) -> Vec<(String, String)> {
    req.raw_query
        .as_deref()
        .unwrap_or_default()
        .split('&')
        .filter(|s| !s.is_empty())
        .filter_map(|pair| {
            let (key, value) = pair.split_once('=').unwrap_or((pair, ""));
            Some((
                crate::http::decode(key, true)?,
                crate::http::decode(value, true)?,
            ))
        })
        .collect()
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
        match key.as_str() {
            "turn" => query.turn = Some(number(&key, &value)?),
            "from_turn" => query.from_turn = Some(number(&key, &value)?),
            "to_turn" => query.to_turn = Some(number(&key, &value)?),
            "search" => query.search = Some(value),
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
        let sid = path_id(p, "sid");
        let query = query(req)?;
        answer(200, crate::history::read(g, &sid, None, &query).await?)
    })
}

/// `GET /v1/sessions/:sid/history/text`: one part of a text handle of this session.
pub(super) fn text<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let sid = path_id(p, "sid");
        let (mut reference, mut from) = (None, 0);
        for (key, value) in pairs(req) {
            match key.as_str() {
                "ref" => reference = Some(value),
                "from" => {
                    from = value
                        .trim()
                        .parse()
                        .map_err(|_| bad("from must be a whole number."))?;
                }
                _ => return Err(bad("history/text takes ref and from.")),
            }
        }
        let reference = reference.ok_or_else(|| bad("Pass the ref of a text handle."))?;
        // A handle of another session is read through that session's route.
        if Address::decode(&reference)?.sid() != sid {
            return Err(bad("This text handle belongs to another session."));
        }
        answer(
            200,
            crate::history::read_text(g, &sid, &reference, from).await?,
        )
    })
}

pub(super) fn trajectory<'a>(
    g: &'a Gateway,
    _: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let raw = path_id(p, "sid");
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
        let bytes = vis_codec::wire::canonical_json_str(&value).into_bytes();
        crate::snapshot::trajectory::check_size(bytes.len(), limit)?;
        Ok(Response::bytes(200, "application/json", bytes))
    })
}
