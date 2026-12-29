use crate::{ApiError, Header, Param, Params, QueryKey, Request, Response, store::ArchiveFilter};
use serde::Serialize;
use serde_json::Value;
use std::borrow::Cow;
use vis_codec::etag::weak_etag_bytes;

/// An acknowledgement without data.
#[expect(
    clippy::empty_structs_with_brackets,
    reason = "a unit struct writes null, not an empty object"
)]
#[derive(Serialize)]
pub(super) struct Empty {}

pub(super) fn answer(status: u16, data: impl Serialize) -> Result<Response, ApiError> {
    Response::written(status, &data)
}

/// An answer with a tag of its text.
pub(super) fn validated(request: &Request, payload: &impl Serialize) -> Result<Response, ApiError> {
    let body = crate::http::to_json(payload)?;
    let tag = weak_etag_bytes(&body);
    let answer = || Response::bytes(200, "application/json", body);
    Ok(tagged(request, tag, answer))
}

/// The tag of an answer that has the time. `parts` is the answer without it.
pub(super) fn tag_of(parts: &impl Serialize) -> Result<String, ApiError> {
    Ok(weak_etag_bytes(&crate::http::to_json(parts)?))
}

/// The answer with its tag. It has no body when the client sent this tag.
pub(super) fn tagged(
    request: &Request,
    tag: String,
    answer: impl FnOnce() -> Response,
) -> Response {
    let mut response = if request.headers.get(Header::IfNoneMatch) == Some(&tag) {
        Response::empty(304)
    } else {
        answer()
    };
    response.headers.insert(Header::Etag, tag);
    response.headers.insert(Header::CacheControl, "no-cache");
    response
}

pub(super) fn archived(request: &Request) -> Result<ArchiveFilter, ApiError> {
    match request.query_str(QueryKey::Archived).as_deref() {
        None | Some("exclude") => Ok(ArchiveFilter::Exclude),
        Some("only") => Ok(ArchiveFilter::Only),
        Some("include") => Ok(ArchiveFilter::Include),
        _ => Err(ApiError::new(
            400,
            "invalid-archived",
            "archived must be exclude, include or only",
        )),
    }
}

pub(crate) use vis_codec::id::is_uuid as valid_uuid;

pub(super) fn path_id(params: Params<'_>, param: Param) -> String {
    let raw = params.get(param).unwrap_or_default();
    crate::http::decode(raw, false).map_or_else(|| raw.into(), Cow::into_owned)
}

pub(super) fn invalid(message: &'static str) -> ApiError {
    ApiError::new(400, "invalid-request", message)
}
pub(super) fn not_found(what: &'static str, id: &str) -> ApiError {
    let (kind, message, key) = match what {
        "session" => ("session-not-found", "unknown session", "session_id"),
        "project" => ("project-not-found", "unknown project", "project_id"),
        _ => ("space-not-found", "unknown Space", "space_id"),
    };
    let error = ApiError::new(404, kind, message).extra(key, id);
    if what == "project" {
        error
    } else {
        error.public(message)
    }
}
pub(super) fn busy(id: &str) -> ApiError {
    ApiError::new(
        409,
        "session-busy",
        "this session is still working - archive it once its turn is done",
    )
    .extra("session_id", id)
}
pub(super) fn text(value: &Value) -> Option<String> {
    let raw = value.as_str()?;
    (!raw.trim().is_empty()).then(|| raw.into())
}
pub(super) fn truthy(value: &Value) -> bool {
    !matches!(value, Value::Null | Value::Bool(false))
}
