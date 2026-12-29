use crate::{ApiError, Header, Param, Params, QueryKey, Request, Response, store::ArchiveFilter};
use serde::Serialize;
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
    let filter = request.query_word(QueryKey::Archived)?;
    Ok(filter.unwrap_or(ArchiveFilter::Exclude))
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
    let public = |kind, message| ApiError::new(404, kind, message).public(message);
    match what {
        "session" => public("session-not-found", "unknown session")
            .detail(|error| error.session_id = Some(id.into())),
        "project" => ApiError::new(404, "project-not-found", "unknown project")
            .detail(|error| error.project_id = Some(id.into())),
        _ => public("space-not-found", "unknown Space")
            .detail(|error| error.space_id = Some(id.into())),
    }
}
pub(super) fn busy(id: &str) -> ApiError {
    ApiError::new(
        409,
        "session-busy",
        "this session is still working - archive it once its turn is done",
    )
    .detail(|error| error.session_id = Some(id.into()))
}
