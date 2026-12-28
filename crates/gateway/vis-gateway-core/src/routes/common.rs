use crate::{ApiError, Params, Request, Response, store::ArchiveFilter};
use serde::Serialize;
use serde_json::Value;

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

/// `payload` with a tag of `parts`: what changes the answer for the client.
pub(super) fn validated(
    request: &Request,
    payload: &impl Serialize,
    parts: &impl Serialize,
) -> Result<Response, ApiError> {
    let parts = serde_json::to_vec(parts)
        .map_err(|_| ApiError::new(500, "internal-error", "Cannot write the response."))?;
    let etag = vis_codec::etag::weak_etag_bytes(&parts);
    let mut response = if request.headers.get("if-none-match") == Some(&etag) {
        Response::empty(304)
    } else {
        Response::json(200, payload)
    };
    response.headers.insert("etag", etag);
    response.headers.insert("cache-control", "no-cache");
    Ok(response)
}

pub(super) fn archived(request: &Request) -> Result<ArchiveFilter, ApiError> {
    match request.query_str("archived").as_deref() {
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

pub(super) fn path_id(params: Params<'_>, name: &str) -> String {
    let raw = params.get(name).unwrap_or_default();
    crate::http::decode(raw, false).unwrap_or_else(|| raw.into())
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
