use crate::{ApiError, Params, Request, Response, store::Archive};
use serde::Serialize;
use serde_json::Value;
use std::any::Any;

pub(super) fn answer(status: u16, data: impl Serialize + 'static) -> Result<Response, ApiError> {
    // Write a value as it is. `to_value` copies it first.
    if let Some(value) = (&data as &dyn Any).downcast_ref() {
        return Ok(Response::json(status, value));
    }
    Ok(Response::json(
        status,
        &serde_json::to_value(data)
            .map_err(|_| ApiError::new(500, "internal-error", "Cannot write the response."))?,
    ))
}

/// The value at `key`, or null. Like `value[key]`, but never indexes.
pub(super) fn field<'a>(value: &'a Value, key: &str) -> &'a Value {
    value.get(key).unwrap_or(&Value::Null)
}

/// `value` with `account` set when there is one. A value that is no object becomes one.
pub(super) fn with_account(value: Value, account: Option<String>) -> Value {
    let Some(account) = account else {
        return value;
    };
    let mut map = value.as_object().cloned().unwrap_or_default();
    map.insert("account".into(), Value::String(account));
    Value::Object(map)
}

pub(super) fn validated(request: &Request, payload: &Value, parts: &Value) -> Response {
    let etag =
        vis_codec::etag::weak_etag_bytes(vis_codec::wire::canonical_json_str(parts).as_bytes());
    let mut response = if request.headers.get("if-none-match") == Some(&etag) {
        Response::empty(304)
    } else {
        Response::json(200, payload)
    };
    response.headers.insert("etag", etag);
    response.headers.insert("cache-control", "no-cache");
    response
}

pub(super) fn archived(request: &Request) -> Result<Archive, ApiError> {
    match request.query_str("archived").as_deref() {
        None | Some("exclude") => Ok(Archive::Exclude),
        Some("only") => Ok(Archive::Only),
        Some("include") => Ok(Archive::Include),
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
