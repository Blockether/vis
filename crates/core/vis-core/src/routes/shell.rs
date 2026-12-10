use super::common::{answer, invalid, path_id};
use crate::{
    Gateway, Method, Params, Request, Response,
    services::{ApiFuture, ShellCall},
};
use serde_json::{Map, Value, json};

/// Accept the old route without adding it to the published contract.
fn legacy_path(path: &str) -> Option<String> {
    let rest = path.strip_prefix("/v1/sessions/")?;
    let (sid, tail) = rest.split_once('/')?;
    let suffix = tail.strip_prefix("bash")?;
    if !suffix.is_empty() && !suffix.starts_with('/') {
        return None;
    }
    Some(format!("/v1/sessions/{sid}/shell{suffix}"))
}

pub(crate) fn canonical_path(path: &str) -> std::borrow::Cow<'_, str> {
    legacy_path(path).map_or_else(|| path.into(), Into::into)
}

pub(super) const ROUTES: super::Area = &[
    (Method::Post, "/v1/sessions/:sid/shell", start),
    (Method::Get, "/v1/sessions/:sid/shell", list),
    (Method::Get, "/v1/sessions/:sid/shell/:shell-id", read),
    (Method::Get, "/v1/sessions/:sid/shell/:shell-id/log", logs),
    (
        Method::Post,
        "/v1/sessions/:sid/shell/:shell-id/input",
        input,
    ),
    (Method::Post, "/v1/sessions/:sid/shell/:shell-id/stop", stop),
];

async fn call(
    g: &Gateway,
    req: &Request,
    p: Params<'_>,
    call: ShellCall,
) -> Result<Response, crate::ApiError> {
    let id = path_id(p, "sid");
    if !g.has_named_lease(req) {
        let message = "A live named SDK client lease is required";
        return Err(crate::ApiError::new(403, "permission-denied", message).public(message));
    }
    if super::sessions::lookup(g, &id).await?.is_none() {
        return Err(
            crate::ApiError::new(404, "session-not-found", "No such session.")
                .public("No such session."),
        );
    }
    answer(200, g.services().shell.shell(req, id, call).await?)
}
fn id(p: &Params<'_>) -> String {
    path_id(p.clone(), "shell-id")
}

fn start<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let body = req.body_json().await?;
        let object = body
            .as_object()
            .ok_or_else(|| invalid("The Shell request must be an object."))?;
        let keys = [
            "command",
            "is_jailed",
            "cwd",
            "env",
            "stdin",
            "is_tty",
            "args",
            "id",
            "allow_read_write",
            "timeout",
        ];
        if object.keys().any(|key| !keys.contains(&key.as_str()))
            || !body["command"].as_str().is_some_and(|s| !s.is_empty())
            || object.get("is_jailed").is_some_and(|v| !v.is_boolean())
            || !["cwd", "id"]
                .into_iter()
                .all(|key| body[key].is_null() || body[key].is_string())
            || body["id"].as_str() == Some("")
            || !stdin_shape(object.get("stdin").unwrap_or(&Value::Null))
            || object.get("is_tty").is_some_and(|v| !v.is_boolean())
            || object.get("args").is_some_and(|v| {
                !v.as_array()
                    .is_some_and(|words| words.iter().all(Value::is_string))
            })
            || (!body["timeout"].is_null()
                && !body["timeout"]
                    .as_f64()
                    .is_some_and(|v| v.is_finite() && v > 0.0))
            || (!body["env"].is_null()
                && !body["env"]
                    .as_object()
                    .is_some_and(|values| values.values().all(|v| v.is_null() || v.is_string())))
            || object.get("allow_read_write").is_some_and(|v| {
                !v.as_array().is_some_and(|paths| {
                    paths
                        .iter()
                        .all(|v| v.as_str().is_some_and(|p| !p.is_empty()))
                })
            })
        {
            return Err(invalid("Check the SDK request arguments."));
        }
        call(g, req, p, ShellCall::Start(body)).await
    })
}
/// Stdin is absent, text, or `{"base64": text}`. The old modes `tty` and `null` are refused.
fn stdin_shape(value: &Value) -> bool {
    match value {
        Value::Null => true,
        Value::String(text) => !matches!(text.as_str(), "tty" | "null"),
        Value::Object(map) => map.len() == 1 && map.get("base64").is_some_and(Value::is_string),
        Value::Bool(_) | Value::Number(_) | Value::Array(_) => false,
    }
}

fn list<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(call(g, req, p, ShellCall::List))
}
fn read<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    let id = id(&p);
    Box::pin(call(
        g,
        req,
        p,
        ShellCall::Read {
            id,
            wait_ms: req.query("wait_ms").unwrap_or(0),
        },
    ))
}
fn logs<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let invalid_options = || {
            let message = "Check the SDK request arguments.";
            invalid(message).public(message)
        };
        let mut options = Map::new();
        for (query, key) in [("start", "offset"), ("lines", "lines"), ("limit", "limit")] {
            if let Some(raw) = req.query_raw(query) {
                let n = raw
                    .trim()
                    .parse::<i64>()
                    .ok()
                    .filter(|n| key != "limit" || *n >= 0)
                    .ok_or_else(invalid_options)?;
                options.insert(key.into(), json!(n));
            }
        }
        if let Some(raw) = req.query_raw("max_pages") {
            let count = if raw == "all" {
                Value::Null
            } else {
                json!(
                    raw.parse::<u64>()
                        .ok()
                        .filter(|n| *n > 0)
                        .ok_or_else(invalid_options)?
                )
            };
            options.insert("max_pages".into(), count);
        }
        if let Some(raw) = req.query_raw("stream") {
            if !matches!(raw.as_str(), "out" | "stdout" | "stderr") {
                return Err(invalid_options());
            }
            options.insert("stream".into(), json!(raw));
        }
        let id = id(&p);
        call(g, req, p, ShellCall::Logs { id, options }).await
    })
}
fn input<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let body = req.body_json().await?;
        let text = body["text"]
            .as_str()
            .filter(|_| body.as_object().is_some_and(|obj| obj.len() == 1))
            .ok_or_else(|| invalid("Check the SDK request arguments."))?;
        let id = id(&p);
        call(
            g,
            req,
            p,
            ShellCall::Input {
                id,
                text: text.into(),
            },
        )
        .await
    })
}
fn stop<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        if !req
            .body_json()
            .await?
            .as_object()
            .is_some_and(Map::is_empty)
        {
            return Err(invalid("Check the SDK request arguments."));
        }
        let id = id(&p);
        call(g, req, p, ShellCall::Stop { id }).await
    })
}
