use super::common::{invalid, path_id};
use crate::{
    Gateway, Method, Params, Request, Response,
    services::{ApiFuture, ProviderOp},
};
use serde_json::{Value, json};

pub(super) const ROUTES: super::Area = &[
    (Method::Get, "/v1/provider-presets", presets),
    (Method::Post, "/v1/providers", add),
    (Method::Delete, "/v1/providers/:provider-id", remove),
    (
        Method::Post,
        "/v1/providers/:provider-id/auth/start",
        auth_start,
    ),
    (
        Method::Post,
        "/v1/providers/:provider-id/auth/complete",
        auth_complete,
    ),
    (
        Method::Post,
        "/v1/providers/:provider-id/auth/poll",
        auth_poll,
    ),
    (
        Method::Post,
        "/v1/providers/:provider-id/auth/cancel",
        auth_cancel,
    ),
    (Method::Get, "/v1/providers/:provider-id/limits", limits),
    (Method::Post, "/v1/providers/:provider-id/logout", logout),
    (Method::Get, "/v1/providers/:provider-id/models", models),
    (
        Method::Post,
        "/v1/providers/:provider-id/reset-credits/consume",
        reset,
    ),
    (Method::Get, "/v1/providers/:provider-id/status", status),
];

macro_rules! route {
    ($name:ident, $op:ident) => {
        pub(super) fn $name<'a>(
            g: &'a Gateway,
            req: &'a Request,
            p: Params<'a>,
        ) -> ApiFuture<'a, Response> {
            dispatch(g, req, p, ProviderOp::$op)
        }
    };
}
route!(presets, Presets);
route!(add, Add);
route!(remove, Remove);
route!(auth_start, AuthStart);
route!(auth_complete, AuthComplete);
route!(auth_poll, AuthPoll);
route!(auth_cancel, AuthCancel);
route!(limits, Limits);
route!(logout, Logout);
route!(models, Models);
route!(reset, ResetCredits);
route!(status, Status);
route!(catalog, Catalog);
route!(select, Select);

fn dispatch<'a>(
    g: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
    op: ProviderOp,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let provider = p.get("provider-id").map(|_| path_id(p, "provider-id"));
        let input = match op {
            ProviderOp::Add => {
                let body = req.body_json().await?;
                let id = nonblank(&body["id"])
                    .ok_or_else(|| invalid("id must be a non-blank provider id"))?;
                let base = nonblank(&body["base_url"])
                    .map(|url| url.trim_end_matches('/'))
                    .filter(|url| !url.is_empty());
                json!({"id": id, "base_url": base})
            }
            ProviderOp::AuthComplete | ProviderOp::AuthPoll | ProviderOp::AuthCancel => {
                let body = req.body_json().await?;
                let flow = body["flow_id"]
                    .as_str()
                    .map(str::to_owned)
                    .or_else(|| req.query_str("flow_id"));
                if op == ProviderOp::AuthComplete {
                    let input = ["redirect_url", "api_key", "code"]
                        .iter()
                        .find_map(|k| body[k].as_str())
                        .map(str::to_owned)
                        .or_else(|| req.query_str("redirect_url"));
                    let mut complete = access_key_fields(&body);
                    complete.insert("flow_id".into(), json!(flow));
                    complete.insert("input".into(), json!(input));
                    Value::Object(complete)
                } else {
                    json!({"flow_id": flow})
                }
            }
            ProviderOp::Models => {
                json!({"show_all":req.query_str("show_all").is_some_and(|v| matches!(v.to_ascii_lowercase().as_str(), "1" | "true" | "yes"))})
            }
            ProviderOp::ResetCredits => {
                let body = req.body_json().await?;
                json!({"account_id":body["account_id"],"idempotency_key":body["idempotency_key"]})
            }
            ProviderOp::Select => router_patch(req.body_json().await?)?,
            ProviderOp::AuthStart | ProviderOp::Logout => {
                let body = req.body_json().await?;
                match body.get("purpose") {
                    None | Some(Value::Null) => Value::Null,
                    Some(purpose) => json!({"purpose": purpose}),
                }
            }
            _ => Value::Null,
        };
        let context = req
            .query_str("context_session_id")
            .filter(|id| !id.is_empty());
        let value = g
            .services()
            .providers
            .provider(op, provider, context, input)
            .await?;
        Ok(Response::json(200, &value))
    })
}

/// The optional AccessKey pair of an auth/complete body, as given.
fn access_key_fields(body: &Value) -> serde_json::Map<String, Value> {
    ["access_key_id", "access_key_secret"]
        .into_iter()
        .filter_map(|key| Some((key.to_owned(), json!(body.get(key)?.as_str()?))))
        .collect()
}

fn nonblank(value: &Value) -> Option<&str> {
    value.as_str().map(str::trim).filter(|s| !s.is_empty())
}

fn router_patch(body: Value) -> Result<Value, crate::ApiError> {
    let role = nonblank(&body["role"])
        .unwrap_or("primary")
        .to_ascii_lowercase();
    let provider = nonblank(&body["provider"]);
    let model = nonblank(&body["model"]);
    match role.as_str() {
        "thinking" if provider.is_none() => {
            return Err(invalid("provider must be a non-blank string"));
        }
        "thinking" => {}
        "fallback" if provider.is_none() && model.is_none() => {}
        "primary" | "fallback" if provider.is_none() || model.is_none() => {
            return Err(invalid("provider and model must be non-blank strings"));
        }
        "primary" | "fallback" => {}
        _ => {
            return Err(invalid(
                "role must be \"primary\", \"fallback\" or \"thinking\"",
            ));
        }
    }
    Ok(
        json!({"role":role,"provider":provider,"model":model,"setting":body["setting"],"value":body["value"]}),
    )
}
