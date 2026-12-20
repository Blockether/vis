use super::common::{field, invalid, path_id, with_account};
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
    (
        Method::Post,
        "/v1/providers/:provider-id/reset-credits/consume",
        reset,
    ),
    (Method::Get, "/v1/providers/:provider-id/status", status),
    (
        Method::Post,
        "/v1/providers/:provider-id/accounts",
        account_add,
    ),
    (
        Method::Post,
        "/v1/providers/:provider-id/accounts/:account-id/auth/start",
        auth_start,
    ),
    (
        Method::Post,
        "/v1/providers/:provider-id/accounts/:account-id/auth/complete",
        auth_complete,
    ),
    (
        Method::Post,
        "/v1/providers/:provider-id/accounts/:account-id/auth/poll",
        auth_poll,
    ),
    (
        Method::Post,
        "/v1/providers/:provider-id/accounts/:account-id/auth/cancel",
        auth_cancel,
    ),
    (
        Method::Get,
        "/v1/providers/:provider-id/accounts/:account-id/limits",
        limits,
    ),
    (
        Method::Post,
        "/v1/providers/:provider-id/accounts/:account-id/logout",
        logout,
    ),
    (
        Method::Get,
        "/v1/providers/:provider-id/accounts/:account-id/status",
        status,
    ),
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
route!(reset, ResetCredits);
route!(status, Status);
route!(catalog, Catalog);
route!(select, Select);
route!(account_add, AddAccount);

fn dispatch<'a>(
    g: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
    op: ProviderOp,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        // A UUID needs no decoding; encoded text is never a UUID.
        let account = p.get("account-id").map(account_id).transpose()?;
        let provider = p.get("provider-id").map(|_| path_id(p, "provider-id"));
        let input = match op {
            ProviderOp::AddAccount => {
                json!({"label": label(field(&req.body_json().await?, "label"))?})
            }
            ProviderOp::Add => {
                let body = req.body_json().await?;
                let id = nonblank(&body["id"])
                    .ok_or_else(|| invalid("id must be a non-blank provider id"))?;
                let base = nonblank(&body["base_url"])
                    .map(|url| url.trim_end_matches('/'))
                    .filter(|url| !url.is_empty());
                let mut entry = json!({"id": id, "base_url": base});
                for key in ["api_style", "models"] {
                    if let Some(value) = body.get(key) {
                        entry[key] = value.clone();
                    }
                }
                entry
            }
            ProviderOp::AuthComplete | ProviderOp::AuthPoll | ProviderOp::AuthCancel => {
                auth_input(req, op == ProviderOp::AuthComplete).await?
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
        let input = with_account(input, account);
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

/// The input of an auth flow step. Completing a flow also takes the pasted answer.
async fn auth_input(req: &Request, complete: bool) -> Result<Value, crate::ApiError> {
    let body = req.body_json().await?;
    let flow = field(&body, "flow_id")
        .as_str()
        .map(str::to_owned)
        .or_else(|| req.query_str("flow_id"));
    if !complete {
        return Ok(json!({"flow_id": flow}));
    }
    let input = ["redirect_url", "api_key", "code"]
        .iter()
        .find_map(|k| field(&body, k).as_str())
        .map(str::to_owned)
        .or_else(|| req.query_str("redirect_url"));
    let confirm = body
        .get("confirm")
        .filter(|answer| !answer.is_null())
        .map(|answer| {
            answer
                .as_str()
                .filter(|answer| matches!(*answer, "same" | "new"))
                .ok_or_else(|| invalid("confirm must be same or new"))
        })
        .transpose()?;
    let mut out = serde_json::Map::new();
    out.insert("flow_id".into(), json!(flow));
    out.insert("input".into(), json!(input));
    if let Some(answer) = confirm {
        out.insert("confirm".into(), json!(answer));
    }
    Ok(Value::Object(out))
}

/// A Vis account id: a lowercase UUID. Any other text names no account.
fn account_id(id: &str) -> Result<String, crate::ApiError> {
    if vis_codec::id::is_uuid(id) && !id.bytes().any(|b| b.is_ascii_uppercase()) {
        Ok(id.to_owned())
    } else {
        Err(crate::ApiError::new(
            404,
            "unknown-account",
            "The provider has no account with this id.",
        ))
    }
}

/// An account label: up to 64 characters, not blank, without `/` or `@`,
/// so pin text `provider@label/model` stays plain.
fn label(value: &Value) -> Result<&str, crate::ApiError> {
    value
        .as_str()
        .map(str::trim)
        .filter(|s| !s.is_empty() && s.chars().count() <= 64 && !s.contains(['/', '@']))
        .ok_or_else(|| invalid("label must be 1 to 64 characters without / or @"))
}

fn nonblank(value: &Value) -> Option<&str> {
    value.as_str().map(str::trim).filter(|s| !s.is_empty())
}

fn router_patch(body: Value) -> Result<Value, crate::ApiError> {
    if body["role"] != "thinking" {
        return Err(invalid("Use model_routing in settings to choose models."));
    }
    let provider = nonblank(&body["provider"])
        .ok_or_else(|| invalid("provider must be a non-blank string"))?;
    Ok(
        json!({"role":"thinking","provider":provider,"setting":body["setting"],"value":body["value"]}),
    )
}
