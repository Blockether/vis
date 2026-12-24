use super::common::{invalid, path_id, with_account};
use crate::{
    ApiError, Gateway, Method, Params, Request, Response,
    services::{ApiFuture, ProviderOp},
    views::{Sent, fields},
};
use serde::{Deserialize, Serialize};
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
            ProviderOp::AddAccount => json!({"label": label(fields(req.body_json().await?))?}),
            ProviderOp::Add => new_provider(fields(req.body_json().await?))?,
            ProviderOp::AuthComplete => auth_answer(req, fields(req.body_json().await?))?,
            ProviderOp::AuthPoll | ProviderOp::AuthCancel => {
                let body: AuthBody = fields(req.body_json().await?);
                json!({"flow_id": flow(req, body.flow_id)})
            }
            ProviderOp::ResetCredits => {
                let body: ResetBody = fields(req.body_json().await?);
                json!({"account_id": body.account_id, "idempotency_key": body.idempotency_key})
            }
            ProviderOp::Select => router_patch(fields(req.body_json().await?))?,
            ProviderOp::AuthStart | ProviderOp::Logout => {
                let body: PurposeBody = fields(req.body_json().await?);
                let purpose = body.purpose;
                purpose.map_or(Value::Null, |purpose| json!({"purpose": purpose}))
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

#[derive(Default, Deserialize)]
#[serde(default)]
struct LabelBody {
    label: Sent<String>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct ProviderBody {
    id: Sent<String>,
    base_url: Sent<String>,
    #[serde(deserialize_with = "given")]
    api_style: Option<Value>,
    #[serde(deserialize_with = "given")]
    models: Option<Value>,
}

/// One step of a sign-in. The answer of the person has the name that its page shows.
#[derive(Default, Deserialize)]
#[serde(default)]
struct AuthBody {
    flow_id: Sent<String>,
    redirect_url: Sent<String>,
    api_key: Sent<String>,
    code: Sent<String>,
    confirm: Sent<String>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct ResetBody {
    account_id: Value,
    idempotency_key: Value,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct PurposeBody {
    purpose: Option<Value>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct RouterBody {
    role: Sent<String>,
    provider: Sent<String>,
    setting: Value,
    value: Value,
}

/// A value that the provider host checks. Null is not absent.
fn given<'de, D: serde::Deserializer<'de>>(from: D) -> Result<Option<Value>, D::Error> {
    Value::deserialize(from).map(Some)
}

fn new_provider(body: ProviderBody) -> Result<Value, ApiError> {
    let id = body.id.text();
    let id = id.ok_or_else(|| invalid("id must be a non-blank provider id"))?;
    let base = body.base_url.text().map(|url| url.trim_end_matches('/'));
    Ok(json!(NewProvider {
        id,
        base_url: base.filter(|url| !url.is_empty()),
        api_style: body.api_style,
        models: body.models,
    }))
}

/// A provider to add, as the host reads it.
#[derive(Serialize)]
struct NewProvider<'a> {
    id: &'a str,
    base_url: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    api_style: Option<Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    models: Option<Value>,
}

fn flow(req: &Request, sent: Sent<String>) -> Option<String> {
    sent.into_value().or_else(|| req.query_str("flow_id"))
}

/// The end of a sign-in, with the pasted answer.
fn auth_answer(req: &Request, body: AuthBody) -> Result<Value, ApiError> {
    let answer = [body.redirect_url, body.api_key, body.code]
        .into_iter()
        .find_map(Sent::into_value)
        .or_else(|| req.query_str("redirect_url"));
    let confirm = match body.confirm {
        Sent::Absent | Sent::Null => None,
        Sent::Value(confirm) if matches!(confirm.as_str(), "same" | "new") => Some(confirm),
        Sent::Value(_) | Sent::Wrong => return Err(invalid("confirm must be same or new")),
    };
    Ok(json!(AuthAnswer {
        flow_id: flow(req, body.flow_id),
        input: answer,
        confirm,
    }))
}

/// The end of a sign-in, as the provider host reads it.
#[derive(Serialize)]
struct AuthAnswer {
    flow_id: Option<String>,
    input: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    confirm: Option<String>,
}

/// A Vis account id: a lowercase UUID. Any other text names no account.
fn account_id(id: &str) -> Result<String, ApiError> {
    if vis_codec::id::is_uuid(id) && !id.bytes().any(|b| b.is_ascii_uppercase()) {
        Ok(id.to_owned())
    } else {
        Err(ApiError::new(
            404,
            "unknown-account",
            "The provider has no account with this id.",
        ))
    }
}

/// An account label: up to 64 characters, not blank, without `/` or `@`,
/// so pin text `provider@label/model` stays plain.
fn label(body: LabelBody) -> Result<String, ApiError> {
    body.label
        .text()
        .filter(|s| s.chars().count() <= 64 && !s.contains(['/', '@']))
        .map(str::to_owned)
        .ok_or_else(|| invalid("label must be 1 to 64 characters without / or @"))
}

fn router_patch(body: RouterBody) -> Result<Value, ApiError> {
    if body.role.value().map(String::as_str) != Some("thinking") {
        return Err(invalid("Use model_routing in settings to choose models."));
    }
    let provider = body.provider.text();
    let provider = provider.ok_or_else(|| invalid("provider must be a non-blank string"))?;
    Ok(
        json!({"role": "thinking", "provider": provider, "setting": body.setting, "value": body.value}),
    )
}
