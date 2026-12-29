use super::common::{invalid, path_id};
use crate::{
    ApiError, Gateway, Method, Param, Params, QueryKey, Request, Response,
    services::{
        ApiFuture, NewProvider, ProviderOp, ProviderTarget, ResetAsk, SignInConfirm, SignInStep,
        ThinkingEdit, ThinkingSetting,
    },
    views::{Sent, fields, nonblank},
};
use serde::{Deserialize, de::DeserializeOwned};
use serde_json::Value;
use vis_contract::provider::SignInPurpose;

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
    ($name:ident, $req:ident => $op:expr) => {
        pub(super) fn $name<'a>(
            g: &'a Gateway,
            $req: &'a Request,
            p: Params<'a>,
        ) -> ApiFuture<'a, Response> {
            Box::pin(async move {
                let target = target($req, p)?;
                let op = $op;
                let value = g.services().providers.provider(op, target).await?;
                Ok(Response::json(200, &value))
            })
        }
    };
}
route!(presets, req => ProviderOp::Presets);
route!(add, req => ProviderOp::Add(new_provider(body(req).await?)?));
route!(remove, req => ProviderOp::Remove);
route!(auth_start, req => ProviderOp::AuthStart(purpose(body(req).await?)?));
route!(auth_complete, req => auth_step(req, body(req).await?, complete)?);
route!(auth_poll, req => auth_step(req, body(req).await?, |_, _| Ok(SignInStep::Poll))?);
route!(auth_cancel, req => auth_step(req, body(req).await?, |_, _| Ok(SignInStep::Cancel))?);
route!(limits, req => ProviderOp::Limits);
route!(logout, req => ProviderOp::Logout(purpose(body(req).await?)?));
route!(reset, req => ProviderOp::ResetCredits(reset_ask(&body(req).await?)));
route!(status, req => ProviderOp::Status);
route!(catalog, req => ProviderOp::Catalog);
route!(select, req => ProviderOp::Select(thinking_edit(&body(req).await?)?));
route!(account_add, req => ProviderOp::AddAccount { label: label(&body(req).await?)? });

fn target(req: &Request, p: Params<'_>) -> Result<ProviderTarget, ApiError> {
    // A UUID needs no decoding; encoded text is never a UUID.
    let account = p.get(Param::AccountId).map(account_id).transpose()?;
    let context = req.query_owned(QueryKey::ContextSessionId);
    Ok(ProviderTarget {
        account,
        context_session: context.filter(|id| !id.is_empty()),
        provider: p
            .get(Param::ProviderId)
            .map(|_| path_id(p, Param::ProviderId)),
    })
}

async fn body<T: Default + DeserializeOwned>(req: &Request) -> Result<T, ApiError> {
    Ok(fields(req.body_json().await?))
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
    api_style: Sent<String>,
    models: Sent<Vec<Value>>,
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
    account_id: Sent<String>,
    idempotency_key: Sent<String>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct PurposeBody {
    purpose: Sent<String>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct RouterBody {
    role: Sent<String>,
    provider: Sent<String>,
    setting: Sent<String>,
    value: Sent<String>,
}

fn new_provider(body: ProviderBody) -> Result<NewProvider, ApiError> {
    let id = body.id.text();
    let id = id.ok_or_else(|| invalid("id must be a non-blank provider id"))?;
    let base = body.base_url.text().map(|url| url.trim_end_matches('/'));
    Ok(NewProvider {
        id: id.into(),
        base_url: base.and_then(nonblank).map(str::to_owned),
        api_style: body.api_style.text().map(str::to_owned),
        models: model_ids(&body.models.into_value().unwrap_or_default()),
    })
}

/// The model ids of a list. One wrong id makes the whole list wrong, and it names none.
fn model_ids(models: &[Value]) -> Vec<String> {
    let ids = models.iter().map(|model| {
        let id = model.as_str().and_then(nonblank)?;
        (!id.contains(char::is_whitespace)).then(|| id.to_owned())
    });
    ids.collect::<Option<_>>().unwrap_or_default()
}

/// What a sign-in or a sign-out is for.
fn purpose(body: PurposeBody) -> Result<Option<SignInPurpose>, ApiError> {
    let purpose = match body.purpose {
        Sent::Absent | Sent::Null => return Ok(None),
        Sent::Value(word) => SignInPurpose::from_wire(&word),
        Sent::Wrong => None,
    };
    let wrong = || ApiError::new(400, "invalid-input", "purpose must be \"console\".");
    purpose.map(Some).ok_or_else(wrong)
}

/// The next step of the flow that the body or the query names.
fn auth_step(
    req: &Request,
    mut body: AuthBody,
    step: impl FnOnce(&Request, AuthBody) -> Result<SignInStep, ApiError>,
) -> Result<ProviderOp, ApiError> {
    let flow = std::mem::take(&mut body.flow_id);
    let flow = flow
        .into_value()
        .or_else(|| req.query_owned(QueryKey::FlowId));
    Ok(ProviderOp::AuthStep {
        flow_id: flow.as_deref().and_then(nonblank).map(str::to_owned),
        step: step(req, body)?,
    })
}

/// The end of a sign-in, with the pasted answer.
fn complete(req: &Request, body: AuthBody) -> Result<SignInStep, ApiError> {
    let answer = [body.redirect_url, body.api_key, body.code]
        .into_iter()
        .find_map(Sent::into_value)
        .or_else(|| req.query_owned(QueryKey::RedirectUrl));
    let confirm = match body.confirm {
        Sent::Absent | Sent::Null => None,
        Sent::Value(word) if word == "same" => Some(SignInConfirm::Same),
        Sent::Value(word) if word == "new" => Some(SignInConfirm::New),
        Sent::Value(_) | Sent::Wrong => return Err(invalid("confirm must be same or new")),
    };
    Ok(SignInStep::Complete {
        input: answer.as_deref().and_then(nonblank).map(str::to_owned),
        confirm,
    })
}

fn reset_ask(body: &ResetBody) -> ResetAsk {
    ResetAsk {
        account_id: body.account_id.text().map(str::to_owned),
        idempotency_key: body.idempotency_key.text().map(str::to_owned),
    }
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
fn label(body: &LabelBody) -> Result<String, ApiError> {
    body.label
        .text()
        .filter(|s| s.chars().count() <= 64 && !s.contains(['/', '@']))
        .map(str::to_owned)
        .ok_or_else(|| invalid("label must be 1 to 64 characters without / or @"))
}

fn thinking_edit(body: &RouterBody) -> Result<ThinkingEdit, ApiError> {
    if body.role.value().map(String::as_str) != Some("thinking") {
        return Err(invalid("Use model_routing in settings to choose models."));
    }
    let provider = body.provider.text();
    let provider = provider.ok_or_else(|| invalid("provider must be a non-blank string"))?;
    let setting = match body.setting.text() {
        Some("reasoning_level" | "reasoning-level") => ThinkingSetting::Level,
        Some("reasoning_effort" | "reasoning-effort") => ThinkingSetting::Effort,
        _ => return Err(invalid("Unknown thinking setting.")),
    };
    Ok(ThinkingEdit {
        provider: provider.into(),
        setting,
        value: body.value.text().map(str::to_owned),
    })
}
