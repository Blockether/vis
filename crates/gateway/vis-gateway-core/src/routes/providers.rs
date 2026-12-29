use super::common::{invalid, path_id};
use crate::{
    ApiError, Gateway, Method, Param, Params, QueryKey, Request, Response,
    rules::Shape,
    services::{ApiFuture, ProviderOp, ProviderTarget, SignInStep},
    views::nonblank,
};
use vis_contract::{
    provider::{
        AccountAdd, ProviderAdd, SignInComplete, SignInPurpose, SignInPurposeRequest, SignInRequest,
    },
    settings::RouterEdit,
};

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
route!(add, req => ProviderOp::Add(new_provider(req.body().await?)?));
route!(remove, req => ProviderOp::Remove);
route!(auth_start, req => ProviderOp::AuthStart(purpose(req).await?));
route!(auth_complete, req => complete(req.body().await?));
route!(auth_poll, req => step(req, SignInStep::Poll).await?);
route!(auth_cancel, req => step(req, SignInStep::Cancel).await?);
route!(limits, req => ProviderOp::Limits);
route!(logout, req => ProviderOp::Logout(purpose(req).await?));
route!(reset, req => ProviderOp::ResetCredits(req.checked(Shape::CreditReset).await?));
route!(status, req => ProviderOp::Status);
route!(catalog, req => ProviderOp::Catalog);
route!(select, req => ProviderOp::Select(thinking_edit(req.body().await?)?));
route!(account_add, req => {
    let AccountAdd { label } = req.checked(Shape::AccountAdd).await?;
    ProviderOp::AddAccount { label }
});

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

/// The provider that a person adds, without the spaces around its texts.
fn new_provider(mut new: ProviderAdd) -> Result<ProviderAdd, ApiError> {
    let trimmed = |text: &str| nonblank(text).map(str::to_owned);
    new.id = trimmed(&new.id).ok_or_else(|| invalid("id must be a non-blank provider id"))?;
    let base = new.base_url.as_deref().and_then(nonblank);
    new.base_url = base.and_then(|url| trimmed(url.trim_end_matches('/')));
    for model in new.models.iter_mut().flatten() {
        let id = trimmed(model).filter(|id| !id.contains(char::is_whitespace));
        *model = id.ok_or_else(|| invalid("models must be a list of ids without spaces"))?;
    }
    Ok(new)
}

/// What a sign-in or a sign-out is for.
async fn purpose(req: &Request) -> Result<Option<SignInPurpose>, ApiError> {
    let SignInPurposeRequest { purpose } = req.body().await?;
    Ok(purpose)
}

/// The next step of the flow that the body names.
async fn step(req: &Request, step: SignInStep) -> Result<ProviderOp, ApiError> {
    let SignInRequest { flow_id } = req.body().await?;
    Ok(ProviderOp::AuthStep { flow_id, step })
}

/// The end of a sign-in, with the pasted answer.
fn complete(body: SignInComplete) -> ProviderOp {
    let answer = body.redirect_url.or(body.api_key).or(body.code);
    ProviderOp::AuthStep {
        flow_id: body.flow_id,
        step: SignInStep::Complete {
            input: answer.as_deref().and_then(nonblank).map(str::to_owned),
            confirm: body.confirm,
        },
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

fn thinking_edit(mut edit: RouterEdit) -> Result<RouterEdit, ApiError> {
    let provider = nonblank(&edit.provider);
    edit.provider = provider
        .ok_or_else(|| invalid("provider must be a non-blank string"))?
        .to_owned();
    let value = edit.value.value().map(String::as_str);
    edit.value = value.and_then(nonblank).map(str::to_owned).into();
    Ok(edit)
}
