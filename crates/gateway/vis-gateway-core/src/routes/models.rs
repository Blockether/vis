use super::{
    common::{answer, invalid, not_found, path_id},
    providers, sessions,
};
use crate::{
    ApiError, Gateway, Method, Param, Params, Request, Response, services::ApiFuture,
    store::ModelPin, views::nonblank,
};
use vis_config::BuiltIn;
use vis_contract::{
    provider::{ModelsCatalog, RouterFleet, RouterModel},
    sessions::{ModelPref, ResponseControls, SessionModel, SessionModelWrite},
};

pub(super) const ROUTES: super::Area = &[
    (Method::Get, "/v1/models", catalog),
    (Method::Patch, "/v1/sessions/:sid/model", patch),
];

fn catalog<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    if req.member().is_none() {
        return providers::catalog(g, req, p);
    }
    Box::pin(async move {
        let choices = member_catalog(g).await?;
        if !req.may_choose_model().await {
            return Err(crate::member_closed());
        }
        answer(200, choices)
    })
}

/// Only machine models. No project context, account, endpoint, quota or provider diagnostics.
async fn member_catalog(g: &Gateway) -> Result<ModelsCatalog, ApiError> {
    use crate::services::{ProviderAnswer, ProviderOp, ProviderTarget};
    use vis_contract::provider::{LimitsReport, Quota, RateLimits, ReportStatus};
    let services = g.services();
    let closed = |_| crate::member_closed();
    // The member reads the gateway catalog without probing accounts.
    let fleet = services.routing.member_models().await.map_err(closed)?;
    let ProviderAnswer::Catalog(mut catalog) = services
        .providers
        .provider(ProviderOp::Catalog, ProviderTarget::default())
        .await
        .map_err(closed)?
    else {
        return Err(crate::member_closed());
    };
    catalog.providers.clear();
    catalog.models.retain_mut(|model| {
        if !fleet
            .providers
            .iter()
            .any(|provider| provider.id == model.provider && provider.models.contains(&model.name))
        {
            return false;
        }
        // Availability here means the member may select it, not provider health.
        model.is_available = true;
        model.label.clone_from(&model.name);
        model.limits = LimitsReport::new(
            model.provider.clone(),
            ReportStatus::Unsupported,
            0,
            RateLimits {
                rpm: None,
                tpm: None,
            },
            Quota::new(Vec::new()),
        );
        true
    });
    Ok(catalog)
}

async fn member_pin(
    g: &Gateway,
    req: &Request,
    id: &str,
    provider: Option<&str>,
    model: Option<&str>,
) -> Result<Response, ApiError> {
    let (Some(provider), Some(model)) = (provider, model) else {
        return Err(crate::member_closed());
    };
    if !member_catalog(g)
        .await?
        .models
        .iter()
        .any(|choice| choice.provider == provider && choice.name == model)
    {
        return Err(crate::member_closed());
    }
    let pin = ModelPref::new(provider.into(), model.into());
    if !req.may_choose_model().await {
        return Err(crate::member_closed());
    }
    g.services()
        .providers
        .session_pin(id.into(), Some(pin.clone()))
        .await
        .map_err(|_| crate::member_closed())?;
    answer(
        200,
        SessionModel {
            model: Some(pin),
            default: None,
        },
    )
}

fn patch<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, Param::Sid);
        let found = sessions::lookup(g, &id)
            .await?
            .ok_or_else(|| not_found("session", &id))?;
        let host = &g.services().providers;
        let model = {
            let body: SessionModelWrite = req.body().await?;
            if found.session.archived_at.is_some() {
                return Err(ApiError::new(
                    409,
                    "session-archived",
                    "this session is archived and read-only - unarchive it to keep working",
                )
                .detail(|error| error.session_id = Some(id.into())));
            }
            let provider = body.provider.value().and_then(|text| nonblank(text));
            let model = body.model.value().and_then(|text| nonblank(text));
            let account = body.account.into_value();
            if let Some(owner) = req.member() {
                if account.is_some() || found.session.owner_id.as_deref() != Some(owner) {
                    return Err(crate::member_closed());
                }
                return member_pin(g, req, &found.session.id, provider, model).await;
            }
            let account = match (provider, model) {
                (Some(provider), Some(_)) => {
                    pin_account(g, Some(&found.session.id), provider, account).await?
                }
                _ if account.is_none() => None,
                _ => return Err(invalid("account needs a provider and a model")),
            };
            let provider = match (provider, model) {
                (None, Some(_)) => Some(default_provider(g, &found).await?),
                (provider, _) => provider.map(Into::into),
            };
            let pin = provider.map(|provider| ModelPin {
                provider,
                model: model.unwrap_or_default().into(),
            });
            let pin = match pin {
                Some(pin) => {
                    let routing = &g.services().routing;
                    let pin = routing.validate_pin_scoped(pin, &found.session.id).await?;
                    (!pin.model.is_empty()).then_some(pin)
                }
                None => None,
            };
            let pin = pin.map(|pin| ModelPref {
                provider: pin.provider,
                model: pin.model,
                account,
            });
            host.session_pin(found.session.id.clone(), pin.clone())
                .await?;
            pin
        };
        let default = preview_default(g, &found).await?;
        answer(200, SessionModel { model, default })
    })
}

/// The provider of a model that the client names alone.
async fn default_provider(
    g: &Gateway,
    facts: &crate::store::SessionFacts,
) -> Result<String, ApiError> {
    let services = g.services();
    Ok(match services.providers.session_default(facts).await? {
        Some(pin) => pin.provider,
        None => services.routing.default_model().await?.provider,
    })
}

fn route(pin: ModelPin) -> ModelPref {
    ModelPref::new(pin.provider, pin.model)
}

/// The route the next turn takes. It names the account when the session stays on one,
/// so clients show the account the session runs on.
async fn preview_default(
    g: &Gateway,
    facts: &crate::store::SessionFacts,
) -> Result<Option<ModelPref>, ApiError> {
    if let Some(sticky) = crate::agents::session_routes(g, &facts.session.id).await? {
        let first = sticky.routes.into_iter().next();
        return Ok(first.map(|first| ModelPref {
            account: sticky.account,
            ..first
        }));
    }
    let configured = g.services().providers.session_default(facts).await?;
    if let Some(next) = g.services().routing.preview_fallback(configured.as_ref())
        && super::settings::effective_setting(g, Some(&facts.session.id), BuiltIn::ProviderFallback)
            .await?
            != false
    {
        return Ok(Some(route(next)));
    }
    Ok(configured.map(route))
}

/// Use the same cached project catalog to choose the route and describe its controls.
async fn creation_snapshot(
    g: &Gateway,
    facts: &crate::store::SessionFacts,
) -> Result<(SessionModel, ResponseControls), ApiError> {
    let settings = super::settings::creation_settings(g, facts).await?;
    let router = &g.services().routing;
    let fleet = router
        .snapshot_scoped(crate::services::Probe::None, &facts.session.id)
        .await?;
    let wanted = crate::agents::Priority::of(&settings.routing);
    let rows = crate::services::RouteRow::from_fleet(&fleet, wanted.models());
    let default = if let Some(routes) =
        crate::agents::scoped_routes(g, &wanted, &rows, &facts.session.id).await?
    {
        routes.into_iter().next()
    } else {
        let configured = g.services().providers.session_default(facts).await?;
        let next = if settings.fallback {
            router.preview_fallback(configured.as_ref()).or(configured)
        } else {
            configured
        };
        next.map(route)
    };
    let detail = match (&facts.session.model_pref, &default) {
        (Some(pref), _) => model_detail(&fleet, &pref.provider, &pref.model),
        (None, Some(pin)) => model_detail(&fleet, &pin.provider, &pin.model),
        (None, None) => None,
    };
    let controls = ResponseControls {
        settings: settings.controls,
        detail: detail.cloned(),
    };
    let model = SessionModel {
        model: facts.session.model_pref.clone(),
        default,
    };
    Ok((model, controls))
}

/// The catalog row of a model, as the router gives it.
fn model_detail<'a>(
    fleet: &'a RouterFleet,
    provider: &str,
    model: &str,
) -> Option<&'a RouterModel> {
    let mut providers = fleet.providers.iter();
    let provider = providers.find(|row| row.id == provider)?;
    provider.model_details.iter().find(|row| row.name == model)
}

pub(super) async fn model_snapshot(
    g: &Gateway,
    facts: &crate::store::SessionFacts,
    creating: bool,
) -> Result<(SessionModel, Option<ResponseControls>), ApiError> {
    if creating {
        let (model, controls) = creation_snapshot(g, facts).await?;
        return Ok((model, Some(controls)));
    }
    let model = facts.session.model_pref.clone();
    let default = preview_default(g, facts).await?;
    Ok((SessionModel { model, default }, None))
}

/// The account of a pin: null, or the id of an account that the provider row lists.
pub(super) async fn pin_account(
    g: &Gateway,
    session: Option<&str>,
    provider: &str,
    account: Option<String>,
) -> Result<Option<String>, ApiError> {
    let Some(account) = account else {
        return Ok(None);
    };
    let router = &g.services().routing;
    let fleet = match session {
        Some(sid) => {
            router
                .snapshot_scoped(crate::services::Probe::None, sid)
                .await?
        }
        None => router.snapshot(crate::services::Probe::None).await?,
    };
    let rows = fleet.providers.iter().filter(|row| row.id == provider);
    let is_listed = rows
        .flat_map(|row| row.accounts.iter().flatten())
        .any(|row| row.account == account);
    if is_listed {
        Ok(Some(account))
    } else {
        Err(ApiError::new(
            404,
            "unknown-account",
            "The provider has no account with this id.",
        )
        .detail(|error| error.provider_id = Some(provider.into())))
    }
}
