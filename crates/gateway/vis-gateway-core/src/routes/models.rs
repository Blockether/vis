use super::{
    common::{invalid, not_found, path_id},
    providers, sessions,
};
use crate::{
    ApiError, Gateway, Method, Params, Request, Response,
    services::{ApiFuture, Catalog},
    store::ModelPin,
    views::{Sent, fields},
};
use serde::Deserialize;
use serde_json::{Value, json};
use vis_contract::{foreign, sessions::ModelPref};

pub(super) const ROUTES: super::Area = &[
    (Method::Get, "/v1/models", providers::catalog),
    (Method::Patch, "/v1/sessions/:sid/model", patch),
];

/// The model that a person chose for a session.
#[derive(Default, Deserialize)]
#[serde(default)]
struct ModelBody {
    provider: Sent<String>,
    model: Sent<String>,
    account: Value,
}

fn patch<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, "sid");
        let found = sessions::lookup(g, &id)
            .await?
            .ok_or_else(|| not_found("session", &id))?;
        let host = &g.services().providers;
        let model = {
            let body: ModelBody = fields(req.body_json().await?);
            if found.session.archived_at.is_some() {
                return Err(ApiError::new(
                    409,
                    "session-archived",
                    "this session is archived and read-only - unarchive it to keep working",
                )
                .extra("session_id", id));
            }
            let provider = pin_text(&body.provider)?;
            let model = pin_text(&body.model)?;
            let account = match (provider, model) {
                (Some(provider), Some(_)) => {
                    pin_account(g, Some(&found.session.id), provider, &body.account).await?
                }
                _ if body.account.is_null() => None,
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
            json!(pin)
        };
        Ok(Response::json(
            200,
            &json!({"model":model,"default":preview_default(g, &found).await?}),
        ))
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

/// The route the next turn takes. It names the account when the session stays on one,
/// so clients show the account the session runs on.
async fn preview_default(
    g: &Gateway,
    facts: &crate::store::SessionFacts,
) -> Result<Value, ApiError> {
    if let Some(sticky) = crate::agents::session_routes(g, &facts.session.id).await? {
        let Some(first) = sticky.routes.into_iter().next() else {
            return Ok(Value::Null);
        };
        return Ok(json!(ModelPref {
            account: sticky.account,
            ..first
        }));
    }
    let configured = g.services().providers.session_default(facts).await?;
    if let Some(next) = g.services().routing.preview_fallback(configured.as_ref())
        && super::settings::effective_setting(g, Some(&facts.session.id), "provider_fallback")
            .await?
            != Some(Value::Bool(false))
    {
        return Ok(json!(next));
    }
    Ok(json!(configured))
}

/// Use the same cached project catalog to choose the route and describe its controls.
async fn creation_snapshot(
    g: &Gateway,
    facts: &crate::store::SessionFacts,
) -> Result<(Value, Value), ApiError> {
    let settings = super::settings::creation_settings(g, facts).await?;
    let router = &g.services().routing;
    let fleet = router
        .snapshot_scoped(crate::services::Probe::None, &facts.session.id)
        .await?;
    let rows = crate::services::RouteRow::from_snapshot(
        &fleet,
        &crate::agents::listed_models(&settings.routing),
    );
    let default = if let Some(routes) =
        crate::agents::scoped_routes(g, &settings.routing, &rows, &facts.session.id).await?
    {
        routes.into_iter().next()
    } else {
        let configured = g.services().providers.session_default(facts).await?;
        let next = if settings.fallback {
            router.preview_fallback(configured.as_ref()).or(configured)
        } else {
            configured
        };
        next.map(|pin| ModelPref::new(pin.provider, pin.model))
    };
    let detail = match (&facts.session.model_pref, &default) {
        (Some(pref), _) => model_detail(&fleet, &pref.provider, &pref.model),
        (None, Some(pin)) => model_detail(&fleet, &pin.provider, &pin.model),
        (None, None) => None,
    };
    let controls = json!({"settings":settings.controls,"detail":detail});
    let model = json!({"model":facts.session.model_pref,"default":default});
    Ok((model, controls))
}

/// The catalog row of a model, as the router gives it.
fn model_detail<'a>(fleet: &'a Value, provider: &str, model: &str) -> Option<&'a Value> {
    let Catalog { providers } = foreign::view(fleet);
    let mut rows = providers.iter().enumerate();
    let (provider, row) = rows.find(|(_, row)| row.id.as_deref() == Some(provider))?;
    let mut models = row.model_details.iter();
    let model = models.position(|row| row.name.as_deref() == Some(model))?;
    fleet.pointer(&format!("/providers/{provider}/model_details/{model}"))
}

pub(super) async fn model_snapshot(
    g: &Gateway,
    facts: &crate::store::SessionFacts,
    creating: bool,
    fields: &mut serde_json::Map<String, Value>,
) -> Result<(), ApiError> {
    let model = if creating {
        let (model, controls) = creation_snapshot(g, facts).await?;
        fields.insert("response_controls".into(), controls);
        model
    } else {
        json!({"model":facts.session.model_pref,"default":preview_default(g, facts).await?})
    };
    fields.insert("model_settings".into(), model);
    Ok(())
}

/// The account of a pin: null, or the id of an account that the provider row lists.
pub(super) async fn pin_account(
    g: &Gateway,
    session: Option<&str>,
    provider: &str,
    account: &Value,
) -> Result<Option<String>, ApiError> {
    if account.is_null() {
        return Ok(None);
    }
    let account = account
        .as_str()
        .ok_or_else(|| invalid("account must be text"))?;
    let router = &g.services().routing;
    let fleet = match session {
        Some(sid) => {
            router
                .snapshot_scoped(crate::services::Probe::None, sid)
                .await?
        }
        None => router.snapshot(crate::services::Probe::None).await?,
    };
    let Catalog { providers } = foreign::view(&fleet);
    let is_listed = providers
        .iter()
        .filter(|row| row.id.as_deref() == Some(provider))
        .flat_map(|row| &row.accounts)
        .any(|row| row.account.as_deref() == Some(account));
    if is_listed {
        Ok(Some(account.to_owned()))
    } else {
        Err(ApiError::new(
            404,
            "unknown-account",
            "The provider has no account with this id.",
        )
        .extra("provider_id", json!(provider)))
    }
}

fn pin_text(sent: &Sent<String>) -> Result<Option<&str>, ApiError> {
    if matches!(sent, Sent::Wrong) {
        return Err(invalid("provider and model must be text"));
    }
    Ok(sent.text())
}
