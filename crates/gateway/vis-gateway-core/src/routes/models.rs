use super::{
    common::{field, invalid, not_found, path_id, with_account},
    providers, sessions,
};
use crate::{
    ApiError, Gateway, Method, Params, Request, Response, services::ApiFuture, store::ModelPin,
};
use serde_json::{Value, json};

pub(super) const ROUTES: super::Area = &[
    (Method::Get, "/v1/models", providers::catalog),
    (Method::Patch, "/v1/sessions/:sid/model", patch),
];

fn patch<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, "sid");
        let found = sessions::lookup(g, &id)
            .await?
            .ok_or_else(|| not_found("session", &id))?;
        let host = &g.services().providers;
        let model = {
            let body = req.body_json().await?;
            if found.session.archived_at.is_some() {
                return Err(ApiError::new(
                    409,
                    "session-archived",
                    "this session is archived and read-only - unarchive it to keep working",
                )
                .extra("session_id", id));
            }
            let provider = pin_text(&body["provider"])?;
            let model = pin_text(&body["model"])?;
            let account = match (provider, model) {
                (Some(provider), Some(_)) => {
                    pin_account(
                        g,
                        Some(&found.session.id),
                        provider,
                        field(&body, "account"),
                    )
                    .await?
                }
                _ if field(&body, "account").is_null() => None,
                _ => return Err(invalid("account needs a provider and a model")),
            };
            if let Some(provider) = provider {
                g.services()
                    .routing
                    .validate_pin_scoped(
                        ModelPin {
                            provider: provider.into(),
                            model: model.unwrap_or_default().into(),
                        },
                        &found.session.id,
                    )
                    .await?;
            }
            let pin = model.map(|model| ModelPin {
                provider: provider.unwrap_or_default().into(),
                model: model.into(),
            });
            host.session_pin(found.session.id.clone(), pin.clone(), account.clone())
                .await?;
            pin.map(|pin| {
                let value = json!({"provider": if pin.provider.is_empty() {None} else {Some(pin.provider)}, "model":pin.model});
                with_account(value, account)
            })
            .unwrap_or_default()
        };
        Ok(Response::json(
            200,
            &json!({"model":model,"default":preview_default(g, &found).await?}),
        ))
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
        return Ok(with_account(json!(first), sticky.account));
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
        &crate::agents::listed_pairs(&settings.routing),
    );
    let default = if let Some(routes) =
        crate::agents::scoped_routes(g, &settings.routing, &rows, &facts.session.id).await?
    {
        routes.into_iter().next()
    } else {
        let configured = g.services().providers.session_default(facts).await?;
        if settings.fallback {
            router.preview_fallback(configured.as_ref()).or(configured)
        } else {
            configured
        }
    };
    let model = json!({"model":facts.session.model_pref,"default":default});
    let active = match &facts.session.model_pref {
        Some(_) => &model["model"],
        None => &model["default"],
    };
    let detail = fleet["providers"]
        .as_array()
        .into_iter()
        .flatten()
        .find(|row| row["id"] == active["provider"])
        .and_then(|row| row["model_details"].as_array())
        .and_then(|models| models.iter().find(|row| row["name"] == active["model"]));
    Ok((model, json!({"settings":settings.controls,"detail":detail})))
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
    let listed = field(&fleet, "providers")
        .as_array()
        .into_iter()
        .flatten()
        .filter(|row| row["id"] == provider)
        .filter_map(|row| row["accounts"].as_array())
        .flatten()
        .any(|row| row["account"] == account);
    if listed {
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

fn pin_text(value: &Value) -> Result<Option<&str>, ApiError> {
    if value.is_null() {
        return Ok(None);
    }
    value
        .as_str()
        .map(|s| Some(s.trim()).filter(|s| !s.is_empty()))
        .ok_or_else(|| invalid("provider and model must be text"))
}
