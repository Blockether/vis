use super::{
    common::{invalid, not_found, path_id},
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
            host.session_pin(found.session.id.clone(), pin.clone())
                .await?;
            pin.map(|pin| json!({"provider": if pin.provider.is_empty() {None} else {Some(pin.provider)}, "model":pin.model})).unwrap_or_default()
        };
        Ok(Response::json(
            200,
            &json!({"model":model,"default":preview_default(g, &found).await?}),
        ))
    })
}

async fn preview_default(
    g: &Gateway,
    facts: &crate::store::SessionFacts,
) -> Result<Option<ModelPin>, ApiError> {
    if let Some(routes) = crate::agents::session_routes(g, &facts.session.id).await? {
        return Ok(routes.into_iter().next());
    }
    let configured = g.services().providers.session_default(facts).await?;
    if let Some(next) = g.services().routing.preview_fallback(configured.as_ref())
        && super::settings::effective_setting(g, Some(&facts.session.id), "provider_fallback")
            .await?
            != Some(Value::Bool(false))
    {
        return Ok(Some(next));
    }
    Ok(configured)
}

pub(super) async fn model_snapshot(
    g: &Gateway,
    facts: &crate::store::SessionFacts,
) -> Result<Value, ApiError> {
    Ok(json!({"model":facts.session.model_pref,"default":preview_default(g, facts).await?}))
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
