use super::{
    common::{invalid, not_found, path_id, valid_uuid},
    providers, sessions,
};
use crate::{
    ApiError, Gateway, Method, Params, Request, Response, services::ApiFuture, store::ModelPin,
};
use serde_json::{Value, json};

pub(super) const ROUTES: super::Area = &[
    (Method::Get, "/v1/models", providers::catalog),
    (Method::Get, "/v1/sessions/:sid/model", get),
    (Method::Patch, "/v1/sessions/:sid/model", patch),
];

fn get<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    session_model(g, req, p, false)
}
fn patch<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    session_model(g, req, p, true)
}

fn session_model<'a>(
    g: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
    patch: bool,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, "sid");
        let found = match sessions::lookup(g, &id).await? {
            Some(found) => found,
            // A well-formed session id with no saved pin or session root has no model pair.
            None if !patch && valid_uuid(&id) => {
                return Ok(Response::json(200, &json!({"model":null,"default":null})));
            }
            None => return Err(not_found("session", &id)),
        };
        let host = &g.services().providers;
        let model = if patch {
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
        } else {
            found.session.model_pref.clone().unwrap_or_default()
        };
        Ok(Response::json(
            200,
            &json!({"model":model,"default":host.session_default(&found).await?}),
        ))
    })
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
