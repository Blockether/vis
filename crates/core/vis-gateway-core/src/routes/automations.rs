use crate::{
    ApiError, Gateway, Method, Params, Request, Response,
    automation::{self as auto, Automation, Run, RunFilter, webhook},
    services::ApiFuture,
};
use serde_json::{Value, json};

pub(super) const ROUTES: super::Area = &[
    (Method::Get, "/v1/automations", handle),
    (Method::Post, "/v1/automations", handle),
    (Method::Patch, "/v1/automations/:automation-id", handle),
    (Method::Delete, "/v1/automations/:automation-id", handle),
    (Method::Post, "/v1/automations/:automation-id/run", handle),
    (
        Method::Post,
        "/v1/automations/:automation-id/secrets",
        handle,
    ),
    (Method::Get, "/v1/automations/runs", handle),
    (Method::Get, "/v1/automations/runs/:run-id", handle),
    (Method::Post, "/v1/hooks/:automation-id", handle),
];

async fn body(req: &Request) -> Result<Value, ApiError> {
    let v = req.body_json().await?;
    if v.is_object() {
        Ok(v)
    } else {
        Err(auto::invalid("The request body must be a JSON object"))
    }
}

fn handle<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let db = &g.services().store;
        let now = auto::now(g);
        let path = |name| {
            p.get(name)
                .and_then(|raw| crate::http::decode(raw, false))
                .unwrap_or_default()
        };
        let id = path("automation-id");
        let run_id = path("run-id");
        let payload = if req.path.starts_with("/v1/hooks/") {
            return hook(g, req, id, now).await;
        } else if !run_id.is_empty() {
            db.automation_run(run_id)
                .await?
                .ok_or_else(|| auto::not_found("Automation run"))?
                .wire()
        } else if req.path == "/v1/automations/runs" {
            let runs = db
                .automation_runs(RunFilter {
                    automation_id: req.query_str("automation_id"),
                    status: req.query_str("status"),
                    session_id: req.query_str("session_id"),
                    limit: Some(req.query::<i64>("limit").unwrap_or(50).clamp(1, 200)),
                })
                .await?;
            json!({"runs":runs.iter().map(Run::wire).collect::<Vec<_>>()})
        } else if req.path == "/v1/automations" {
            if req.method == "POST" {
                let rows = db.automations().await?;
                if rows.len() >= 256 {
                    return Err(ApiError::new(
                        409,
                        "automation-limit",
                        "An automation store holds at most 256 automations",
                    ));
                }
                let def = auto::definition(body(req).await?, now)?;
                let row = Automation {
                    id: auto::id(g)?,
                    name: def["name"].as_str().unwrap_or_default().into(),
                    enabled: def["enabled"].as_bool().unwrap_or(true),
                    definition: def,
                    created_at: now,
                    updated_at: now,
                    ..Automation::default()
                };
                db.automation_put(row.clone()).await?;
                auto::changed(g, &row.id);
                row.wire(now, None)
            } else {
                let rows = match req.query_str("id") {
                    Some(id) => db.automation_get(id).await?.into_iter().collect(),
                    None => db.automations().await?,
                };
                let mut wire = Vec::with_capacity(rows.len());
                for row in rows {
                    wire.push(describe(g, &row, now).await?);
                }
                json!({"automations":wire})
            }
        } else {
            let input = if req.method == "PATCH" || req.path.ends_with("/secrets") {
                body(req).await?
            } else {
                Value::Null
            };
            if req.method == "PATCH" {
                auto::patch_shape(&input)?;
            }
            let mut row = db
                .automation_get(id.clone())
                .await?
                .ok_or_else(|| auto::not_found("Automation"))?;
            if req.method == "DELETE" {
                if !db.automation_delete(id.clone()).await? {
                    return Err(auto::not_found("Automation"));
                }
                auto::changed(g, &id);
                json!({"id":id,"is_deleted":true})
            } else if req.path.ends_with("/run") {
                let key = format!("manual:{}", auto::id(g)?);
                auto::claim(g, &row, "manual", key, row.prompt(), None, false)
                    .await?
                    .ok_or_else(|| ApiError::new(409, "automation-error", "Cannot claim the run"))?
                    .wire()
            } else if req.path.ends_with("/secrets") {
                let kind = input["kind"].as_str().unwrap_or_default();
                let mut bytes = [0; 32];
                if !g.ports().random.fill(&mut bytes) {
                    return Err(ApiError::new(
                        500,
                        "automation-error",
                        "Cannot allocate a secret",
                    ));
                }
                let secret = format!("whsec_{}", vis_codec::base64::base64_encode(&bytes));
                match kind {
                    "webhook" => row.webhook_secret = Some(secret.clone()),
                    "callback" => row.callback_secret = Some(secret.clone()),
                    _ => {
                        return Err(auto::invalid(
                            "Automation is not valid at /kind: use one of webhook, callback",
                        ));
                    }
                }
                row.updated_at = now.max(row.updated_at.saturating_add(1));
                db.automation_put(row).await?;
                json!({"kind":kind,"secret":secret})
            } else {
                let mut patch = input.as_object().cloned().unwrap_or_default();
                if let Some(owner) = &row.owner
                    && patch.keys().any(|k| k != "enabled")
                {
                    return Err(ApiError::new(
                        409,
                        "extension-owned",
                        format!(
                            "The extension \"{}\" owns the automation \"{}\". Change it in the extension. Here you can only pause it.",
                            owner.extension, owner.key
                        ),
                    ));
                }
                if let Some(def) = row.definition.as_object_mut() {
                    def.append(&mut patch);
                }
                row.definition = auto::definition(row.definition, now)?;
                row.name = row.definition["name"].as_str().unwrap_or_default().into();
                row.enabled = row.definition["enabled"].as_bool().unwrap_or(true);
                row.updated_at = now.max(row.updated_at.saturating_add(1));
                db.automation_put(row.clone()).await?;
                auto::changed(g, &row.id);
                describe(g, &row, now).await?
            }
        };
        Ok(Response::json(200, &payload))
    })
}

async fn describe(g: &Gateway, row: &Automation, now: i64) -> Result<Value, ApiError> {
    let runs = g
        .services()
        .store
        .automation_runs(RunFilter {
            automation_id: Some(row.id.clone()),
            limit: Some(1),
            ..RunFilter::default()
        })
        .await?;
    Ok(row.wire(now, runs.first()))
}

async fn hook(g: &Gateway, req: &Request, id: String, now: i64) -> Result<Response, ApiError> {
    let bytes = req.body_prefix(1_048_577).await?;
    if bytes.len() > 1_048_576 {
        return Err(ApiError::new(
            413,
            "payload-too-large",
            "The webhook body is too large",
        ));
    }
    let missing = || ApiError::new(404, "not-found", "This automation has no webhook");
    let row = g
        .services()
        .store
        .automation_get(id.clone())
        .await?
        .ok_or_else(missing)?;
    let trigger = row.webhook().ok_or_else(missing)?;
    let secret = row.webhook_secret.as_deref().ok_or_else(|| {
        ApiError::new(
            401,
            "invalid-signature",
            "Create a webhook secret for this automation first",
        )
    })?;
    webhook::verify(
        trigger["signature"].as_str().unwrap_or_default(),
        secret,
        &req.headers,
        &bytes,
        now,
    )
    .map_err(|e| ApiError::new(401, "invalid-signature", e))?;
    let key = webhook::delivery_id(&req.headers)
        .map(str::to_owned)
        .map_or_else(|| auto::id(g), Ok)?;
    if !g.automation_rate.borrow_mut().allow(&id, now) {
        return Err(ApiError::new(
            429,
            "rate-limited",
            "Too many webhook requests",
        ));
    }
    let raw = String::from_utf8_lossy(&bytes);
    let payload: Value = serde_json::from_slice(&bytes).unwrap_or_default();
    let ignore = if !row.enabled {
        Some("disabled")
    } else if !webhook::event_passes(trigger, &req.headers, &payload) {
        Some("event")
    } else if !webhook::filters_pass(trigger, &payload) {
        Some("filter")
    } else {
        None
    };
    if let Some(reason) = ignore {
        return Ok(Response::json(
            202,
            &json!({"status":"ignored","run_id":null,"reason":reason}),
        ));
    }
    let request = webhook::render(
        row.definition["prompt"].as_str().unwrap_or_default(),
        &payload,
        &raw,
    );
    Ok(
        match auto::claim(
            g,
            &row,
            "webhook",
            format!("webhook:{key}"),
            Some(request),
            None,
            false,
        )
        .await?
        {
            Some(run) => Response::json(
                202,
                &json!({"status":"accepted","run_id":run.id,"reason":null}),
            ),
            None => Response::json(
                200,
                &json!({"status":"duplicate","run_id":null,"reason":"delivery"}),
            ),
        },
    )
}
