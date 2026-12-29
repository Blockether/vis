use super::spaces;
use crate::{
    ApiError, Gateway, Method, Param, Params, QueryKey, Request, Response,
    automation::{self as auto, RunFilter, webhook},
    rules::Shape,
    services::ApiFuture,
};
use serde::Serialize;
use serde_json::Value;
use vis_contract::automations::{
    Automation, AutomationDeleted, AutomationList, AutomationPatch, AutomationRecord, RunList,
    RunStatus, RunTriggerKind, SecretKind, SecretRequest, Target, WebhookReason, WebhookResult,
    WebhookStatus,
};

pub(super) const ROUTES: super::Area = &[
    (Method::Get, "/v1/automations", list),
    (Method::Post, "/v1/automations", create),
    (Method::Patch, "/v1/automations/:automation-id", patch),
    (Method::Delete, "/v1/automations/:automation-id", delete),
    (Method::Post, "/v1/automations/:automation-id/run", run_now),
    (
        Method::Post,
        "/v1/automations/:automation-id/secrets",
        create_secret,
    ),
    (Method::Get, "/v1/automations/runs", runs),
    (Method::Get, "/v1/automations/runs/:run-id", run),
    (Method::Post, "/v1/hooks/:automation-id", hook),
];

fn path_id(params: Params<'_>, param: Param) -> String {
    let raw = params.get(param);
    raw.and_then(|raw| crate::http::decode(raw, false))
        .unwrap_or_default()
        .into_owned()
}

/// The automation that the path names.
async fn named(g: &Gateway, params: Params<'_>) -> Result<AutomationRecord, ApiError> {
    let id = path_id(params, Param::AutomationId);
    let row = g.services().store.automation_get(id).await?;
    row.ok_or_else(|| auto::not_found("Automation"))
}

/// A change is newer than the one before, also when the clock went back.
fn touch(row: &mut AutomationRecord, now: u64) {
    row.updated_at = now.max(row.updated_at.saturating_add(1));
}

fn list<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let db = &g.services().store;
        let rows = match req.query_owned(QueryKey::Id) {
            Some(id) => db.automation_get(id).await?.into_iter().collect(),
            None => db.automations().await?,
        };
        let mut automations = Vec::with_capacity(rows.len());
        for row in rows {
            automations.push(describe(g, row).await?);
        }
        Ok(Response::json(200, &AutomationList { automations }))
    })
}

async fn check_target(g: &Gateway, req: &Request, target: &Target) -> Result<(), ApiError> {
    if matches!(target, Target::Session { .. }) {
        return Ok(());
    }
    req.check_host_folder(target.root().map(str::trim)).await?;
    if let Target::New(target) = target
        && let Some(id) = &target.space_id
    {
        spaces::existing(g, id).await?;
    }
    Ok(())
}

fn create<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let db = &g.services().store;
        if db.automations().await?.len() >= 256 {
            return Err(ApiError::new(
                409,
                "automation-limit",
                "An automation store holds at most 256 automations",
            ));
        }
        let now = auto::now(g);
        let input = req.checked(Shape::AutomationInput).await?;
        let definition = auto::definition(input, now)?;
        check_target(g, req, &definition.target).await?;
        let row = AutomationRecord::new(auto::id(g)?, definition, now);
        db.automation_put(row.clone()).await?;
        auto::changed(g, &row.id);
        Ok(Response::json(200, &auto::answer(row, now, None)))
    })
}

fn patch<'a>(g: &'a Gateway, req: &'a Request, params: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let patch: AutomationPatch = req.checked(Shape::AutomationPatch).await?;
        let mut row = named(g, params).await?;
        let pause = AutomationPatch {
            enabled: patch.enabled,
            ..AutomationPatch::default()
        };
        if let Some(owner) = &row.owner
            && patch != pause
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
        let now = auto::now(g);
        let updated = auto::patched(&row.definition, patch, now)?;
        // Turning off a stored automation does not need authority to use its folder.
        if updated.enabled || updated.target != row.definition.target {
            check_target(g, req, &updated.target).await?;
        }
        row.definition = updated;
        touch(&mut row, now);
        g.services().store.automation_put(row.clone()).await?;
        auto::changed(g, &row.id);
        Ok(Response::json(200, &describe(g, row).await?))
    })
}

fn delete<'a>(g: &'a Gateway, _: &'a Request, params: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(params, Param::AutomationId);
        if !g.services().store.automation_delete(id.clone()).await? {
            return Err(auto::not_found("Automation"));
        }
        auto::changed(g, &id);
        let deleted = AutomationDeleted {
            id,
            is_deleted: true,
        };
        Ok(Response::json(200, &deleted))
    })
}

fn run_now<'a>(g: &'a Gateway, req: &'a Request, params: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let row = named(g, params).await?;
        check_target(g, req, &row.definition.target).await?;
        let kind = RunTriggerKind::Manual;
        let key = format!("{}:{}", kind.wire(), auto::id(g)?);
        let prompt = Some(row.definition.prompt.clone());
        let run = auto::claim(g, &row, kind, key, prompt, None, false).await?;
        let run =
            run.ok_or_else(|| ApiError::new(409, "automation-error", "Cannot claim the run"))?;
        Ok(Response::json(200, &run))
    })
}

/// The one answer that shows a secret. It has no debug text.
#[derive(Serialize)]
struct SecretCreated {
    kind: SecretKind,
    secret: String,
}

fn create_secret<'a>(
    g: &'a Gateway,
    req: &'a Request,
    params: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let SecretRequest { kind } = req.body().await?;
        let mut row = named(g, params).await?;
        let mut bytes = [0; 32];
        if !g.ports().random.fill(&mut bytes) {
            return Err(ApiError::new(
                500,
                "automation-error",
                "Cannot allocate a secret",
            ));
        }
        let secret = format!("whsec_{}", vis_contract::base64::base64_encode(&bytes));
        let place = match kind {
            SecretKind::Webhook => &mut row.webhook_secret,
            SecretKind::Callback => &mut row.callback_secret,
        };
        *place = Some(secret.clone());
        touch(&mut row, auto::now(g));
        g.services().store.automation_put(row).await?;
        Ok(Response::json(200, &SecretCreated { kind, secret }))
    })
}

fn runs<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let status = req.query_str(QueryKey::Status);
        let known = status.as_deref().map(RunStatus::from_wire);
        let records = if known == Some(None) {
            // No run has a status that the contract does not know.
            Vec::new()
        } else {
            let filter = RunFilter {
                automation_id: req.query_owned(QueryKey::AutomationId),
                status: known.flatten(),
                session_id: req.query_owned(QueryKey::SessionId),
                limit: Some(
                    req.query::<i64>(QueryKey::Limit)
                        .unwrap_or(50)
                        .clamp(1, 200),
                ),
            };
            g.services().store.automation_runs(filter).await?
        };
        let runs = records.into_iter().map(|record| record.run).collect();
        Ok(Response::json(200, &RunList { runs }))
    })
}

fn run<'a>(g: &'a Gateway, _: &'a Request, params: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(params, Param::RunId);
        let record = g.services().store.automation_run(id).await?;
        let record = record.ok_or_else(|| auto::not_found("Automation run"))?;
        Ok(Response::json(200, &record.run))
    })
}

async fn describe(g: &Gateway, row: AutomationRecord) -> Result<Automation, ApiError> {
    let runs = g.services().store.automation_runs(RunFilter {
        automation_id: Some(row.id.clone()),
        limit: Some(1),
        ..RunFilter::default()
    });
    let last = runs.await?.pop().map(|record| record.run);
    Ok(auto::answer(row, auto::now(g), last))
}

/// The body, or an error when it is too large.
async fn hook_body(req: &Request) -> Result<Vec<u8>, ApiError> {
    let bytes = req.body_prefix(1_048_577).await?;
    if bytes.len() > 1_048_576 {
        return Err(ApiError::new(
            413,
            "payload-too-large",
            "The webhook body is too large",
        ));
    }
    Ok(bytes)
}

fn hook<'a>(g: &'a Gateway, req: &'a Request, params: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let now = auto::now(g);
        let bytes = hook_body(req).await?;
        let missing = || ApiError::new(404, "not-found", "This automation has no webhook");
        let id = path_id(params, Param::AutomationId);
        let row = g.services().store.automation_get(id).await?;
        let row = row.ok_or_else(missing)?;
        let trigger = row.definition.webhook().ok_or_else(missing)?;
        let secret = row.webhook_secret.as_deref().ok_or_else(|| {
            ApiError::new(
                401,
                "invalid-signature",
                "Create a webhook secret for this automation first",
            )
        })?;
        webhook::verify(trigger.signature, secret, &req.headers, &bytes, now)
            .map_err(|e| ApiError::new(401, "invalid-signature", e))?;
        let key = webhook::delivery_id(&req.headers)
            .map(str::to_owned)
            .map_or_else(|| auto::id(g), Ok)?;
        if !g.automation_rate.lock().allow(&row.id, now) {
            return Err(ApiError::new(
                429,
                "rate-limited",
                "Too many webhook requests",
            ));
        }
        let raw = String::from_utf8_lossy(&bytes);
        let payload: Value = serde_json::from_slice(&bytes).unwrap_or_default();
        let events = trigger.events.as_deref().unwrap_or_default();
        let mut filters = trigger.filters.iter().flatten();
        let ignored = if !row.definition.enabled {
            Some(WebhookReason::Disabled)
        } else if !webhook::event_passes(events, &req.headers, &payload) {
            Some(WebhookReason::Event)
        } else if !filters.all(|filter| webhook::filter_passes(filter, &payload)) {
            Some(WebhookReason::Filter)
        } else {
            None
        };
        if ignored.is_some() {
            return Ok(hook_reply(202, WebhookStatus::Ignored, None, ignored));
        }
        let request = webhook::render(&row.definition.prompt, &payload, &raw);
        let kind = RunTriggerKind::Webhook;
        let key = format!("{}:{key}", kind.wire());
        let run = auto::claim(g, &row, kind, key, Some(request), None, false).await?;
        let Some(run) = run else {
            let reason = Some(WebhookReason::Delivery);
            return Ok(hook_reply(200, WebhookStatus::Duplicate, None, reason));
        };
        Ok(hook_reply(202, WebhookStatus::Accepted, Some(run.id), None))
    })
}

fn hook_reply(
    code: u16,
    status: WebhookStatus,
    run_id: Option<String>,
    reason: Option<WebhookReason>,
) -> Response {
    let result = WebhookResult {
        status,
        run_id,
        reason,
    };
    Response::json(code, &result)
}
