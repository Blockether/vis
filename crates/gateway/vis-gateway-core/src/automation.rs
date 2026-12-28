//! Automation records and scheduling.
mod activation;
mod delivery;
mod driver;
mod input;
pub use activation::{AutomationActivation, AutomationRunner};
pub(crate) use delivery::changed;
pub use delivery::{AutomationIo, AutomationSignal, deliver_due, terminal as deliver_terminal};
pub use input::{Declared, declared, owned_definition};
pub(crate) use input::{definition, patch_shape, patched, secret_kind};
pub mod schedule;
pub mod webhook;
pub use driver::{Scheduler, SchedulerPass};

use crate::ApiError;
use vis_contract::automations::{
    Automation, AutomationRecord, Run, RunRecord, RunStatus, RunTriggerKind, SecretsState,
    WebhookEndpoint,
};

#[derive(Clone, Debug, Default)]
pub struct RunFilter {
    pub automation_id: Option<String>,
    pub status: Option<RunStatus>,
    pub session_id: Option<String>,
    pub limit: Option<i64>,
}

/// What a client gets of a stored automation.
pub(crate) fn answer(row: AutomationRecord, now: u64, last_run: Option<Run>) -> Automation {
    let webhook = row.definition.webhook().map(|_| WebhookEndpoint {
        path: format!("/v1/hooks/{}", row.id),
    });
    let next = |trigger| schedule::next_fire(trigger, row.created_at, now);
    let triggers = row.definition.triggers.iter();
    let next_run_at = triggers.filter_map(|t| next(t).ok().flatten()).min();
    let definition = row.definition;
    Automation {
        id: row.id,
        name: definition.name,
        enabled: definition.enabled,
        triggers: definition.triggers,
        prompt: definition.prompt,
        target: definition.target,
        delivery: definition.delivery,
        model: definition.model,
        deliver_only: definition.deliver_only,
        created_at: row.created_at,
        updated_at: row.updated_at,
        next_run_at: next_run_at.filter(|_| definition.enabled),
        webhook,
        secrets: SecretsState {
            webhook: row.webhook_secret.is_some(),
            callback: row.callback_secret.is_some(),
        },
        owner: row.owner,
        last_run,
    }
}

pub(crate) fn invalid(message: impl Into<String>) -> ApiError {
    ApiError::new(400, "invalid-automation", message)
}

pub(crate) fn not_found(what: &str) -> ApiError {
    ApiError::new(404, "not-found", format!("{what} not found"))
}

pub(crate) fn now(g: &crate::Gateway) -> u64 {
    g.ports().clock.wall_ms()
}

pub(crate) fn id(g: &crate::Gateway) -> Result<String, ApiError> {
    g.ports()
        .random
        .uuid()
        .ok_or_else(|| ApiError::new(500, "automation-error", "Cannot allocate an automation ID"))
}

#[derive(Debug, Default)]
pub(crate) struct Rate(std::collections::BTreeMap<String, std::collections::VecDeque<u64>>);
impl Rate {
    pub(crate) fn allow(&mut self, id: &str, now: u64) -> bool {
        self.0.retain(|_, times| {
            times.retain(|at| now.saturating_sub(*at) < 60_000);
            !times.is_empty()
        });
        let hits = self.0.entry(id.into()).or_default();
        if hits.len() >= 30 {
            false
        } else {
            hits.push_back(now);
            true
        }
    }
}

/// Store a new run. With `overlap` the run is skipped, because another one still works.
pub(crate) async fn claim(
    g: &crate::Gateway,
    row: &AutomationRecord,
    trigger: RunTriggerKind,
    key: String,
    request: Option<String>,
    scheduled_at: Option<u64>,
    overlap: bool,
) -> Result<Option<Run>, ApiError> {
    let now = now(g);
    let name = row.definition.name.clone();
    let mut run = Run::queued(id(g)?, row.id.clone(), name, trigger, now);
    run.scheduled_at = scheduled_at;
    if overlap {
        run.status = RunStatus::Skipped;
        run.reason = Some("overlap".into());
        run.finished_at = Some(now);
    }
    let record = RunRecord {
        run,
        key,
        request,
        owner: None,
    };
    let Some(RunRecord { run, .. }) = g.services().store.automation_claim(record).await? else {
        return Ok(None);
    };
    delivery::status(g, &run);
    // The queue was full.
    if !overlap && run.status == RunStatus::Skipped {
        delivery::terminal(g, row, &run).await?;
    }
    Ok(Some(run))
}
