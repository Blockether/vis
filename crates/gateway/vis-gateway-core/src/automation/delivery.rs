//! Durable callback delivery. A later attempt uses the current URL and secret.
use super::{id, now, webhook};
use crate::{
    ApiError, Gateway,
    devices::{Alert, AlertData, answer_banner},
    http::unwritten,
    services::ApiFuture,
};
use serde::Serialize;
use vis_contract::automations::{
    AutomationChanged, AutomationRecord, AutomationRunChanged, CallbackRecord, CallbackStatus,
    DueCallback, Run, RunEvent, RunStatus,
};

pub trait AutomationIo: Send + Sync {
    fn callback(
        &self,
        url: String,
        id: String,
        timestamp: String,
        signature: Option<String>,
        payload: String,
    ) -> ApiFuture<'_, Option<u16>>;
    fn signal(&self, _signal: &AutomationSignal) {}
}

/// What subscribers of `vis.automation.*` get.
#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
#[serde(untagged)]
pub enum AutomationSignal {
    Run(AutomationRunChanged),
    Changed(AutomationChanged),
}

impl AutomationSignal {
    pub fn topic(&self) -> String {
        match self {
            Self::Run(run) => format!("vis.automation.run.{}", run.status.wire()),
            Self::Changed(_) => "vis.automation.changed".to_owned(),
        }
    }
}

pub(super) fn status(g: &Gateway, run: &Run) {
    if let Some(io) = &g.services().automation_io {
        io.signal(&AutomationSignal::Run(AutomationRunChanged {
            automation_id: run.automation_id.clone(),
            run_id: run.id.clone(),
            status: run.status,
            session_id: run.session_id.clone(),
        }));
    }
}

pub(crate) fn changed(g: &Gateway, automation_id: &str) {
    if let Some(io) = &g.services().automation_io {
        io.signal(&AutomationSignal::Changed(AutomationChanged {
            automation_id: Some(automation_id.to_owned()),
        }));
    }
}

/// Enqueue terminal delivery after the store commits the new run status.
pub async fn terminal(g: &Gateway, row: &AutomationRecord, run: &Run) -> Result<(), ApiError> {
    let Some(event) = run.status.event() else {
        return Ok(());
    };
    if run.status == RunStatus::Completed && run.is_silent {
        return Ok(());
    }
    let delivery = &row.definition.delivery;
    if let Some(callback) = &delivery.callback
        && callback.wants(event)
    {
        let at = now(g);
        let body = RunEvent {
            r#type: event,
            timestamp: at,
            data: run.clone(),
        };
        let record = CallbackRecord {
            id: id(g)?,
            run_id: run.id.clone(),
            event,
            payload: vis_codec::json::to_string(&body).map_err(unwritten)?,
            status: CallbackStatus::Pending,
            attempts: 0,
            next_attempt_at: at,
            last_error: None,
            created_at: at,
            updated_at: at,
        };
        g.services().store.automation_callback_put(record).await?;
    }
    if delivery.push {
        push(g, &row.definition.name, run).await?;
    }
    Ok(())
}

/// Send the result to each device. A skipped run sends nothing.
async fn push(g: &Gateway, name: &str, run: &Run) -> Result<(), ApiError> {
    let is_failed = match run.status {
        RunStatus::Skipped => return Ok(()),
        RunStatus::Failed | RunStatus::Cancelled | RunStatus::Unknown => true,
        RunStatus::Queued | RunStatus::Running | RunStatus::Completed => false,
    };
    if let Some(devices) = &g.services().devices
        && let Some(sender) = devices.sender()
    {
        let answer = run
            .answer
            .as_deref()
            .or(run.error.as_deref())
            .or(run.reason.as_deref());
        let (title, body) = answer_banner(Some(name), answer, is_failed);
        let data = AlertData::AutomationRun {
            automation_id: run.automation_id.clone(),
            run_id: run.id.clone(),
            status: run.status,
            gateway_id: g.instance_id().to_owned(),
            session_id: run.session_id.clone(),
        };
        let alert = Alert { title, body, data };
        for mut device in devices.devices().await? {
            if let Ok(verdict) = sender.send(device.clone(), alert.clone()).await {
                if verdict.evict {
                    let _ = devices.remove(device.id).await;
                } else if let Some(environment) = verdict.environment {
                    device.environment = environment;
                    let _ = devices.register(device).await;
                }
            }
        }
    }
    Ok(())
}

const EQUIPMENT_RETRY: [u64; 5] = [30_000, 120_000, 600_000, 3_600_000, 21_600_000];

/// One callback pass. The host can run it in a separate task.
pub async fn deliver_due(g: &Gateway) -> Result<(), ApiError> {
    let Some(io) = &g.services().automation_io else {
        return Ok(());
    };
    let store = &g.services().store;
    for due in store.automation_callback_due(now(g), 16).await? {
        let DueCallback {
            mut request,
            url,
            secret,
        } = due;
        let delay = usize::try_from(request.attempts)
            .ok()
            .and_then(|sent| EQUIPMENT_RETRY.get(sent));
        request.attempts += 1;
        let Some(url) = url else {
            request.status = CallbackStatus::Failed;
            request.last_error = Some("The automation has no callback now.".into());
            request.updated_at = now(g);
            store.automation_callback_update(request).await?;
            continue;
        };
        let timestamp = (now(g) / 1000).to_string();
        let signature = secret.and_then(|secret| {
            let payload = request.payload.as_bytes();
            webhook::standard_signature(&secret, &request.id, &timestamp, payload)
        });
        let (id, payload) = (request.id.clone(), request.payload.clone());
        let sent = io.callback(url, id, timestamp, signature, payload).await;
        let status = sent.unwrap_or_default();
        request.updated_at = now(g);
        if status.is_some_and(|status| (200..300).contains(&status)) {
            request.status = CallbackStatus::Delivered;
        } else {
            request.last_error = Some(status.map_or_else(
                || "The callback request failed.".into(),
                |status| format!("HTTP {status}"),
            ));
            if let Some(delay) = delay {
                request.next_attempt_at = request.updated_at.saturating_add(*delay);
            } else {
                request.status = CallbackStatus::Failed;
            }
        }
        store.automation_callback_update(request).await?;
    }
    Ok(())
}
