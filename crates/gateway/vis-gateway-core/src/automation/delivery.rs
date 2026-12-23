//! Durable callback delivery. A later attempt uses the current URL and secret.
use super::{Automation, Run, id, now, webhook};
use crate::{
    ApiError, Gateway,
    devices::{Alert, answer_banner},
    services::ApiFuture,
};
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};

#[derive(Clone, Default, PartialEq, Eq, Deserialize, Serialize)]
pub struct Delivery {
    pub id: String,
    pub run_id: String,
    pub event: String,
    pub payload: String,
    pub status: String,
    pub attempts: i64,
    pub next_attempt_at: i64,
    pub last_error: Option<String>,
    pub created_at: i64,
    pub updated_at: i64,
    pub callback_url: Option<String>,
    pub callback_secret: Option<String>,
}

impl std::fmt::Debug for Delivery {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Delivery")
            .field("id", &self.id)
            .finish_non_exhaustive()
    }
}

pub trait AutomationIo: Send + Sync {
    fn callback(
        &self,
        url: String,
        id: String,
        timestamp: String,
        signature: Option<String>,
        payload: String,
    ) -> ApiFuture<'_, Option<u16>>;
    fn signal(&self, _topic: &str, _payload: Value) {}
}

pub(super) fn status(g: &Gateway, run: &Run) {
    if let Some(io) = &g.services().automation_io {
        io.signal(&format!("vis.automation.run.{}",run.status),json!({"automation_id":run.automation_id,"run_id":run.id,"status":run.status,"session_id":run.session_id}));
    }
}

pub(crate) fn changed(g: &Gateway, automation_id: &str) {
    if let Some(io) = &g.services().automation_io {
        io.signal(
            "vis.automation.changed",
            json!({"automation_id":automation_id}),
        );
    }
}

/// Enqueue terminal delivery after the store commits the new run status.
pub async fn terminal(g: &Gateway, row: &Automation, run: &Run) -> Result<(), ApiError> {
    if run.status == "completed" && run.is_silent {
        return Ok(());
    }
    let event = format!("run.{}", run.status);
    let cb = &row.definition["delivery"]["callback"];
    if cb.is_object()
        && cb["events"]
            .as_array()
            .is_none_or(|a| a.is_empty() || a.iter().any(|e| e == &event))
    {
        let at = now(g);
        let delivery = Delivery {
            id: id(g)?,
            run_id: run.id.clone(),
            event: event.clone(),
            payload: json!({"type":event,"timestamp":at,"data":run.wire()}).to_string(),
            status: "pending".into(),
            next_attempt_at: at,
            created_at: at,
            updated_at: at,
            ..Default::default()
        };
        g.services().store.automation_delivery_put(delivery).await?;
    }
    if row.definition["delivery"]["push"] == true
        && run.status != "skipped"
        && let Some(devices) = &g.services().devices
        && let Some(sender) = devices.sender()
    {
        let answer = run
            .answer
            .as_deref()
            .or(run.error.as_deref())
            .or(run.reason.as_deref());
        let (title, body) = answer_banner(
            Some(&row.name),
            answer,
            matches!(run.status.as_str(), "failed" | "cancelled" | "unknown"),
        );
        let mut data = json!({"type":"automation.run","automation_id":run.automation_id,"run_id":run.id,"status":run.status,"gateway_id":g.instance_id()});
        if let Some(session_id) = &run.session_id {
            data["session_id"] = json!(session_id);
        }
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

const EQUIPMENT_RETRY: [i64; 5] = [30_000, 120_000, 600_000, 3_600_000, 21_600_000];

/// One callback pass. The host can run it on a separate local task.
pub async fn deliver_due(g: &Gateway) -> Result<(), ApiError> {
    let Some(io) = &g.services().automation_io else {
        return Ok(());
    };
    let store = &g.services().store;
    for mut d in store.automation_delivery_due(now(g), 16).await? {
        d.attempts += 1;
        if let Some(url) = d.callback_url.take() {
            let timestamp = (now(g) / 1000).to_string();
            let signature = d.callback_secret.as_deref().and_then(|s| {
                webhook::standard_signature(s, &d.id, &timestamp, d.payload.as_bytes())
            });
            let status = io
                .callback(url, d.id.clone(), timestamp, signature, d.payload.clone())
                .await
                .unwrap_or_default();
            d.updated_at = now(g);
            if status.is_some_and(|s| (200..300).contains(&s)) {
                d.status = "delivered".into();
            } else {
                d.last_error = Some(status.map_or_else(
                    || "The callback request failed.".into(),
                    |s| format!("HTTP {s}"),
                ));
                if let Some(delay) = usize::try_from(d.attempts - 1)
                    .ok()
                    .and_then(|i| EQUIPMENT_RETRY.get(i))
                {
                    d.next_attempt_at = d.updated_at.saturating_add(*delay);
                } else {
                    d.status = "failed".into();
                }
            }
        } else {
            d.status = "failed".into();
            d.last_error = Some("The automation has no callback now.".into());
            d.updated_at = now(g);
        }
        store.automation_delivery_update(d).await?;
    }
    Ok(())
}
