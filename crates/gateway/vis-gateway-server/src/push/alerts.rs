//! Send alerts for new operator events, not journal replay.
use std::sync::Arc;
use vis_contract::{
    content,
    event::{Payload, TurnEnded, ViewOpened},
    turns::{RequestKind, TurnSettledStatus},
    view::InputView,
};
use vis_events::Event;
use vis_gateway_core::{
    Gateway,
    devices::{Alert, AlertData, answer_banner, question_banner},
};

pub(crate) fn on_event(gateway: Arc<Gateway>, event: &Event) {
    let Some(subject) = subject(event.payload()) else {
        return;
    };
    let sid = event.sid().to_owned();
    let spawner = gateway.ports().spawner.clone();
    spawner.spawn(Box::pin(async move {
        let services = gateway.services();
        let Some(host) = &services.devices else {
            return;
        };
        let Some(sender) = host.sender() else { return };
        let Ok(devices) = host.devices().await else {
            return;
        };
        if devices.is_empty() || host.status().await.is_ok_and(|s| !s.is_available) {
            return;
        }
        let alert = match subject {
            Subject::Question(form) => {
                let (title, body) = question_banner(Some(&form.title), form.description.as_deref());
                let data = AlertData::ViewOpen {
                    session_id: sid,
                    view_id: Some(form.id),
                    gateway_id: gateway.instance_id().to_owned(),
                };
                Alert { title, body, data }
            }
            Subject::Turn(end) => {
                if quiet(&gateway, &sid, &end).await {
                    return;
                }
                turn_alert(&gateway, &sid, end).await
            }
        };
        for mut device in devices {
            if let Ok(verdict) = sender.send(device.clone(), alert.clone()).await {
                if verdict.evict {
                    let _ = host.remove(device.id).await;
                } else if let Some(env) = verdict.environment {
                    device.environment = env;
                    let _ = host.register(device).await;
                }
            }
        }
    }));
}

/// What the user hears about.
enum Subject {
    Question(Box<InputView>),
    Turn(Box<TurnEnded>),
}

fn subject(payload: &Payload) -> Option<Subject> {
    if let Payload::ViewOpen(opened) = payload
        && let ViewOpened::Input { view, .. } = &**opened
    {
        return Some(Subject::Question(view.clone().into()));
    }
    let (Payload::TurnCompleted(end) | Payload::TurnFailed(end) | Payload::TurnInterrupted(end)) =
        payload
    else {
        return None;
    };
    let is_quiet = end.request_kind == Some(RequestKind::Council) || end.subagent == Some(true);
    (!is_quiet).then(|| Subject::Turn(end.clone().into()))
}

async fn turn_alert(gateway: &Gateway, sid: &str, end: Box<TurnEnded>) -> Alert {
    let facts = gateway.services().store.session_get(sid.into()).await;
    let title = facts.ok().flatten().and_then(|f| f.session.title);
    let status = match end.status {
        TurnSettledStatus::Failed => "failed",
        TurnSettledStatus::Interrupted => "interrupted",
        TurnSettledStatus::Completed
        | TurnSettledStatus::Cancelled
        | TurnSettledStatus::Sent
        | TurnSettledStatus::Suspended => "completed",
    };
    let answer = if end.status == TurnSettledStatus::Interrupted {
        end.error.unwrap_or_default()
    } else {
        content::text(&end.content.unwrap_or_default())
    };
    let (title, body) = answer_banner(title.as_deref(), Some(&answer), status != "completed");
    let data = AlertData::TurnEnd {
        session_id: sid.to_owned(),
        turn_id: Some(end.turn_id.as_str().to_owned()),
        status,
        gateway_id: gateway.instance_id().to_owned(),
    };
    Alert { title, body, data }
}

async fn quiet(gateway: &Gateway, sid: &str, end: &TurnEnded) -> bool {
    let Some(id) = end
        .idempotency_key
        .as_deref()
        .and_then(|key| key.strip_prefix("automation-"))
    else {
        return false;
    };
    gateway
        .services()
        .store
        .automation_run(id.into())
        .await
        .ok()
        .flatten()
        .is_some_and(|row| row.run.session_id.is_none_or(|id| id.as_str() == sid))
}
