//! Send alerts for new operator events, not journal replay.
use serde_json::{Value, json};
use std::sync::Arc;
use vis_events::{Event, Kind};
use vis_gateway_core::{
    Gateway,
    devices::{Alert, answer_banner, question_banner},
};

pub(crate) fn on_event(gateway: Arc<Gateway>, event: &Event) {
    let Some(kind) = event.kind() else { return };
    let wire = event.as_wire();
    let input = kind == Kind::ViewOpen && wire["kind"] == "input";
    let terminal = matches!(
        kind,
        Kind::TurnCompleted | Kind::TurnFailed | Kind::TurnInterrupted
    ) && wire["request_kind"] != "council"
        && wire["subagent"] != true;
    if !(input || terminal) {
        return;
    }
    let event = event.clone();
    let spawner = gateway.ports().spawner.clone();
    spawner.spawn(Box::pin(async move {
        let services = gateway.services();
        let Some(host) = &services.devices else { return };
        let Some(sender) = host.sender() else { return };
        let Ok(devices) = host.devices().await else { return };
        if devices.is_empty() || host.status().await.is_ok_and(|s| s["is_available"] != true) {
            return;
        }
        let sid = event.sid();
        let wire = event.as_wire();
        let gateway_id = gateway.instance_id();
        let alert = if input {
            let (title, body) = question_banner(&wire["view"]);
            let data = json!({"session_id":sid,"view_id":wire["view"]["id"],"type":"view.open","gateway_id":gateway_id});
            Alert { title, body, data }
        } else {
            if quiet(&gateway, sid, wire).await {
                return;
            }
            turn_alert(&gateway, sid, kind, wire).await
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

async fn turn_alert(gateway: &Gateway, sid: &str, kind: Kind, wire: &Value) -> Alert {
    let facts = gateway.services().store.session_get(sid.into()).await;
    let title = facts.ok().flatten().and_then(|f| f.session.title);
    let answer = if kind == Kind::TurnInterrupted {
        wire["error"].as_str().unwrap_or_default().to_owned()
    } else {
        vis_codec::wire::text_projection(&wire["content"])
    };
    let failed = kind != Kind::TurnCompleted;
    let (title, body) = answer_banner(title.as_deref(), Some(&answer), failed);
    let status = if kind == Kind::TurnFailed {
        "failed"
    } else if kind == Kind::TurnInterrupted {
        "interrupted"
    } else {
        "completed"
    };
    let data = json!({"session_id":sid,"turn_id":wire["turn_id"],"status":status,"type":"turn.end","gateway_id":gateway.instance_id()});
    Alert { title, body, data }
}

async fn quiet(gateway: &Gateway, sid: &str, wire: &Value) -> bool {
    let Some(id) = wire["idempotency_key"]
        .as_str()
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
