use crate::{
    ApiError, Gateway, Method, Params, Request, Response,
    devices::{self, Alert, Device},
    services::ApiFuture,
};
use serde_json::{Value, json};

pub(super) const ROUTES: super::Area = &[
    (Method::Get, "/v1/devices", handle),
    (Method::Post, "/v1/devices", handle),
    (Method::Delete, "/v1/devices/:token", handle),
    (Method::Post, "/v1/devices/actions/test", handle),
    (Method::Post, "/v1/machines/order", handle),
];

pub(super) async fn status(g: &Gateway) -> Result<Value, ApiError> {
    if let Some(host) = &g.services().devices {
        host.status().await
    } else {
        Ok(devices::unavailable())
    }
}

fn string(v: &Value) -> Option<String> {
    if v.is_null() {
        return None;
    }
    let t = v.as_str().map_or_else(|| v.to_string(), str::to_owned);
    let t = t.trim();
    (!t.is_empty()).then(|| t.to_owned())
}

fn default(v: &Value, fallback: &str) -> Value {
    if matches!(v, Value::Null | Value::Bool(false)) {
        json!(fallback)
    } else {
        v.clone()
    }
}

fn handle<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let host = g.services().devices.as_deref();
        let unavailable = || {
            ApiError::new(
                503,
                "push-unavailable",
                "push is not configured on this gateway",
            )
        };
        let payload = if req.path == "/v1/machines/order" {
            let raw = req.body_json().await.unwrap_or_default();
            let ids = raw["machine_ids"]
                .as_array()
                .filter(|ids| {
                    ids.len() <= 256
                        && ids.iter().all(|v| {
                            v.as_str().is_some_and(|s| {
                                (1..=200).contains(&s.len())
                                    && s.bytes()
                                        .all(|b| b.is_ascii_alphanumeric() || b"_-".contains(&b))
                            })
                        })
                })
                .ok_or_else(|| {
                    ApiError::new(
                        400,
                        "invalid-machine-ids",
                        "machine_ids must contain at most 256 gateway ids.",
                    )
                })?;
            let ids = ids
                .iter()
                .filter_map(Value::as_str)
                .map(str::to_owned)
                .collect();
            json!({"machine_ids":host.ok_or_else(unavailable)?.machine_order(g.id.clone(),ids).await?})
        } else if req.path == "/v1/devices/actions/test" {
            let push = status(g).await?;
            let Some(host) = host.filter(|_| push["is_available"] == true) else {
                return Err(unavailable().extra("push", push));
            };
            let alert = Alert {
                title: "Vis".into(),
                body: "Push notifications are working.".into(),
                data: json!({"type":"test"}),
            };
            let mut answers = Vec::new();
            for mut device in host.devices().await? {
                let preview = devices::mask(device.token.as_deref().unwrap_or("nil"));
                let verdict = if let Some(sender) = host.sender() {
                    sender.send(device.clone(), alert.clone()).await?
                } else {
                    device.unavailable()
                };
                if verdict.evict {
                    host.remove(device.id).await?;
                } else if let Some(env) = verdict.environment {
                    device.environment = env;
                    host.register(device).await?;
                }
                answers.push(json!({"token_preview":preview,"status":verdict.status,"reason":verdict.reason,"is_delivered":(200..300).contains(&verdict.status)}));
            }
            json!({"results":answers,"push":status(g).await?})
        } else if req.method == "GET" {
            let rows = if let Some(host) = host {
                host.devices().await?
            } else {
                Vec::new()
            };
            json!({"devices":rows.iter().map(Device::wire).collect::<Vec<_>>(),"push":status(g).await?})
        } else if req.method == "DELETE" {
            let id = super::common::path_id(p, "token");
            let removed = if let Some(host) = host {
                host.remove(id).await?
            } else {
                false
            };
            json!({"is_removed":removed})
        } else {
            let raw = req.body_json().await?;
            let token = string(&raw["token"]);
            let grant = string(&raw["grant"]);
            let id = token
                .clone()
                .or_else(|| grant.clone())
                .ok_or_else(|| ApiError::new(400, "bad-request", "token or grant is required"))?;
            let now = g.ports().clock.wall_ms();
            let row = host
                .ok_or_else(unavailable)?
                .register(Device {
                    id,
                    token,
                    grant,
                    relay_url: raw["relay_url"]
                        .as_str()
                        .and_then(devices::usable_relay)
                        .map(str::to_owned),
                    platform: default(&raw["platform"], "ios"),
                    environment: if raw["environment"] == "sandbox" {
                        "sandbox"
                    } else {
                        "production"
                    }
                    .into(),
                    client: default(&raw["client"], "vis-companion"),
                    client_version: raw["client_version"].clone(),
                    label: raw["label"].clone(),
                    bundle_id: raw["bundle_id"].clone(),
                    registered_at: now,
                    last_seen: now,
                })
                .await?;
            json!({"device":row.wire(),"push":status(g).await?})
        };
        Ok(Response::json(200, &payload))
    })
}
