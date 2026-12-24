use super::common::answer;
use crate::{
    ApiError, Gateway, Method, Params, Request, Response,
    devices::{self, Alert, AlertData, Device, Devices},
    services::ApiFuture,
    views::{Sent, fields},
};
use serde::Deserialize;
use serde_json::json;
use vis_contract::push::{
    DeviceDelivery, DeviceList, DeviceRegistered, DeviceTest, MachineOrder, PushStatus,
};

pub(super) const ROUTES: super::Area = &[
    (Method::Get, "/v1/devices", list),
    (Method::Post, "/v1/devices", register),
    (Method::Delete, "/v1/devices/:token", remove),
    (Method::Post, "/v1/devices/actions/test", test),
    (Method::Post, "/v1/machines/order", order),
];

#[derive(Default, Deserialize)]
#[serde(default)]
struct Registration {
    token: Sent<String>,
    grant: Sent<String>,
    relay_url: Sent<String>,
    platform: Sent<String>,
    environment: Sent<String>,
    client: Sent<String>,
    client_version: Sent<String>,
    label: Sent<String>,
    bundle_id: Sent<String>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Machines {
    machine_ids: Sent<Vec<String>>,
}

pub(super) async fn status(g: &Gateway) -> Result<PushStatus, ApiError> {
    if let Some(host) = &g.services().devices {
        host.status().await
    } else {
        Ok(devices::unavailable())
    }
}

fn unavailable() -> ApiError {
    ApiError::new(
        503,
        "push-unavailable",
        "push is not configured on this gateway",
    )
}

fn host(g: &Gateway) -> Result<&dyn Devices, ApiError> {
    g.services().devices.as_deref().ok_or_else(unavailable)
}

fn is_machine_id(id: &str) -> bool {
    (1..=200).contains(&id.len())
        && id
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || b"_-".contains(&b))
}

fn order<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let body: Machines = fields(req.body_json().await.unwrap_or_default());
        let ids = body.machine_ids.into_value();
        let ids = ids
            .filter(|ids| ids.len() <= 256 && ids.iter().all(|id| is_machine_id(id)))
            .ok_or_else(|| {
                ApiError::new(
                    400,
                    "invalid-machine-ids",
                    "machine_ids must contain at most 256 gateway ids.",
                )
            })?;
        let machine_ids = host(g)?.machine_order(g.id.clone(), ids).await?;
        answer(200, MachineOrder { machine_ids })
    })
}

fn test<'a>(g: &'a Gateway, _: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let push = status(g).await?;
        let Some(host) = host(g).ok().filter(|_| push.is_available) else {
            return Err(unavailable().extra("push", json!(push)));
        };
        let alert = Alert {
            title: "Vis".into(),
            body: "Push notifications are working.".into(),
            data: AlertData::Test,
        };
        let mut results = Vec::new();
        for mut device in host.devices().await? {
            let token_preview = devices::mask(device.token.as_deref().unwrap_or("nil"));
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
            results.push(DeviceDelivery {
                token_preview,
                status: verdict.status.into(),
                reason: verdict.reason,
                is_delivered: (200..300).contains(&verdict.status),
            });
        }
        let push = status(g).await?;
        answer(200, DeviceTest { results, push })
    })
}

fn list<'a>(g: &'a Gateway, _: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let rows = match host(g) {
            Ok(host) => host.devices().await?,
            Err(_) => Vec::new(),
        };
        let devices = rows.iter().map(Device::view).collect();
        let push = status(g).await?;
        answer(200, DeviceList { devices, push })
    })
}

fn remove<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = super::common::path_id(p, "token");
        let is_removed = match host(g) {
            Ok(host) => host.remove(id).await?,
            Err(_) => false,
        };
        answer(200, json!({"is_removed": is_removed}))
    })
}

fn register<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let body: Registration = fields(req.body_json().await?);
        let token = body.token.text().map(str::to_owned);
        let grant = body.grant.text().map(str::to_owned);
        let id = token
            .clone()
            .or_else(|| grant.clone())
            .ok_or_else(|| ApiError::new(400, "bad-request", "token or grant is required"))?;
        let environment = match body.environment.value().map(String::as_str) {
            Some("sandbox") => "sandbox",
            Some(_) | None => "production",
        };
        let or =
            |text: Sent<String>, other: &str| text.into_value().unwrap_or_else(|| other.into());
        let relay = body.relay_url.value().map(String::as_str);
        let now = g.ports().clock.wall_ms();
        let device = Device {
            id,
            token,
            grant,
            relay_url: relay.and_then(devices::usable_relay).map(str::to_owned),
            platform: or(body.platform, "ios"),
            environment: environment.into(),
            client: or(body.client, "vis-companion"),
            client_version: body.client_version.into_value(),
            label: body.label.into_value(),
            bundle_id: body.bundle_id.into_value(),
            registered_at: now,
            last_seen: now,
        };
        let device = host(g)?.register(device).await?.view();
        let push = status(g).await?;
        answer(200, DeviceRegistered { device, push })
    })
}
