use super::common::answer;
use crate::{
    ApiError, Gateway, Method, Param, Params, Request, Response,
    devices::{self, Alert, AlertData, Device, Devices},
    services::ApiFuture,
    views::nonblank,
};
use vis_contract::{
    push::{
        DeviceDelivery, DeviceList, DeviceRegistered, DeviceRegistration, DeviceTest, MachineOrder,
        PushStatus,
    },
    sessions::Removed,
    web::MachineOrderRequest,
};

pub(super) const ROUTES: super::Area = &[
    (Method::Get, "/v1/devices", list),
    (Method::Post, "/v1/devices", register),
    (Method::Delete, "/v1/devices/:token", remove),
    (Method::Post, "/v1/devices/actions/test", test),
    (Method::Post, "/v1/machines/order", order),
];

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
        let MachineOrderRequest { machine_ids } = req.body().await?;
        if machine_ids.len() > 256 || !machine_ids.iter().all(|id| is_machine_id(id)) {
            return Err(ApiError::new(
                400,
                "invalid-machine-ids",
                "machine_ids must contain at most 256 gateway ids.",
            ));
        }
        let machine_ids = host(g)?.machine_order(g.id.clone(), machine_ids).await?;
        answer(200, MachineOrder { machine_ids })
    })
}

fn test<'a>(g: &'a Gateway, _: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let push = status(g).await?;
        let Some(host) = host(g).ok().filter(|_| push.is_available) else {
            return Err(unavailable().extra("push", push));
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
        let id = super::common::path_id(p, Param::Token);
        let is_removed = match host(g) {
            Ok(host) => host.remove(id).await?,
            Err(_) => false,
        };
        answer(200, Removed { is_removed })
    })
}

fn register<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let body: DeviceRegistration = req.body().await?;
        let filled = |text: Option<String>| nonblank(&text?).map(str::to_owned);
        let (token, grant) = (filled(body.token), filled(body.grant));
        let id = token
            .clone()
            .or_else(|| grant.clone())
            .ok_or_else(|| ApiError::new(400, "bad-request", "token or grant is required"))?;
        let environment = match body.environment.as_deref() {
            Some("sandbox") => "sandbox",
            Some(_) | None => "production",
        };
        let relay = body.relay_url.as_deref();
        let now = g.ports().clock.wall_ms();
        let device = Device {
            id,
            token,
            grant,
            relay_url: relay.and_then(devices::usable_relay).map(str::to_owned),
            platform: body.platform.unwrap_or_else(|| "ios".into()),
            environment: environment.into(),
            client: body.client.unwrap_or_else(|| "vis-companion".into()),
            client_version: body.client_version,
            label: body.label,
            bundle_id: body.bundle_id,
            registered_at: now,
            last_seen: now,
        };
        let device = host(g)?.register(device).await?.view();
        let push = status(g).await?;
        answer(200, DeviceRegistered { device, push })
    })
}
