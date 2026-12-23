//! The gateway owns devices.json. The Companion relay keeps no device registry.
use super::{NativeStore, db};
use crate::{discovery::write_atomic, push::DEFAULT_RELAY};
use serde_json::{Value, json};
use std::{
    collections::{BTreeMap, BTreeSet},
    fs,
    path::{Path, PathBuf},
    sync::Arc,
};
use vis_gateway_core::{
    ApiError,
    devices::{Device, Devices, PushSender, usable_relay},
    services::ApiFuture,
};

pub(crate) struct NativeDevices {
    store: Arc<NativeStore>,
    sender: Option<Arc<dyn PushSender>>,
    home: PathBuf,
}

impl NativeDevices {
    pub(crate) fn new(
        store: Arc<NativeStore>,
        home: PathBuf,
        sender: Option<Arc<dyn PushSender>>,
    ) -> Self {
        Self {
            store,
            home,
            sender,
        }
    }
}

fn read_value(p: &Path) -> Value {
    fs::read(p)
        .ok()
        .and_then(|b| serde_json::from_slice(&b).ok())
        .unwrap_or_default()
}

fn read_devices(p: &Path) -> BTreeMap<String, Device> {
    let v = read_value(p);
    v.as_object()
        .into_iter()
        .flatten()
        .filter_map(|(id, v)| {
            let mut d: Device = serde_json::from_value(v.clone()).ok()?;
            d.id = id.clone();
            Some((id.clone(), d))
        })
        .collect()
}

fn save(p: &Path, v: &Value) -> db::Result<()> {
    if let Some(dir) = p.parent() {
        fs::create_dir_all(dir)?;
    }
    write_atomic(p, &serde_json::to_vec(v)?)?;
    Ok(())
}

fn ordered(rows: BTreeMap<String, Device>) -> Vec<Device> {
    let mut list = rows.into_values().collect::<Vec<_>>();
    list.sort_by_key(|d| std::cmp::Reverse(d.last_seen));
    list
}

pub(crate) fn relay_settings(home: &Path) -> (String, &'static str) {
    let (url, source) = if let Some(url) = crate::nonblank("VIS_PUSH_RELAY_URL") {
        (url, "env")
    } else if let Some(url) = read_value(&home.join("relay.json"))["url"].as_str() {
        (url.to_owned(), "file")
    } else {
        (DEFAULT_RELAY.into(), "default")
    };
    (url.trim().trim_end_matches('/').to_owned(), source)
}

fn status(home: &Path, count: usize) -> Value {
    let (relay, relay_source) = relay_settings(home);
    let relay_on = usable_relay(&relay).is_some();
    let fcm = crate::push::fcm::status(home);
    let fcm_on = fcm["is_available"] == true;
    let web = crate::push::web::status(home);
    let web_on = web["is_available"] == true;
    let apns = crate::push::apns::status(home);
    let apns_on = apns["is_available"] == true;
    json!({"is_available":apns_on || relay_on || web_on || fcm_on,
        "provider":if apns_on && fcm_on {"apns+fcm"} else if fcm_on {"fcm"} else if relay_on && !apns_on {"relay"} else if web_on {"web"} else {"apns"},
        "environment":apns["environment"],"topic":apns["topic"],"missing":apns["missing"],"apns":apns,
        "fcm":fcm,"web_push":web,
        "relay":{"is_available":relay_on,"url":(!relay.is_empty()).then_some(relay.as_str()),
            "source":relay_source,"is_insecure":!relay.is_empty() && !relay_on},
        "devices":count})
}

impl Devices for NativeDevices {
    fn devices(&self) -> ApiFuture<'_, Vec<Device>> {
        let file = self.home.join("devices.json");
        Box::pin(async move {
            Ok(self
                .store
                .call(move |_| Ok(ordered(read_devices(&file))))
                .await?)
        })
    }
    fn register(&self, mut device: Device) -> ApiFuture<'_, Device> {
        let file = self.home.join("devices.json");
        Box::pin(async move {
            self.store
                .call(move |_| {
                    let mut rows = read_devices(&file);
                    if let Some(old) = rows.get(&device.id) {
                        device.registered_at = old.registered_at;
                        device.relay_url = device.relay_url.or_else(|| old.relay_url.clone());
                    }
                    rows.insert(device.id.clone(), device.clone());
                    if rows.len() > 200 {
                        rows = ordered(rows)
                            .into_iter()
                            .take(200)
                            .map(|d| (d.id.clone(), d))
                            .collect();
                    }
                    save(&file, &serde_json::to_value(rows)?)?;
                    Ok(device)
                })
                .await
                .map_err(ApiError::from)
        })
    }
    fn remove(&self, id: String) -> ApiFuture<'_, bool> {
        let file = self.home.join("devices.json");
        Box::pin(async move {
            self.store
                .call(move |_| {
                    let mut rows = read_devices(&file);
                    let removed = rows.remove(&id).is_some();
                    if removed {
                        save(&file, &serde_json::to_value(rows)?)?;
                    }
                    Ok(removed)
                })
                .await
                .map_err(ApiError::from)
        })
    }
    fn machine_order(&self, leading: String, incoming: Vec<String>) -> ApiFuture<'_, Vec<String>> {
        // The configuration host will bind the legacy machine tier.
        let file = self.home.join("machine-order.json");
        Box::pin(async move {
            self.store
                .call(move |_| {
                    let prior = read_value(&file);
                    let mut known = BTreeSet::from([leading.clone()]);
                    let mut order = vec![leading];
                    for id in prior
                        .as_array()
                        .into_iter()
                        .flatten()
                        .filter_map(Value::as_str)
                    {
                        if known.insert(id.into()) {
                            order.push(id.into());
                        }
                    }
                    order.extend(
                        incoming
                            .into_iter()
                            .filter(|i| known.insert(i.clone()))
                            .collect::<BTreeSet<_>>(),
                    );
                    save(&file, &json!(order))?;
                    Ok(order)
                })
                .await
                .map_err(ApiError::from)
        })
    }
    fn status(&self) -> ApiFuture<'_, Value> {
        let home = self.home.clone();
        Box::pin(async move {
            Ok(self
                .store
                .call(move |_| {
                    Ok(status(
                        &home,
                        read_devices(&home.join("devices.json")).len(),
                    ))
                })
                .await?)
        })
    }
    fn sender(&self) -> Option<&dyn PushSender> {
        self.sender.as_deref()
    }
}
