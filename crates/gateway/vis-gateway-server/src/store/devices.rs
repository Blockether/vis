//! The gateway owns devices.json. The Companion relay keeps no device registry.
use super::{NativeStore, db};
use crate::{discovery::write_atomic, push::DEFAULT_RELAY};
use serde::{Deserialize, Serialize, de::DeserializeOwned};
use serde_json::Value;
use std::{
    collections::{BTreeMap, BTreeSet},
    fs,
    path::{Path, PathBuf},
    sync::Arc,
};
use vis_contract::{
    env::Var,
    push::{PushProvider, PushSource, PushStatus, RelayStatus},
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

/// The document at `p`. A file that is missing or damaged has nothing.
fn read<T: Default + DeserializeOwned>(p: &Path) -> T {
    fs::read(p)
        .ok()
        .and_then(|b| serde_json::from_slice(&b).ok())
        .unwrap_or_default()
}

/// The devices that can be read. A damaged row does not hide the others.
fn read_devices(p: &Path) -> BTreeMap<String, Device> {
    let rows: BTreeMap<String, Value> = read(p);
    rows.into_iter()
        .filter_map(|(id, row)| {
            let mut device: Device = serde_json::from_value(row).ok()?;
            device.id.clone_from(&id);
            Some((id, device))
        })
        .collect()
}

fn save(p: &Path, document: &impl Serialize) -> db::Result<()> {
    if let Some(dir) = p.parent() {
        fs::create_dir_all(dir)?;
    }
    write_atomic(p, &vis_codec::json::to_vec(document)?)?;
    Ok(())
}

fn ordered(rows: BTreeMap<String, Device>) -> Vec<Device> {
    let mut list = rows.into_values().collect::<Vec<_>>();
    list.sort_by_key(|d| std::cmp::Reverse(d.last_seen));
    list
}

#[derive(Default, Deserialize)]
struct RelayFile {
    url: Option<String>,
}

pub(crate) fn relay_settings(home: &Path) -> (String, PushSource) {
    let (url, source) = if let Some(url) = Var::PushRelayUrl.text() {
        (url, PushSource::Env)
    } else if let Some(url) = read::<RelayFile>(&home.join("relay.json")).url {
        (url, PushSource::File)
    } else {
        (DEFAULT_RELAY.into(), PushSource::Default)
    };
    (url.trim().trim_end_matches('/').to_owned(), source)
}

fn status(home: &Path, count: usize) -> PushStatus {
    let (url, source) = relay_settings(home);
    let is_usable = usable_relay(&url).is_some();
    let relay = RelayStatus {
        is_available: is_usable,
        is_insecure: !url.is_empty() && !is_usable,
        url: (!url.is_empty()).then_some(url),
        source,
    };
    let fcm = crate::push::fcm::status(home);
    let web_push = crate::push::web::status(home);
    let apns = crate::push::apns::status(home);
    let provider = if apns.is_available && fcm.is_available {
        PushProvider::ApnsFcm
    } else if fcm.is_available {
        PushProvider::Fcm
    } else if relay.is_available && !apns.is_available {
        PushProvider::Relay
    } else if web_push.is_available {
        PushProvider::Web
    } else {
        PushProvider::Apns
    };
    PushStatus {
        is_available: apns.is_available
            || relay.is_available
            || web_push.is_available
            || fcm.is_available,
        provider,
        environment: apns.environment,
        topic: apns.topic.clone(),
        missing: apns.missing.clone(),
        apns,
        fcm,
        web_push,
        relay,
        devices: count as u64,
    }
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
                    save(&file, &rows)?;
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
                        save(&file, &rows)?;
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
                    let prior: Vec<Value> = read(&file);
                    let mut known = BTreeSet::from([leading.clone()]);
                    let mut order = vec![leading];
                    for id in prior.iter().filter_map(Value::as_str) {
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
                    save(&file, &order)?;
                    Ok(order)
                })
                .await
                .map_err(ApiError::from)
        })
    }
    fn status(&self) -> ApiFuture<'_, PushStatus> {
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
