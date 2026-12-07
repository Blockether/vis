//! Keep the machine order without enabling push in the browser.
use crate::sqlite::{SqliteStore, statement};
use serde_json::{Value, json};
use vis_core::{
    ApiError,
    devices::{Device, Devices, unavailable},
    services::ApiFuture,
    store::StoreError,
};

pub(crate) struct MachineOrder(pub SqliteStore);

impl Devices for MachineOrder {
    fn devices(&self) -> ApiFuture<'_, Vec<Device>> {
        Box::pin(async { Ok(Vec::new()) })
    }

    fn register(&self, _: Device) -> ApiFuture<'_, Device> {
        Box::pin(async {
            Err(ApiError::new(
                503,
                "push-unavailable",
                "push is not configured on this gateway",
            ))
        })
    }

    fn remove(&self, _: String) -> ApiFuture<'_, bool> {
        Box::pin(async { Ok(false) })
    }

    fn status(&self) -> ApiFuture<'_, Value> {
        Box::pin(async { Ok(unavailable()) })
    }

    fn machine_order(&self, leading: String, incoming: Vec<String>) -> ApiFuture<'_, Vec<String>> {
        Box::pin(async move {
            let rows = self.0.sidecar(&[
                statement("INSERT OR IGNORE INTO machine_order VALUES(?1)", json!([leading])),
                statement("INSERT OR IGNORE INTO machine_order SELECT DISTINCT value FROM json_each(?1) ORDER BY value",
                    json!([json!(incoming).to_string()])),
                statement("SELECT id FROM machine_order ORDER BY id<>?1,rowid", json!([leading])),
            ]).await?;
            rows[2]
                .as_array()
                .ok_or(StoreError::Failed)?
                .iter()
                .map(|r| {
                    r["id"]
                        .as_str()
                        .map(str::to_owned)
                        .ok_or_else(|| StoreError::Failed.into())
                })
                .collect()
        })
    }
}
