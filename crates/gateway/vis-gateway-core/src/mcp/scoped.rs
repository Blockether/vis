//! Session definitions use the same SQLite rows as scoped settings.

use super::{Definition, canonical_name};
use crate::{
    ApiError,
    store::{SettingChanges, SettingOwner, Settings, Store, StoreError},
};
use serde_json::json;
use vis_contract::config::McpServer;

const PREFIX: &str = "config:mcp/servers:";

pub(super) fn applies(owner: &SettingOwner) -> bool {
    matches!(owner, SettingOwner::Session(_))
}

#[derive(Default)]
pub(super) struct Snapshot {
    pub definitions: Vec<Definition>,
    pub availability: Vec<(String, bool)>,
}

pub(super) async fn read(store: &dyn Store, owner: &SettingOwner) -> Result<Snapshot, ApiError> {
    let mut snapshot = Snapshot::default();
    for (key, value) in store.settings_read(owner.clone()).await? {
        if let Some(name) = key.strip_prefix(PREFIX) {
            let spec = McpServer::read(&value).ok();
            snapshot.definitions.extend(spec.map(|spec| Definition {
                name: name.into(),
                spec,
                managed: true,
            }));
        } else if key.starts_with("mcp_")
            && let Some(enabled) = value.as_bool()
        {
            snapshot.availability.push((key, enabled));
        }
    }
    Ok(snapshot)
}

pub(super) async fn write(
    store: &dyn Store,
    owner: &SettingOwner,
    name: &str,
    spec: Option<McpServer>,
) -> Result<(), ApiError> {
    let spec = spec.map(|spec| json!(spec));
    let key = format!("{PREFIX}{name}");
    save(store, owner, |before| {
        let mut changes = before
            .keys()
            .filter(|k| {
                **k != key
                    && k.strip_prefix(PREFIX).and_then(canonical_name).as_deref() == Some(name)
            })
            .map(|k| (k.clone(), None))
            .collect::<SettingChanges>();
        changes.insert(key.clone(), spec.clone());
        changes
    })
    .await
}

pub(super) async fn save(
    store: &dyn Store,
    owner: &SettingOwner,
    changes: impl Fn(&Settings) -> SettingChanges,
) -> Result<(), ApiError> {
    for _ in 0..4 {
        let before = store.settings_read(owner.clone()).await?;
        let changes = changes(&before);
        match store.settings_write(owner.clone(), before, changes).await {
            Ok(_) => return Ok(()),
            Err(StoreError::Conflict) => {}
            Err(error) => return Err(error.into()),
        }
    }
    Err(super::fault(
        409,
        "mcp/stale-config",
        "MCP configuration changed during the write",
    ))
}
