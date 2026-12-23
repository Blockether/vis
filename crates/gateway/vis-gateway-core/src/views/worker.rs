//! In-process View ownership for one runtime worker.

use super::{Entry, EntryRef, ViewRegistry};
use crate::{ApiError, Gateway, ports::Clock};
use serde_json::{Value, json};
use std::sync::{Arc, Weak};

/// The host retains this identity while the worker is active. It is not a wire value.
#[derive(Debug)]
pub struct WorkerViews {
    pub(super) identity: Weak<()>,
    can_listen: bool,
}

impl WorkerViews {
    pub fn new(identity: &Arc<()>, can_listen: bool) -> Self {
        Self {
            identity: Arc::downgrade(identity),
            can_listen,
        }
    }

    pub(super) fn can_listen(&self) -> bool {
        self.can_listen
    }

    /// Close only inline Views of this worker. Persistent panels and input
    /// receipts have separate owners. The identity can already be revoked.
    pub async fn close_inline(&self, gateway: &Gateway, sid: &str) -> Result<(), ApiError> {
        let registry = gateway.views();
        let entries: Vec<_> = registry
            .entries
            .lock()
            .values()
            .filter(|entry| {
                entry.is_open()
                    && entry.sid().as_deref() == Some(sid)
                    && entry
                        .inline_worker
                        .lock()
                        .as_ref()
                        .is_some_and(|identity| identity.ptr_eq(&self.identity))
            })
            .cloned()
            .collect();
        let ending = json!({"reason":"interrupted"});
        for entry in entries {
            if registry.current(&entry) {
                registry.close(gateway, &entry, &ending, false).await?;
            }
        }
        Ok(())
    }

    pub async fn live(
        &self,
        gateway: &Gateway,
        sid: &str,
        owner: &str,
        payload: Value,
    ) -> Result<(Value, Option<WorkerListener>), ApiError> {
        if self.identity.strong_count() == 0 {
            return Err(ApiError::new(
                410,
                "view-not-found",
                "The View worker stopped.",
            ));
        }
        gateway
            .views()
            .extension_live_for(gateway, sid, owner, payload, Some(self))
            .await
    }
}

/// One subscription to the exact View generation opened by this worker.
#[derive(Debug)]
pub struct WorkerListener {
    entry: Weak<Entry>,
    worker: Weak<()>,
}

impl WorkerListener {
    pub(super) fn new(entry: &EntryRef, worker: &WorkerViews) -> Self {
        Self {
            entry: Arc::downgrade(entry),
            worker: worker.identity.clone(),
        }
    }

    /// Check again after taking the worker connection lock. Never rebind an old event.
    pub fn is_current(&self, registry: &ViewRegistry) -> bool {
        self.worker.strong_count() > 0
            && self.entry.upgrade().is_some_and(|entry| {
                registry.current(&entry) && entry.is_open() && !entry.is_stale()
            })
    }

    pub async fn next(&self, after: u64, clock: &dyn Clock) -> Option<(u64, Vec<Value>)> {
        let entry = self.entry.upgrade()?;
        let page = entry.page(after, 1_000, true, clock).await;
        if self.worker.strong_count() == 0 || page["is_open"] != true || page["is_stale"] == true {
            return None;
        }
        let cursor = page["cursor"].as_u64().unwrap_or(after);
        let mut events = match page {
            Value::Object(mut page) => page.shift_remove("events")?,
            _ => return None,
        };
        let id = json!(entry.id());
        for event in events.as_array_mut()? {
            event["view_id"] = id.clone();
        }
        let Value::Array(events) = events else {
            return None;
        };
        Some((cursor, events))
    }
}
