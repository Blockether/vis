//! Bind a live View to the extension worker that opened it.

use super::*;

pub trait ExtensionViewBinding: std::fmt::Debug + Send + Sync {
    fn is_active(&self) -> bool;
    fn has_callback(&self, target: &str) -> bool;
    fn event(&self, target: &str, event: Value);
}

/// The saved app may reconnect only through its reviewed owner and hook.
#[derive(Debug)]
pub struct ViewReload {
    pub session: Option<String>,
    pub extension: String,
    pub key: String,
    pub view_id: String,
    pub hook: String,
}

#[derive(Debug)]
pub(super) struct Generation {
    pub binding: Arc<dyn ExtensionViewBinding>,
    pub listener: Option<String>,
    pub reload: Option<String>,
}

pub(super) fn stale_owner() -> ApiError {
    ApiError::new(
        409,
        "view-owner-inactive",
        "The extension view owner is no longer active.",
    )
}

impl ViewRegistry {
    /// Whether a live entry uses the bound-callback protocol.
    pub fn has_extension_generation(&self, id: &str) -> bool {
        self.entries
            .lock()
            .get(id)
            .is_some_and(|entry| entry.extension.is_some())
    }
    /// Handle worker messages under a fixed owner, session and worker generation.
    pub async fn extension_live(
        &self,
        gw: &Gateway,
        sid: Option<&str>,
        extension: &str,
        binding: Arc<dyn ExtensionViewBinding>,
        envelope: Value,
    ) -> Result<Value, ApiError> {
        if !binding.is_active() {
            return Err(stale_owner());
        }
        let owner = Owner::Extension(extension.to_owned());
        let invalid = || invalid_patch("Use a View operation for this extension session.");
        let verb = envelope["op"].as_str().ok_or_else(invalid)?;
        if verb == "open" {
            let mut view = envelope["view"].clone();
            if view
                .get("session_id")
                .is_some_and(|id| id.as_str() != sid || sid.is_none())
                || (sid.is_some() && view["scope"] == "global")
            {
                return Err(invalid_patch(
                    "An extension can open views only in its own session.",
                ));
            }
            view.as_object_mut()
                .ok_or_else(invalid)?
                .remove("session_id");
            let listener = if envelope["on_event"].is_null() {
                None
            } else {
                Some(
                    nonblank(&envelope["on_event"])
                        .map(|name| format!("app_actions/{name}"))
                        .filter(|target| binding.has_callback(target))
                        .ok_or_else(|| {
                            invalid_patch("Use an app action ID declared by this extension.")
                        })?,
                )
            };
            if listener.is_none() && validators(&envelope)?.is_some_and(|ids| !ids.is_empty()) {
                return Err(invalid_patch(
                    "Use a declared on_event callback for a view with validators.",
                ));
            }
            let reload = if envelope["hooks"].is_null() {
                None
            } else {
                let expected = nonblank(&view["key"]).map(|key| format!("apps/{key}"));
                Some(
                    expected
                        .filter(|target| {
                            view["placement"] == "attachment"
                                && envelope["hooks"].as_object().is_some_and(|m| m.len() == 1)
                                && envelope["hooks"]["reload"] == target.as_str()
                                && binding.has_callback(target)
                        })
                        .ok_or_else(|| {
                            invalid_patch(
                                "The reload hook must be the app's declared open callback.",
                            )
                        })?,
                )
            };
            return self
                .open_generation(
                    gw,
                    sid,
                    owner,
                    view,
                    &envelope,
                    Some(Generation {
                        binding,
                        listener,
                        reload,
                    }),
                )
                .await;
        }
        if !envelope["on_event"].is_null() || !envelope["hooks"].is_null() {
            return Err(invalid());
        }
        let id = nonblank(&envelope["view_id"]).ok_or_else(invalid)?;
        let entry = self
            .load(gw, sid, id)
            .await?
            .filter(|entry| !entry.is_input() && entry.is_owned(&owner))
            .ok_or_else(|| {
                ApiError::new(
                    404,
                    "view-not-found",
                    "The extension does not own this view in the calling session.",
                )
            })?;
        if entry
            .extension
            .as_ref()
            .is_none_or(|generation| !Arc::ptr_eq(&generation.binding, &binding))
        {
            return Err(stale_owner());
        }
        match verb {
            "state" => Ok(entry.state()),
            "patch" => {
                let mut patch = if let Some(nodes) = envelope.get("nodes") {
                    json!({"nodes":nodes})
                } else {
                    envelope["patch"].clone()
                };
                if let Some(value) = envelope.get("validators").filter(|_| patch.is_object()) {
                    patch["validators"] = value.clone();
                }
                self.patch(gw, &entry, patch).await
            }
            "close" => self.close(gw, &entry, &envelope["ending"], false).await,
            "archive" => self.archive(gw, &entry).await,
            "validated" => self.validate(gw, &entry, &envelope),
            "submission" => self.submission(gw, &entry, &envelope).await,
            "reply" => self.reply(gw, &entry, &envelope).await,
            "watch" => self.watch(
                gw,
                entry,
                envelope["after"].as_u64().unwrap_or_default(),
                envelope["after_seq"].as_u64().unwrap_or_default(),
            ),
            "watch_result" | "unwatch" => {
                let ms = envelope["timeout_ms"]
                    .as_u64()
                    .unwrap_or_default()
                    .min(30_000);
                let watch_id = nonblank(&envelope["watch_id"]).ok_or_else(invalid)?;
                Ok(self
                    .watch_result(gw, &entry, watch_id, ms, verb == "unwatch")
                    .await)
            }
            _ => Err(invalid()),
        }
    }

    /// A session with a live callback owner is not idle.
    pub fn owns_open_extension_view(&self, sid: &str) -> bool {
        self.entries.lock().values().any(|entry| {
            entry.is_open()
                && entry.record.lock().view["session_id"] == sid
                && entry
                    .extension
                    .as_ref()
                    .is_some_and(|generation| generation.binding.is_active())
        })
    }

    /// Close live Views and disconnect apps of retired extension workers.
    pub async fn retire_extension_views(&self, gw: &Gateway, session: Option<&str>) {
        let entries = self
            .entries
            .lock()
            .values()
            .filter(|entry| {
                session.is_none_or(|sid| entry.sid().as_deref() == Some(sid))
                    && entry.is_open()
                    && entry
                        .extension
                        .as_ref()
                        .is_some_and(|generation| !generation.binding.is_active())
                    && entry.record.lock().view["is_stale"] != true
            })
            .cloned()
            .collect::<Vec<_>>();
        for entry in entries {
            if !self.current(&entry) {
                continue;
            }
            if entry.is_app() {
                entry.record.lock().view["is_stale"] = json!(true);
                entry.feed.clear_validations(u64::MAX);
                self.notify_watches(&entry);
                let _ = publish_opened(gw, &entry, entry.picture()).await;
            } else {
                let _ = self
                    .close(
                        gw,
                        &entry,
                        &json!({"summary":"The extension unloaded."}),
                        false,
                    )
                    .await;
            }
        }
    }

    pub(super) async fn reconnect_extension(
        &self,
        gw: &Gateway,
        entry: &Entry,
    ) -> Result<bool, ApiError> {
        if !entry.is_stale() {
            return Ok(true);
        }
        let (session, view_id) = (entry.sid(), entry.id().to_owned());
        let call = {
            let row = entry.record.lock();
            let (Owner::Extension(extension), Some(hook), Some(key)) =
                (&row.owner, &row.reload, nonblank(&row.view["key"]))
            else {
                return Ok(false);
            };
            ViewReload {
                session,
                extension: extension.clone(),
                key: key.into(),
                view_id,
                hook: hook.clone(),
            }
        };
        if !gw.services().views.reconnect(call).await? {
            return Ok(false);
        }
        Ok(self
            .get(entry.sid().as_deref(), entry.id())
            .is_some_and(|active| active.is_open() && !active.is_stale()))
    }
}
