//! Bind a live View to the extension worker that opened it.

use super::*;

pub trait ExtensionViewBinding: std::fmt::Debug + Send + Sync {
    fn is_active(&self) -> bool;
    fn has_callback(&self, target: &str) -> bool;
    /// Call `target` with `event`. End `delivery` after the callback returned without an error.
    fn event(&self, target: &str, event: Value, delivery: Option<Delivery>);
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

/// The view that a worker opens, and the callbacks that Vis calls for it.
fn generation(
    sid: Option<&str>,
    binding: Arc<dyn ExtensionViewBinding>,
    envelope: Envelope,
) -> Result<(Opening, Generation), ApiError> {
    let invalid = || invalid_patch("Use a View operation for this extension session.");
    let mut opening = Opening::read(envelope.view).ok_or_else(invalid)?;
    if !opening.is_for(sid) || sid.is_some() && opening.is_global() {
        return Err(invalid_patch(
            "An extension can open views only in its own session.",
        ));
    }
    let mut listener = None;
    if !envelope.on_event.is_empty() {
        let action = envelope.on_event.text();
        let target = action.map(|name| format!("app_actions/{name}"));
        listener = target.filter(|target| binding.has_callback(target));
        if listener.is_none() {
            return Err(invalid_patch(
                "Use an app action ID declared by this extension.",
            ));
        }
    }
    let validators = ops::validators(envelope.validators)?.unwrap_or_default();
    if listener.is_none() && !validators.is_empty() {
        return Err(invalid_patch(
            "Use a declared on_event callback for a view with validators.",
        ));
    }
    opening.validators = Sent::Value(validators);
    let mut reload = None;
    if !envelope.hooks.is_empty() {
        let hooks = envelope.hooks.value().filter(|_| opening.is_app());
        let target = opening.key.text().map(|key| format!("apps/{key}"));
        reload = target.filter(|target| {
            hooks.is_some_and(|Exact(hooks)| hooks.reload == *target)
                && binding.has_callback(target)
        });
        if reload.is_none() {
            return Err(invalid_patch(
                "The reload hook must be the app's declared open callback.",
            ));
        }
    }
    let generation = Generation {
        binding,
        listener,
        reload,
    };
    Ok((opening, generation))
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
    ) -> Result<ViewAnswer, ApiError> {
        if !binding.is_active() {
            return Err(stale_owner());
        }
        let owner = Owner::Extension(extension.to_owned());
        let invalid = || invalid_patch("Use a View operation for this extension session.");
        let envelope: Envelope = fields(envelope);
        let verb = envelope.op.value().cloned().ok_or_else(invalid)?;
        if verb == "open" {
            let (opening, generation) = generation(sid, binding, envelope)?;
            let opened = self.open_entry(gw, sid, owner, opening, None, Some(generation));
            return Ok(opened.await?.answer.into());
        }
        if !envelope.on_event.is_empty() || !envelope.hooks.is_empty() {
            return Err(invalid());
        }
        let id = envelope.view_id.text().ok_or_else(invalid)?;
        let entry = self
            .load(gw, sid, id)
            .await?
            .filter(|entry| entry.is_owned(&owner))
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
        let command = match verb.as_str() {
            "watch" => Some(Command::Watch(ViewWatch {
                after: envelope.after.into_value().unwrap_or_default(),
                after_seq: envelope.after_seq.into_value().unwrap_or_default(),
            })),
            "watch_result" | "unwatch" => {
                let wait_ms = envelope.timeout_ms.value().copied().unwrap_or_default();
                Some(Command::WatchResult {
                    id: envelope.watch_id.text().ok_or_else(invalid)?.to_owned(),
                    wait_ms: wait_ms.min(30_000),
                    is_cancelled: verb == "unwatch",
                })
            }
            _ => envelope.command(&verb)?,
        };
        self.run(gw, entry, command.ok_or_else(invalid)?).await
    }

    /// A session with a live callback owner is not idle.
    pub fn owns_open_extension_view(&self, sid: &str) -> bool {
        self.entries.lock().values().any(|entry| {
            entry.is_open()
                && entry.sid().as_deref() == Some(sid)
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
                    && entry.record.lock().view.is_stale != Some(true)
            })
            .cloned()
            .collect::<Vec<_>>();
        for entry in entries {
            if !self.current(&entry) {
                continue;
            }
            if entry.is_app() {
                Arc::make_mut(&mut entry.record.lock().view).is_stale = Some(true);
                entry.feed.clear_validations(u64::MAX);
                self.notify_watches(&entry);
                let _ = publish_opened(gw, &entry, entry.picture()).await;
            } else {
                let ending = Ending::completed("The extension unloaded.");
                let _ = self.close(gw, &entry, ending, false).await;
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
            let key = row.view.key.as_deref().and_then(nonblank);
            let (Owner::Extension(extension), Some(hook), Some(key)) =
                (&row.owner, &row.reload, key)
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
