//! In-process View ownership for one runtime worker.

use super::{
    Command, Ending, Entry, EntryRef, Envelope, Exact, Opening, Owner, ViewRegistry, fields,
};
use super::{Delivery, Desk, Sent, Shown, ViewAnswer, invalid_patch, owner_event};
use crate::{ApiError, Gateway, ports::Clock};
use serde_json::Value;
use std::sync::{Arc, Weak};
use vis_contract::view::{AppSurfaces, Placement, SessionSurface, SettlementReason, ViewEvent};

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

    /// Close only inline Views of this worker. Persistent panels and input
    /// receipts have separate owners. The identity can already be revoked.
    pub async fn close_inline(&self, gateway: &Gateway, sid: &str) -> Result<(), ApiError> {
        let registry = gateway.views();
        let entries: Vec<_> = registry
            .entries
            .lock()
            .values()
            .filter(|entry| {
                entry.is_open() && entry.sid().as_deref() == Some(sid) && self.shows(entry)
            })
            .cloned()
            .collect();
        for entry in entries {
            if registry.current(&entry) {
                let ending = Ending::of(SettlementReason::Interrupted);
                registry.close(gateway, &entry, ending, false).await?;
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
    ) -> Result<(ViewAnswer, Option<WorkerListener>), ApiError> {
        if self.identity.strong_count() == 0 {
            return Err(ApiError::new(
                410,
                "view-not-found",
                "The View worker stopped.",
            ));
        }
        let sent: Envelope = fields(payload);
        let is_plain = sent.on_event.is_empty()
            && sent.hooks.is_absent()
            && (sent.validators.is_empty() || sent.validators.value().is_some_and(Vec::is_empty));
        let is_listener = match sent.is_worker_listener {
            Sent::Absent | Sent::Value(false) => false,
            Sent::Value(true) if self.can_listen => true,
            Sent::Value(true) | Sent::Null | Sent::Wrong => return Err(invalid()),
        };
        let verb = sent.op.value().cloned();
        let owner = Owner::Extension(owner.to_owned());
        if verb.as_deref() == Some("open") {
            let opening = Opening::read(sent.view).ok_or_else(invalid)?;
            let place = opening
                .placement
                .value()
                .and_then(|word| Placement::from_wire(word));
            if is_listener && !matches!(place, Some(Placement::Panel | Placement::Attachment)) {
                return Err(invalid());
            }
            if !is_plain {
                return Err(no_callbacks());
            }
            return self.open(gateway, sid, owner, opening, is_listener).await;
        }
        if is_listener {
            return Err(invalid());
        }
        if !is_plain {
            return Err(no_callbacks());
        }
        let id = sent.view_id.text().ok_or_else(invalid)?;
        let entry = self.find(gateway, sid, &owner, id).await?;
        let verb =
            verb.filter(|verb| matches!(verb.as_str(), "state" | "patch" | "close" | "archive"));
        let command = sent.command(&verb.ok_or_else(invalid)?)?;
        let command = command.ok_or_else(invalid)?;
        if let Command::Patch(patch) = &command
            && patch.validators.is_some()
        {
            return Err(invalid());
        }
        Ok((gateway.views().run(gateway, entry, command).await?, None))
    }

    async fn open(
        &self,
        gateway: &Gateway,
        sid: &str,
        owner: Owner,
        mut opening: Opening,
        is_listener: bool,
    ) -> Result<(ViewAnswer, Option<WorkerListener>), ApiError> {
        if !opening.is_for(Some(sid)) || opening.is_global() {
            return Err(invalid());
        }
        opening.validators = Sent::Absent;
        if opening.is_app() && opening.surfaces.is_absent() {
            opening.surfaces = Sent::Value(Exact(AppSurfaces {
                inline: Some(true),
                session: Some(SessionSurface::Sidebar),
            }));
        }
        let views = gateway.views();
        let opened = views.open_entry(gateway, Some(sid), owner, opening, Some(self), None);
        let shown = opened.await?;
        let listener = is_listener.then(|| WorkerListener::new(&shown, self));
        Ok((shown.answer.into(), listener))
    }

    /// The view `id` of this worker, or the global app of its extension.
    async fn find(
        &self,
        gateway: &Gateway,
        sid: &str,
        owner: &Owner,
        id: &str,
    ) -> Result<EntryRef, ApiError> {
        let views = gateway.views();
        let mut entry = views.load(gateway, Some(sid), id).await?;
        if entry.is_none() {
            let global = views.load(gateway, None, id).await?;
            entry = global.filter(|entry| entry.is_app() && entry.sid().is_none());
        }
        let entry = entry.filter(|entry| {
            let is_inline = entry.record.lock().view.placement == Some(Placement::Inline);
            entry.extension.is_none() && entry.is_owned(owner) && (!is_inline || self.shows(entry))
        });
        entry.ok_or_else(|| ApiError::new(404, "view-not-found", "No such view for this caller."))
    }

    /// True for an inline view that this worker opened.
    fn shows(&self, entry: &Entry) -> bool {
        let worker = entry.inline_worker.as_ref();
        worker.is_some_and(|worker| worker.ptr_eq(&self.identity))
    }
}

fn invalid() -> ApiError {
    invalid_patch("Use a View operation for this extension session.")
}

fn no_callbacks() -> ApiError {
    invalid_patch("Extension View callbacks are not available.")
}

/// One subscription to the exact View generation opened by this worker.
#[derive(Debug)]
pub struct WorkerListener {
    entry: Weak<Entry>,
    worker: Weak<()>,
    view_id: String,
    /// The event before the first one of this worker.
    pub start: u64,
}

impl WorkerListener {
    pub(super) fn new(shown: &Shown, worker: &WorkerViews) -> Self {
        Self {
            entry: Arc::downgrade(&shown.entry),
            worker: worker.identity.clone(),
            view_id: shown.entry.id.clone(),
            start: shown.events_cursor,
        }
    }

    /// Check again after taking the worker connection lock. Never rebind an old event.
    pub fn is_current(&self, registry: &ViewRegistry) -> bool {
        self.worker.strong_count() > 0
            && self.entry.upgrade().is_some_and(|entry| {
                registry.current(&entry) && entry.is_open() && !entry.is_stale()
            })
    }

    pub async fn next(&self, after: u64, clock: &dyn Clock) -> Option<(u64, Vec<ViewEvent>)> {
        let entry = self.entry.upgrade()?;
        let page = entry.page(after, 1_000, true, clock).await;
        let is_live = page.is_open == Some(true) && page.is_stale != Some(true);
        if self.worker.strong_count() == 0 || !is_live {
            return None;
        }
        Some((page.cursor, page.events))
    }

    /// The JSON of `event` for the callback of the worker. End the delivery after the callback
    /// returned without an error.
    pub fn deliver(&self, gw: &Gateway, event: &ViewEvent) -> (Value, Option<Delivery>) {
        let entry = self.entry.upgrade();
        let delivery = entry.and_then(|entry| entry.delivery(&Desk::of(gw), event));
        (owner_event(&self.view_id, event), delivery)
    }
}
