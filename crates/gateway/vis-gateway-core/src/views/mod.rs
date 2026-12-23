//! Session Views and global Apps. The host supplies storage and guest calls.

#[cfg(test)]
mod cost_tests;
mod extension;
mod faults;
mod logic;
mod materialize;
mod operator;
mod session_guest;
mod surfaces;
mod table;
mod worker;
mod worker_input;
pub use worker::{WorkerListener, WorkerViews};
pub use worker_input::{InputDelivery, WorkerReceipt};

pub use extension::{ExtensionViewBinding, ViewReload};

pub(crate) use materialize::{
    invalid, invalid_patch, invalid_view, log_page_size, matches as matches_view, nonblank, term,
};

use crate::{
    ApiError, Gateway,
    events::ViewReader,
    ports::Clock,
    services::{ApiFuture, Events},
};
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};
use std::{
    collections::{BTreeMap, VecDeque},
    future::poll_fn,
    sync::{
        Arc, Weak,
        atomic::{AtomicBool, AtomicU64, Ordering},
    },
    task::{Poll, Waker},
};
use vis_codec::lock::Lock;
use vis_events::{Fields, Kind};

const EVENT_LIMIT: usize = 256;
const WATCH_LEASE_MS: u64 = 120_000;
const SECRET_LIMIT: usize = 128;
const SECRET_PREFIX: &str = "vis-secret:";

#[derive(Default)]
struct SecretVault(VecDeque<(String, String)>);

impl std::fmt::Debug for SecretVault {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.debug_struct("SecretVault").finish_non_exhaustive()
    }
}

/// The producer identity is not part of the public View picture.
#[derive(Clone, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum Owner {
    #[default]
    Unowned,
    Lease(String),
    AppDoor(String),
    Extension(String),
    Guest,
    SessionGuest(String),
}

impl Owner {
    fn name(&self) -> Option<String> {
        match self {
            Self::Unowned | Self::Guest | Self::SessionGuest(_) => None,
            Self::Lease(id) => Some(format!("sdk-lease/{id}")),
            Self::AppDoor(name) => Some(format!("sdk/{name}")),
            Self::Extension(name) => Some(name.clone()),
        }
    }
}

/// A durable row supplied by the Store port. Input receipts are never stored here.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct ViewRecord {
    pub owner: Owner,
    pub view: Value,
    pub result: Option<Value>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub reload: Option<String>,
    #[serde(default)]
    pub logs: BTreeMap<String, Vec<(String, Value)>>,
}

/// A user action directed to the approved guest which owns this View.
#[derive(Clone, Debug)]
pub struct ViewGuestAction {
    pub owner: Owner,
    pub session: Option<String>,
    pub view_id: String,
    pub action: Value,
}

#[derive(Clone, Debug, serde::Serialize)]
pub struct AppLauncher {
    pub extension: String,
    pub key: String,
    pub title: String,
    pub icon: Option<String>,
}

/// Tools join supplies this port. `None` means no guest action is bound.
pub trait ViewHost: Send + Sync {
    fn launchers<'a>(
        &'a self,
        _session: &'a crate::store::SessionFacts,
        _role: &'a str,
    ) -> ApiFuture<'a, Vec<AppLauncher>> {
        Box::pin(async { Ok(Vec::new()) })
    }

    fn reconnect(&self, _call: ViewReload) -> ApiFuture<'_, bool> {
        Box::pin(async { Ok(false) })
    }

    fn action(&self, _call: ViewGuestAction) -> ApiFuture<'_, Option<Value>> {
        Box::pin(async { Ok(None) })
    }
}

pub(crate) struct Offline;
impl ViewHost for Offline {}

#[derive(Debug, Default)]
struct Signal {
    serial: AtomicU64,
    waiters: Lock<Vec<Weak<Lock<Option<Waker>>>>>,
}

impl Signal {
    fn notify(&self) {
        self.serial.fetch_add(1, Ordering::SeqCst);
        let pending = self.waiters.take();
        for w in pending {
            if let Some(slot) = w.upgrade()
                && let Some(waker) = slot.lock().take()
            {
                waker.wake();
            }
        }
    }

    async fn wait(&self, serial: u64, clock: &dyn Clock, ms: u64) {
        let slot = Arc::new(Lock::new(None::<Waker>));
        self.waiters.lock().retain(|slot| slot.strong_count() != 0);
        self.waiters.lock().push(Arc::downgrade(&slot));
        let mut sleep = clock.sleep(ms);
        poll_fn(|cx| {
            if self.serial.load(Ordering::SeqCst) != serial || sleep.as_mut().poll(cx).is_ready() {
                return Poll::Ready(());
            }
            *slot.lock() = Some(cx.waker().clone());
            Poll::Pending
        })
        .await;
    }
}

#[derive(Debug)]
pub(crate) struct Entry {
    record: Lock<ViewRecord>,
    signal: Signal,
    events: Lock<VecDeque<Value>>,
    cursor: AtomicU64,
    public_cursor: AtomicU64,
    deltas: Lock<VecDeque<Value>>,
    validators: Lock<Vec<String>>,
    validation: Lock<BTreeMap<String, operator::Validation>>,
    is_input: bool,
    owner_gone: AtomicBool,
    inline_worker: Lock<Option<Weak<()>>>,
    worker_input: Option<worker_input::Input>,
    extension: Option<extension::Generation>,
}

pub(crate) type EntryRef = Arc<Entry>;

impl Entry {
    fn new(record: ViewRecord, is_input: bool) -> Self {
        Self {
            record: Lock::new(record),
            signal: Signal::default(),
            events: Lock::default(),
            cursor: AtomicU64::new(0),
            public_cursor: AtomicU64::new(0),
            deltas: Lock::default(),
            validators: Lock::default(),
            validation: Lock::default(),
            is_input,
            owner_gone: AtomicBool::new(false),
            inline_worker: Lock::default(),
            worker_input: None,
            extension: None,
        }
    }

    pub(crate) fn is_owned(&self, owner: &Owner) -> bool {
        self.record.lock().owner == *owner
    }
    fn is_extension_owned(&self) -> bool {
        matches!(self.record.lock().owner, Owner::Extension(_))
    }
    pub(crate) fn is_app(&self) -> bool {
        self.record.lock().view["placement"] == "attachment"
    }
    pub(crate) fn is_input(&self) -> bool {
        self.is_input
    }
    pub(crate) fn is_open(&self) -> bool {
        self.record.lock().result.is_none()
    }
    pub(crate) fn picture(&self) -> Value {
        let (mut view, is_reloadable) = {
            let row = self.record.lock();
            (row.view.clone(), row.reload.is_some())
        };
        if self.is_open() && self.is_extension_owned() && self.is_stale() {
            view["is_stale"] = json!(true);
            if is_reloadable && self.is_app() {
                view["is_reconnectable"] = json!(true);
            }
        }
        view
    }
    fn id(&self) -> String {
        // The open path gives each stored View a string id.
        self.record.lock().view["id"]
            .as_str()
            .unwrap_or_default()
            .to_owned()
    }
    fn sid(&self) -> Option<String> {
        self.record.lock().view["session_id"]
            .as_str()
            .map(str::to_owned)
    }
    fn sequence(&self) -> u64 {
        self.record.lock().view["seq"].as_u64().unwrap_or_default()
    }
    fn result(&self) -> Option<Value> {
        self.record.lock().result.clone()
    }
    fn is_stale(&self) -> bool {
        self.owner_gone.load(Ordering::SeqCst)
            || self
                .extension
                .as_ref()
                .is_some_and(|generation| !generation.binding.is_active())
            || self.record.lock().view["is_stale"] == true
    }

    fn clear_validations(&self) {
        if !self.validation.lock().is_empty() {
            self.validation.lock().clear();
            self.events
                .lock()
                .retain(|event| event["type"] != "validate");
        }
        self.signal.notify();
    }

    pub(crate) fn answer(&self, since: Option<u64>) -> Value {
        let view = self.picture();
        if let Some(since) = since {
            let deltas = self.deltas.lock();
            if let Some(last) = deltas.back() {
                if last["patch"]["seq"].as_u64() == Some(since)
                    && view["seq"].as_u64() == Some(since)
                {
                    return json!({"patches":[]});
                }
                if let Some(start) = deltas
                    .iter()
                    .position(|v| v["first_seq"].as_u64() == since.checked_add(1))
                {
                    let patches: Vec<_> = deltas.iter().skip(start).collect();
                    if text_chars(&json!(patches)) < text_chars(&view) {
                        return json!({"patches":patches});
                    }
                }
            }
        }
        json!({"view":view})
    }

    fn event(&self, typ: &str, body: Value, now: u64) {
        let seq = self.cursor.load(Ordering::SeqCst).saturating_add(1);
        self.cursor.store(seq, Ordering::SeqCst);
        if typ != "validate" {
            self.public_cursor.store(seq, Ordering::SeqCst);
        }
        let mut fields = body.as_object().cloned().unwrap_or_default();
        fields.insert("type".into(), json!(typ));
        fields.insert("seq".into(), json!(seq));
        fields.insert("at".into(), json!(now));
        let mut events = self.events.lock();
        if events.len() == EVENT_LIMIT {
            events.pop_front();
        }
        let event = Value::Object(fields);
        if let Some(generation) = &self.extension
            && let Some(target) = &generation.listener
            && generation.binding.is_active()
        {
            let mut payload = event.clone();
            payload["view_id"] = json!(self.id());
            generation.binding.event(target, payload);
        }
        events.push_back(event);
        drop(events);
        self.signal.notify();
    }

    async fn page(&self, after: u64, ms: u64, public: bool, clock: &dyn Clock) -> Value {
        let deadline = clock.monotonic_ms().saturating_add(ms);
        loop {
            let serial = self.signal.serial.load(Ordering::SeqCst);
            if self.owner_gone.load(Ordering::SeqCst) {
                return json!({"events":[],"cursor":after,"is_open":false});
            }
            if let Some(result) = self.result() {
                return json!({"events":[],"cursor":after,"is_open":false,"result":result});
            }
            if self.is_stale() {
                return json!({"events":[],"cursor":0,"is_open":true,"is_stale":true});
            }
            let events = self
                .events
                .lock()
                .iter()
                .filter(|v| {
                    v["seq"].as_u64().unwrap_or_default() > after
                        && (!public || v["type"] != "validate")
                })
                .cloned()
                .collect::<Vec<_>>();
            let left = deadline.saturating_sub(clock.monotonic_ms());
            if !events.is_empty() || left == 0 {
                let cursor = if public {
                    self.public_cursor.load(Ordering::SeqCst)
                } else {
                    self.cursor.load(Ordering::SeqCst)
                };
                return json!({"events":events,"cursor":cursor,"is_open":true,"seq":self.sequence()});
            }
            self.signal.wait(serial, clock, left).await;
        }
    }

    pub(crate) fn state(&self) -> Value {
        let id = self.id();
        if let Some(result) = self.result() {
            let mut answer = json!({"view_id":id,"is_open":false,"result":result});
            if self.is_app() {
                answer["view"] = self.picture();
            }
            answer
        } else {
            json!({"view_id":id,"is_open":true,"view":self.picture()})
        }
    }
}

fn text_chars(v: &Value) -> usize {
    match v {
        Value::String(s) => s.encode_utf16().count(),
        Value::Object(m) => m.values().map(text_chars).sum(),
        Value::Array(a) => a.iter().map(text_chars).sum(),
        _ => 0,
    }
}

struct Reader(Arc<Entry>, Arc<dyn Clock>);

impl ViewReader for Reader {
    fn read(&self, after: u64, timeout_ms: u64, public_only: bool) -> ApiFuture<'_, Value> {
        Box::pin(async move { Ok(self.0.page(after, timeout_ms, public_only, &*self.1).await) })
    }
}

#[derive(Debug)]
struct Watch {
    entry: EntryRef,
    after: u64,
    after_seq: u64,
    expires: u64,
    ready: Option<Value>,
}

#[derive(Debug, Default)]
pub struct ViewRegistry {
    entries: Lock<BTreeMap<String, EntryRef>>,
    watches: Lock<BTreeMap<String, Watch>>,
    secrets: Lock<SecretVault>,
    app_settings: Lock<Vec<vis_config::SettingSpec>>,
}

impl ViewRegistry {
    /// The settings of the session apps that a reader saw, in first-seen order.
    pub(crate) fn app_settings(&self) -> Vec<vis_config::SettingSpec> {
        self.app_settings.lock().clone()
    }

    /// `views` as a reader gets them. A session app gains its effective `surfaces`
    /// and, when it has a key, its `settings_key`; its own settings exist from then
    /// on. A global app and any other view pass through.
    pub(crate) async fn shown(&self, gw: &Gateway, mut views: Vec<Value>) -> Vec<Value> {
        let mut specs = Vec::new();
        for view in views.iter().filter(|v| surfaces::applies(v)) {
            if let Some(key) = surfaces::settings_key(view) {
                specs.extend(surfaces::specs(&key, view));
            }
        }
        self.register_app_settings(&specs);
        // An unreadable configuration leaves the declared surfaces.
        let values = crate::routes::settings::global_values(gw, &specs)
            .await
            .unwrap_or_default();
        for view in views.iter_mut().filter(|v| surfaces::applies(v)) {
            surfaces::decorate(view, &values);
        }
        views
    }

    /// Registering again replaces the label and the default; a stored value stays.
    fn register_app_settings(&self, specs: &[vis_config::SettingSpec]) {
        let mut known = self.app_settings.lock();
        for spec in specs {
            match known.iter_mut().find(|row| row.id == spec.id) {
                Some(row) => *row = spec.clone(),
                None => known.push(spec.clone()),
            }
        }
    }

    /// One view as a reader gets it. See [`Self::shown`].
    pub(crate) async fn shown_one(&self, gw: &Gateway, view: Value) -> Value {
        self.shown(gw, vec![view]).await.pop().unwrap_or_default()
    }

    fn stash_secrets(&self, values: Vec<(String, String)>) {
        let mut vault = self.secrets.lock();
        vault.0.extend(values);
        while vault.0.len() > SECRET_LIMIT {
            vault.0.pop_front();
        }
    }

    pub(crate) fn reveal_secret(&self, handle: &str) -> Option<String> {
        self.secrets
            .lock()
            .0
            .iter()
            .find(|(key, _)| key == handle)
            .map(|(_, value)| value.clone())
    }

    pub(crate) fn forget_secret(&self, handle: &str) -> bool {
        let mut vault = self.secrets.lock();
        let index = vault.0.iter().position(|(key, _)| key == handle);
        index.and_then(|index| vault.0.remove(index)).is_some()
    }

    fn current(&self, entry: &Entry) -> bool {
        self.entries
            .lock()
            .get(&entry.id())
            .is_some_and(|live| std::ptr::eq(live.as_ref(), entry))
    }

    fn get(&self, sid: Option<&str>, id: &str) -> Option<EntryRef> {
        self.entries
            .lock()
            .get(id)
            .filter(|e| e.sid().as_deref() == sid)
            .cloned()
    }

    pub fn is_app(&self, sid: Option<&str>, id: &str) -> bool {
        self.get(sid, id).is_some_and(|e| e.is_app())
    }

    pub(crate) fn reader(&self, entry: EntryRef, clock: Arc<dyn Clock>) -> Arc<dyn ViewReader> {
        Arc::new(Reader(entry, clock))
    }

    fn restore(&self, mut row: ViewRecord) -> Option<EntryRef> {
        let id = row.view["id"].as_str()?.to_owned();
        // A view file can be corrupt. Load only a picture that publish could make.
        if !materialize::stored_ok(&row.view) {
            return None;
        }
        if row.result.is_none() {
            row.view["is_stale"] = json!(true);
        }
        let mut entries = self.entries.lock();
        Some(
            entries
                .entry(id)
                .or_insert_with(|| Arc::new(Entry::new(row, false)))
                .clone(),
        )
    }

    pub(crate) async fn load(
        &self,
        gw: &Gateway,
        sid: Option<&str>,
        id: &str,
    ) -> Result<Option<EntryRef>, ApiError> {
        if let Some(entry) = self.get(sid, id) {
            return Ok(Some(entry));
        }
        let row = gw
            .services()
            .store
            .view_get(sid.map(str::to_owned), id.to_owned())
            .await?;
        Ok(row.and_then(|row| self.restore(row)))
    }

    pub(crate) async fn restore_session_apps(
        &self,
        gw: &Gateway,
        sid: &str,
    ) -> Result<(), ApiError> {
        for row in gw.services().store.view_list(Some(sid.to_owned())).await? {
            self.restore(row);
        }
        Ok(())
    }

    pub(crate) fn launched_app(&self, sid: &str, app: &AppLauncher) -> Option<(String, bool)> {
        let owner = Owner::Extension(app.extension.clone());
        self.entries
            .lock()
            .values()
            .filter(|entry| {
                let row = entry.record.lock();
                !entry.is_input
                    && row.owner == owner
                    && row.view.get("session_id").and_then(Value::as_str) == Some(sid)
                    && row.view.get("key").and_then(Value::as_str) == Some(app.key.as_str())
                    && row.view.get("placement").and_then(Value::as_str) == Some("attachment")
                    && row.view.get("is_archived").and_then(Value::as_bool) != Some(true)
            })
            .max_by_key(|entry| {
                (
                    entry.is_open(),
                    entry
                        .record
                        .lock()
                        .view
                        .get("created_at")
                        .and_then(Value::as_u64),
                )
            })
            .map(|entry| (entry.id(), entry.is_open() && !entry.is_stale()))
    }

    pub(crate) async fn list(
        &self,
        gw: &Gateway,
        sid: Option<&str>,
        placement: Option<&str>,
        archived: bool,
        summary: bool,
    ) -> Result<Vec<Value>, ApiError> {
        let rows = gw
            .services()
            .store
            .view_list(sid.map(str::to_owned))
            .await?;
        for row in rows {
            self.restore(row);
        }
        let mut rows = self
            .entries
            .lock()
            .values()
            .filter(|e| {
                let record = e.record.lock();
                let view = &record.view;
                !e.is_input
                    && view["session_id"].as_str() == sid
                    && (record.result.is_none() || view["placement"] == "attachment")
                    && (view["is_archived"] == true) == archived
                    && placement.is_none_or(|p| view["placement"] == p)
            })
            .map(|e| e.picture())
            .collect::<Vec<_>>();
        rows.sort_by_key(|v| v["created_at"].as_u64().unwrap_or(0));
        let mut rows = self.shown(gw, rows).await;
        if summary {
            rows.iter_mut().for_each(summarize);
        }
        Ok(rows)
    }

    pub(crate) fn inputs(&self, sid: &str) -> Vec<Value> {
        let mut out = self
            .entries
            .lock()
            .values()
            .filter(|e| e.is_input && e.is_open() && e.sid().as_deref() == Some(sid))
            .map(|e| e.picture())
            .collect::<Vec<_>>();
        out.sort_by_key(|v| v["created_at"].as_u64().unwrap_or(0));
        out
    }

    /// Release private input receipts, watches, and producer readers.
    pub(crate) async fn release(&self, gw: &Gateway, ids: &[String]) {
        let ended =
            |e: &Entry| matches!(&e.record.lock().owner, Owner::Lease(id) if ids.contains(id));
        self.watches.lock().retain(|_, watch| !ended(&watch.entry));
        let removed = {
            let mut state = self.entries.lock();
            let mut removed = Vec::new();
            state.retain(|_, entry| {
                if !ended(entry) {
                    return true;
                }
                entry.owner_gone.store(true, Ordering::SeqCst);
                entry.clear_validations();
                if entry.is_input {
                    removed.push(entry.clone());
                    false
                } else {
                    true
                }
            });
            removed
        };
        for entry in removed {
            let _ = self.settle_input(gw, &entry, "interrupted", None).await;
        }
    }
}

/// An app without its body: view.json `live_view_summary`.
fn summarize(view: &mut Value) {
    let app = view.get("placement").and_then(Value::as_str) == Some("attachment");
    let Some(fields) = view.as_object_mut().filter(|_| app) else {
        return;
    };
    for field in ["nodes", "log", "submissions", "agent_note"] {
        fields.shift_remove(field);
    }
    fields.insert("is_summary".into(), json!(true));
}

pub(crate) fn id(gw: &Gateway) -> Result<String, ApiError> {
    gw.ports()
        .random
        .uuid()
        .ok_or_else(|| ApiError::new(500, "internal-error", "Cannot generate a View ID."))
}

/// Publish `view.open`. An opened app carries the surfaces that the settings of
/// the person give it.
async fn publish_opened(gw: &Gateway, entry: &Entry, view: Value) -> Result<(), ApiError> {
    let view = gw.views().shown_one(gw, view).await;
    publish(gw, entry, Kind::ViewOpen, json!({"view":view})).await
}

async fn publish(gw: &Gateway, entry: &Entry, kind: Kind, body: Value) -> Result<(), ApiError> {
    publish_at(
        &*gw.services().events,
        entry,
        kind,
        body,
        gw.ports().clock.wall_ms(),
    )
    .await
}

async fn publish_at(
    events: &dyn Events,
    entry: &Entry,
    kind: Kind,
    body: Value,
    now: u64,
) -> Result<(), ApiError> {
    let mut fields: Fields = body.as_object().cloned().unwrap_or_default();
    fields.insert(
        "kind".into(),
        json!(if entry.is_input { "input" } else { "live" }),
    );
    fields.insert("view_id".into(), json!(entry.id()));
    let sid = entry.sid();
    events
        .publish_view(sid.as_deref(), kind, now, fields, !entry.is_app())
        .await
}

async fn save(gw: &Gateway, entry: &Entry) -> Result<(), ApiError> {
    if entry.is_input {
        return Ok(());
    }
    let row = entry.record.lock().clone();
    gw.services().store.view_put(row).await?;
    Ok(())
}

fn status(entry: &Entry) -> Value {
    let mut value = json!({"view_id":entry.id(),"is_open":entry.is_open()});
    if let Some(result) = entry.result() {
        value["result"] = result;
    }
    value
}

fn validators(body: &Value) -> Result<Option<Vec<String>>, ApiError> {
    let Some(value) = body.get("validators").filter(|v| !v.is_null()) else {
        return Ok(None);
    };
    let Some(list) = value
        .as_array()
        .filter(|a| a.len() <= 64 && a.iter().all(|v| nonblank(v).is_some()))
    else {
        return Err(invalid_patch(
            "validators must name at most 64 validator ids",
        ));
    };
    Ok(Some(
        list.iter()
            .filter_map(|v| nonblank(v).map(str::to_owned))
            .collect(),
    ))
}

impl ViewRegistry {
    async fn extension_live_for(
        &self,
        gw: &Gateway,
        sid: &str,
        extension: &str,
        envelope: Value,
        worker: Option<&WorkerViews>,
    ) -> Result<(Value, Option<WorkerListener>), ApiError> {
        let owner = Owner::Extension(extension.to_owned());
        let invalid = || invalid_patch("Use a View operation for this extension session.");
        let listen = match envelope.get("is_worker_listener") {
            None | Some(Value::Bool(false)) => false,
            Some(Value::Bool(true))
                if worker.is_some_and(WorkerViews::can_listen)
                    && envelope["op"] == "open"
                    && matches!(
                        envelope["view"]["placement"].as_str(),
                        Some("panel" | "attachment")
                    ) =>
            {
                true
            }
            _ => return Err(invalid()),
        };
        if !envelope["on_event"].is_null()
            || envelope.get("hooks").is_some()
            || envelope
                .get("validators")
                .is_some_and(|v| !v.is_null() && v.as_array().is_none_or(|a| !a.is_empty()))
        {
            return Err(invalid_patch("Extension View callbacks are not available."));
        }
        if envelope["op"] == "open" {
            let mut view = envelope["view"].clone();
            if view.get("session_id").is_some_and(|id| id != sid) || view["scope"] == "global" {
                return Err(invalid());
            }
            let fields = view.as_object_mut().ok_or_else(invalid)?;
            fields.remove("session_id");
            if fields.get("placement").and_then(Value::as_str) == Some("attachment") {
                fields
                    .entry("surfaces")
                    .or_insert_with(|| json!({"inline":true,"session":"sidebar"}));
            }
            let (response, entry) = self
                .open_live_entry(gw, Some(sid), owner, view, &Value::Null, worker, None)
                .await?;
            return Ok((
                response,
                worker
                    .filter(|_| listen)
                    .map(|worker| WorkerListener::new(&entry, worker)),
            ));
        }
        let id = nonblank(&envelope["view_id"]).ok_or_else(invalid)?;
        let entry = match self.load(gw, Some(sid), id).await? {
            Some(entry) => Some(entry),
            None => self
                .load(gw, None, id)
                .await?
                .filter(|entry| entry.is_app() && entry.sid().is_none()),
        };
        let entry = entry
            .filter(|entry| {
                !entry.is_input()
                    && entry.extension.is_none()
                    && entry.is_owned(&owner)
                    && if entry.record.lock().view["placement"] == "inline" {
                        match (&*entry.inline_worker.lock(), worker) {
                            (Some(opened), Some(caller)) => opened.ptr_eq(&caller.identity),
                            (None, None) => true,
                            _ => false,
                        }
                    } else {
                        true
                    }
            })
            .ok_or_else(|| ApiError::new(404, "view-not-found", "No such view for this caller."))?;
        let value = match envelope["op"].as_str() {
            Some("state") => Ok(entry.state()),
            Some("patch") => {
                let patch = if let Some(nodes) = envelope.get("nodes") {
                    json!({"nodes":nodes})
                } else {
                    envelope["patch"].clone()
                };
                if patch.get("validators").is_some() {
                    return Err(invalid());
                }
                self.patch(gw, &entry, patch).await
            }
            Some("close") => {
                self.close(
                    gw,
                    &entry,
                    envelope.get("ending").unwrap_or(&Value::Null),
                    false,
                )
                .await
            }
            Some("archive") => self.archive(gw, &entry).await,
            _ => Err(invalid()),
        }?;
        Ok((value, None))
    }

    pub async fn open_live(
        &self,
        gw: &Gateway,
        sid: Option<&str>,
        owner: Owner,
        body: Value,
        validator_spec: &Value,
    ) -> Result<Value, ApiError> {
        self.open_live_entry(gw, sid, owner, body, validator_spec, None, None)
            .await
            .map(|(value, _)| value)
    }

    async fn open_generation(
        &self,
        gw: &Gateway,
        sid: Option<&str>,
        owner: Owner,
        body: Value,
        validators: &Value,
        generation: Option<extension::Generation>,
    ) -> Result<Value, ApiError> {
        self.open_live_entry(gw, sid, owner, body, validators, None, generation)
            .await
            .map(|(value, _)| value)
    }

    #[allow(clippy::too_many_arguments)]
    fn open_live_entry<'a>(
        &'a self,
        gw: &'a Gateway,
        sid: Option<&'a str>,
        owner: Owner,
        body: Value,
        validator_spec: &'a Value,
        worker: Option<&'a WorkerViews>,
        generation: Option<extension::Generation>,
    ) -> ApiFuture<'a, (Value, EntryRef)> {
        Box::pin(async move {
            let validator_ids = validators(validator_spec)?.unwrap_or_default();
            let Some(mut view) = body.as_object().cloned() else {
                return Err(invalid_view("a live view must be a map"));
            };
            for field in ["id", "seq", "created_at"] {
                if view.contains_key(field) {
                    return Err(invalid_view(format!("the gateway supplies {field}")));
                }
            }
            let title = view
                .get("title")
                .and_then(nonblank)
                .ok_or_else(|| invalid_view("a live view needs a non-blank :title"))?
                .to_owned();
            let nodes =
                materialize::normalize_nodes(view.get("nodes").unwrap_or(&Value::Null), true)?;
            logic::check(view.get("state").unwrap_or(&Value::Null), &nodes)
                .map_err(invalid_view)?;
            let place = view
                .get("placement")
                .and_then(Value::as_str)
                .unwrap_or("inline")
                .to_owned();
            if !term("placement", &place) {
                return Err(invalid_view(
                    ":placement must be one of attachment, inline, panel",
                ));
            }
            let key = view.get("key").and_then(nonblank).map(str::to_owned);
            let extension = owner.name();
            if place == "panel" && (key.is_none() || extension.is_none()) {
                return Err(invalid_view(
                    "a panel view needs an extension and a :key that names it",
                ));
            }
            if sid.is_none() && (place != "attachment" || key.is_none() || extension.is_none()) {
                return Err(invalid_view("a global app needs a :key that names it"));
            }
            if (!matches!(view.get("scope"), None | Some(Value::Null))
                && (place != "attachment"
                    || !view
                        .get("scope")
                        .and_then(Value::as_str)
                        .is_some_and(|s| term("app_scope", s))))
                || (view.contains_key("is_persistent")
                    && (sid.is_some() || !view["is_persistent"].is_boolean()))
            {
                return Err(invalid_view(
                    "only a global app takes :is-persistent and only an app takes :scope",
                ));
            }
            let timeout = match view.get("timeout_ms") {
                None => 0,
                Some(v) => v
                    .as_u64()
                    .filter(|n| *n <= i64::MAX as u64)
                    .ok_or_else(|| invalid_view(":timeout-ms must be a nonnegative integer"))?,
            };
            let now = gw.ports().clock.wall_ms();
            // An open app with the same scope, owner and key can be adopted.
            let old = if place == "attachment" && key.is_some() {
                for row in gw
                    .services()
                    .store
                    .view_list(sid.map(str::to_owned))
                    .await?
                {
                    self.restore(row);
                }
                self.entries
                    .lock()
                    .values()
                    .filter(|entry| {
                        let row = entry.record.lock();
                        row.owner == owner
                            && row.result.is_none()
                            && row.view["session_id"].as_str() == sid
                            && row.view["key"].as_str() == key.as_deref()
                            && row.view["placement"] == "attachment"
                            && row.view["is_archived"] != true
                    })
                    .max_by_key(|entry| entry.record.lock().view["created_at"].as_u64())
                    .cloned()
            } else {
                None
            };
            let view_id = old
                .as_ref()
                .map_or_else(|| id(gw), |entry| Ok(entry.id()))?;
            view.retain(|k, _| {
                [
                    "description",
                    "source",
                    "header",
                    "shortcuts",
                    "icon",
                    "surfaces",
                    "settings_name",
                    "agent_note",
                    "is_persistent",
                    "state",
                ]
                .contains(&k.as_str())
            });
            for (k, v) in [
                ("id", json!(view_id)),
                ("title", json!(title)),
                ("placement", json!(place)),
                ("nodes", nodes),
                ("timeout_ms", json!(timeout)),
                ("channel_ids", json!(["tui", "app"])),
                ("seq", json!(0)),
                ("created_at", json!(now)),
            ] {
                view.insert(k.into(), v);
            }
            if let Some(sid) = sid {
                view.insert("session_id".into(), json!(sid));
            } else {
                view.insert("scope".into(), json!("global"));
            }
            if let Some(key) = &key {
                view.insert("key".into(), json!(key));
            }
            if place != "inline"
                && let Some(extension) = extension
            {
                view.insert("extension".into(), json!(extension));
            }
            let view = Value::Object(view);
            if !matches_view("live_view", &view) {
                return Err(invalid_view(
                    "the live View fields do not match the contract",
                ));
            }
            let reload = generation.as_ref().and_then(|owner| owner.reload.clone());
            let (mut entry, publish_open) = if let Some(old) = &old
                && generation.is_some()
            {
                let mut row = old.record.lock().clone();
                let Some(saved) = row.view.as_object_mut() else {
                    return Err(invalid_patch(
                        "the live View fields do not match the contract",
                    ));
                };
                let mut changed = false;
                for field in [
                    "title",
                    "description",
                    "shortcuts",
                    "header",
                    "icon",
                    "settings_name",
                    "state",
                ] {
                    if let Some(value) = view.get(field) {
                        changed |= saved.get(field) != Some(value);
                        saved.insert(field.into(), value.clone());
                    } else if field != "settings_name" {
                        changed |= saved.remove(field).is_some();
                    }
                }
                if changed {
                    let seq = old
                        .sequence()
                        .checked_add(1)
                        .ok_or_else(|| invalid_patch("the View sequence is exhausted"))?;
                    saved.insert("seq".into(), json!(seq));
                }
                saved.remove("is_stale");
                row.reload = reload;
                let entry = Entry::new(row, false);
                entry
                    .cursor
                    .store(old.cursor.load(Ordering::SeqCst), Ordering::SeqCst);
                entry
                    .public_cursor
                    .store(old.public_cursor.load(Ordering::SeqCst), Ordering::SeqCst);
                entry.events.replace(
                    old.events
                        .lock()
                        .iter()
                        .filter(|v| v["type"] != "validate")
                        .cloned()
                        .collect(),
                );
                if !changed {
                    entry.deltas.replace(old.deltas.lock().clone());
                }
                (entry, changed || old.is_stale())
            } else {
                let entry = Entry::new(
                    ViewRecord {
                        owner,
                        view,
                        result: None,
                        reload,
                        logs: BTreeMap::new(),
                    },
                    false,
                );
                operator::capture_logs(&entry, None);
                (entry, true)
            };
            entry.extension = generation;
            entry.validators.replace(validator_ids);
            if place == "inline"
                && let Some(worker) = worker
            {
                entry.inline_worker.replace(Some(worker.identity.clone()));
            }
            let entry = Arc::new(entry);
            save(gw, &entry).await?;
            let old = self.entries.lock().insert(view_id.clone(), entry.clone());
            if let Some(old) = old {
                old.record.lock().result = Some(json!("superseded"));
                old.clear_validations();
                self.notify_watches(&old);
            }
            let view = entry.picture();
            if publish_open {
                publish_opened(gw, &entry, view.clone()).await?;
            }
            Ok((
                json!({"view_id":view_id,"is_open":true,"events_cursor":entry.public_cursor.load(Ordering::SeqCst),"view":view}),
                entry,
            ))
        })
    }

    pub(crate) fn patch<'a>(
        &'a self,
        gw: &'a Gateway,
        entry: &'a Entry,
        body: Value,
    ) -> ApiFuture<'a, Value> {
        Box::pin(async move {
            let validator_ids = validators(&body)?;
            if !entry.is_open() {
                return Ok(status(entry));
            }
            let view = entry.picture();
            let ops = if let Some(nodes) = body["nodes"].as_array() {
                view["nodes"]
                    .as_array()
                    .into_iter()
                    .flatten()
                    .map(|n| json!({"op":"remove-node","node_id":n["id"]}))
                    .chain(nodes.iter().map(|n| json!({"op":"add-node","node_spec":n})))
                    .collect::<Vec<_>>()
            } else {
                body["ops"]
                    .as_array()
                    .cloned()
                    .ok_or_else(|| invalid_patch("a patch needs ops"))?
            };
            self.apply(gw, entry, ops).await?;
            if let Some(ids) = validator_ids {
                entry.validators.replace(ids);
            }
            Ok(json!({"view_id":entry.id(),"is_open":true,"seq":entry.sequence()}))
        })
    }

    fn apply<'a>(
        &'a self,
        gw: &'a Gateway,
        entry: &'a Entry,
        mut ops: Vec<Value>,
    ) -> ApiFuture<'a, ()> {
        Box::pin(async move {
            let seq = entry
                .sequence()
                .checked_add(1)
                .ok_or_else(|| invalid_patch("the View sequence is exhausted"))?;
            let view =
                materialize::apply(entry.picture(), &mut ops, seq, gw.ports().clock.wall_ms())?;
            entry.record.lock().view = view;
            operator::capture_logs(entry, Some(&ops));
            let patch = json!({"view_id":entry.id(),"seq":seq,"ops":ops});
            if entry.is_app() {
                let mut deltas = entry.deltas.lock();
                if deltas.len() == 32 {
                    deltas.pop_front();
                }
                deltas.push_back(json!({"first_seq":seq,"patch":patch,"splices":[]}));
            }
            self.notify_watches(entry);
            entry.clear_validations();
            save(gw, entry).await?;
            publish(
                gw,
                entry,
                Kind::ViewPatch,
                json!({"first_seq":seq,"patch":patch}),
            )
            .await
        })
    }

    pub(crate) fn close<'a>(
        &'a self,
        gw: &'a Gateway,
        entry: &'a Entry,
        ending: &'a Value,
        human: bool,
    ) -> ApiFuture<'a, Value> {
        Box::pin(async move {
            if !entry.is_open() {
                return Ok(status(entry));
            }
            let reason = ending
                .get("reason")
                .and_then(Value::as_str)
                .unwrap_or("completed");
            if !term("settlement_reason", reason) {
                return Err(invalid_patch(":reason must name a live ending"));
            }
            let mut picture = entry.picture();
            let mut verdict = json!({"view_id":entry.id(),"is_completed":reason == "completed","is_from_human":human,"reason":reason,
            "view":{"title":picture["title"],"nodes":picture["nodes"]}});
            for field in ["summary", "error", "artifact_id", "note"] {
                if let Some(text) = nonblank(&ending[field]) {
                    verdict[field] = json!(text);
                }
            }
            if let Some(desc) = picture.get("description") {
                verdict["view"]["description"] = desc.clone();
            }
            if entry.is_app() {
                picture["is_closed"] = json!(true);
            }
            {
                let mut row = entry.record.lock();
                row.view = picture;
                row.result = Some(verdict.clone());
            }
            self.notify_watches(entry);
            entry.clear_validations();
            save(gw, entry).await?;
            publish(
                gw,
                entry,
                Kind::ViewClose,
                json!({"result":verdict,"record_turn_id":null}),
            )
            .await?;
            Ok(status(entry))
        })
    }

    pub(crate) fn archive<'a>(&'a self, gw: &'a Gateway, entry: &'a Entry) -> ApiFuture<'a, Value> {
        Box::pin(async move {
            if !entry.is_app() {
                return Err(invalid_patch("archive is only for an app"));
            }
            if entry.is_open() {
                self.close(
                    gw,
                    entry,
                    &json!({"summary":"The owner archived the app."}),
                    false,
                )
                .await?;
            }
            entry.record.lock().view["is_archived"] = json!(true);
            save(gw, entry).await?;
            Ok(json!({"view_id":entry.id(),"is_open":false,"is_closed":true,"is_archived":true}))
        })
    }

    fn notify_watches(&self, entry: &Entry) {
        for watch in self.watches.lock().values_mut() {
            if std::ptr::eq(watch.entry.as_ref(), entry) && watch.ready.is_none() {
                watch.ready = readiness(entry, watch.after, watch.after_seq);
            }
        }
    }

    pub(crate) fn watch(
        &self,
        gw: &Gateway,
        entry: EntryRef,
        after: u64,
        after_seq: u64,
    ) -> Result<Value, ApiError> {
        if let Some(reply) = readiness(&entry, after, after_seq) {
            return Ok(reply);
        }
        let now = gw.ports().clock.monotonic_ms();
        let id = id(gw)?;
        let mut watches = self.watches.lock();
        watches.retain(|_, watch| watch.expires > now);
        watches.insert(
            id.clone(),
            Watch {
                entry,
                after,
                after_seq,
                expires: now.saturating_add(WATCH_LEASE_MS),
                ready: None,
            },
        );
        Ok(json!({"watch_id":id}))
    }

    pub(crate) async fn watch_result(
        &self,
        gw: &Gateway,
        entry: &EntryRef,
        id: &str,
        ms: u64,
        cancel: bool,
    ) -> Value {
        let clock = &*gw.ports().clock;
        let deadline = clock.monotonic_ms().saturating_add(ms);
        loop {
            let serial = entry.signal.serial.load(Ordering::SeqCst);
            let left = deadline.saturating_sub(clock.monotonic_ms());
            {
                let now = clock.monotonic_ms();
                let mut watches = self.watches.lock();
                watches.retain(|_, w| w.expires > now);
                let Some(watch) = watches.get_mut(id).filter(|w| Arc::ptr_eq(&w.entry, entry))
                else {
                    return json!({"readiness":"closed"});
                };
                if cancel {
                    watches.remove(id);
                    drop(watches);
                    entry.signal.notify();
                    return json!({"readiness":"cancelled"});
                }
                if let Some(reply) = watch
                    .ready
                    .take()
                    .or_else(|| readiness(entry, watch.after, watch.after_seq))
                {
                    watches.remove(id);
                    return reply;
                }
                if left == 0 {
                    return json!({});
                }
                watch.expires = now.saturating_add(WATCH_LEASE_MS);
            }
            entry.signal.wait(serial, clock, left).await;
        }
    }
}

fn readiness(entry: &Entry, after: u64, after_seq: u64) -> Option<Value> {
    if let Some(result) = entry.result() {
        Some(json!({"readiness":"closed","result":result}))
    } else if entry.public_cursor.load(Ordering::SeqCst) > after {
        Some(json!({"readiness":"event"}))
    } else if entry.sequence() != after_seq {
        Some(json!({"readiness":"changed"}))
    } else {
        None
    }
}
