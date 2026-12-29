//! Session Views and global Apps. The host supplies storage and guest calls.

mod comments;
#[cfg(test)]
mod cost_tests;
mod delivery;
mod doors;
mod extension;
mod faults;
mod form;
mod logic;
mod logs;
mod materialize;
mod node;
mod operator;
mod ops;
mod owner;
mod rules;
mod sent;
mod session_guest;
mod surfaces;
mod table;
mod worker;
mod worker_input;
pub use worker::{WorkerListener, WorkerViews};
pub use worker_input::{InputDelivery, WorkerReceipt};

pub use delivery::Delivery;
pub use extension::{ExtensionViewBinding, ViewReload};
pub use rules::json_type;

pub(crate) use doors::{Command, Ending, Envelope, Opening, Reply};
pub(crate) use form::{Form, FormOpening};
pub(crate) use logs::empty_page;
pub(crate) use materialize::{invalid, invalid_patch, invalid_view, log_page_size, nonblank};
pub(crate) use ops::{Patch, PatchBody};
pub(crate) use rules::Shape;
pub(crate) use sent::{Exact, Sent, fields, strict};

use crate::{
    ApiError, Gateway, events::ViewReader, ports::Clock, services::ApiFuture, signal::Signal,
    store::Store,
};
use delivery::{Desk, Reader};
use ops::Op;
use serde::{Deserialize, Deserializer, Serialize, de::Error};
use serde_json::{Value, json};
use std::{
    collections::{BTreeMap, HashMap, HashSet, VecDeque},
    future::poll_fn,
    sync::{
        Arc, Weak,
        atomic::{AtomicBool, Ordering},
    },
    task::Poll,
};
use vis_codec::lock::Lock;
use vis_contract::{
    event::{Payload, ViewClosed, ViewClosedLive, ViewOpened, ViewPatched, ViewPatchedKind},
    nullable::Nullable,
    open::or_default,
    view::{
        LivePatch, LiveResult, LiveView, LiveViewSummary, Placement, Submission, ViewEnding,
        ViewEvent, ViewEventKind, ViewEvents, ViewPicture, ViewReadiness, ViewState, ViewStatus,
        ViewWatch, ViewWatchReply,
    },
};

const EVENT_LIMIT: usize = 256;
/// More nodes than a view can have.
const WRITE_LIMIT: usize = 4096;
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
    #[serde(deserialize_with = "stored_view")]
    pub view: LiveView,
    #[serde(default, deserialize_with = "stored_result")]
    pub result: Option<ViewEnding>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub reload: Option<String>,
    #[serde(default, deserialize_with = "or_default")]
    pub logs: logs::Logs,
}

fn stored_view<'de, D: Deserializer<'de>>(row: D) -> Result<LiveView, D::Error> {
    LiveView::read(Value::deserialize(row)?).ok_or_else(|| D::Error::custom("not a View"))
}

/// A result that does not fit still says that the view is closed.
fn stored_result<'de, D: Deserializer<'de>>(row: D) -> Result<Option<ViewEnding>, D::Error> {
    let result = Option::<Value>::deserialize(row)?.map(serde_json::from_value);
    Ok(result.map(|ending| ending.unwrap_or_else(|_| ViewEnding::Text("closed".into()))))
}

#[derive(Clone, Debug)]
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
}

pub(crate) struct Offline;
impl ViewHost for Offline {}

/// The events of one view. A new generation of an app takes the feed of the old
/// one, so that a reader and an event between them lose nothing.
#[derive(Debug, Default)]
struct Feed {
    signal: Signal,
    state: Lock<FeedState>,
    /// The Sends that a callback of the owner works on now. Take no other lock with it: a full
    /// queue drops its [`Delivery`] while `state` is held.
    calling: Lock<HashSet<String>>,
}

#[derive(Debug, Default)]
struct FeedState {
    events: VecDeque<ViewEvent>,
    cursor: u64,
    public_cursor: u64,
    validations: BTreeMap<String, operator::Validation>,
}

impl Feed {
    /// End the validations of each picture before `seq`.
    fn clear_validations(&self, seq: u64) {
        let mut state = self.state.lock();
        let FeedState {
            events,
            validations,
            ..
        } = &mut *state;
        if !validations.is_empty() {
            validations.retain(|_, row| row.picture_seq >= seq);
            events.retain(|event| {
                let id = event.request_id.as_ref();
                event.r#type != ViewEventKind::Validate
                    || id.is_some_and(|id| validations.contains_key(id))
            });
        }
        drop(state);
        self.signal.notify();
    }
}

/// One patch for a client that has the picture before it.
#[derive(Debug, Serialize)]
pub(crate) struct Delta {
    first_seq: u64,
    splices: [u8; 0],
    patch: LivePatch,
}

pub(crate) fn patches_json(patches: &[Arc<Delta>]) -> Value {
    patches.iter().map(|delta| json!(**delta)).collect()
}

/// What a client gets that reads a view again.
pub(crate) enum Answer {
    Patches(Vec<Arc<Delta>>),
    View(Box<LiveView>),
}

/// Take `record` before `deltas` and before the state of `feed`.
#[derive(Debug)]
pub(crate) struct Entry {
    id: String,
    record: Lock<ViewRecord>,
    feed: Arc<Feed>,
    deltas: Lock<VecDeque<Arc<Delta>>>,
    /// The sequence of the last write to each node, since this gateway started.
    writes: Lock<HashMap<String, u64>>,
    validators: Lock<Vec<String>>,
    owner_gone: AtomicBool,
    /// The worker that shows this inline view.
    inline_worker: Option<Weak<()>>,
    extension: Option<extension::Generation>,
}

/// A new view in the registry and the write of its row.
struct Opened<'a> {
    entry: EntryRef,
    old: Option<EntryRef>,
    saved: ApiFuture<'a, ()>,
    is_new_picture: bool,
    /// The last public event before the new view. Its owner reads from here.
    events_cursor: u64,
    /// The Sends that the new owner gets after this cursor.
    waiting: Vec<Submission>,
}

/// A new view that the clients see.
struct Shown {
    /// The JSON of a `ViewOpened` for the owner.
    answer: Value,
    entry: EntryRef,
    events_cursor: u64,
}

/// A change in memory. `stored` has the patch and the write of the row, or
/// `None` when only an event was added.
struct Change<'a> {
    seq: u64,
    stored: Option<(Arc<Delta>, ApiFuture<'a, ()>)>,
}

/// One change of a picture and the event that tells the app about it.
struct Edit {
    ops: Vec<Op>,
    event: Option<ViewEvent>,
}

impl From<Vec<Op>> for Edit {
    fn from(ops: Vec<Op>) -> Self {
        Self { ops, event: None }
    }
}

impl ViewRecord {
    /// The picture that a reader gets. `is_owner_gone` is true when the worker
    /// of the owner stopped after the picture was stored.
    fn picture(&self, is_owner_gone: bool) -> LiveView {
        let mut view = self.view.clone();
        if self.result.is_none()
            && matches!(self.owner, Owner::Extension(_))
            && (is_owner_gone || view.is_stale == Some(true))
        {
            view.is_stale = Some(true);
            if self.reload.is_some() && view.is_app() {
                view.is_reconnectable = Some(true);
            }
        }
        view
    }
}

pub(crate) type EntryRef = Arc<Entry>;

impl Entry {
    fn new(record: ViewRecord) -> Self {
        Self {
            id: record.view.id.clone(),
            record: Lock::new(record),
            feed: Arc::default(),
            deltas: Lock::default(),
            writes: Lock::default(),
            validators: Lock::default(),
            owner_gone: AtomicBool::new(false),
            inline_worker: None,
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
        self.record.lock().view.is_app()
    }
    pub(crate) fn is_open(&self) -> bool {
        self.record.lock().result.is_none()
    }
    pub(crate) fn picture(&self) -> LiveView {
        let is_owner_gone = self.is_owner_gone();
        self.record.lock().picture(is_owner_gone)
    }
    fn id(&self) -> &str {
        &self.id
    }
    fn sid(&self) -> Option<String> {
        let row = self.record.lock();
        let sid = row.view.session_id.as_ref();
        sid.map(|sid| sid.as_str().to_owned())
    }
    fn sequence(&self) -> u64 {
        self.record.lock().view.seq
    }
    fn result(&self) -> Option<ViewEnding> {
        self.record.lock().result.clone()
    }
    fn is_owner_gone(&self) -> bool {
        self.owner_gone.load(Ordering::SeqCst)
            || self
                .extension
                .as_ref()
                .is_some_and(|generation| !generation.binding.is_active())
    }
    fn is_stale(&self) -> bool {
        self.is_owner_gone() || self.record.lock().view.is_stale == Some(true)
    }

    /// The patches after `since` when they have less text than the whole view.
    pub(crate) fn answer(&self, since: Option<u64>) -> Answer {
        let mut view = self.picture();
        let Some(since) = since else {
            return Answer::View(view.into());
        };
        let deltas = self.deltas.lock();
        if view.seq == since && deltas.back().is_some_and(|last| last.patch.seq == since) {
            return Answer::Patches(Vec::new());
        }
        let is_next = |delta: &Arc<Delta>| Some(delta.first_seq) == since.checked_add(1);
        let Some(start) = deltas.iter().position(is_next) else {
            return Answer::View(view.into());
        };
        let patches: Vec<_> = deltas.iter().skip(start).cloned().collect();
        drop(deltas);
        let size = patches
            .iter()
            .map(|delta| delta.text_chars())
            .sum::<usize>();
        if size < view_chars(&mut view) {
            return Answer::Patches(patches);
        }
        Answer::View(view.into())
    }

    /// Number `event` and give it to the owner.
    fn event(&self, desk: &Desk, mut event: ViewEvent) {
        let listener = self
            .extension
            .as_ref()
            .filter(|generation| generation.binding.is_active())
            .and_then(|generation| Some((&generation.binding, generation.listener.as_ref()?)));
        let delivery = listener.and_then(|_| self.delivery(desk, &event));
        let mut feed = self.feed.state.lock();
        feed.cursor = feed.cursor.saturating_add(1);
        if event.r#type != ViewEventKind::Validate {
            feed.public_cursor = feed.cursor;
        }
        event.seq = feed.cursor;
        event.at = desk.clock.wall_ms();
        if let Some((binding, target)) = listener {
            binding.event(target, owner_event(&self.id, &event), delivery);
        }
        if feed.events.len() == EVENT_LIMIT {
            feed.events.pop_front();
        }
        feed.events.push_back(event);
        drop(feed);
        self.feed.signal.notify();
    }

    /// Change the open view under its lock. See [`ViewRegistry::edit`].
    fn change<'a>(
        &self,
        desk: &'a Desk,
        make: impl FnOnce(&LiveView) -> Result<Option<Edit>, ApiError>,
    ) -> Result<Option<Change<'a>>, ApiError> {
        let is_owner_gone = self.is_owner_gone();
        let now = desk.clock.wall_ms();
        let mut row = self.record.lock();
        if row.result.is_some() {
            return Ok(None);
        }
        let view = row.picture(is_owner_gone);
        let Some(Edit { mut ops, event }) = make(&view)? else {
            return Ok(None);
        };
        let (seq, stored) = if ops.is_empty() && event.is_some() {
            (view.seq, None)
        } else {
            let seq = next_seq(view.seq)?;
            row.view = materialize::apply(view, &mut ops, seq, now)?;
            logs::capture(&mut row, &ops);
            self.keep_writes(&row.view, &ops, seq);
            let ops = ops.into_iter().map(Op::into_wire).collect();
            let view_id = self.id.clone();
            let delta = Arc::new(Delta {
                first_seq: seq,
                patch: LivePatch { view_id, seq, ops },
                splices: [],
            });
            if row.view.is_app() {
                self.keep_delta(delta.clone());
            }
            (seq, Some((delta, save(&*desk.store, &row))))
        };
        if let Some(event) = event {
            self.event(desk, event);
        }
        Ok(Some(Change { seq, stored }))
    }

    /// Take the place of the open app `old` and keep its picture, its logs and its feed: they
    /// have what people wrote. True means that the person sees a new picture.
    fn take_over(&mut self, old: &Self, old_row: &ViewRecord) -> Result<bool, ApiError> {
        self.id.clone_from(&old.id);
        let row = self.record.get_mut();
        let mut view = old_row.view.clone();
        let is_changed = adopt(&mut view, &row.view)?;
        row.view = view;
        row.logs.clone_from(&old_row.logs);
        self.feed = old.feed.clone();
        self.writes = Lock::new(old.writes.lock().clone());
        if !is_changed {
            self.deltas = Lock::new(old.deltas.lock().clone());
        }
        Ok(is_changed)
    }

    /// Remember which nodes `ops` wrote. A removed node goes when there are too many.
    fn keep_writes(&self, view: &LiveView, ops: &[Op], seq: u64) {
        let mut writes = self.writes.lock();
        let written = ops.iter().filter_map(Op::written);
        writes.extend(written.map(|id| (id.to_owned(), seq)));
        if writes.len() > WRITE_LIMIT {
            let held = node::flatten(&view.nodes).into_iter();
            let held: HashSet<_> = held.filter_map(node::Node::id).collect();
            writes.retain(|id, _| held.contains(id.as_str()));
        }
    }

    /// True when the node `id` changed after the picture `base`, which a client edited.
    fn is_written(&self, id: &str, base: Option<u64>) -> bool {
        base.is_some_and(|base| self.writes.lock().get(id).is_some_and(|seq| *seq > base))
    }

    /// Keep the last 32 patches of an attached view.
    fn keep_delta(&self, delta: Arc<Delta>) {
        let mut deltas = self.deltas.lock();
        if deltas.len() == 32 {
            deltas.pop_front();
        }
        deltas.push_back(delta);
    }

    /// Close the view under its lock, or return `None` when it is closed.
    fn close<'a>(
        &self,
        gw: &'a Gateway,
        ending: Ending,
        is_from_human: bool,
    ) -> Option<(LiveResult, ApiFuture<'a, ()>)> {
        let is_owner_gone = self.is_owner_gone();
        let mut row = self.record.lock();
        if row.result.is_some() {
            return None;
        }
        let mut view = row.picture(is_owner_gone);
        let mut picture = ViewPicture::new(view.title.clone(), view.nodes.clone());
        picture.description.clone_from(&view.description);
        let reason = ending.reason;
        let is_completed = reason == vis_contract::view::SettlementReason::Completed;
        let result = LiveResult {
            summary: ending.summary,
            error: ending.error,
            artifact_id: ending.artifact_id,
            note: ending.note,
            ..LiveResult::new(
                self.id.clone(),
                is_completed,
                reason,
                is_from_human,
                picture,
            )
        };
        if view.is_app() {
            view.is_closed = Some(true);
        }
        row.view = view;
        row.result = Some(ViewEnding::Object(Box::new(result.clone())));
        Some((result, save(&*gw.services().store, &row)))
    }

    /// The events after `after`, and the cursor of the feed that the caller can see.
    fn events_after(&self, after: u64, public: bool) -> (Vec<ViewEvent>, u64) {
        let feed = self.feed.state.lock();
        let events = feed.events.iter().filter(|event| {
            event.seq > after && !(public && event.r#type == ViewEventKind::Validate)
        });
        let cursor = if public {
            feed.public_cursor
        } else {
            feed.cursor
        };
        (events.cloned().collect(), cursor)
    }

    async fn page(&self, after: u64, ms: u64, public: bool, clock: &dyn Clock) -> ViewEvents {
        let deadline = clock.monotonic_ms().saturating_add(ms);
        loop {
            let serial = self.feed.signal.serial();
            let result = self.result();
            if self.owner_gone.load(Ordering::SeqCst) || result.is_some() {
                return ViewEvents {
                    is_open: Some(false),
                    result: result.filter(|_| !self.owner_gone.load(Ordering::SeqCst)),
                    ..ViewEvents::new(Vec::new(), after)
                };
            }
            if self.is_stale() {
                return ViewEvents {
                    is_open: Some(true),
                    is_stale: Some(true),
                    ..ViewEvents::new(Vec::new(), 0)
                };
            }
            let (events, cursor) = self.events_after(after, public);
            let left = deadline.saturating_sub(clock.monotonic_ms());
            if !events.is_empty() || left == 0 {
                return ViewEvents {
                    is_open: Some(true),
                    seq: Some(self.sequence()),
                    ..ViewEvents::new(events, cursor)
                };
            }
            self.feed.signal.wait(serial, clock, left).await;
        }
    }

    /// The JSON of a [`ViewState`]. Only an app keeps its picture after its end.
    pub(crate) fn state(&self) -> Value {
        let is_owner_gone = self.is_owner_gone();
        let row = self.record.lock();
        let mut state = ViewState::new(self.id.clone(), row.result.is_none());
        state.result.clone_from(&row.result);
        let view = row.picture(is_owner_gone);
        let mut state = json!(state);
        // The nodes move. `json!` would copy them.
        if (row.result.is_none() || view.is_app())
            && let Some(state) = state.as_object_mut()
        {
            state.insert("view".into(), view.into_json());
        }
        state
    }
}

/// The JSON of `event` for a worker, which can own more views.
fn owner_event(view_id: &str, event: &ViewEvent) -> Value {
    #[derive(Serialize)]
    struct OwnerEvent<'a> {
        #[serde(flatten)]
        event: &'a ViewEvent,
        view_id: &'a str,
    }
    json!(OwnerEvent { event, view_id })
}

impl Delta {
    fn text_chars(&self) -> usize {
        let ops = self.patch.ops.iter().map(text_chars).sum::<usize>();
        ops.saturating_add(self.patch.view_id.encode_utf16().count())
    }
}

fn next_seq(seq: u64) -> Result<u64, ApiError> {
    let next = seq.checked_add(1);
    next.ok_or_else(|| invalid_patch("the View sequence is exhausted"))
}

fn text_chars(v: &Value) -> usize {
    match v {
        Value::String(s) => s.encode_utf16().count(),
        Value::Object(m) => m.values().map(text_chars).sum(),
        Value::Array(a) => a.iter().map(text_chars).sum(),
        _ => 0,
    }
}

/// The text of the whole view. The nodes move out and back.
fn view_chars(view: &mut LiveView) -> usize {
    let nodes = std::mem::take(&mut view.nodes);
    let head = text_chars(&json!(view));
    view.nodes = nodes;
    let nodes = view.nodes.iter().map(text_chars).sum::<usize>();
    head.saturating_add(nodes)
}

#[derive(Debug)]
struct Watch {
    entry: EntryRef,
    since: ViewWatch,
    expires: u64,
    ready: Option<ViewWatchReply>,
}

#[derive(Debug, Default)]
pub struct ViewRegistry {
    entries: Lock<BTreeMap<String, EntryRef>>,
    forms: Lock<BTreeMap<String, Arc<Form>>>,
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
    pub(crate) async fn shown(&self, gw: &Gateway, mut views: Vec<LiveView>) -> Vec<LiveView> {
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
    pub(crate) async fn shown_one(&self, gw: &Gateway, view: LiveView) -> Option<LiveView> {
        self.shown(gw, vec![view]).await.pop()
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
            .get(entry.id())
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

    pub(crate) fn reader(gw: &Gateway, entry: EntryRef) -> Arc<dyn ViewReader> {
        let desk = Desk::of(gw);
        Arc::new(Reader { desk, entry })
    }

    fn restore(&self, mut row: ViewRecord) -> Option<EntryRef> {
        // A view file can be corrupt. Load only a picture that publish could make.
        if !materialize::stored_ok(&row.view) {
            return None;
        }
        if row.result.is_none() {
            row.view.is_stale = Some(true);
        }
        let mut entries = self.entries.lock();
        let entry = entries.entry(row.view.id.clone());
        Some(entry.or_insert_with(|| Arc::new(Entry::new(row))).clone())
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
        let entries = self.entries.lock();
        let found = entries
            .values()
            .filter(|entry| entry.record.lock().is_app(&owner, Some(sid), &app.key))
            .max_by_key(|entry| (entry.is_open(), entry.record.lock().view.created_at))?;
        let is_live = found.is_open() && !found.is_stale();
        Some((found.id().to_owned(), is_live))
    }

    pub(crate) async fn list(
        &self,
        gw: &Gateway,
        sid: Option<&str>,
        placement: Option<Placement>,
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
        let is_listed = |entry: &&EntryRef| {
            let ViewRecord { view, result, .. } = &*entry.record.lock();
            view.session_id.as_ref().map(|sid| sid.as_str()) == sid
                && (result.is_none() || view.is_app())
                && (view.is_archived == Some(true)) == archived
                && placement.is_none_or(|placement| view.placement == Some(placement))
        };
        let listed: Vec<_> = self
            .entries
            .lock()
            .values()
            .filter(is_listed)
            .cloned()
            .collect();
        let mut views: Vec<_> = listed.iter().map(|entry| entry.picture()).collect();
        views.sort_by_key(|view| view.created_at);
        let views = self.shown(gw, views).await.into_iter();
        Ok(views
            .map(|view| {
                if summary {
                    summarize(view)
                } else {
                    view.into_json()
                }
            })
            .collect())
    }

    /// Release private input receipts, watches, and producer readers.
    pub(crate) async fn release(&self, gw: &Gateway, ids: &[String]) {
        let is_ended = |owner: &Owner| matches!(owner, Owner::Lease(id) if ids.contains(id));
        let ended = |entry: &Entry| is_ended(&entry.record.lock().owner);
        self.watches.lock().retain(|_, watch| !ended(&watch.entry));
        for entry in self.entries.lock().values().filter(|entry| ended(entry)) {
            entry.owner_gone.store(true, Ordering::SeqCst);
            entry.feed.clear_validations(u64::MAX);
        }
        self.release_forms(gw, is_ended).await;
    }
}

/// An app without its body: view.json `live_view_summary`.
fn summarize(mut view: LiveView) -> Value {
    if !view.is_app() {
        return view.into_json();
    }
    let drafts = view.drafts();
    // The summary has no body, so do not copy it.
    view.nodes.clear();
    let view = &view;
    json!(LiveViewSummary { view, drafts })
}

pub(crate) fn id(gw: &Gateway) -> Result<String, ApiError> {
    gw.ports()
        .random
        .uuid()
        .ok_or_else(|| ApiError::new(500, "internal-error", "Cannot generate a View ID."))
}

/// Publish `view.open`. An opened app carries the surfaces that the settings of
/// the person give it. A view that closed in the meantime closes again: a client
/// that got the close first else keeps it open.
async fn publish_opened(
    gw: &Gateway,
    entry: &EntryRef,
    mut view: LiveView,
) -> Result<(), ApiError> {
    let mut entry = entry.clone();
    loop {
        if let Some(view) = gw.views().shown_one(gw, view).await {
            let view_id = entry.id().to_owned();
            let opened = ViewOpened::Live { view_id, view };
            publish(&Desk::of(gw), &entry, Payload::ViewOpen(opened.into())).await?;
        }
        match entry.result() {
            None => return Ok(()),
            Some(ViewEnding::Object(result)) => {
                return publish_closed(gw, &entry, *result).await;
            }
            Some(ViewEnding::Text(_)) => {}
        }
        // A new app took this id, and its picture can be out already. It must be the last one.
        let live = gw.views().entries.lock().get(entry.id()).cloned();
        match live.filter(|live| !Arc::ptr_eq(live, &entry)) {
            Some(live) => entry = live,
            None => return Ok(()),
        }
        view = entry.picture();
    }
}

async fn publish_closed(gw: &Gateway, entry: &Entry, result: LiveResult) -> Result<(), ApiError> {
    let closed = ViewClosedLive {
        record_turn_id: Nullable::Null,
        ..ViewClosedLive::new(entry.id().to_owned(), result.into())
    };
    publish(
        &Desk::of(gw),
        entry,
        Payload::ViewClose(ViewClosed::Live(closed).into()),
    )
    .await
}

async fn publish(desk: &Desk, entry: &Entry, event: Payload) -> Result<(), ApiError> {
    let sid = entry.sid();
    let now = desk.clock.wall_ms();
    let sent = desk
        .events
        .publish_view(sid.as_deref(), now, event, !entry.is_app());
    sent.await
}

/// Queue the row while the caller holds its lock. Then the store gets two
/// changes of one view in their order.
fn save<'a>(store: &'a dyn Store, row: &ViewRecord) -> ApiFuture<'a, ()> {
    let saved = store.view_put(row.clone());
    Box::pin(async move { Ok(saved.await?) })
}

/// An app that its owner archived.
#[derive(Serialize)]
#[expect(
    clippy::struct_excessive_bools,
    reason = "each flag is a field of the answer"
)]
struct Archived<'a> {
    view_id: &'a str,
    is_open: bool,
    is_closed: bool,
    is_archived: bool,
}

fn status(entry: &Entry) -> ViewStatus {
    let result = entry.result();
    let mut status = ViewStatus::new(entry.id.clone(), result.is_none());
    status.result = result;
    status
}

impl ViewRegistry {
    pub(crate) async fn open_live(
        &self,
        gw: &Gateway,
        sid: Option<&str>,
        owner: Owner,
        opening: Opening,
    ) -> Result<Value, ApiError> {
        let opened = self.open_entry(gw, sid, owner, opening, None, None).await?;
        Ok(opened.answer)
    }

    /// Open a view for its owner.
    fn open_entry<'a>(
        &'a self,
        gw: &'a Gateway,
        sid: Option<&'a str>,
        owner: Owner,
        mut opening: Opening,
        worker: Option<&'a WorkerViews>,
        generation: Option<extension::Generation>,
    ) -> ApiFuture<'a, Shown> {
        Box::pin(async move {
            let validators = ops::validators(std::mem::take(&mut opening.validators))?;
            let mut view = opening.into_view(sid, owner.name())?;
            // An open app with the same scope, owner and key can be adopted.
            let app_key = view.key.clone().filter(|_| view.is_app());
            if app_key.is_some() {
                let stored = gw.services().store.view_list(sid.map(str::to_owned));
                for row in stored.await? {
                    self.restore(row);
                }
            }
            view.id = id(gw)?;
            view.created_at = gw.ports().clock.wall_ms();
            if !materialize::is_live_view(&mut view) {
                return Err(sent::Misfit.into());
            }
            let is_inline = view.placement == Some(Placement::Inline);
            let mut row = ViewRecord {
                owner,
                view,
                result: None,
                reload: generation.as_ref().and_then(|owner| owner.reload.clone()),
                logs: BTreeMap::new(),
            };
            logs::capture(&mut row, &[]);
            let mut entry = Entry::new(row);
            entry.extension = generation;
            entry.validators = Lock::new(validators.unwrap_or_default());
            let worker = worker.filter(|_| is_inline);
            entry.inline_worker = worker.map(|worker| worker.identity.clone());
            let opened = self.put_open(gw, entry, app_key.as_deref())?;
            self.show_open(gw, opened).await
        })
    }

    /// Wait for the write of a new view, then show the view to the clients.
    async fn show_open(&self, gw: &Gateway, opened: Opened<'_>) -> Result<Shown, ApiError> {
        let Opened {
            entry,
            old,
            saved,
            is_new_picture,
            events_cursor,
            waiting,
        } = opened;
        if let Err(error) = saved.await {
            self.undo_open(&entry, old);
            return Err(error);
        }
        if let Some(old) = old {
            self.notify_watches(&old);
        }
        entry.send_again(&Desk::of(gw), waiting);
        let view = entry.picture();
        if is_new_picture {
            publish_opened(gw, &entry, view.clone()).await?;
        }
        let answer = [
            ("view_id", json!(entry.id())),
            ("is_open", true.into()),
            ("events_cursor", json!(events_cursor)),
            ("view", view.into_json()),
        ];
        let answer = answer.map(|(key, value)| (key.to_owned(), value));
        let answer = Value::Object(answer.into_iter().collect());
        Ok(Shown {
            answer,
            entry,
            events_cursor,
        })
    }

    /// Put a new view in the registry. An open app with the same scope, owner and
    /// `key` closes in the same step, and a new worker generation takes over its
    /// picture and its feed. Else a change of the old app could get lost.
    fn put_open<'a>(
        &self,
        gw: &'a Gateway,
        mut entry: Entry,
        key: Option<&str>,
    ) -> Result<Opened<'a>, ApiError> {
        let mut entries = self.entries.lock();
        let found = key.and_then(|key| open_app(&entries, entry.record.get_mut(), key));
        let is_stale = found.as_ref().is_some_and(|old| old.is_stale());
        // A close since the search leaves no app to replace.
        let mut old_row = found
            .as_ref()
            .map(|old| old.record.lock())
            .filter(|row| row.result.is_none());
        let old = found.as_ref().filter(|_| old_row.is_some());
        let is_new_picture = match (old, old_row.as_deref()) {
            (Some(old), Some(old_row)) => entry.take_over(old, old_row)? || is_stale,
            _ => true,
        };
        let entry = Arc::new(entry);
        let saved = save(&*gw.services().store, &entry.record.lock());
        if let Some(row) = &mut old_row {
            row.result = Some(ViewEnding::Text("superseded".into()));
        }
        let events_cursor = entry.feed.state.lock().public_cursor;
        drop(old_row);
        if let Some(old) = old {
            old.feed.clear_validations(u64::MAX);
        }
        entries.insert(entry.id.clone(), entry.clone());
        Ok(Opened {
            waiting: entry.waiting_sends(),
            entry,
            old: old.cloned(),
            saved,
            is_new_picture,
            events_cursor,
        })
    }

    /// The store refused the new app: the old one stays open.
    fn undo_open(&self, entry: &EntryRef, old: Option<EntryRef>) {
        let mut entries = self.entries.lock();
        if !entries
            .get(entry.id())
            .is_some_and(|live| Arc::ptr_eq(live, entry))
        {
            return;
        }
        if let Some(old) = old {
            old.record.lock().result = None;
            entries.insert(old.id().to_owned(), old);
        } else {
            entries.remove(entry.id());
        }
    }

    pub(crate) fn patch<'a>(
        &'a self,
        gw: &'a Gateway,
        entry: &'a Entry,
        mut patch: Patch,
    ) -> ApiFuture<'a, ViewStatus> {
        Box::pin(async move {
            let validators = patch.validators.take();
            let make = |view: &LiveView| Ok(Some(patch.into_ops(view).into()));
            let Some(seq) = self.edit(gw, entry, make).await? else {
                return Ok(status(entry));
            };
            if let Some(ids) = validators {
                entry.validators.replace(ids);
            }
            let mut status = ViewStatus::new(entry.id.clone(), true);
            status.seq = Some(seq);
            Ok(status)
        })
    }

    /// Change an open view in one step. `make` reads the picture that it changes
    /// and returns `None` to change nothing. The value is the new sequence, or
    /// `None` when nothing changed.
    fn edit<'a>(
        &'a self,
        gw: &'a Gateway,
        entry: &'a Entry,
        make: impl FnOnce(&LiveView) -> Result<Option<Edit>, ApiError> + Send + 'a,
    ) -> ApiFuture<'a, Option<u64>> {
        let desk = Desk::of(gw);
        Box::pin(async move { self.edit_at(&desk, entry, make).await })
    }

    fn edit_at<'a>(
        &'a self,
        desk: &'a Desk,
        entry: &'a Entry,
        make: impl FnOnce(&LiveView) -> Result<Option<Edit>, ApiError> + Send + 'a,
    ) -> ApiFuture<'a, Option<u64>> {
        Box::pin(async move {
            let Some(Change { seq, stored }) = entry.change(desk, make)? else {
                return Ok(None);
            };
            let Some((delta, saved)) = stored else {
                return Ok(Some(seq));
            };
            self.notify_watches(entry);
            entry.feed.clear_validations(seq);
            saved.await?;
            let patched = ViewPatched {
                patch: Some(delta.patch.clone()),
                ..ViewPatched::new(ViewPatchedKind::Live, entry.id().to_owned(), seq)
            };
            publish(desk, entry, Payload::ViewPatch(patched)).await?;
            Ok(Some(seq))
        })
    }

    pub(crate) fn close<'a>(
        &'a self,
        gw: &'a Gateway,
        entry: &'a Entry,
        mut ending: Ending,
        is_from_human: bool,
    ) -> ApiFuture<'a, ViewStatus> {
        Box::pin(async move {
            let model_result = ending.model_result.take().map(ViewEnding::Text);
            let Some((result, saved)) = entry.close(gw, ending, is_from_human) else {
                return Ok(status(entry));
            };
            self.notify_watches(entry);
            entry.feed.clear_validations(u64::MAX);
            saved.await?;
            publish_closed(gw, entry, result).await?;
            let mut status = status(entry);
            status.result = model_result.or(status.result);
            Ok(status)
        })
    }

    fn archive<'a>(&'a self, gw: &'a Gateway, entry: &'a Entry) -> ApiFuture<'a, Archived<'a>> {
        Box::pin(async move {
            if !entry.is_app() {
                return Err(invalid_patch("archive is only for an app"));
            }
            let ending = Ending::completed("The owner archived the app.");
            self.close(gw, entry, ending, false).await?;
            let saved = {
                let mut row = entry.record.lock();
                row.view.is_archived = Some(true);
                save(&*gw.services().store, &row)
            };
            saved.await?;
            Ok(Archived {
                view_id: entry.id(),
                is_open: false,
                is_closed: true,
                is_archived: true,
            })
        })
    }

    fn notify_watches(&self, entry: &Entry) {
        for watch in self.watches.lock().values_mut() {
            if std::ptr::eq(watch.entry.as_ref(), entry) && watch.ready.is_none() {
                watch.ready = readiness(entry, &watch.since);
            }
        }
    }

    pub(crate) fn watch(
        &self,
        gw: &Gateway,
        entry: EntryRef,
        since: ViewWatch,
    ) -> Result<ViewWatchReply, ApiError> {
        if let Some(reply) = readiness(&entry, &since) {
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
                since,
                expires: now.saturating_add(WATCH_LEASE_MS),
                ready: None,
            },
        );
        Ok(ViewWatchReply {
            watch_id: Some(id),
            ..ViewWatchReply::default()
        })
    }

    pub(crate) async fn watch_result(
        &self,
        gw: &Gateway,
        entry: &EntryRef,
        id: &str,
        ms: u64,
        cancel: bool,
    ) -> ViewWatchReply {
        let clock = &*gw.ports().clock;
        let deadline = clock.monotonic_ms().saturating_add(ms);
        loop {
            let serial = entry.feed.signal.serial();
            let left = deadline.saturating_sub(clock.monotonic_ms());
            {
                let now = clock.monotonic_ms();
                let mut watches = self.watches.lock();
                watches.retain(|_, w| w.expires > now);
                let Some(watch) = watches.get_mut(id).filter(|w| Arc::ptr_eq(&w.entry, entry))
                else {
                    return ready(ViewReadiness::Closed);
                };
                if cancel {
                    watches.remove(id);
                    drop(watches);
                    entry.feed.signal.notify();
                    return ready(ViewReadiness::Cancelled);
                }
                if let Some(reply) = watch
                    .ready
                    .take()
                    .or_else(|| readiness(entry, &watch.since))
                {
                    watches.remove(id);
                    return reply;
                }
                if left == 0 {
                    return ViewWatchReply::default();
                }
                watch.expires = now.saturating_add(WATCH_LEASE_MS);
            }
            entry.feed.signal.wait(serial, clock, left).await;
        }
    }
}

impl ViewRecord {
    /// True for an app in the lists: the same owner, scope and key.
    fn is_app(&self, owner: &Owner, sid: Option<&str>, key: &str) -> bool {
        let view = &self.view;
        self.owner == *owner
            && view.session_id.as_ref().map(|sid| sid.as_str()) == sid
            && view.key.as_deref() == Some(key)
            && view.is_app()
            && view.is_archived != Some(true)
    }
}

/// The newest open app with the scope and the owner of `new` and this `key`.
fn open_app(entries: &BTreeMap<String, EntryRef>, new: &ViewRecord, key: &str) -> Option<EntryRef> {
    let sid = new.view.session_id.as_ref().map(|sid| sid.as_str());
    let is_same = |entry: &&EntryRef| {
        let row = entry.record.lock();
        row.result.is_none() && row.is_app(&new.owner, sid, key)
    };
    entries
        .values()
        .filter(is_same)
        .max_by_key(|entry| entry.record.lock().view.created_at)
        .cloned()
}

/// Give the saved picture `saved` of an app the fields that the new generation
/// declares. The value says whether the picture changed.
fn adopt(saved: &mut LiveView, new: &LiveView) -> Result<bool, ApiError> {
    let is_renamed = new.settings_name.is_some() && new.settings_name != saved.settings_name;
    let is_changed = is_renamed
        || new.title != saved.title
        || new.description != saved.description
        || new.shortcuts != saved.shortcuts
        || new.header != saved.header
        || new.icon != saved.icon
        || new.state != saved.state;
    if is_changed {
        saved.seq = next_seq(saved.seq)?;
        saved.title.clone_from(&new.title);
        saved.description.clone_from(&new.description);
        saved.shortcuts.clone_from(&new.shortcuts);
        saved.header.clone_from(&new.header);
        saved.icon = new.icon;
        saved.state.clone_from(&new.state);
    }
    if is_renamed {
        saved.settings_name.clone_from(&new.settings_name);
    }
    saved.is_stale = None;
    Ok(is_changed)
}

fn ready(readiness: ViewReadiness) -> ViewWatchReply {
    ViewWatchReply {
        readiness: Some(readiness),
        ..ViewWatchReply::default()
    }
}

fn readiness(entry: &Entry, since: &ViewWatch) -> Option<ViewWatchReply> {
    if let Some(result) = entry.result() {
        let mut reply = ready(ViewReadiness::Closed);
        reply.result = Some(result);
        Some(reply)
    } else if entry.feed.state.lock().public_cursor > since.after {
        Some(ready(ViewReadiness::Event))
    } else if entry.sequence() != since.after_seq {
        Some(ready(ViewReadiness::Changed))
    } else {
        None
    }
}
