//! Root state and message reduction. I/O runs outside this module.

pub mod cancellation;
mod draft;
pub mod ingress;
pub mod iteration;
mod mirror;
mod queue;
mod session;
mod turn;
mod voice;

pub use draft::{Draft, HISTORY_LIMIT, History};
pub use mirror::{TaskState, TeamState, ViewMsg, ViewRecord, ViewsState};
pub use queue::{Delivery, QueueCommand, QueueMsg, QueueRow, QueueState};
pub use session::{ReadPermit, RepairBaseline, RepairPart, SessionState};
pub(crate) use turn::complete_trace;
pub use turn::{ActiveTurn, Turn, TurnStatus};

pub use queue::request_body;

use crate::voice::{VoiceEffect, VoiceMsg, VoiceState};
use ingress::{Event, EventAction};
use serde_json::Value;
use std::collections::{BTreeMap, BTreeSet, VecDeque};
use vis_tui_theme::{Scheme, Theme};
use vis_tui_wire::{
    events::{Ack, ResumeStatus, Stamp, Watch},
    model::Session,
};

pub type Msg = Message;
pub type AppState = App;

#[derive(Debug)]
pub enum Message {
    Sessions(Vec<Session>),
    Opened(Session),
    OpenedAt {
        session: Session,
        data: Value,
    },
    StartLocal {
        key: String,
        project_id: Option<String>,
        workspace_root: Option<String>,
    },
    BindLocal {
        key: String,
        session: Session,
        data: Value,
        now_ms: u64,
    },
    FailLocal(String),
    ClosedSession,
    Close(String),
    Activate(String),
    DeleteSession(String),
    GroupArchived {
        id: String,
        archived: bool,
    },
    GatewayError(String),
    LaunchError(String),
    CreateStartupSession,
    Scheme(Scheme),
    Move(i32),
    Resize,
    SettingsChanged,
    /// The provider routes changed. Read the model of each open session again.
    RoutesChanged,
    FleetGap,
    StreamConnected,
    FleetAppsLoaded(Value),
    FleetAppFrame(Value),
    LocalNotice {
        text: String,
        now_ms: u64,
    },
    TimedNotice {
        text: String,
        level: &'static str,
        ttl_ms: u64,
        now_ms: u64,
    },
    ReadFleetApp {
        id: String,
        now_ms: u64,
        whole: bool,
    },
    FleetAppRead {
        id: String,
        view: Option<Value>,
        now_ms: u64,
    },
    StreamDisconnected,
    SessionNotLive {
        tab: Watch,
        missing: bool,
    },
    AttachFrames(Vec<(Stamp, Value, u64, bool)>),
    Gateway {
        event: Event,
        now_ms: u64,
    },
    Session {
        id: String,
        action: SessionMsg,
    },
    Response {
        id: String,
        epoch: u64,
        request: SessionRequest,
        result: Result<Value, String>,
        now_ms: u64,
    },
    Tick(u64),
    Voice(VoiceMsg),
}

impl Message {
    /// Map one fleet frame. A fleet frame counts on the fleet cursor, so a frame
    /// for one session keeps that session's cursor as it was.
    pub fn fleet(event: Value, now_ms: u64) -> Option<Self> {
        match event["type"].as_str() {
            Some("event.elided") => Some(Self::FleetGap),
            Some("settings.changed") => Some(Self::SettingsChanged),
            Some("view.open" | "view.patch" | "view.close") => Some(Self::FleetAppFrame(event)),
            Some("session.deleted" | "session.title_updated" | "extensions.reloaded") => {
                Some(Self::Gateway {
                    event: ingress::decode_fleet(event, now_ms),
                    now_ms,
                })
            }
            _ => None,
        }
    }
}

#[derive(Clone, Debug, PartialEq)]
pub enum SessionMsg {
    SetDraft(Draft),
    ClearDraft,
    HistoryPrevious,
    HistoryNext,
    SetSaveableCommands(BTreeSet<String>),
    RememberInput(String),
    Metadata(Value),
    Model(Value),
    Queue(QueueMsg),
    Submit {
        client_id: String,
        now_ms: u64,
    },
    Cancel {
        now_ms: u64,
    },
    TaskStopPending {
        id: String,
        pending: bool,
    },
    CancelTask(String),
    StopAllTasks(Vec<String>),
    SubmitCommand {
        text: String,
        client_id: String,
        now_ms: u64,
    },
    RestoreOwnedQueue,
    ReadOlder,
    ToggleThinkingSummary,
    View(ViewMsg),
    RequestRepair {
        now_ms: u64,
    },
}

#[derive(Clone, Debug, PartialEq)]
pub enum Effect {
    Subscribe(Vec<Watch>),
    Applied(Ack),
    ReleaseSession(String),
    DeleteUnboundSession(String),
    MarkSessionRead(String),
    RefreshFleetApps,
    ReadFleetApp {
        id: String,
        held: Option<Value>,
    },
    Session {
        id: String,
        epoch: u64,
        request: SessionRequest,
    },
}

#[derive(Clone, Debug, PartialEq)]
pub enum SessionRequest {
    Repair(RepairBaseline),
    History {
        offset: u64,
        limit: u64,
    },
    Submit {
        row: Box<QueueRow>,
    },
    Queue(QueueCommand),
    Cancel {
        turn_id: String,
        generation: u64,
    },
    CancelCurrent {
        owner_key: String,
        generation: u64,
    },
    CancelTask {
        id: String,
        before: Value,
    },
    CancelDetached,
    ProbeOwnedTurn {
        owner_key: String,
        generation: u64,
    },
    Workspace {
        before: Value,
    },
    /// Read the cached version-control state after the session opens.
    Vc,
    DrainIdle,
    Turn {
        turn_id: String,
        purpose: TurnRead,
    },
    AttachmentWords {
        turn_id: String,
        seq: i64,
    },
    View {
        id: String,
        since: i64,
        revision: u64,
    },
    RecoverView {
        id: String,
        stamp: Stamp,
        epoch: u64,
        through: u64,
        permit: ReadPermit,
    },
    ProviderLimits {
        provider: String,
        revision: u64,
    },
    RefreshModel {
        revision: u64,
    },
    Slashes {
        revision: u64,
    },
    Keybindings {
        revision: u64,
    },
    Subagents {
        revision: u64,
    },
    ToggleThinkingSummary,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum TurnRead {
    Probe {
        generation: u64,
    },
    Terminal {
        generation: u64,
        pending: Option<ReadPermit>,
    },
    Earlier {
        generation: u64,
        before: usize,
    },
    Seed {
        generation: u64,
    },
    Recovery {
        stamp: Stamp,
        trace: bool,
    },
}

#[derive(Clone, Debug, Default)]
pub struct Update {
    pub repaint: bool,
    pub effects: Vec<Effect>,
    pub voice: Vec<VoiceEffect>,
    voice_answers: Vec<(String, String)>,
    notices: Vec<Value>,
}

/// A visible tab that does not own a gateway session.
pub struct LocalTab {
    pub key: String,
    pub project_id: Option<String>,
    pub(crate) workspace_root: Option<String>,
    pub draft: Draft,
    /// `Some` only while the create request is in flight.
    pending: Option<Vec<(String, Draft)>>,
}

impl LocalTab {
    pub fn starting(&self) -> bool {
        self.pending.is_some()
    }

    pub fn pending_drafts(&self) -> impl Iterator<Item = &Draft> {
        self.pending.iter().flatten().map(|(_, draft)| draft)
    }
}

/// The status before the gateway answers or fails.
pub const CONNECTING: &str = "Connecting to the gateway…";

pub struct App {
    pub sessions: Vec<Session>,
    pub selected: usize,
    /// Compatibility summary for the skeleton's first screen.
    pub opened: Option<Session>,
    pub status: String,
    pub scheme: Scheme,
    pub theme_id: Option<String>,
    pub notices: VecDeque<Value>,
    pub voice: VoiceState,
    pub fleet_apps: crate::apps::fleet::FleetApps,
    voice_submit_serial: u64,
    tabs: Vec<String>,
    models: BTreeMap<String, SessionState>,
    locals: BTreeMap<String, LocalTab>,
    active_local: Option<String>,
    next_local: u64,
    archived_groups: BTreeSet<String>,
    reload_seen: VecDeque<String>,
    next_epoch: u64,
    recent_tabs: Vec<String>,
}

impl App {
    pub fn new(theme_id: Option<String>) -> Self {
        Self {
            sessions: Vec::new(),
            selected: 0,
            opened: None,
            status: CONNECTING.into(),
            scheme: Scheme::Light,
            theme_id,
            notices: VecDeque::new(),
            voice: VoiceState::default(),
            fleet_apps: Default::default(),
            voice_submit_serial: 0,
            tabs: Vec::new(),
            models: BTreeMap::new(),
            locals: BTreeMap::new(),
            active_local: None,
            next_local: 0,
            archived_groups: BTreeSet::new(),
            reload_seen: VecDeque::new(),
            next_epoch: 0,
            recent_tabs: Vec::new(),
        }
    }

    pub fn theme(&self) -> &'static Theme {
        Theme::resolve(self.theme_id.as_deref(), self.scheme)
    }
    pub fn selected_session(&self) -> Option<&Session> {
        self.sessions.get(self.selected)
    }
    pub fn session(&self, id: &str) -> Option<&SessionState> {
        self.models.get(id)
    }
    pub fn active_session(&self) -> Option<&SessionState> {
        self.session(&self.opened.as_ref()?.id)
    }
    /// The gateway or launch failed before a session opened.
    pub fn startup_failed(&self) -> bool {
        !self.status.is_empty() && self.status != CONNECTING
    }
    pub fn local_tab(&self) -> Option<&LocalTab> {
        self.locals.get(self.active_local.as_deref()?)
    }
    pub fn build_key(&self) -> Option<String> {
        (self.tab_count() < 8).then(|| self.next_local_key())
    }
    fn next_local_key(&self) -> String {
        format!("local:{}", self.next_local.wrapping_add(1))
    }
    fn tab_count(&self) -> usize {
        self.tabs.len() + self.locals.values().filter(|tab| tab.starting()).count()
    }
    pub fn active_project_id(&self) -> Option<&str> {
        self.active_session()
            .and_then(|session| session.project_id.as_deref())
            .or_else(|| self.local_tab()?.project_id.as_deref())
    }
    pub fn tabs(&self) -> impl Iterator<Item = &SessionState> {
        self.tabs.iter().filter_map(|id| self.models.get(id))
    }
    pub fn dirty_session_ids(&self) -> impl Iterator<Item = &str> {
        self.models
            .values()
            .filter(|s| s.draft.is_dirty())
            .map(|s| s.id.as_str())
    }

    /// Use `reduce` in a host which runs effects. This facade remains for the
    /// initial terminal theme and for callers that only need repaint intent.
    pub fn update(&mut self, message: Message) -> bool {
        self.reduce(message).repaint
    }

    /// The next retry, deferred commit, refresh, or voice clock change.
    pub fn next_tick_ms(&self, now: u64) -> Option<u64> {
        self.tabs()
            .filter_map(|session| session.next_tick_ms(now))
            .chain(self.voice.next_tick_ms())
            .min()
    }

    pub fn reduce(&mut self, message: Message) -> Update {
        self.reduce_at(message, None)
    }

    pub fn reduce_at(&mut self, message: Message, now: Option<u64>) -> Update {
        let mut out = Update::default();
        if let Some(now) = now.filter(|_| !matches!(message, Message::Tick(_))) {
            // Voice events set deadlines relative to their arrival, even after a long idle.
            self.apply_voice(VoiceMsg::Tick(now), &mut out);
        }
        match message {
            Message::Sessions(sessions) => self.set_sessions(sessions, &mut out),
            Message::Opened(session) => self.open(session, Value::Null, true, &mut out),
            Message::OpenedAt { session, data } => self.open(session, data, true, &mut out),
            Message::StartLocal {
                key,
                project_id,
                workspace_root,
            } => {
                self.next_local = self.next_local.wrapping_add(1);
                self.locals.insert(
                    key.clone(),
                    LocalTab {
                        key: key.clone(),
                        project_id,
                        workspace_root,
                        draft: Draft::default(),
                        pending: Some(Vec::new()),
                    },
                );
                self.activate_local(key, &mut out);
            }
            Message::BindLocal {
                key,
                session,
                data,
                now_ms,
            } => {
                if let Some(tab) = self.locals.remove(&key) {
                    let id = session.id.clone();
                    let foreground = self.active_local.as_deref() == Some(&key);
                    self.open(session, data, foreground, &mut out);
                    if let Some(model) = self.models.get_mut(&id) {
                        for (client_id, draft) in tab.pending.into_iter().flatten() {
                            model.action(SessionMsg::SetDraft(draft), &mut out);
                            model.action(SessionMsg::Submit { client_id, now_ms }, &mut out);
                        }
                        model.action(SessionMsg::SetDraft(tab.draft), &mut out);
                    }
                } else {
                    out.effects.push(Effect::DeleteUnboundSession(session.id));
                }
            }
            Message::FailLocal(key) => {
                if let Some(tab) = self.locals.get_mut(&key) {
                    if let Some(pending) = tab.pending.take() {
                        let mut restored = Draft::default();
                        for (_, draft) in pending {
                            restored.append(draft);
                        }
                        restored.append(std::mem::take(&mut tab.draft));
                        tab.draft = restored;
                    }
                    out.repaint = true;
                }
            }
            Message::ClosedSession => {
                if let Some(id) = self.opened.as_ref().map(|session| session.id.clone()) {
                    self.close(&id, false, &mut out);
                } else if let Some(key) = self.active_local.clone() {
                    self.close_local(&key, &mut out);
                }
            }
            Message::Close(id) => {
                if self.locals.contains_key(&id) {
                    self.close_local(&id, &mut out);
                } else {
                    self.close(&id, false, &mut out);
                }
            }
            Message::Activate(id) => {
                if self.tabs.contains(&id) {
                    self.activate(&id, &mut out);
                } else if self.locals.contains_key(&id) {
                    self.activate_local(id, &mut out);
                }
            }
            Message::DeleteSession(id) => self.close(&id, true, &mut out),
            Message::GroupArchived { id, archived } => {
                if archived {
                    self.archived_groups.insert(id.clone());
                } else {
                    self.archived_groups.remove(&id);
                }
                for session in self
                    .models
                    .values_mut()
                    .filter(|s| s.group_id.as_deref() == Some(&id))
                {
                    session.set_group_archived(archived);
                }
                out.repaint = true;
            }
            Message::CreateStartupSession => {}
            Message::GatewayError(error) | Message::LaunchError(error) => {
                out.repaint = self.status != error;
                self.status = error;
            }
            Message::Scheme(scheme) => {
                let theme = self.theme().name.as_str();
                self.scheme = scheme;
                out.repaint = self.theme().name != theme;
            }
            Message::Move(offset) => {
                let target = self
                    .selected
                    .saturating_add_signed(offset as isize)
                    .min(self.sessions.len().saturating_sub(1));
                out.repaint = self.selected != target;
                self.selected = target;
            }
            Message::Resize => out.repaint = true,
            Message::SettingsChanged => {
                for id in &self.tabs {
                    if let Some(session) = self.models.get_mut(id) {
                        session.refresh_subagents(&mut out);
                    }
                }
            }
            Message::RoutesChanged => {
                for id in &self.tabs {
                    if let Some(session) = self.models.get_mut(id) {
                        session.refresh_model(&mut out);
                    }
                }
            }
            Message::StreamConnected | Message::FleetGap => {}
            Message::FleetAppsLoaded(views) => {
                self.fleet_apps.loaded(views);
                out.repaint = true;
            }
            Message::FleetAppFrame(frame) => out.repaint = self.fleet_apps.frame(frame),
            Message::LocalNotice { text, now_ms } => {
                if self.notices.len() == 64 {
                    self.notices.pop_front();
                }
                self.notices.push_back(serde_json::json!({"id": format!("local-{now_ms}"), "text": text, "level":"info"}));
                out.repaint = true;
            }
            Message::TimedNotice {
                text,
                level,
                ttl_ms,
                now_ms,
            } => {
                if self.notices.len() == 64 {
                    self.notices.pop_front();
                }
                self.notices.push_back(serde_json::json!({"id": format!("local-{now_ms}"), "text": text, "level":level, "ttl_ms":ttl_ms}));
                out.repaint = true;
            }
            Message::ReadFleetApp { id, now_ms, whole } => {
                if self.fleet_apps.begin_read(&id, now_ms) {
                    let held = (!whole)
                        .then(|| self.fleet_apps.view(&id))
                        .flatten()
                        .cloned();
                    out.effects.push(Effect::ReadFleetApp { id, held });
                }
            }
            Message::FleetAppRead { id, view, now_ms } => {
                out.repaint = self.fleet_apps.finish_read(&id, view, now_ms);
            }
            Message::SessionNotLive { tab, missing } => {
                if let Some(session) = self
                    .models
                    .get_mut(&tab.session)
                    .filter(|m| m.epoch == tab.token)
                {
                    if missing {
                        // A missing session is gone, not waiting to reconnect.
                        self.close(&tab.session, true, &mut out);
                    } else {
                        out.repaint |= !session.team.stale
                            && self.opened.as_ref().is_some_and(|s| s.id == tab.session);
                        session.mark_not_live();
                    }
                }
            }
            Message::StreamDisconnected => {
                for id in &self.tabs {
                    if let Some(session) = self.models.get_mut(id) {
                        out.repaint |= !session.team.stale
                            && self.opened.as_ref().is_some_and(|s| s.id == *id);
                        session.mark_not_live();
                    }
                }
            }
            Message::AttachFrames(frames) => {
                for (stamp, frame, now, recovery) in frames {
                    self.attach_frame(stamp, frame, now, recovery, &mut out);
                }
            }
            Message::Gateway { event, now_ms } => self.gateway(event, now_ms, &mut out),
            Message::Session { id, action } => {
                if let Some(session) = self.models.get_mut(&id) {
                    session.action(action, &mut out);
                } else if let Some(tab) = self.locals.get_mut(&id) {
                    match action {
                        SessionMsg::SetDraft(draft) => tab.draft = draft,
                        SessionMsg::ClearDraft => tab.draft = Draft::default(),
                        SessionMsg::Submit { client_id, .. } if tab.draft.is_dirty() => {
                            if let Some(pending) = &mut tab.pending {
                                pending.push((client_id, std::mem::take(&mut tab.draft)));
                            }
                        }
                        SessionMsg::SubmitCommand {
                            text, client_id, ..
                        } => {
                            if let Some(pending) = &mut tab.pending {
                                pending.push((
                                    client_id,
                                    Draft {
                                        text,
                                        ..Draft::default()
                                    },
                                ));
                            }
                        }
                        _ => {}
                    }
                    out.repaint = true;
                }
            }
            Message::Response {
                id,
                epoch,
                request,
                result,
                now_ms,
            } => {
                if let Some(session) = self.models.get_mut(&id).filter(|s| s.epoch == epoch) {
                    session.response(request, result, now_ms, &mut out);
                }
            }
            Message::Tick(now_ms) => {
                self.apply_voice(VoiceMsg::Tick(now_ms), &mut out);
                for id in &self.tabs {
                    if let Some(s) = self.models.get_mut(id) {
                        s.tick(now_ms, &mut out);
                    }
                }
            }
            Message::Voice(message) => self.apply_voice(message, &mut out),
        }
        self.speak_live_answers(&mut out);
        for notice in std::mem::take(&mut out.notices) {
            out.repaint |= self.push_notice(notice);
        }
        out
    }

    fn set_sessions(&mut self, sessions: Vec<Session>, out: &mut Update) {
        out.repaint = self.sessions != sessions || !self.status.is_empty();
        let selected = self.selected_session().map(|s| s.id.as_str());
        self.selected = selected
            .and_then(|id| sessions.iter().position(|s| s.id == id))
            .unwrap_or(self.selected.min(sessions.len().saturating_sub(1)));
        for row in &sessions {
            if let Some(model) = self.models.get_mut(&row.id) {
                model.summary = row.clone();
            }
        }
        self.sessions = sessions;
        self.status.clear();
        self.sync_opened();
    }

    fn open(&mut self, row: Session, data: Value, foreground: bool, out: &mut Update) {
        let id = row.id.clone();
        if self.tabs.contains(&id) {
            if foreground {
                self.activate(&id, out);
            }
            return;
        }
        self.next_epoch = self.next_epoch.wrapping_add(1);
        let model = self
            .models
            .entry(id.clone())
            .or_insert_with(|| SessionState::new(row.clone()));
        model.summary = row;
        model.epoch = self.next_epoch;
        model.cursor = -1;
        let known_archived = data["group_id"]
            .as_str()
            .is_some_and(|g| self.archived_groups.contains(g));
        model.open(data, known_archived, out);
        let project_id = model.project_id.clone();
        let after_project = project_id.as_deref().and_then(|project| {
            self.tabs
                .iter()
                .rposition(|id| self.models[id].project_id.as_deref() == Some(project))
        });
        if let Some(index) = after_project {
            self.tabs.insert(index + 1, id.clone());
        } else {
            self.tabs.push(id.clone());
        }
        self.recent_tabs.push(id.clone());
        if foreground {
            self.activate(&id, out);
        }
        out.repaint = true;
        self.subscriptions(out);
    }

    fn close_local(&mut self, key: &str, out: &mut Update) {
        let Some(tab) = self.locals.remove(key) else {
            return;
        };
        if self.active_local.as_deref() == Some(key) {
            self.active_local = None;
            if let Some(id) = self
                .tabs
                .iter()
                .find(|id| self.models[*id].project_id == tab.project_id)
                .cloned()
            {
                self.activate(&id, out);
            } else {
                self.empty_project_tab(tab.project_id, tab.workspace_root, out);
            }
        }
        out.repaint = true;
    }

    fn defocus(&mut self) {
        if let Some(old) = &self.opened
            && let Some(model) = self.models.get_mut(&old.id)
        {
            model.focused = false;
        }
    }

    fn activate_local(&mut self, key: String, out: &mut Update) {
        self.defocus();
        self.opened = None;
        self.active_local = Some(key);
        self.apply_voice(VoiceMsg::SetActive(None), out);
        out.repaint = true;
    }

    fn empty_project_tab(
        &mut self,
        project_id: Option<String>,
        root: Option<String>,
        out: &mut Update,
    ) {
        if let Some(tab) = self
            .locals
            .values()
            .find(|tab| tab.project_id == project_id)
        {
            self.activate_local(tab.key.clone(), out);
            return;
        }
        let key = self.next_local_key();
        self.next_local = self.next_local.wrapping_add(1);
        self.locals.insert(
            key.clone(),
            LocalTab {
                key: key.clone(),
                project_id,
                workspace_root: root,
                draft: Draft::default(),
                pending: None,
            },
        );
        self.activate_local(key, out);
    }

    fn activate(&mut self, id: &str, out: &mut Update) {
        self.defocus();
        self.active_local = None;
        if let Some(model) = self.models.get_mut(id) {
            model.focused = true;
            out.repaint |= std::mem::take(&mut model.unread);
            let summary = Some(model.summary.clone());
            out.repaint |= self.opened != summary;
            self.opened = summary;
            let workspace = voice::workspace(model);
            self.apply_voice(VoiceMsg::SetActive(Some(workspace)), out);
            out.effects.push(Effect::MarkSessionRead(id.into()));
            self.recent_tabs.retain(|tab| tab != id);
            self.recent_tabs.insert(0, id.into());
            self.subscriptions(out);
        }
    }

    fn sync_opened(&mut self) {
        if let Some(opened) = &mut self.opened
            && let Some(s) = self.models.get(&opened.id)
        {
            opened.clone_from(&s.summary);
        }
    }

    fn close(&mut self, id: &str, delete: bool, out: &mut Update) {
        if let Some(pos) = self.tabs.iter().position(|tab| tab == id) {
            self.tabs.remove(pos);
            self.recent_tabs.retain(|tab| tab != id);
            if let Some(model) = self.models.get_mut(id) {
                model.mark_not_live();
                let workspace = voice::workspace(model);
                self.apply_voice(VoiceMsg::CloseWorkspace(workspace), out);
            }
            if self
                .voice
                .picker()
                .is_some_and(|picker| picker.session_id == id)
            {
                self.apply_voice(VoiceMsg::ClosePicker, out);
            }
            if let Some(model) = self.models.get(id)
                && model.active_turn.is_none()
                && model.queue.rows.is_empty()
                && !delete
            {
                out.effects.push(Effect::ReleaseSession(id.into()));
            }
            if self.opened.as_ref().is_some_and(|s| s.id == id) {
                let next = if delete {
                    let project = &self.models[id].project_id;
                    self.tabs
                        .iter()
                        .find(|tab| &self.models[*tab].project_id == project)
                } else {
                    self.tabs.get(pos.min(self.tabs.len().saturating_sub(1)))
                };
                if let Some(next) = next.cloned() {
                    self.activate(&next, out);
                } else if delete {
                    let removed = &self.models[id];
                    self.empty_project_tab(
                        removed.project_id.clone(),
                        removed.workspace_root.clone(),
                        out,
                    );
                } else {
                    self.defocus();
                    self.opened = None;
                }
            }
            self.subscriptions(out);
            out.repaint = true;
        }
        if delete {
            self.models.remove(id);
            self.sessions.retain(|s| s.id != id);
            self.selected = self.selected.min(self.sessions.len().saturating_sub(1));
            out.repaint = true;
        }
    }

    fn subscriptions(&self, out: &mut Update) {
        out.effects.push(Effect::Subscribe(
            self.recent_tabs
                .iter()
                .map(|id| Watch {
                    session: id.clone(),
                    token: self.models[id].epoch,
                })
                .collect(),
        ));
    }

    fn push_notice(&mut self, notice: Value) -> bool {
        let id = &notice["notice_id"];
        if notice["text"].as_str().is_none_or(|s| s.trim().is_empty())
            || (!id.is_null() && self.notices.iter().any(|n| n["notice_id"] == *id))
        {
            return false;
        }
        if self.notices.len() == 64 {
            self.notices.pop_front();
        }
        self.notices.push_back(notice);
        true
    }

    fn attach_frame(
        &mut self,
        stamp: Stamp,
        mut frame: Value,
        now: u64,
        recovery: bool,
        out: &mut Update,
    ) {
        let Some(id) = frame["session_id"].as_str().map(str::to_owned) else {
            return;
        };
        let Some(model) = self
            .models
            .get_mut(&id)
            .filter(|m| m.epoch == stamp.token && self.tabs.contains(&id))
        else {
            return;
        };
        let seq = frame["seq"].as_u64();
        match frame["type"].as_str() {
            Some("session.attached") => {
                // A snapshot and its missed events become visible together.
                let missed = frame.get_mut("missed").map(Value::take);
                model.begin_attach(stamp, &frame, recovery);
                for event in missed
                    .and_then(|v| v.as_array().cloned())
                    .unwrap_or_default()
                {
                    self.gateway(ingress::decode(event, now), now, out);
                }
                if let Some(model) = self.models.get_mut(&id) {
                    model.apply_snapshot(frame, now, out);
                }
            }
            _ => self.gateway(ingress::decode(frame, now), now, out),
        }
        if seq.is_some() {
            out.effects.push(Effect::Applied(Ack {
                session: id,
                stamp,
                seq,
                resume: ResumeStatus::Unchanged,
            }));
        }
    }

    fn gateway(&mut self, event: Event, now_ms: u64, out: &mut Update) {
        if !self.tabs.contains(&event.session_id) {
            return;
        }
        let Some(model) = self.models.get_mut(&event.session_id) else {
            return;
        };
        if !model.accepts(&event, now_ms) {
            return;
        }
        match event.action {
            EventAction::Title { id, title } => {
                if let Some(row) = self.sessions.iter_mut().find(|s| s.id == id) {
                    row.title.clone_from(&title);
                }
                if let Some(model) = self.models.get_mut(&id) {
                    model.summary.title = title;
                }
                self.sync_opened();
                out.repaint = true;
            }
            EventAction::Deleted => self.close(&event.session_id, true, out),
            EventAction::Notice(notice) => out.repaint |= self.push_notice(notice),
            EventAction::Reload(id) => {
                if let Some(id) = id {
                    if self.reload_seen.contains(&id) {
                        return;
                    }
                    if self.reload_seen.len() == 16 {
                        self.reload_seen.pop_front();
                    }
                    self.reload_seen.push_back(id);
                }
                for id in &self.tabs {
                    if let Some(model) = self.models.get_mut(id) {
                        model.refresh_extensions(out);
                    }
                }
            }
            action => model.event(action, event.seq, now_ms, out),
        }
    }
}

pub fn update(app: &mut App, msg: Msg) -> Vec<Effect> {
    app.reduce(msg).effects
}

#[cfg(test)]
mod tests;
