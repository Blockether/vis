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
pub use session::{RepairBaseline, SessionState};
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
    ClosedSession,
    Close(String),
    Activate(String),
    DeleteSession(String),
    GroupArchived {
        id: String,
        archived: bool,
    },
    GatewayError(String),
    Scheme(Scheme),
    Move(i32),
    Resize,
    SettingsChanged,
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
    AttachFrames(Vec<(Stamp, Value, u64)>),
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

#[derive(Clone, Debug, PartialEq)]
pub enum SessionMsg {
    SetDraft(Draft),
    ClearDraft,
    HistoryPrevious,
    HistoryNext,
    SetSaveableCommands(BTreeSet<String>),
    RememberInput(String),
    Metadata(Value),
    Queue(QueueMsg),
    Submit { client_id: String, now_ms: u64 },
    Cancel { now_ms: u64 },
    CancelTask(String),
    StopAllTasks(Vec<String>),
    RestoreOwnedQueue,
    ReadOlder,
    View(ViewMsg),
    RequestRepair { now_ms: u64 },
}

#[derive(Clone, Debug, PartialEq)]
pub enum Effect {
    Subscribe(Vec<Watch>),
    Applied(Ack),
    ReleaseSession(String),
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
    ProviderLimits {
        provider: String,
        revision: u64,
    },
    RefreshModel {
        revision: u64,
    },
    Slashes,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum TurnRead {
    Probe { generation: u64 },
    Terminal { generation: u64 },
    Earlier { generation: u64, before: usize },
    Seed { generation: u64 },
}

#[derive(Clone, Debug, Default)]
pub struct Update {
    pub repaint: bool,
    pub effects: Vec<Effect>,
    pub voice: Vec<VoiceEffect>,
    voice_answers: Vec<(String, String)>,
    notices: Vec<Value>,
}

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
            status: "Connecting to the gateway…".into(),
            scheme: Scheme::Light,
            theme_id,
            notices: VecDeque::new(),
            voice: VoiceState::default(),
            fleet_apps: Default::default(),
            voice_submit_serial: 0,
            tabs: Vec::new(),
            models: BTreeMap::new(),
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

    pub fn reduce(&mut self, message: Message) -> Update {
        let mut out = Update::default();
        match message {
            Message::Sessions(sessions) => self.set_sessions(sessions, &mut out),
            Message::Opened(session) => self.open(session, Value::Null, &mut out),
            Message::OpenedAt { session, data } => self.open(session, data, &mut out),
            Message::ClosedSession => {
                if let Some(id) = self.opened.as_ref().map(|session| session.id.clone()) {
                    self.close(&id, false, &mut out);
                }
            }
            Message::Close(id) => self.close(&id, false, &mut out),
            Message::Activate(id) => {
                if self.tabs.contains(&id) {
                    self.activate(&id, &mut out);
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
            Message::GatewayError(error) => {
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
            Message::SettingsChanged | Message::StreamConnected | Message::FleetGap => {}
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
            Message::StreamDisconnected => {
                for id in &self.tabs {
                    if let Some(session) = self.models.get_mut(id) {
                        out.repaint |= !session.team.stale
                            && self.opened.as_ref().is_some_and(|s| s.id == *id);
                        session.team.stale = true;
                    }
                }
            }
            Message::AttachFrames(frames) => {
                for (stamp, frame, now) in frames {
                    self.attach_frame(stamp, frame, now, &mut out);
                }
            }
            Message::Gateway { event, now_ms } => self.gateway(event, now_ms, &mut out),
            Message::Session { id, action } => {
                if let Some(session) = self.models.get_mut(&id) {
                    session.action(action, &mut out);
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

    fn open(&mut self, row: Session, data: Value, out: &mut Update) {
        let id = row.id.clone();
        if self.tabs.contains(&id) {
            self.activate(&id, out);
            return;
        }
        if self.tabs.len() >= 8 {
            self.status = "Too many open tabs".into();
            out.repaint = true;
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
        self.activate(&id, out);
    }

    fn activate(&mut self, id: &str, out: &mut Update) {
        if let Some(old) = &self.opened
            && let Some(model) = self.models.get_mut(&old.id)
        {
            model.focused = false;
        }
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
            if let Some(model) = self.models.get(id) {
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
                if let Some(next) = self
                    .tabs
                    .get(pos.min(self.tabs.len().saturating_sub(1)))
                    .cloned()
                {
                    self.activate(&next, out);
                } else {
                    self.opened = None;
                    if let Some(model) = self.models.get_mut(id) {
                        model.focused = false;
                    }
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

    fn attach_frame(&mut self, stamp: Stamp, mut frame: Value, now: u64, out: &mut Update) {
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
                model.begin_attach(stamp, &frame);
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
