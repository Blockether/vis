//! Team, background task, and notification surfaces.

#[path = "agent_team/background.rs"]
pub mod background;
#[path = "agent_team/card.rs"]
pub mod card;
#[path = "agent_team/details.rs"]
pub mod details;
#[path = "agent_team/dock.rs"]
pub mod dock;
#[path = "agent_team/model.rs"]
pub mod model;
#[path = "agent_team/notifications.rs"]
pub mod notifications;
#[path = "agent_team/paint.rs"]
mod paint;
#[path = "agent_team/toasts.rs"]
pub mod toasts;

use background::{Background, Geometry, Popover, Task};
use model::{Agent, Row};
use notifications::{Notice, Notifications};
use ratatui::{buffer::Buffer, layout::Rect};
use serde::Deserialize;
use std::collections::BTreeMap;
use toasts::{LinkTarget, ToastAction};
use vis_tui_theme::Palette;

/// The shell resolves these labels with the composer keymap. Input is normalized here.
#[derive(Clone, Debug, Default, PartialEq, Eq, Deserialize)]
#[serde(default)]
pub struct Chords {
    pub toggle_dock: String,
    pub toggle_timeline: String,
    pub background_tasks: String,
    pub background_stop_all: String,
    pub open_agents: Vec<String>,
}

pub fn background_chip(dock: &Background, chords: &Chords) -> Option<String> {
    (!dock.rows.is_empty()).then(|| {
        format!(
            "■ {} background ({})",
            dock.rows.len(),
            chords.background_tasks
        )
    })
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Effect {
    OpenSession { id: String },
    RefreshTeam { sid: String },
    CancelTask { sid: String, id: String },
    StopAll { sid: String },
    OpenTaskLog { sid: String, row: Box<Task> },
    OpenView { id: String },
    OpenLink(LinkTarget),
}

#[derive(Clone, Debug, Default)]
pub struct AgentTeamState {
    /// A dock keeps its scroll and fold state across session switches.
    pub docks: BTreeMap<String, dock::DockState>,
    pub popover: Popover,
    pub notifications: Notifications,
}

#[derive(Debug)]
pub enum AgentTeamMsg<'a> {
    ToggleDock {
        sid: &'a str,
    },
    ToggleTimeline {
        sid: &'a str,
    },
    ScrollDock {
        sid: &'a str,
        rows: usize,
        delta: isize,
    },
    OpenAgent {
        agents: &'a [Agent],
        turn: Option<&'a str>,
        digit: usize,
    },
    DockHit {
        sid: &'a str,
        action: dock::Action,
    },
    ShowBackground {
        confirm: bool,
    },
    BackgroundChanged {
        dock: &'a Background,
        now: i64,
        cols: u16,
    },
    BackgroundInput {
        key: background::Input,
        dock: &'a Background,
        geometry: Option<Geometry>,
        chords: &'a Chords,
    },
    Notice {
        notice: Notice,
        now: i64,
    },
    ShowNotices {
        sid: Option<String>,
        now: i64,
    },
    Tick {
        now: i64,
    },
    ClearNotices,
    Toast {
        id: &'a str,
        action: ToastAction,
        now: i64,
    },
}

pub fn update(state: &mut AgentTeamState, msg: AgentTeamMsg<'_>) -> Vec<Effect> {
    fn dock<'a>(state: &'a mut AgentTeamState, sid: &str) -> &'a mut dock::DockState {
        state.docks.entry(sid.to_owned()).or_default()
    }
    match msg {
        AgentTeamMsg::ToggleDock { sid } => dock(state, sid).toggle(),
        AgentTeamMsg::ToggleTimeline { sid } => dock(state, sid).switch(),
        AgentTeamMsg::ScrollDock { sid, rows, delta } => dock(state, sid).scroll(rows, delta),
        AgentTeamMsg::OpenAgent {
            agents,
            turn,
            digit,
        } => {
            if (1..=9).contains(&digit)
                && let Some(id) = model::dock_rows(agents, turn)
                    .get(digit - 1)
                    .and_then(Row::session_to_open)
            {
                return vec![Effect::OpenSession { id: id.into() }];
            }
        }
        AgentTeamMsg::DockHit { sid, action } => match action {
            dock::Action::Toggle => dock(state, sid).toggle(),
            dock::Action::Switch => dock(state, sid).switch(),
            dock::Action::Agent(id) => return vec![Effect::OpenSession { id }],
            dock::Action::Scroll => (),
        },
        AgentTeamMsg::ShowBackground { confirm } => state.popover.show(confirm),
        AgentTeamMsg::BackgroundChanged { dock, now, cols } => {
            state.popover.reconcile(dock, now, cols)
        }
        AgentTeamMsg::BackgroundInput {
            key,
            dock,
            geometry,
            chords,
        } => return state.popover.input(key, dock, geometry, chords),
        AgentTeamMsg::Notice { notice, now } => state.notifications.push(notice, now),
        AgentTeamMsg::ShowNotices { sid, now } => state.notifications.show(sid, now),
        AgentTeamMsg::Tick { now } => state.notifications.tick(now),
        AgentTeamMsg::ClearNotices => state.notifications.clear(),
        AgentTeamMsg::Toast { id, action, now } => match action {
            ToastAction::Dismiss => {
                state.notifications.dismiss(id, now);
            }
            ToastAction::Next => {
                state.notifications.page(id, 1, now);
            }
            ToastAction::Link(target) => return vec![Effect::OpenLink(target)],
        },
    }
    Vec::new()
}

pub struct TeamInput<'a> {
    pub sid: &'a str,
    pub dock: dock::Dock<'a>,
}

pub fn render(
    area: Rect,
    buffer: &mut Buffer,
    state: &AgentTeamState,
    input: &TeamInput<'_>,
    palette: &dyn Palette,
) -> Vec<dock::Hit> {
    let default = dock::DockState::default();
    dock::render(
        area,
        buffer,
        state.docks.get(input.sid).unwrap_or(&default),
        &input.dock,
        palette,
    )
}

/// Speaker data for the first row of a transcript bubble. The transcript adds its metadata.
pub struct Speaker<'a> {
    pub name: &'a str,
    pub request_kind: Option<&'a str>,
    pub thread: Option<u64>,
    pub assistant: bool,
    pub queued: bool,
}

pub fn render_speaker(
    area: Rect,
    buffer: &mut Buffer,
    speaker: &Speaker<'_>,
    palette: &dyn Palette,
) {
    let mut paint = paint::Paint {
        area,
        buffer,
        palette,
    };
    let role = if speaker.queued {
        "dialog-hint"
    } else if speaker.assistant {
        "ai-role-fg"
    } else {
        "user-role-fg"
    };
    let style = paint.style(role, "terminal-bg").add_modifier(paint::BOLD);
    let label = model::speaker_label(
        speaker.name,
        speaker.request_kind,
        speaker.thread,
        speaker.assistant,
        speaker.queued,
        usize::from(area.width),
    );
    paint.text(0, 0, &label, style);
}
