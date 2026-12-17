//! Foreground feature state and input adapters.

use std::{
    collections::{BTreeMap, BTreeSet},
    time::{Duration, Instant},
};

use crossterm::event::{
    Event, KeyCode, KeyEvent, KeyModifiers, MouseButton, MouseEvent, MouseEventKind,
};
use ratatui::layout::{Position, Rect};

use super::{compose::Prompt, hit::Action};
use crate::{
    agent_team::{
        self, AgentTeamMsg, AgentTeamState, Chords, TeamInput,
        background::Background,
        dock,
        model::{self, Agent, TeamClock},
    },
    dialogs::{self, Dialog, DialogsMsg, DialogsState, Key, Modal, Painted, Pointer},
    live_views::LiveViewsState,
    media::{
        self, MediaMsg, MediaState,
        artifact_inspector::{InspectorAction, InspectorMsg, Source},
    },
    navigator::{
        NavigatorState,
        browser::BrowserState,
        modal::{Intent, SidebarCommand},
    },
    network::Feature,
    settings::{SettingsState, startup},
    state::{App, Message, SessionMsg},
    transcript::{self, Effect as TranscriptEffect, FindAction, TranscriptMsg, TranscriptState},
};

#[derive(Default)]
pub struct Runtime {
    pub last_limits: super::last_limits::LastLimits,
    pub prompt: Prompt,
    pub local_command_session: Option<String>,
    pub(super) refused_keybindings: Vec<(serde_json::Value, &'static str)>,
    pub(super) palette: super::palette_action::State,
    pub dialogs: DialogsState,
    pub browser: BrowserState,
    /// The session browser catalog was read before the first open, as the reference does.
    pub(super) browser_catalog_read: bool,
    pub navigator: NavigatorState,
    pub(super) sidebar_project_tabs: BTreeMap<String, String>,
    pub launch: crate::cli::Launch,
    pub model_settings: BTreeMap<String, BTreeMap<String, serde_json::Value>>,
    pub(super) pending_models: BTreeMap<String, super::model_keys::PendingModel>,
    pub navigator_intents: BTreeMap<String, (Intent, Option<dialogs::Region>)>,
    pub metrics: Option<(String, crate::navigator::metrics::MetricsState)>,
    pub settings: SettingsState,
    pub(super) settings_edit: Option<super::settings_editor::Intent>,
    pub startup: startup::Phase,
    pub attempted_startup: bool,
    pub painted: Painted,
    pub help_scroll: usize,
    pub help_max: usize,
    pub help_prefix: bool,
    pub transcript: BTreeMap<String, TranscriptState>,
    scrollbar_grip: Option<u16>,
    pub(super) transcript_wheel: WheelMomentum,
    pub(super) live_wheel: WheelMomentum,
    pub(super) dock_wheel: WheelMomentum,
    selection_press: Option<(String, u16, Instant)>,
    selection_line: bool,
    pub team: AgentTeamState,
    pub seen_notices: BTreeSet<String>,
    pub live: BTreeMap<String, LiveViewsState>,
    pub live_panel: bool,
    pub(super) live_control: Option<super::live_keys::LiveControl>,
    pub(super) log_search_request: u64,
    pub live_band_area: Option<Rect>,
    pub agents: Vec<Agent>,
    /// The session a Council chip opened, and the session that leads back from it.
    pub return_to: Option<(String, String)>,
    pub clocks: Vec<TeamClock>,
    team_leader: Option<model::LeaderTurn>,
    pub background: Background,
    pub(super) internal_tasks_sid: Option<String>,
    pub(super) background_prefix: Option<Option<crate::composer::keymap::Group>>,
    pub(super) task_log: Option<(crate::network::TaskLog, Option<std::time::Instant>)>,
    pub background_geometry: Option<agent_team::background::Geometry>,
    pub media: MediaState,
    pub(super) background_agents: Vec<String>,
    pub cell_size: crate::media::terminal_image::Pixels,
    pub(super) inspector_session: Option<String>,
    pub(super) artifact_request_id: u64,
    pub native_images: bool,
    pub gallery: Option<media::gallery::Gallery>,
    pub(super) file_picker: Option<super::attachment_keys::FilePicker>,
    pub(super) file_picker_pending: Option<String>,
    pub show_details: bool,
    pub(super) automation: super::automations::State,
    pub(super) now_ms: u64,
    pub(super) fold_labels: Option<Vec<(char, super::hit::Disclosure, Action)>>,
    pub(super) activity_search: Option<(String, String)>,
    pub(super) staged_previews: Vec<tempfile::TempDir>,
}

#[derive(Default)]
pub struct Input {
    pub messages: Vec<Message>,
    pub requests: Vec<Feature>,
    pub open: Option<String>,
    pub copy: Option<String>,
    pub command: Option<(String, bool)>,
    pub sidebar_command: Option<SidebarCommand>,
    pub focus: Option<super::Focus>,
    pub repaint: bool,
}

impl Input {
    pub fn merge(&mut self, next: Self) {
        self.messages.extend(next.messages);
        self.requests.extend(next.requests);
        self.open = next.open.or(self.open.take());
        self.copy = next.copy.or(self.copy.take());
        self.command = next.command.or(self.command.take());
        self.focus = next.focus.or(self.focus.take());
        self.sidebar_command = next.sidebar_command.or(self.sidebar_command.take());
        self.repaint |= next.repaint;
    }
}

#[derive(Default)]
pub(super) struct WheelMomentum(Option<(i32, Instant)>);

impl WheelMomentum {
    /// A short sign reversal is a trackpad tail, not a new gesture.
    pub(super) fn step(&mut self, kind: MouseEventKind, count: i32, now: Instant) -> Option<i32> {
        let raw = match kind {
            MouseEventKind::ScrollUp => -count,
            MouseEventKind::ScrollDown => count,
            _ => return None,
        };
        let held = self.0.map_or(0, |(old, last)| {
            let elapsed = now.duration_since(last).as_millis().min(150) as i32;
            if elapsed == 150 {
                0
            } else {
                // Match Math.round, including ties towards positive infinity.
                let scaled = (old * (150 - elapsed) + 75).div_euclid(150);
                if scaled == 0 { old.signum() } else { scaled }
            }
        });
        let sum = held + raw;
        let effective = if held == 0 || raw.signum() == held.signum() {
            raw
        } else if sum != 0 && sum.signum() != held.signum() {
            sum
        } else {
            return None;
        };
        self.0 = Some((sum.clamp(-12, 12), now));
        Some(effective)
    }
}

fn drag_edge_scroll(area: Rect, row: u16) -> Option<TranscriptMsg> {
    const EDGE: u16 = 6;
    if area.height == 0 {
        return None;
    }
    if row < area.y.saturating_add(EDGE) {
        Some(TranscriptMsg::ScrollUp(usize::from(
            EDGE - row.saturating_sub(area.y),
        )))
    } else if row >= area.bottom().saturating_sub(EDGE) {
        Some(TranscriptMsg::ScrollDown(usize::from(
            EDGE - (area.bottom() - 1).saturating_sub(row),
        )))
    } else {
        None
    }
}

fn running_leader(turn: &crate::state::ActiveTurn) -> model::LeaderTurn {
    use model::{Activity, ActivityRow, Form, Step};
    let steps = turn
        .trace
        .entries()
        .into_iter()
        .map(|entry| Step {
            assistant_prose: entry.assistant_prose.or(entry
                .forms
                .is_empty()
                .then_some(entry.content_stream)
                .flatten()),
            forms: entry
                .forms
                .into_iter()
                .filter_map(|form| {
                    let rows = form
                        .activity?
                        .get("rows")?
                        .as_array()?
                        .iter()
                        .filter(|row| row["operation"] == "council.wait")
                        .map(|row| ActivityRow {
                            operation: "council.wait".into(),
                            state: row["state"].as_str().unwrap_or_default().into(),
                            duration_ms: row["duration_ms"].as_i64(),
                        })
                        .collect::<Vec<_>>();
                    (!rows.is_empty()).then_some(Form {
                        started_at_ms: form.started_at_ms,
                        activity: Activity { rows },
                    })
                })
                .collect(),
        })
        .collect();
    model::LeaderTurn {
        start: i64::try_from(turn.local_started_ms).ok(),
        steps,
        ..model::LeaderTurn::default()
    }
}

impl Runtime {
    pub(super) fn command_notice(
        &mut self,
        text: String,
        level: crate::agent_team::notifications::Level,
    ) -> Input {
        let now = self.now_ms;
        self.team.notifications.push(
            crate::agent_team::notifications::Notice {
                id: format!("command:{now}"),
                text,
                level,
                ttl_ms: Some(level.ttl()),
                ..crate::agent_team::notifications::Notice::default()
            },
            now as i64,
        );
        Input {
            repaint: true,
            ..Input::default()
        }
    }

    pub(super) fn info_notice(&mut self, text: &str, ttl: i64) {
        self.keyboard_notice(text, ttl, self.navigator.active_session.clone());
    }

    pub(super) fn global_info_notice(&mut self, text: &str, ttl: i64) {
        self.keyboard_notice(text, ttl, None);
    }

    pub(super) fn keyboard_notice(&mut self, text: &str, ttl: i64, session_id: Option<String>) {
        use crate::agent_team::notifications::{Level, Notice};
        self.team.notifications.push(
            Notice {
                id: format!("keyboard:{text}"),
                text: text.into(),
                session_id,
                level: Level::Info,
                ttl_ms: Some(ttl),
                ..Notice::default()
            },
            self.now_ms as i64,
        );
    }

    pub fn set_launch(&mut self, launch: crate::cli::Launch) {
        self.launch = launch;
    }

    pub fn sample_clock(&mut self, now: u64) {
        self.navigator.now_ms = now as i64;
        self.now_ms = now;
    }

    pub fn sync(&mut self, app: &App, now: u64) -> Input {
        self.sync_frame(app, now, true)
    }

    pub fn sync_frame(&mut self, app: &App, now: u64, project_transcript: bool) -> Input {
        self.sample_clock(now);
        self.prompt.sync(app);
        self.sync_navigator(app, now);
        let mut input = Input::default();
        if app.active_session().is_some()
            && !self.browser_catalog_read
            && self.browser.projects.is_empty()
        {
            // Rows name their project only until the catalog is known. Read it now, so the
            // first open of the session browser does not show the full location first.
            self.browser_catalog_read = true;
            input.requests.push(Feature::BrowserCatalog);
        }
        if let Some(session) = app.active_session() {
            (self.agents, self.clocks) =
                model::wire_rows(&session.team.agents, &session.team.clocks);
            self.team_leader = session
                .active_turn
                .as_ref()
                .filter(|turn| {
                    turn.turn
                        .id
                        .as_deref()
                        .is_some_and(|id| self.agents.iter().any(|a| a.current_turn() == Some(id)))
                })
                .map(running_leader);
            if !self.agents.is_empty() {
                self.team.docks.entry(session.id.clone()).or_default();
            }
            self.background_agents = session
                .tasks
                .rows
                .iter()
                .filter(|row| row["kind"] == "subagent" && row["cancel_reason"].is_null())
                .filter_map(|row| row["id"].as_str())
                .filter(|id| !session.tasks.pending.contains(*id))
                .map(str::to_owned)
                .collect();
            self.background = if model::breadcrumb(&session.id, &self.agents).is_some() {
                Background::default()
            } else {
                Background::from_wire(
                    &session.id,
                    session
                        .tasks
                        .shown(now, self.internal_tasks_sid.as_ref() == Some(&session.id)),
                    session
                        .tasks
                        .rows
                        .iter()
                        .filter(|task| task["kind"] == "subagent")
                        .count(),
                    &session.tasks.pending,
                    session.views.live.keys(),
                )
            };
            // Do not store layout in the application reducer.
            let state = self.transcript.entry(session.id.clone()).or_default();
            transcript::update(state, TranscriptMsg::Clock(now));
            if project_transcript {
                for effect in state.sync(session) {
                    self.transcript_effect(&mut input, &session.id, effect);
                }
            }
        } else {
            self.team_leader = None;
            self.agents.clear();
            self.clocks.clear();
            self.background = Background::default();
            self.background_agents.clear();
        }
        self.sync_layers(app, now);
        let keymap = self.prompt.editor.keymap();
        if self.refused_keybindings != keymap.refused
            && let Some(text) = keymap.refusal_notice()
        {
            use crate::agent_team::notifications::{Level, Notice};
            self.refused_keybindings.clone_from(&keymap.refused);
            self.team.notifications.push(
                Notice {
                    id: format!("refused-keybindings:{now}"),
                    text,
                    level: Level::Warn,
                    ttl_ms: Some(3000),
                    ..Notice::default()
                },
                now as i64,
            );
            self.team.notifications.show(
                app.active_session().map(|session| session.id.clone()),
                now as i64,
            );
        }
        // The reference leaves a completed alias visible behind a modal dialog.
        // Help is a screen toggle, so it clears the alias as soon as it opens.
        if self.dialogs.top().is_none_or(|modal| modal.id == "help")
            && !self.palette.waiting()
            && !self.automation.waiting()
            && self.file_picker_pending != self.local_command_session
            && let Some(id) = self.local_command_session.take()
        {
            self.prompt.clear_local_command(&id);
            input.messages.push(Message::Session {
                id,
                action: SessionMsg::ClearDraft,
            });
        }
        input
    }

    pub fn chords(&self) -> Chords {
        let map = self.prompt.editor.keymap();
        let chord = |id| map.chord(id).unwrap_or_default();
        Chords {
            toggle_dock: chord("toggle-agent-dock"),
            toggle_timeline: chord("toggle-agent-timeline"),
            background_tasks: chord("background-tasks"),
            background_stop_all: chord("background-stop-all"),
            open_agents: (1..=9).filter_map(|n| map.row_chord("agents", n)).collect(),
        }
    }

    pub fn team_input<'a>(
        &'a self,
        sid: &'a str,
        running_turn: Option<&'a str>,
        chords: &'a Chords,
        now: u64,
    ) -> TeamInput<'a> {
        TeamInput {
            sid,
            dock: dock::Dock {
                agents: &self.agents,
                running_turn,
                clocks: &self.clocks,
                leader: self.team_leader.as_ref(),
                now: now as i64,
                max_lines: None,
                chords,
                axis_marks: &crate::live_views::time_axis::axis_marks,
            },
        }
    }

    pub fn composer_action(
        &mut self,
        sid: Option<&str>,
        action: crate::composer::keymap::Action,
        from_key: bool,
        now: u64,
    ) -> Input {
        use crate::composer::keymap::Action;
        let mut input = Input::default();
        match action {
            Action::Verb(verb) => input.command = Some((verb, from_key)),
            Action::Command(text) => {
                if let Some(sid) = sid {
                    input.messages.push(Message::Session {
                        id: sid.into(),
                        action: self.prompt.bare_command(text, now),
                    });
                }
            }
            Action::Run(binding) => {
                if let (Some(sid), Some(extension), Some(key)) =
                    (sid, binding["extension"].as_str(), binding["key"].as_str())
                {
                    input.requests.push(Feature::RunKeybinding {
                        sid: sid.into(),
                        extension: extension.into(),
                        key: key.into(),
                        group: binding["group"].as_str().map(str::to_owned),
                        label: binding["label"].as_str().unwrap_or(key).into(),
                    });
                }
            }
        }
        input
    }

    pub fn open_help(&mut self) {
        self.help_scroll = 0;
        self.help_prefix = false;
        dialogs::update(
            &mut self.dialogs,
            DialogsMsg::Open(Modal::new("help", "Keyboard shortcuts", Dialog::Custom)),
        );
    }

    pub fn open_palette(&mut self, app: &App) {
        let session = app.active_session();
        let picker = super::palette::build(
            self.prompt.editor.keymap(),
            session.is_some_and(|s| !s.turns.is_empty()),
            session.is_some_and(|s| model::breadcrumb(&s.id, &self.agents).is_some()),
            session.is_some_and(crate::state::SessionState::thinking_summary_available),
        );
        dialogs::update(
            &mut self.dialogs,
            DialogsMsg::Open(Modal::new(
                "palette",
                "Command Palette",
                Dialog::Picker(picker),
            )),
        );
    }

    pub fn overlay_input(&mut self, event: Event, now: u64) -> Input {
        self.overlay_input_counted(event, 1, now)
    }

    pub fn overlay_input_counted(&mut self, event: Event, count: i32, now: u64) -> Input {
        if count > 1 {
            let mut input = Input::default();
            for _ in 0..count {
                input.merge(self.overlay_input(event.clone(), now));
            }
            return input;
        }
        if let Event::Paste(text) = &event
            && self
                .dialogs
                .top()
                .is_some_and(|m| m.id == crate::settings::dialog::SETTINGS_ID)
        {
            let mut input = Input::default();
            for ch in text.chars().filter(|ch| !ch.is_control()) {
                input.merge(self.settings_input(crate::settings::SettingsMsg::Search(ch)));
            }
            return input;
        }
        if self
            .dialogs
            .top()
            .is_some_and(|m| m.id == crate::navigator::modal::BROWSER_ID)
        {
            use crate::navigator::browser::BrowserMsg;
            match event {
                Event::Key(key) => return self.browser_input(BrowserMsg::Key(key)),
                Event::Paste(text) => return self.browser_input(BrowserMsg::Paste(text)),
                _ => {}
            }
        }
        let msg = match event {
            Event::Key(key)
                if key.kind != crossterm::event::KeyEventKind::Release
                    && key.code == KeyCode::Char('h')
                    && key.modifiers == KeyModifiers::CONTROL
                    && self.dialogs.top().is_some_and(|modal| {
                        modal.id == crate::navigator::modal::SIDEBAR_MENU_ID
                    }) =>
            {
                Some(DialogsMsg::Key(Key::Escape))
            }
            Event::Key(key) => Key::from_terminal(key).map(DialogsMsg::Key),
            Event::Paste(text) => Some(DialogsMsg::Key(Key::Paste(text))),
            Event::Mouse(mouse) => {
                Pointer::from_terminal(mouse).map(|pointer| DialogsMsg::Pointer {
                    pointer,
                    painted: self.painted,
                })
            }
            _ => None,
        };
        let mut input = Input {
            repaint: msg.is_some(),
            ..Input::default()
        };
        if let Some(msg) = msg {
            for effect in dialogs::update(&mut self.dialogs, msg) {
                if let Some(selected) = crate::settings::dialog::session_model_result(&effect) {
                    input.merge(self.choose_model(selected));
                    continue;
                }
                match effect {
                    dialogs::Effect::Finished {
                        id,
                        result: dialogs::DialogResult::Item(item),
                    } if id == "palette" => {
                        if item.id == "focus-attachments" {
                            crate::composer::update(
                                &mut self.prompt.editor,
                                crate::composer::ComposerMsg::FocusAttachments,
                            );
                        } else {
                            input.command = item.id.as_str().map(|verb| (verb.to_owned(), false));
                        }
                    }
                    dialogs::Effect::QueryChanged { id, query }
                        if id == super::attachment_keys::ID =>
                    {
                        self.file_query(query);
                    }
                    dialogs::Effect::CustomKey { id, key } if id == "help" => self.help_key(key),
                    dialogs::Effect::CustomKey { id, key } if id == media::gallery::ID => {
                        input.merge(self.gallery_key(key));
                    }
                    dialogs::Effect::Finished { id, .. } if id == media::gallery::ID => {
                        self.gallery = None;
                    }
                    dialogs::Effect::CustomKey { id, key } if id == "media" => {
                        input.merge(self.media_key(key))
                    }
                    dialogs::Effect::RefreshText { id } if id == "task-log" => {
                        input.requests.extend(self.poll_task_log(true));
                    }
                    dialogs::Effect::Finished { id, .. } if id == "task-log" => {
                        self.task_log = None;
                    }
                    dialogs::Effect::Finished { id, .. } if id == "media" => {
                        self.inspector_session = None;
                        media::update(&mut self.media, MediaMsg::Close);
                    }
                    dialogs::Effect::CustomKey { id, key } => {
                        input.merge(self.custom_input(&id, key))
                    }
                    dialogs::Effect::Finished { id, result } => {
                        input.merge(self.finish_dialog(&id, result))
                    }
                    _ => {}
                }
            }
        }
        input
    }

    fn help_key(&mut self, key: Key) {
        let armed = std::mem::take(&mut self.help_prefix);
        let scroll = &mut self.help_scroll;
        match key {
            Key::Escape
            | Key::Char {
                ch: 'h',
                ctrl: false,
                alt: false,
            } if armed || key == Key::Escape => {
                dialogs::update(
                    &mut self.dialogs,
                    DialogsMsg::Close(dialogs::DialogResult::Closed),
                );
            }
            Key::Char {
                ch,
                ctrl: true,
                alt: false,
            } if ch == crate::composer::keymap::prefix() => self.help_prefix = true,
            Key::Down => *scroll = scroll.saturating_add(1),
            Key::Up => *scroll = scroll.saturating_sub(1),
            Key::PageDown => *scroll = scroll.saturating_add(20),
            Key::PageUp => *scroll = scroll.saturating_sub(20),
            Key::Home => *scroll = 0,
            Key::End => *scroll = self.help_max,
            Key::Pointer(Pointer {
                kind: dialogs::PointerKind::Wheel(delta),
                ..
            }) => *scroll = scroll.saturating_add_signed(delta * 3),
            _ => {}
        }
        *scroll = (*scroll).min(self.help_max);
    }

    pub fn open_staged_attachment(&self, id: &str) -> Input {
        let Some(item) = self
            .prompt
            .editor
            .attachments
            .iter()
            .find(|item| item.id == id)
        else {
            return Input::default();
        };
        Input {
            requests: vec![Feature::OpenStagedFile(item.clone())],
            ..Input::default()
        }
    }

    pub fn inspect(&mut self, app: &App) -> Input {
        let Some(session) = app.active_session() else {
            return Input::default();
        };
        Input {
            requests: vec![self.inspect_request(session.id.clone())],
            ..Input::default()
        }
    }

    pub(super) fn inspect_request(&mut self, sid: String) -> Feature {
        self.artifact_request_id = self.artifact_request_id.wrapping_add(1);
        Feature::InspectArtifacts {
            sid,
            request_id: self.artifact_request_id,
        }
    }

    pub(super) fn show_inspector(
        &mut self,
        app: &App,
        artifacts: Result<Vec<serde_json::Value>, String>,
    ) {
        let Some(session) = app.active_session() else {
            return;
        };
        let sent = super::attachment_keys::session_pictures(
            session,
            self.transcript.get(&session.id),
            true,
        );
        self.inspector_session = Some(session.id.clone());
        let (produced, error) = match artifacts {
            Ok(rows) => (rows, None),
            Err(message) => (Vec::new(), Some(message)),
        };
        media::update(
            &mut self.media,
            MediaMsg::ShowInspector {
                staged: session.draft.attachments.clone(),
                sent,
                produced,
                error,
            },
        );
        let mut modal = Modal::new("media", "Attachments", Dialog::Custom);
        if let media::Surface::Inspector(inspector) = &self.media.surface {
            let area = self.dialogs.area;
            modal.host.content_width = Some(self.dialogs.metrics.default_width(area.width));
            modal.host.content_height = Some(
                inspector
                    .line_count()
                    .max(3)
                    .min(usize::from(area.height.saturating_sub(8).max(3))),
            );
        }
        dialogs::update(&mut self.dialogs, DialogsMsg::Open(modal));
    }

    fn media_key(&mut self, key: Key) -> Input {
        let message = match key {
            Key::Up => InspectorMsg::Up,
            Key::Down => InspectorMsg::Down,
            Key::PageUp => InspectorMsg::PageUp,
            Key::PageDown => InspectorMsg::PageDown,
            Key::Home => InspectorMsg::Home,
            Key::End => InspectorMsg::End,
            Key::Delete | Key::Backspace => InspectorMsg::Remove,
            key @ (Key::Enter
            | Key::Char {
                ch: 'o',
                ctrl: false,
                alt: false,
            }) => {
                if let media::Surface::Inspector(inspector) = &self.media.surface
                    && let Some(row) = inspector.rows.get(inspector.selected)
                    && let Some((iteration, index)) = row.mcp_app_locator()
                    && let Some(sid) = self.inspector_session.take()
                {
                    let request = Feature::OpenMcpApp {
                        sid,
                        iteration: iteration.into(),
                        index,
                    };
                    dialogs::update(
                        &mut self.dialogs,
                        DialogsMsg::Close(dialogs::DialogResult::Closed),
                    );
                    media::update(&mut self.media, MediaMsg::Close);
                    return Input {
                        requests: vec![request],
                        repaint: true,
                        ..Input::default()
                    };
                }
                if matches!(key, Key::Enter) {
                    InspectorMsg::Read
                } else {
                    InspectorMsg::External
                }
            }
            Key::Escape => {
                dialogs::update(
                    &mut self.dialogs,
                    DialogsMsg::Close(dialogs::DialogResult::Closed),
                );
                media::update(&mut self.media, MediaMsg::Close);
                self.inspector_session = None;
                return Input {
                    repaint: true,
                    ..Input::default()
                };
            }
            _ => return Input::default(),
        };
        let height = self.dialogs.top().map_or(1, |modal| {
            dialogs::measure_dialog(self.dialogs.area, modal.host, self.dialogs.metrics)
                .content
                .height
        });
        let mut input = Input {
            repaint: true,
            ..Input::default()
        };
        for effect in media::update(
            &mut self.media,
            MediaMsg::Inspector {
                msg: message,
                height,
            },
        ) {
            dialogs::update(
                &mut self.dialogs,
                DialogsMsg::Close(dialogs::DialogResult::Closed),
            );
            let media::Effect::Inspector(action) = effect else {
                continue;
            };
            let sid = self.inspector_session.take();
            match action {
                InspectorAction::Remove(row) => {
                    if let Some(id) = row.value["id"].as_str() {
                        input
                            .messages
                            .extend(self.prompt.remove(id.into(), self.now_ms).messages);
                    }
                    if let Some(sid) = sid {
                        input.requests.push(self.inspect_request(sid));
                    }
                }
                InspectorAction::Open(row) if row.source == Source::Produced => {
                    if let Some(sid) = sid {
                        input.requests.push(Feature::OpenArtifact { sid, row });
                    }
                }
                InspectorAction::Open(row) if row.source == Source::Staged => {
                    input.requests.push(Feature::OpenMedia {
                        node: serde_json::json!({"data": row.value["base64"], "media_type": row.media_type}),
                        before: false,
                    });
                }
                InspectorAction::View(row) | InspectorAction::Open(row) => {
                    input
                        .requests
                        .extend(super::attachment_keys::picture_request(&row.value));
                }
                InspectorAction::Close => {}
            }
        }
        input
    }

    pub fn apply_transcript(&mut self, sid: &str, msg: TranscriptMsg) -> Input {
        let Some(state) = self.transcript.get_mut(sid) else {
            return Input::default();
        };
        let mut input = Input {
            repaint: true,
            ..Input::default()
        };
        for effect in transcript::update(state, msg) {
            self.transcript_effect(&mut input, sid, effect);
        }
        input
    }

    pub(super) fn transcript_effect(
        &mut self,
        input: &mut Input,
        sid: &str,
        effect: TranscriptEffect,
    ) {
        match effect {
            TranscriptEffect::ReadBefore { .. } => input.messages.push(Message::Session {
                id: sid.into(),
                action: SessionMsg::ReadOlder,
            }),
            TranscriptEffect::Copy(text) => input.copy = Some(text),
            TranscriptEffect::ExportActivities(parts) => {
                input.requests.push(Feature::ExportActivities {
                    sid: sid.into(),
                    parts,
                });
            }
            TranscriptEffect::ExportActivity { id, revision } => {
                input.requests.push(Feature::ExportActivity {
                    sid: sid.into(),
                    id,
                    revision,
                })
            }
            TranscriptEffect::ReadActivity {
                id,
                after,
                revision,
                query,
            } => input.requests.push(Feature::Activity {
                sid: sid.into(),
                id,
                after,
                revision,
                query,
            }),
            TranscriptEffect::OpenLink { url, .. } | TranscriptEffect::OpenPath(url) => {
                input.requests.extend(Feature::session_link(sid, url));
            }
            TranscriptEffect::OpenSession(sid) => input.open = Some(sid),
            TranscriptEffect::OpenCouncil(target) => {
                self.return_to = Some((target.clone(), sid.into()));
                input.open = Some(target);
            }
            TranscriptEffect::OpenTable { title, csv } => {
                if !self.dialogs.is_active() {
                    dialogs::update(
                        &mut self.dialogs,
                        DialogsMsg::Open(Modal::new(
                            "transcript-table",
                            title.as_ref(),
                            Dialog::Table(dialogs::Table::from_csv(&csv)),
                        )),
                    );
                }
            }
            TranscriptEffect::OpenSavedPicture(path) => {
                input.requests.push(Feature::OpenSessionImage(path))
            }
            TranscriptEffect::Fork { session, turn } => input.requests.push(Feature::Mutate(
                vis_tui_wire::navigator::Mutation::ForkSession {
                    id: session,
                    through: Some(turn),
                },
            )),
        }
    }

    pub fn find_input(&mut self, sid: &str, event: &Event) -> Option<Input> {
        let state = self.transcript.get(sid)?;
        if !state.find.active {
            return None;
        }
        let message = match event {
            Event::Key(KeyEvent {
                code: KeyCode::Esc, ..
            }) => TranscriptMsg::Find(FindAction::Close),
            Event::Key(KeyEvent {
                code: KeyCode::Enter,
                ..
            }) => TranscriptMsg::Find(FindAction::Next),
            Event::Key(KeyEvent {
                code: KeyCode::Char('n' | 'N'),
                modifiers,
                ..
            }) if modifiers.contains(KeyModifiers::CONTROL) => {
                TranscriptMsg::Find(FindAction::Next)
            }
            Event::Key(KeyEvent {
                code: KeyCode::Char('p' | 'P'),
                modifiers,
                ..
            }) if modifiers.contains(KeyModifiers::CONTROL) => {
                TranscriptMsg::Find(FindAction::Previous)
            }
            Event::Key(KeyEvent {
                code: KeyCode::Char('c' | 'C'),
                modifiers,
                ..
            }) if modifiers.contains(KeyModifiers::ALT) => TranscriptMsg::Find(FindAction::Case),
            Event::Key(KeyEvent {
                code: KeyCode::Backspace,
                ..
            }) => {
                let mut query = state.find.query.clone();
                query.pop();
                TranscriptMsg::FindQuery(query)
            }
            Event::Key(KeyEvent {
                code: KeyCode::Char(ch),
                modifiers,
                ..
            }) if !modifiers.intersects(KeyModifiers::CONTROL | KeyModifiers::ALT) => {
                let mut query = state.find.query.clone();
                query.push(*ch);
                TranscriptMsg::FindQuery(query)
            }
            // Bracketed paste owns the composer draft, even while Find owns keys.
            Event::Paste(_) => return None,
            Event::Key(_) => return Some(Input::default()),
            _ => return None,
        };
        Some(self.apply_transcript(sid, message))
    }

    pub fn transcript_mouse(
        &mut self,
        sid: &str,
        area: Rect,
        mouse: MouseEvent,
        wheel_count: i32,
    ) -> Input {
        let Some(state) = self.transcript.get_mut(sid) else {
            return Input::default();
        };
        use super::viewport::{Bar, content};
        let needs_offset = match mouse.kind {
            MouseEventKind::Down(MouseButton::Left) => {
                Bar::new(area, state).is_some_and(|bar| bar.owns(mouse.column, mouse.row))
            }
            MouseEventKind::Drag(MouseButton::Left) => self.scrollbar_grip.is_some(),
            _ => false,
        };
        if needs_offset {
            state.finish_measurements();
        }
        if let Some(bar) = Bar::new(area, state) {
            let row = mouse.row;
            let next = match mouse.kind {
                MouseEventKind::Down(MouseButton::Left) if bar.owns(mouse.column, row) => {
                    let grip = bar.grip(row);
                    self.scrollbar_grip = Some(grip);
                    self.selection_press = None;
                    if bar.is_thumb(row) {
                        return Input::default();
                    }
                    Some(bar.position(row, grip))
                }
                MouseEventKind::Drag(MouseButton::Left) if self.scrollbar_grip.is_some() => {
                    self.scrollbar_grip.map(|grip| bar.position(row, grip))
                }
                MouseEventKind::Up(MouseButton::Left) if self.scrollbar_grip.take().is_some() => {
                    return Input::default();
                }
                _ => None,
            };
            if let Some(offset) = next {
                return self.apply_transcript(sid, TranscriptMsg::ScrollTo(offset));
            }
        } else {
            self.scrollbar_grip = None;
        }
        let track = area;
        let area = content(track);
        let pos = Position::new(mouse.column, mouse.row);
        let point = state.document_point(
            area,
            Position::new(
                mouse
                    .column
                    .clamp(area.x, area.right().saturating_sub(1).max(area.x)),
                mouse
                    .row
                    .clamp(area.y, area.bottom().saturating_sub(1).max(area.y)),
            ),
        );
        let wheel = transcript::wheel_step(area.height.into());
        let msg = match mouse.kind {
            MouseEventKind::ScrollUp | MouseEventKind::ScrollDown => {
                let Some(delta) =
                    self.transcript_wheel
                        .step(mouse.kind, wheel_count, Instant::now())
                else {
                    return Input::default();
                };
                let amount = wheel * delta.unsigned_abs() as usize;
                if delta < 0 {
                    TranscriptMsg::ScrollUp(amount)
                } else {
                    TranscriptMsg::ScrollDown(amount)
                }
            }
            MouseEventKind::Down(MouseButton::Left) => {
                let now = Instant::now();
                let control = mouse.modifiers.contains(KeyModifiers::CONTROL);
                let doubled = !control
                    && self
                        .selection_press
                        .take()
                        .is_some_and(|(previous_sid, row, at)| {
                            previous_sid == sid
                                && row == mouse.row
                                && now.duration_since(at) <= Duration::from_millis(500)
                        });
                self.selection_line = doubled;
                self.selection_press = (!doubled && !control).then(|| (sid.into(), mouse.row, now));
                if doubled {
                    TranscriptMsg::SelectLine(point)
                } else {
                    TranscriptMsg::BeginSelection(point)
                }
            }
            MouseEventKind::Moved if area.contains(pos) => {
                // Paint only when the pointer opens or closes a chip.
                let before = state.peeked().map(str::to_owned);
                transcript::update(state, TranscriptMsg::Hover(point));
                return Input {
                    repaint: state.peeked() != before.as_deref(),
                    ..Input::default()
                };
            }
            MouseEventKind::Drag(MouseButton::Left) if self.selection_line => {
                return Input::default();
            }
            MouseEventKind::Drag(MouseButton::Left) => {
                let scroll = state
                    .selection
                    .filter(|s| s.anchor.row != point.row && state.bottom() > 0)
                    .and_then(|_| {
                        drag_edge_scroll(
                            Rect {
                                height: area.height,
                                ..track
                            },
                            mouse.row,
                        )
                    });
                let mut out = self.apply_transcript(sid, TranscriptMsg::ExtendSelection(point));
                if let Some(scroll) = scroll {
                    out.merge(self.apply_transcript(sid, scroll));
                }
                return out;
            }
            MouseEventKind::Up(MouseButton::Left) => {
                let line = std::mem::take(&mut self.selection_line);
                let simple = state.selection.is_none_or(|s| s.anchor == point);
                if !line && simple {
                    let copy = area
                        .contains(pos)
                        .then(|| state.copy_bubble(point))
                        .flatten();
                    let mut out = self.apply_transcript(sid, TranscriptMsg::ClearSelection);
                    out.copy = copy;
                    return out;
                }
                if !line && state.selection.is_some() {
                    self.apply_transcript(sid, TranscriptMsg::ExtendSelection(point));
                }
                TranscriptMsg::EndSelection
            }
            _ => return Input::default(),
        };
        self.apply_transcript(sid, msg)
    }

    pub fn command(
        &mut self,
        app: &App,
        host: &mut super::ShellState,
        verb: &str,
        from_key: bool,
    ) -> Input {
        if let Some(input) = self.palette_action(app, verb) {
            return input;
        }
        let session = app.active_session();
        let sid = session.map(|s| s.id.as_str());
        let visible = usize::from(
            host.frame
                .layout
                .area(super::layout::Slot::Transcript)
                .height,
        );
        // The transcript rectangle includes two margin rows. Keep two rows of context.
        let step = visible.saturating_sub(4).max(1);
        let mut input = Input {
            repaint: true,
            ..Input::default()
        };
        let transcript = match verb {
            "toggle-help" => {
                self.open_help();
                None
            }
            "show-palette" => {
                self.open_palette(app);
                None
            }
            "show-sessions" => return self.open_browser(app),
            "automations" => return self.open_automations(),
            "switch-project" => {
                let height = host.frame.layout.area(super::layout::Slot::Overlay).height;
                let msg = if self.navigator.open {
                    crate::navigator::NavigatorMsg::Close
                } else {
                    crate::navigator::NavigatorMsg::Open {
                        focused: true,
                        height,
                    }
                };
                host.focus = if self.navigator.open {
                    super::Focus::Chat
                } else {
                    super::Focus::Sidebar
                };
                return self.navigator_input(msg);
            }
            "open-settings" | "providers" | "mcp" | "session-settings" | "group-settings"
            | "project-settings" => {
                use crate::settings::{SettingsMsg, Target};
                let scoped = match verb {
                    "session-settings" => sid.zip(Some("session")),
                    "group-settings" => session
                        .and_then(|s| s.group_id.as_deref())
                        .zip(Some("group")),
                    "project-settings" => session
                        .and_then(|s| s.project_id.as_deref())
                        .zip(Some("project")),
                    _ => None,
                };
                if scoped.is_none() && verb.ends_with("-settings") && verb != "open-settings" {
                    let scope = verb.trim_end_matches("-settings");
                    return self.command_notice(
                        format!("This session has no {scope}"),
                        crate::agent_team::notifications::Level::Warn,
                    );
                }
                return self.open_settings(SettingsMsg::Open {
                    target: scoped.map_or_else(Target::default, |(id, scope)| Target {
                        id: id.into(),
                        scope: scope.into(),
                        label: if scope == "session" {
                            app.opened
                                .as_ref()
                                .and_then(|row| row.title.clone())
                                .unwrap_or_default()
                        } else {
                            id.into()
                        },
                    }),
                    session: sid.map(str::to_owned),
                    focus: match verb {
                        "providers" => Some("Providers".into()),
                        "mcp" => Some("MCP servers".into()),
                        _ => None,
                    },
                });
            }
            "queue-edit" | "queue-send-all-now" => {
                return sid.map_or(input, |sid| {
                    super::queue::action(
                        sid,
                        if verb == "queue-edit" {
                            crate::state::QueueMsg::SelectNewest
                        } else {
                            crate::state::QueueMsg::SendNow
                        },
                    )
                });
            }
            "close-tab" => {
                input.messages.push(Message::ClosedSession);
                None
            }
            "new-session" => return self.new_session_here(app, None, self.navigator.now_ms as u64),
            "delete-session" | "archive-session" | "session-group" => {
                return session.map_or(input, |session| self.session_action(session, verb));
            }
            "session-metrics" => {
                if let Some(session) = session {
                    let sid = session.id.clone();
                    self.metrics_open(sid.clone(), session.model.as_ref());
                    input.requests.push(Feature::Navigation(
                        vis_tui_wire::navigator::Query::Usage {
                            session: sid.clone(),
                        },
                        crate::navigator::Reply::Metrics { session: sid },
                    ));
                }
                None
            }
            "cycle-model"
            | "pick-reasoning"
            | "cycle-codex-speed"
            | "cycle-verbosity"
            | "toggle-thinking-summary" => return self.model_key(sid, verb),
            "pick-model" => {
                if let Some(sid) = sid {
                    input.requests.push(Feature::Models(sid.into()));
                }
                None
            }
            "pick-file" => return self.pick_files(session),
            "focus-attachments" => return self.inspect(app),
            "view-images" | "open-newest-image" => return self.image_key(session, verb),
            "search-open" => Some(TranscriptMsg::OpenFind),
            "recenter" | "scroll-to-bottom" => Some(TranscriptMsg::Latest),
            "scroll-to-top" => Some(TranscriptMsg::Top),
            "scroll-up" => Some(TranscriptMsg::ScrollUp(step)),
            "scroll-down" => Some(TranscriptMsg::ScrollDown(step)),
            "toggle-detail-labels" => {
                if !from_key {
                    self.fold_labels = Some(super::fold_labels::freeze(&host.frame.hits));
                } else if self.fold_labels.take().is_none() {
                    let labels = super::fold_labels::freeze(&host.frame.hits);
                    if labels.is_empty() {
                        self.global_info_notice(
                            "No collapsible elements on screen to label.",
                            2000,
                        );
                    } else {
                        self.fold_labels = Some(labels);
                    }
                }
                None
            }
            "toggle-all-details" => {
                self.show_details = !self.show_details;
                Some(TranscriptMsg::SetAll(self.show_details))
            }
            "live-panel" => {
                let has_panel = sid.is_some_and(|id| {
                    self.live.get(id).is_some_and(|state| {
                        state
                            .panes
                            .iter()
                            .any(|pane| pane.placement() == "panel" && !pane.dormant())
                    })
                });
                if !has_panel {
                    self.info_notice("No view uses the side panel in this session.", 4000);
                    return input;
                }
                self.live_panel = !self.live_panel;
                host.focus = if self.live_panel {
                    super::Focus::Panel
                } else {
                    super::Focus::Chat
                };
                None
            }
            "toggle-internal-tasks" => {
                if let Some(sid) = sid {
                    self.toggle_internal_tasks(sid);
                }
                None
            }
            "background-tasks" | "background-stop-all" => {
                return self.open_background(verb == "background-stop-all");
            }
            "agent-parent" => {
                input.open = sid
                    .and_then(|sid| model::breadcrumb(sid, &self.agents))
                    .map(|b| b.parent_id);
                None
            }
            "agent-team" => return session.map_or(input, |s| self.team_key(s)),
            "toggle-agent-dock" | "toggle-agent-timeline" => {
                if let Some(sid) = sid {
                    let msg = if verb == "toggle-agent-dock" {
                        AgentTeamMsg::ToggleDock { sid }
                    } else {
                        AgentTeamMsg::ToggleTimeline { sid }
                    };
                    input.open = team_open(agent_team::update(&mut self.team, msg));
                }
                None
            }
            _ => {
                input.repaint = false;
                None
            }
        };
        if let Some((sid, msg)) = sid.zip(transcript) {
            return self.apply_transcript(sid, msg);
        }
        input
    }

    pub fn click(&mut self, app: &App, action: Action, now: u64) -> Input {
        let sid = app.active_session().map(|session| session.id.as_str());
        let mut input = Input {
            repaint: true,
            ..Input::default()
        };
        match action {
            Action::Help => self.open_help(),
            Action::Background => return self.open_background(false),
            Action::Toast { id, action } => return self.toast_input(&id, action, now),
            Action::Live { id, action } => {
                if let Some(sid) = sid {
                    return self.live_click(sid, id, action);
                }
            }
            Action::InspectAttachment(id) => {
                if let Some(row) = app.active_session().and_then(|session| {
                    session
                        .draft
                        .attachments
                        .iter()
                        .find(|row| row["id"].as_str() == Some(&id))
                }) {
                    input
                        .requests
                        .push(Feature::OpenStagedAttachment(row.clone()));
                }
            }
            Action::QueueSend { session, turn } => {
                return super::queue::action(
                    &session,
                    crate::state::QueueMsg::ToggleDeliveryFor(turn),
                );
            }
            Action::QueueSendAll { session } => {
                return super::queue::action(&session, crate::state::QueueMsg::SendNow);
            }
            Action::QueueResume { session } => {
                return super::queue::action(&session, crate::state::QueueMsg::Resume);
            }
            Action::QueueFocus { session, index } => {
                return super::queue::action(&session, crate::state::QueueMsg::FocusAt(index));
            }
            Action::QueueEditRow { session, key } => {
                return super::queue::action(&session, crate::state::QueueMsg::EditRow(key));
            }
            Action::QueueRemove { session, key } => {
                return super::queue::action(
                    &session,
                    crate::state::QueueMsg::RemoveRow { key, now_ms: now },
                );
            }
            Action::QueueEdit { session } => {
                return super::queue::action(&session, crate::state::QueueMsg::SelectNewest);
            }
            Action::Model => input.command = Some(("pick-model".into(), false)),
            Action::Reasoning => input.command = Some(("pick-reasoning".into(), false)),
            Action::ThinkingSummary => {
                input.command = Some(("toggle-thinking-summary".into(), false))
            }
            Action::SwitchSession(id) => input.open = Some(id),
            Action::CopyId(id) => input.copy = super::header::marked_session_id(&id),
            Action::RemoveAttachment(id) => {
                input.messages.extend(self.prompt.remove(id, now).messages)
            }
            Action::Transcript(
                transcript::Target::Artifact(value)
                | transcript::Target::LiveArtifact { value, .. },
            ) => {
                if let Some(sid) = sid {
                    let row = crate::media::artifact_inspector::Row::produced(&value);
                    input.requests.push(Feature::OpenArtifact {
                        sid: sid.into(),
                        row,
                    });
                }
            }
            Action::Transcript(transcript::Target::ActivitySearch(id)) => {
                if let Some(sid) = sid {
                    return self.prompt_activity_search(sid, id);
                }
            }
            Action::Transcript(target) => {
                if let Some(sid) = sid {
                    return self.apply_transcript(sid, TranscriptMsg::Activate(target));
                }
            }
            Action::Dock(action) => {
                if let Some(sid) = sid {
                    input.open = team_open(agent_team::update(
                        &mut self.team,
                        AgentTeamMsg::DockHit { sid, action },
                    ));
                }
            }
            _ => input.repaint = false,
        }
        input
    }
}

fn team_open(effects: Vec<agent_team::Effect>) -> Option<String> {
    effects.into_iter().find_map(|effect| match effect {
        agent_team::Effect::OpenSession { id } => Some(id),
        _ => None,
    })
}

#[cfg(test)]
mod artifact_tests {
    use super::*;
    use crate::network::FeatureReply;
    use serde_json::json;

    #[test]
    fn inspector_opens_the_selected_mcp_artifact_via_its_server_locator() {
        let mut app = App::new(None);
        app.reduce(Message::Opened(
            serde_json::from_value(json!({"id":"s", "status":"idle", "agent_name":"Vis", "turn_count":0, "live":false})).unwrap(),
        ));
        let mut runtime = Runtime::default();
        assert!(
            matches!(runtime.inspect(&app).requests.as_slice(), [Feature::InspectArtifacts { sid, request_id: 1 }] if sid == "s")
        );
        runtime.feature_reply(&app, FeatureReply::Artifacts {
            sid: "s".into(),
            request_id: 1,
            result: Ok(vec![json!({"media_type":"application/vnd.vis.mcp-app+json; charset=UTF-8", "filename":"App.json", "iteration_id":"i", "index":4})]),
        }, 0);
        assert!(
            matches!(runtime.media_key(Key::Enter).requests.as_slice(), [Feature::OpenMcpApp { sid, iteration, index: 4 }] if sid == "s" && iteration == "i")
        );
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn agent_team_opens_without_a_settings_request() {
        let mut app = App::new(None);
        app.reduce(Message::Opened(
            serde_json::from_value(serde_json::json!({"id":"s", "status":"idle", "agent_name":"Vis", "turn_count":0, "live":false})).unwrap(),
        ));
        let mut runtime = Runtime::default();
        let mut host = crate::shell::ShellState::default();
        let input = runtime.command(&app, &mut host, "agent-team", true);
        assert!(input.requests.is_empty());
        assert!(runtime.dialogs.is_active());
    }

    #[test]
    fn leader_note_includes_streamed_prose_before_the_step_ends() {
        let mut turn = crate::state::ActiveTurn::default();
        turn.trace
            .repair(vec![crate::state::iteration::IterationEntry {
                content_stream: Some("Reading the tests.".into()),
                ..Default::default()
            }]);
        assert_eq!(
            running_leader(&turn).row().unwrap().note,
            "Reading the tests."
        );
    }

    #[test]
    fn council_open_remembers_the_way_back() {
        let mut runtime = Runtime::default();
        let mut input = Input::default();
        runtime.transcript_effect(
            &mut input,
            "here",
            TranscriptEffect::OpenCouncil("there".into()),
        );
        assert_eq!(input.open.as_deref(), Some("there"));
        assert_eq!(
            runtime.return_to,
            Some(("there".to_owned(), "here".to_owned()))
        );
    }

    #[test]
    fn sidebar_menu_closes_on_its_help_key() {
        let mut runtime = Runtime::default();
        runtime.navigator.focused = true;
        runtime.open_navigator_modal(crate::navigator::modal::sidebar_menu());
        runtime.overlay_input(
            Event::Key(KeyEvent::new(KeyCode::Char('h'), KeyModifiers::CONTROL)),
            0,
        );
        assert!(runtime.dialogs.top().is_none());
        assert!(runtime.navigator_intents.is_empty());
        assert!(runtime.navigator.focused);
    }

    #[test]
    fn find_owns_emacs_keys_and_clears_on_abort() {
        let mut runtime = Runtime::default();
        let mut state = TranscriptState::default();
        transcript::update(
            &mut state,
            TranscriptMsg::Resize {
                columns: 60,
                rows: 20,
                answer_band: false,
            },
        );
        transcript::update(
            &mut state,
            TranscriptMsg::Replace {
                bubbles: vec![transcript::Bubble::user("turn", "one one")],
                has_older: false,
            },
        );
        transcript::update(&mut state, TranscriptMsg::OpenFind);
        transcript::update(&mut state, TranscriptMsg::FindQuery("one".into()));
        runtime.transcript.insert("sid".into(), state);
        let mut press = |code, mods| {
            assert!(
                runtime
                    .find_input("sid", &Event::Key(KeyEvent::new(code, mods)))
                    .is_some()
            );
            let find = &runtime.transcript["sid"].find;
            (
                find.index,
                find.case_sensitive,
                find.active,
                find.query.clone(),
            )
        };
        assert_eq!(press(KeyCode::Char('n'), KeyModifiers::CONTROL).0, 1);
        assert_eq!(press(KeyCode::Down, KeyModifiers::NONE).0, 1);
        assert_eq!(press(KeyCode::Char('p'), KeyModifiers::CONTROL).0, 0);
        assert!(press(KeyCode::Char('c'), KeyModifiers::ALT).1);
        assert_eq!(
            press(KeyCode::Esc, KeyModifiers::NONE),
            (0, false, false, String::new())
        );
    }

    #[test]
    fn transcript_mouse_copies_source_on_click_and_cells_on_drag() {
        let area = Rect::new(0, 0, 41, 10);
        let body = super::super::viewport::content(area);
        let mut runtime = Runtime::default();
        let mut state = TranscriptState::default();
        transcript::update(
            &mut state,
            TranscriptMsg::Resize {
                columns: body.width.into(),
                rows: 8,
                answer_band: false,
            },
        );
        transcript::update(
            &mut state,
            TranscriptMsg::Replace {
                bubbles: vec![transcript::Bubble::user("turn", "words to copy")],
                has_older: false,
            },
        );
        // Find the rendered text rather than assuming a bubble's internal offsets.
        let mut row = None;
        for y in 1..9 {
            let point = state.document_point(body, Position::new(body.x, y));
            transcript::update(&mut state, TranscriptMsg::BeginSelection(point));
            transcript::update(
                &mut state,
                TranscriptMsg::ExtendSelection(transcript::Point { col: 30, ..point }),
            );
            if state
                .copy_selection()
                .is_some_and(|text| text.contains("words to copy"))
            {
                row = Some(y);
                break;
            }
        }
        let row = row.unwrap();
        runtime.transcript.insert("sid".into(), state);
        let mut mouse = |kind, column| {
            runtime.transcript_mouse(
                "sid",
                area,
                MouseEvent {
                    kind,
                    column,
                    row,
                    modifiers: KeyModifiers::NONE,
                },
                1,
            )
        };
        mouse(MouseEventKind::Down(MouseButton::Left), body.x);
        assert_eq!(
            mouse(MouseEventKind::Up(MouseButton::Left), body.x)
                .copy
                .as_deref(),
            Some("words to copy"),
        );
        assert!(mouse(MouseEventKind::Down(MouseButton::Left), body.x + 2).repaint);
        mouse(MouseEventKind::Drag(MouseButton::Left), body.x + 32);
        assert!(
            mouse(MouseEventKind::Up(MouseButton::Left), body.x + 32)
                .copy
                .unwrap()
                .contains("rds to copy")
        );
        mouse(MouseEventKind::Down(MouseButton::Left), body.x);
        mouse(MouseEventKind::Drag(MouseButton::Left), body.x + 32);
        assert!(
            mouse(MouseEventKind::Up(MouseButton::Left), body.x + 32)
                .copy
                .unwrap()
                .contains("words to copy")
        );
        assert!(runtime.transcript["sid"].selection.is_none());
    }

    use serde_json::json;
    use vis_tui_wire::model::Session;

    #[test]
    fn ready_team_gets_a_folded_dock_and_only_task_rows_count_for_stop_all() {
        let mut app = App::new(None);
        app.reduce(Message::Opened(Session {
            id: "parent".into(),
            channel: None,
            title: None,
            agent_name: String::new(),
            turn_count: 0,
            status: "idle".into(),
            live: false,
            modified_at: None,
            created_at: None,
            favorite_rank: None,
            runtime_id: None,
        }));
        let ready = json!({
            "type": "session.detail", "session_id": "parent",
            "agents": [{"session_id":"child", "team_id":"turn", "status":"running"}],
            "tasks": [
                {"id":"t1", "session_id":"parent", "state":"running", "kind":"shell", "detached":true},
                {"id":"t2", "session_id":"parent", "state":"running", "kind":"shell", "started_at":900},
                {"id":"t3", "session_id":"parent", "state":"running", "kind":"shell", "detached":true, "origin":{"extension":"vis-lang-rust"}}
            ]
        });
        app.reduce(Message::Gateway {
            event: crate::state::ingress::decode(ready, 1000),
            now_ms: 1000,
        });
        for event in [
            json!({"type":"turn.started","turn_id":"turn","session_id":"parent"}),
            json!({"type":"content.block.delta","turn_id":"turn","session_id":"parent",
                   "iteration":1,"block_id":"reply:assistant-prose:1","field":"markdown",
                   "offset":0,"text":"Checking the worker logs."}),
        ] {
            app.reduce(Message::Gateway {
                event: crate::state::ingress::decode(event, 1000),
                now_ms: 1000,
            });
        }
        let mut runtime = Runtime::default();
        runtime.sync(&app, 1000);
        assert_eq!(runtime.team.docks["parent"].mode, dock::Mode::Folded);
        assert_eq!(runtime.background.stop_scope(), "Stop 1 task?");
        runtime.toggle_internal_tasks("parent");
        runtime.sync(&app, 1000);
        assert_eq!(runtime.background.rows.len(), 2);
        let chords = runtime.chords();
        let dock = runtime
            .team_input("parent", Some("turn"), &chords, 1000)
            .dock;
        assert_eq!(
            dock.leader.unwrap().row().unwrap().note,
            "Checking the worker logs."
        );
    }
}
