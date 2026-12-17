//! Foreground team, live view, and media layers.

use crossterm::event::{Event, KeyCode, KeyModifiers, MouseEventKind};
use ratatui::{
    buffer::Buffer,
    layout::{Position, Rect},
};
use serde_json::Value;
use vis_tui_theme::Palette;

use crate::{
    agent_team::{
        self, AgentTeamMsg, background,
        notifications::{Lane, Notice},
        toasts,
    },
    dialogs::{self, Dialog, DialogsMsg, Modal},
    live_views::{self, LiveViewsMsg, form::FormKey, layout::Control, model, paint},
    media::{self, MediaMsg},
    network::Feature,
    state::{App, Message, SessionMsg, SessionState},
};

use super::{
    hit::{Action, HitMap},
    layout::{Layout, Slot},
    runtime::{Input, Runtime},
};

fn cancel_background(input: &mut Input, sid: &str, id: &str) {
    input.messages.push(Message::Session {
        id: sid.into(),
        action: SessionMsg::TaskStopPending {
            id: id.into(),
            pending: true,
        },
    });
    input.requests.push(Feature::CancelTask {
        sid: sid.into(),
        id: id.into(),
    });
}

impl Runtime {
    /// Fast ticks animate live views; slow ticks update visible team clocks.
    pub fn visible_motion(&self, sid: &str, now: u64) -> (bool, bool) {
        if self.dialogs.is_active() {
            return (false, false);
        }
        let live = self.live.get(sid).is_some_and(|state| {
            state.panes.iter().any(|pane| {
                let shown = if pane.placement() == "panel" {
                    self.live_panel
                        && !state.panel.folded.contains(pane.id())
                        && state.panel.tab.as_ref().is_none_or(|tab| {
                            live_views::layout::flat(&pane.view["extension"]) == *tab
                        })
                } else {
                    pane.viewer
                };
                shown && pane.animates(now as i64)
            })
        });
        let team = self.team.docks.get(sid).is_some_and(|dock| {
            self.clocks
                .iter()
                .any(|clock| clock.busy_started_at.is_some())
                || (dock.mode != agent_team::dock::Mode::Folded
                    && self
                        .agents
                        .iter()
                        .any(|agent| agent.busy_started_at.is_some()))
        });
        (live, team)
    }

    pub fn sync_layers(&mut self, app: &App, now: u64) {
        let now = now as i64;
        let sid = app.active_session().map(|session| session.id.clone());
        let notifications = &mut self.team.notifications;
        notifications.show(sid.clone(), now);
        let mut pushed = false;
        for notice in &app.notices {
            let Some(id) = notice["notice_id"]
                .as_str()
                .or_else(|| notice["id"].as_str())
            else {
                continue;
            };
            if self.seen_notices.insert(id.to_owned()) {
                let mut row = notice.clone();
                row["id"] = Value::String(id.into());
                if let Ok(notice) = Notice::from_wire(row) {
                    notifications.push(notice, now);
                    pushed = true;
                }
            }
        }
        if pushed {
            // Start the newly shown page's clock in the frame that first paints it.
            notifications.show(sid, now);
        }
        if let Some(session) = app.active_session() {
            self.sync_live(session, now);
        }
        if self.team.popover.open {
            self.team
                .popover
                .reconcile(&self.background, self.dialogs.area.width);
        }
    }

    fn sync_live(&mut self, session: &SessionState, now: i64) {
        let state = self.live.entry(session.id.clone()).or_default();
        state.now_ms = now;
        for (id, record) in &session.views.live {
            if let Some(pane) = state.panes.iter_mut().find(|pane| pane.id() == id) {
                for patch in &record.patches {
                    let _ = pane.patch(patch);
                }
                if record.seq > pane.view["seq"].as_i64().unwrap_or_default()
                    && record.patches.is_empty()
                {
                    pane.replace_view(view_value(id, &record.data, record.seq));
                }
            } else {
                let seq = record.data["seq"]
                    .as_i64()
                    .or_else(|| record.data["last_seq"].as_i64())
                    .unwrap_or_default();
                let mut pane = live_views::Pane::opened(view_value(id, &record.data, seq));
                for patch in &record.patches {
                    let _ = pane.patch(patch);
                }
                state.panes.push(pane);
            }
        }
        for pane in &mut state.panes {
            if session.views.live.contains_key(pane.id()) || pane.settlement.is_some() {
                continue;
            }
            if let Some(row) = session.views.recorded.iter().rev().find(|r| {
                r["view_id"]
                    .as_str()
                    .or_else(|| r["id"].as_str())
                    .or_else(|| r["view"]["view_id"].as_str())
                    .or_else(|| r["view"]["id"].as_str())
                    == Some(pane.id())
            }) {
                for patch in row["patches"].as_array().into_iter().flatten() {
                    let _ = pane.patch(patch);
                }
                pane.settle(
                    row.get("result").unwrap_or(row),
                    row["ended_at"].as_i64().unwrap_or(now),
                );
            } else {
                pane.settle(&Value::Null, now);
            }
        }
        let request = session.views.input.last();
        let request_id = |request: &Value| {
            request["id"]
                .as_str()
                .or_else(|| request["request_id"].as_str())
                .unwrap_or_default()
                .to_owned()
        };
        if state.form.as_ref().map(|form| form.id().to_owned()) != request.map(request_id) {
            state.form = request.map(|request| {
                let mut request = request.clone();
                request["id"] = Value::String(request_id(&request));
                live_views::form::FormState::new(request)
            });
        }
    }

    pub fn open_agent(&mut self, app: &App, digit: usize) -> Input {
        let turn = app
            .active_session()
            .and_then(|s| s.active_turn.as_ref()?.turn.id.as_deref());
        let effects = agent_team::update(
            &mut self.team,
            AgentTeamMsg::OpenAgent {
                agents: &self.agents,
                turn,
                digit,
            },
        );
        self.team_effects(effects)
    }

    pub(super) fn toggle_internal_tasks(&mut self, sid: &str) {
        self.internal_tasks_sid =
            (self.internal_tasks_sid.as_deref() != Some(sid)).then(|| sid.to_owned());
    }

    pub fn open_background(&mut self, confirm: bool) -> Input {
        self.background_prefix = None;
        if self.team.popover.open && !confirm {
            return self.background_input(background::Input::Toggle);
        }
        if self.background.rows.is_empty() {
            return Input::default();
        }
        agent_team::update(&mut self.team, AgentTeamMsg::ShowBackground { confirm });
        self.team
            .popover
            .reconcile(&self.background, self.dialogs.area.width);
        Input {
            repaint: true,
            ..Input::default()
        }
    }

    pub fn background_event(&mut self, event: &Event) -> Option<Input> {
        if !self.team.popover.open || self.dialogs.is_active() {
            return None;
        }
        let key = match event {
            Event::Key(key) => {
                use crate::composer::keymap::{self, Action};
                let mut prefix = self.background_prefix.take();
                if key.code == KeyCode::Char(keymap::prefix())
                    && key.modifiers == KeyModifiers::CONTROL
                {
                    self.background_prefix = Some(None);
                    return Some(Input::default());
                }
                if let KeyCode::Char(ch) = key.code
                    && key.modifiers.is_empty()
                    && let Some(group) = prefix.take()
                {
                    let keymap = self.prompt.editor.keymap();
                    if group.is_none()
                        && let Some(group) = keymap.group(ch)
                    {
                        self.background_prefix = Some(Some(group));
                        return Some(Input::default());
                    }
                    if let Some(binding) = keymap.lookup(group.as_ref(), ch)
                        && let Action::Verb(verb) = &binding.action
                    {
                        if verb == "background-tasks" {
                            return Some(self.open_background(false));
                        }
                        if verb == "toggle-internal-tasks" {
                            let sid = self.background.sid.clone();
                            self.toggle_internal_tasks(&sid);
                            return Some(self.open_background(false));
                        }
                        if verb == "background-stop-all" {
                            return Some(self.open_background(true));
                        }
                    }
                }
                match key.code {
                    KeyCode::Up => background::Input::Up,
                    KeyCode::Down => background::Input::Down,
                    KeyCode::Enter => background::Input::Open,
                    KeyCode::Esc => background::Input::Escape,
                    KeyCode::Char('x') if !key.modifiers.contains(KeyModifiers::CONTROL) => {
                        background::Input::Stop
                    }
                    KeyCode::Char('g') if key.modifiers.contains(KeyModifiers::CONTROL) => {
                        background::Input::Escape
                    }
                    _ => return Some(Input::default()),
                }
            }
            Event::Paste(_) => return Some(Input::default()),
            Event::Mouse(mouse) => match mouse.kind {
                MouseEventKind::Down(_) => background::Input::Press {
                    x: mouse.column.into(),
                    y: mouse.row.into(),
                },
                // The modal owns the pointer. In particular, an unpaired
                // release cannot activate a hit in the covered chat.
                _ => return Some(Input::default()),
            },
            _ => return None,
        };
        Some(self.background_input(key))
    }

    fn background_input(&mut self, key: background::Input) -> Input {
        let chords = self.chords();
        let effects = agent_team::update(
            &mut self.team,
            AgentTeamMsg::BackgroundInput {
                key,
                dock: &self.background,
                geometry: self.background_geometry,
                chords: &chords,
            },
        );
        self.team_effects(effects)
    }

    pub fn toast_input(&mut self, id: &str, action: toasts::ToastAction, now: u64) -> Input {
        let effects = agent_team::update(
            &mut self.team,
            AgentTeamMsg::Toast {
                id,
                action,
                now: now as i64,
            },
        );
        self.team_effects(effects)
    }

    fn team_effects(&mut self, effects: Vec<agent_team::Effect>) -> Input {
        let mut input = Input {
            repaint: true,
            ..Input::default()
        };
        for effect in effects {
            use agent_team::Effect::*;
            match effect {
                OpenSession { id } => input.open = Some(id),
                CancelTask { sid, id } => cancel_background(&mut input, &sid, &id),
                StopAll { sid } if sid == self.background.sid => {
                    for id in self
                        .background
                        .rows
                        .iter()
                        .filter(|row| {
                            row.cancel_reason.is_none()
                                && !self.background.pending.contains(&row.id)
                        })
                        .map(|row| &row.id)
                        .chain(&self.background_agents)
                    {
                        cancel_background(&mut input, &sid, id);
                    }
                }
                OpenTaskLog { sid, row } => {
                    let title = row.label().to_owned();
                    let log = crate::network::TaskLog {
                        sid,
                        id: row.id,
                        title,
                    };
                    self.task_log = Some((log.clone(), None));
                    input.requests.push(Feature::TaskLog(log))
                }
                OpenView { id } => input.merge(
                    self.live_input(&self.background.sid.clone(), LiveViewsMsg::OpenViewer(id)),
                ),
                OpenLink(link) => input.merge(self.toast_link(link)),
                _ => {}
            }
        }
        input
    }

    fn toast_link(&self, link: toasts::LinkTarget) -> Input {
        let target = match link {
            toasts::LinkTarget::Path(path) | toasts::LinkTarget::Url(path) => path,
        };
        Input {
            requests: vec![Feature::OpenTarget(target)],
            ..Input::default()
        }
    }

    pub fn dock_event(
        &mut self,
        app: &App,
        slot: Slot,
        event: &Event,
        wheel_count: i32,
    ) -> Option<Input> {
        if slot != Slot::Dock {
            return None;
        }
        let Event::Mouse(mouse) = event else {
            return None;
        };
        if !matches!(
            mouse.kind,
            MouseEventKind::ScrollUp | MouseEventKind::ScrollDown
        ) {
            return None;
        }
        let session = app.active_session()?;
        let mut input = Input::default();
        if let Some(delta) =
            self.dock_wheel
                .step(mouse.kind, wheel_count, std::time::Instant::now())
        {
            let turn = session
                .active_turn
                .as_ref()
                .and_then(|a| a.turn.id.as_deref());
            let rows = agent_team::model::dock_rows(&self.agents, turn).len();
            let before = self
                .team
                .docks
                .get(&session.id)
                .map_or(0, |dock| dock.offset);
            agent_team::update(
                &mut self.team,
                AgentTeamMsg::ScrollDock {
                    sid: &session.id,
                    rows,
                    delta: delta as isize,
                },
            );
            input.repaint = self
                .team
                .docks
                .get(&session.id)
                .is_some_and(|dock| dock.offset != before);
        }
        Some(input)
    }

    pub fn live_event(
        &mut self,
        sid: &str,
        slot: Slot,
        event: &Event,
        wheel_count: i32,
    ) -> Option<Input> {
        let state = self.live.get(sid)?;
        if let Event::Mouse(mouse) = event {
            if slot != Slot::Panel
                && !self
                    .live_band_area
                    .is_some_and(|area| area.contains(Position::new(mouse.column, mouse.row)))
            {
                return None;
            }
            let delta = match mouse.kind {
                MouseEventKind::ScrollUp => -3,
                MouseEventKind::ScrollDown => 3,
                _ => return None,
            };
            let id = if slot == Slot::Panel {
                state.panel.selected.as_deref()
            } else {
                state.panes.iter().rev().find(|p| p.viewer).map(|p| p.id())
            }?;
            let id = id.to_owned();
            let delta = if slot == Slot::Panel {
                delta * wheel_count as isize
            } else {
                let Some(ticks) =
                    self.live_wheel
                        .step(mouse.kind, wheel_count, std::time::Instant::now())
                else {
                    return Some(Input::default());
                };
                let height = self
                    .live_band_area
                    .map_or(0, |area| usize::from(area.height));
                ticks as isize * crate::transcript::wheel_step(height) as isize
            };
            return Some(self.live_input(sid, LiveViewsMsg::Scroll { id, delta }));
        }
        let form = state.form.is_some();
        if form && !self.prompt.prefix_input(event) {
            return Some(Self::form_key(event).map_or_else(Input::default, |key| {
                self.live_input(sid, LiveViewsMsg::FormKey(key))
            }));
        }
        if self.prompt.prefix_input(event) && form {
            return None;
        }
        if slot == Slot::Panel
            && let Some(input) = self.live_panel_key(sid, event)
        {
            return Some(input);
        }
        let state = self.live.get(sid)?;
        if let Some((id, search)) = state.panes.iter().rev().find_map(|pane| {
            pane.log_search
                .as_ref()
                .map(|search| (pane.id().to_owned(), search))
        }) {
            let request_id = self.log_search_request.wrapping_add(1);
            let Some(message) = Self::live_search_message(id, search, event, request_id) else {
                return Some(Input::default());
            };
            if matches!(message, LiveViewsMsg::LogSearchRequest { .. }) {
                self.log_search_request = request_id;
            }
            return Some(self.live_input(sid, message));
        }
        let state = self.live.get(sid)?;
        if let Some(id) = state
            .panes
            .iter()
            .rev()
            .find(|p| p.stop.is_some())
            .map(|p| p.id().to_owned())
        {
            return Some(Self::form_key(event).map_or_else(Input::default, |key| {
                self.live_input(sid, LiveViewsMsg::StopKey { id, key })
            }));
        }
        self.live_viewer_key(sid, event)
    }

    fn form_key(event: &Event) -> Option<FormKey> {
        Some(match event {
            Event::Paste(text) => FormKey::Paste(text.clone()),
            Event::Key(key) => match key.code {
                KeyCode::Tab | KeyCode::Down => FormKey::Next,
                KeyCode::BackTab | KeyCode::Up => FormKey::Prev,
                KeyCode::Left => FormKey::Left,
                KeyCode::Right => FormKey::Right,
                KeyCode::Home => FormKey::Home,
                KeyCode::End => FormKey::End,
                KeyCode::PageUp => FormKey::PageUp,
                KeyCode::PageDown => FormKey::PageDown,
                KeyCode::Enter
                    if key
                        .modifiers
                        .intersects(KeyModifiers::CONTROL | KeyModifiers::ALT) =>
                {
                    FormKey::Submit
                }
                KeyCode::Enter => FormKey::Enter,
                KeyCode::Esc => FormKey::Cancel,
                KeyCode::Backspace => FormKey::Backspace,
                KeyCode::Delete => FormKey::Delete,
                KeyCode::Char('g' | 'G') if key.modifiers.contains(KeyModifiers::CONTROL) => {
                    FormKey::Cancel
                }
                KeyCode::Char('s' | 'S') if key.modifiers.contains(KeyModifiers::CONTROL) => {
                    FormKey::Submit
                }
                KeyCode::Char(ch)
                    if !ch.is_control() && !key.modifiers.contains(KeyModifiers::CONTROL) =>
                {
                    FormKey::Char(ch)
                }
                _ => return None,
            },
            _ => return None,
        })
    }

    fn live_search_message(
        id: String,
        search: &live_views::LogSearch,
        event: &Event,
        request_id: u64,
    ) -> Option<LiveViewsMsg> {
        let from = match event {
            Event::Key(key) => match (key.code, key.modifiers) {
                (KeyCode::Esc, _) | (KeyCode::Char('g'), KeyModifiers::CONTROL) => {
                    return Some(LiveViewsMsg::LogSearchClose(id));
                }
                (KeyCode::Enter, _) => 0,
                (KeyCode::PageUp | KeyCode::PageDown, _) if search.requested.is_none() => {
                    let next = key.code == KeyCode::PageDown;
                    let page = search.page.as_ref()?;
                    let offset = if let Some(offsets) = page["page_offsets"].as_array() {
                        offsets.get(usize::from(next))?.as_u64()?
                    } else {
                        let from = page["from"].as_u64().unwrap_or(0);
                        let offset = if next {
                            from.checked_add(vis_tui_wire::VIEW_LOG_SEARCH_PAGE_SIZE as u64)?
                        } else {
                            from.checked_sub(vis_tui_wire::VIEW_LOG_SEARCH_PAGE_SIZE as u64)?
                        };
                        (offset < page["matched"].as_u64().unwrap_or(0)).then_some(offset)?
                    };
                    usize::try_from(offset).ok()?
                }
                (KeyCode::Up | KeyCode::Down, _) => {
                    let delta = if key.code == KeyCode::Up { -1 } else { 1 };
                    return Some(LiveViewsMsg::Scroll { id, delta });
                }
                (KeyCode::Backspace, _) => {
                    let mut query = search.query.clone();
                    query.pop();
                    return Some(LiveViewsMsg::LogSearchQuery { id, query });
                }
                (KeyCode::Char(ch), modifiers)
                    if !ch.is_control()
                        && !modifiers.intersects(KeyModifiers::CONTROL | KeyModifiers::ALT) =>
                {
                    let mut query = search.query.clone();
                    query.push(ch);
                    return Some(LiveViewsMsg::LogSearchQuery { id, query });
                }
                _ => return None,
            },
            Event::Paste(text) => {
                let mut query = search.query.clone();
                query.extend(text.chars().filter(|ch| !ch.is_control()));
                return Some(LiveViewsMsg::LogSearchQuery { id, query });
            }
            _ => return None,
        };
        Some(LiveViewsMsg::LogSearchRequest {
            id,
            request_id,
            from,
        })
    }

    pub fn live_click(&mut self, sid: &str, id: String, action: paint::Action) -> Input {
        let Some(state) = self.live.get_mut(sid) else {
            return Input::default();
        };
        let message = match action {
            paint::Action::Minimize => LiveViewsMsg::Minimize(id),
            paint::Action::Restore | paint::Action::Row(Control::Restore) => {
                LiveViewsMsg::Restore(id)
            }
            paint::Action::OpenViewer => LiveViewsMsg::OpenViewer(id),
            paint::Action::Close => {
                if state
                    .panes
                    .iter()
                    .any(|pane| pane.id() == id && pane.viewer)
                {
                    LiveViewsMsg::CloseViewer(id)
                } else if state
                    .panes
                    .iter()
                    .any(|pane| pane.id() == id && pane.settlement.is_some())
                {
                    LiveViewsMsg::Reopen(id)
                } else {
                    LiveViewsMsg::ArmStop(id)
                }
            }
            paint::Action::Fold => {
                if !state.panel.folded.remove(&id) {
                    state.panel.folded.insert(id);
                }
                return Input {
                    repaint: true,
                    ..Input::default()
                };
            }
            paint::Action::Tab(tab) => {
                state.panel.tab = Some(tab);
                return Input {
                    repaint: true,
                    ..Input::default()
                };
            }
            paint::Action::Row(Control::Expand(node)) => LiveViewsMsg::Expand { id, node },
            paint::Action::Row(Control::ExpandGroup { node, group }) => {
                if let Some(pane) = state.panes.iter_mut().find(|pane| pane.id() == id) {
                    let pair = (node, group);
                    if !pane.groups.remove(&pair) {
                        pane.groups.insert(pair);
                    }
                }
                return Input {
                    repaint: true,
                    ..Input::default()
                };
            }
            paint::Action::Row(Control::SearchLog(node)) => {
                if !state
                    .panes
                    .iter()
                    .any(|pane| pane.id() == id && pane.placement() != "panel")
                {
                    return Input::default();
                }
                LiveViewsMsg::LogSearchOpen { id, node }
            }
            paint::Action::Row(Control::Tab { node, child }) => {
                let repaint = state
                    .panes
                    .iter_mut()
                    .find(|pane| pane.id() == id)
                    .is_some_and(|pane| pane.switch_tab(&node, &child, state.now_ms));
                return Input {
                    repaint,
                    ..Input::default()
                };
            }
            paint::Action::Row(Control::Activate(node)) => {
                let Some(activation) = state
                    .panes
                    .iter_mut()
                    .find(|pane| pane.id() == id)
                    .and_then(|pane| pane.activate(&node, state.now_ms))
                else {
                    return Input::default();
                };
                let mut input = match activation {
                    live_views::Activation::Local => Input::default(),
                    live_views::Activation::Send(body) => self.view_action(sid, id, body),
                };
                input.repaint = true;
                return input;
            }
            paint::Action::Row(Control::SortTable(node)) => {
                let repaint = state
                    .panes
                    .iter_mut()
                    .find(|pane| pane.id() == id)
                    .is_some_and(|pane| pane.cycle_table_sort(&node));
                return Input {
                    repaint,
                    ..Input::default()
                };
            }
            paint::Action::Row(Control::MoveList(node)) => {
                return self.open_live_moves(sid, &id, &node);
            }
            paint::Action::Row(Control::MoveItem {
                node,
                item,
                before,
                base_seq,
            }) => {
                if state
                    .panes
                    .iter()
                    .any(|pane| pane.id() == id && pane.settlement.is_none())
                {
                    let body = serde_json::json!({"action":"reorder", "node_id":node,
                        "item_id":item, "before_id":before, "base_seq":base_seq});
                    return self.view_action(sid, id, body);
                }
                return Input::default();
            }
            paint::Action::Row(Control::Radio { node, option }) => {
                let value = state
                    .panes
                    .iter()
                    .find(|pane| pane.id() == id && pane.settlement.is_none())
                    .and_then(|pane| model::node_at(&pane.view, &node))
                    .and_then(|field| live_views::form::radio_choice(field, option));
                return value.map_or_else(Input::default, |value| {
                    self.view_action(
                        sid,
                        id,
                        serde_json::json!({"action":"change", "node_id":node, "value":value}),
                    )
                });
            }
            paint::Action::Row(Control::Select { node, item }) => {
                return self.view_action(
                    sid,
                    id,
                    serde_json::json!({"action":"select", "node_id":node, "item_ids":[item]}),
                );
            }
            paint::Action::Row(Control::OpenLink { target, .. }) => {
                return Input {
                    requests: Feature::session_link(sid, target).into_iter().collect(),
                    ..Input::default()
                };
            }
            paint::Action::Row(Control::OpenMedia { node, before, play }) => {
                let Some(node) = state
                    .panes
                    .iter()
                    .find(|pane| pane.id() == id)
                    .and_then(|pane| model::node_at(&pane.view, &node))
                    .cloned()
                else {
                    return Input::default();
                };
                if node["kind"] == "image" && !play {
                    return self.open_picture(node);
                }
                return Input {
                    requests: vec![Feature::OpenMedia { node, before }],
                    ..Input::default()
                };
            }
            _ => return Input::default(),
        };
        self.live_input(sid, message)
    }

    pub(super) fn live_input(&mut self, sid: &str, message: LiveViewsMsg) -> Input {
        let mut input = Input {
            repaint: true,
            ..Input::default()
        };
        if let Some(state) = self.live.get_mut(sid) {
            for effect in live_views::update(state, message) {
                input.requests.push(Feature::Live {
                    sid: sid.to_owned(),
                    effect,
                });
            }
        }
        input
    }

    pub(super) fn view_action(&self, sid: &str, id: String, body: Value) -> Input {
        Input {
            requests: vec![Feature::ViewAction {
                sid: sid.into(),
                id,
                body,
            }],
            ..Input::default()
        }
    }

    pub(super) fn open_picture(&mut self, node: Value) -> Input {
        let requests = media::update(
            &mut self.media,
            MediaMsg::PreparePicture {
                node,
                cols: self.dialogs.area.width,
                cell: self.cell_size,
            },
        )
        .into_iter()
        .map(Feature::Media)
        .collect();
        dialogs::update(
            &mut self.dialogs,
            DialogsMsg::Open(Modal::new("media", "Picture", Dialog::Custom)),
        );
        Input {
            repaint: true,
            requests,
            ..Input::default()
        }
    }

    pub fn paint_layers(
        &mut self,
        app: &App,
        layout: &Layout,
        buf: &mut Buffer,
        hits: &mut HitMap,
        palette: &dyn Palette,
        now: u64,
    ) -> Option<Position> {
        self.live_band_area = None;
        let mut cursor = None;
        let full = layout.area(Slot::Overlay);
        let transcript = layout.area(Slot::Transcript);
        let footer = layout.area(Slot::Footer).y;
        if let Some(state) = app.active_session().and_then(|s| self.live.get_mut(&s.id)) {
            let top = transcript.y.saturating_add(layout.area(Slot::Dock).height);
            let area = Rect::new(
                transcript.x,
                top,
                transcript.width,
                full.bottom().saturating_sub(top),
            );
            let prompt = layout.area(Slot::Composer).height;
            if let Some(form) = &state.form {
                cursor = live_views::form::render(area, buf, form, palette, prompt)
                    .map(|(x, y)| Position::new(x, y));
            } else {
                let painted = state.panes.iter().find(|pane| pane.viewer).map_or_else(
                    paint::PaintResult::default,
                    |pane| {
                        paint::band(
                            area,
                            buf,
                            std::slice::from_ref(pane),
                            palette,
                            prompt,
                            now as i64,
                        )
                    },
                );
                cursor = painted.cursor;
                self.live_band_area = painted.rows.map(|(top, bottom)| {
                    Rect::new(
                        area.x,
                        top,
                        area.width,
                        bottom.saturating_sub(top).saturating_add(1),
                    )
                });
                apply_live_paint(state, hits, painted);
                if let Some(pane) = state
                    .panes
                    .iter()
                    .rev()
                    .find(|p| p.dormant() && p.placement() == "inline")
                    && let Some(hit) = paint::inline(
                        Rect::new(
                            transcript.x + 1,
                            transcript.y,
                            transcript.width.saturating_sub(2),
                            1,
                        ),
                        buf,
                        pane,
                        palette,
                    )
                {
                    hits.register(
                        hit.area,
                        Action::Live {
                            id: hit.id,
                            action: hit.action,
                        },
                    );
                }
            }
        }
        let notices = &self.team.notifications;
        // Match the chat text margin, not the transcript slot's top row.
        let toast_area = Rect::new(
            transcript.x,
            transcript.y.saturating_add(1),
            transcript.width,
            transcript.height.saturating_sub(1),
        );
        for card in toasts::cards(
            notices.pager(Lane::Global, now as i64),
            notices.pager(Lane::Session, now as i64),
            full,
            toast_area,
        )
        .iter()
        .flatten()
        {
            toasts::paint(card, buf, palette);
            for hit in card.hit_regions() {
                hits.register(
                    hit.bounds,
                    Action::Toast {
                        id: hit.id,
                        action: hit.action,
                    },
                );
            }
        }
        if self.team.popover.open {
            self.team.popover.pin_frame(full, footer);
            self.background_geometry = self.team.popover.measure_frame(full, footer);
            background::render(
                full,
                buf,
                &self.team.popover,
                background::PaintInput {
                    dock: &self.background,
                    footer,
                    now: now as i64,
                    chords: &self.chords(),
                },
                palette,
            );
        } else {
            self.background_geometry = None;
        }
        cursor
    }
}

pub(super) fn view_value(id: &str, data: &Value, seq: i64) -> Value {
    let mut view = data.get("view").unwrap_or(data).clone();
    view["id"] = Value::String(id.into());
    if view["seq"].is_null() {
        view["seq"] = Value::from(seq);
    }
    view
}

pub(crate) fn apply_live_paint(
    state: &mut live_views::LiveViewsState,
    hits: &mut HitMap,
    painted: paint::PaintResult,
) {
    if let Some(pane) = painted
        .view_id
        .as_ref()
        .and_then(|id| state.panes.iter_mut().find(|pane| pane.id() == id))
        && let Some(plan) = &painted.plan
    {
        pane.measured(plan, painted.offset, painted.visible);
    }
    for hit in painted.hits {
        hits.register(
            hit.area,
            Action::Live {
                id: hit.id,
                action: hit.action,
            },
        );
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::state::ViewMsg;
    use serde_json::json;
    use vis_tui_wire::model::Session;

    #[test]
    fn motion_ticks_stop_for_hidden_panes_and_dialogs() {
        let mut runtime = Runtime::default();
        let pane = live_views::Pane::opened(json!({
            "id":"v", "placement":"panel", "extension":"sample", "nodes":[
                {"id":"busy", "type":"spinner", "text":"Working", "is_active":true}
            ]
        }));
        runtime.live.entry("s".into()).or_default().panes.push(pane);
        assert_eq!(runtime.visible_motion("s", 0), (false, false));
        runtime.live_panel = true;
        assert_eq!(runtime.visible_motion("s", 0), (true, false));

        let state = runtime.live.get_mut("s").unwrap();
        state.panel.folded.insert("v".into());
        assert_eq!(runtime.visible_motion("s", 0), (false, false));
        let state = runtime.live.get_mut("s").unwrap();
        state.panel.folded.clear();
        state.panel.tab = Some("other".into());
        assert_eq!(runtime.visible_motion("s", 0), (false, false));

        runtime.live.get_mut("s").unwrap().panel.tab = None;
        runtime.team.docks.entry("s".into()).or_default();
        runtime.clocks.push(agent_team::model::TeamClock {
            busy_started_at: Some(0),
            ..Default::default()
        });
        assert_eq!(runtime.visible_motion("s", 0), (true, true));
        runtime.open_help();
        assert_eq!(runtime.visible_motion("s", 0), (false, false));
    }

    #[test]
    fn button_click_updates_the_pane_before_sending_activate() {
        let mut runtime = Runtime::default();
        let pane =
            live_views::Pane::opened(json!({"id":"v", "seq":4, "state":{"open":false}, "nodes":[
                {"id":"open", "type":"button", "label":"Open", "on":[{"$toggle":"/open"}]},
                {"id":"details", "type":"paragraph", "text":"Details", "when":{"$state":"/open"}}
            ]}));
        runtime.live.entry("s".into()).or_default().panes.push(pane);
        let input = runtime.live_click(
            "s",
            "v".into(),
            paint::Action::Row(Control::Activate("open".into())),
        );
        assert!(input.repaint);
        assert!(
            matches!(input.requests.as_slice(), [Feature::ViewAction { id, sid, body }]
            if id == "v" && sid == "s" && *body == json!({"action":"activate", "node_id":"open"}))
        );
        let pane = &runtime.live["s"].panes[0];
        assert!(model::node_at(&pane.view, "details").is_some());
        assert_eq!(pane.view["seq"], 4);
    }

    #[test]
    fn copy_activation_sends_explicit_keys_and_local_buttons_send_nothing() {
        let mut runtime = Runtime::default();
        let pane = live_views::Pane::opened(json!({"id":"v", "state":{"open":false}, "nodes":[
            {"id":"rows/a", "type":"each", "key":"/id", "items":{"$lit":[{"id":"b/c"}]}, "children":[
                {"id":"pick/d", "type":"button", "label":"Pick"},
                {"id":"local", "type":"button", "label":"Local", "is_local":true, "on":[{"$toggle":"/open"}]}
            ]},
            {"id":"details", "type":"paragraph", "text":"Details", "when":{"$state":"/open"}}
        ]}));
        runtime.live.entry("s".into()).or_default().panes.push(pane);
        let copy = runtime.live_click(
            "s",
            "v".into(),
            paint::Action::Row(Control::Activate("rows/a/b/c/pick/d".into())),
        );
        assert!(
            matches!(copy.requests.as_slice(), [Feature::ViewAction { body, .. }]
            if *body == json!({"action":"activate", "node_id":"pick/d", "copy":{"each_id":"rows/a", "key":"b/c"}}))
        );
        let local = runtime.live_click(
            "s",
            "v".into(),
            paint::Action::Row(Control::Activate("rows/a/b/c/local".into())),
        );
        assert!(local.repaint);
        assert!(local.requests.is_empty());
        let pane = runtime
            .live
            .get("s")
            .and_then(|s| s.panes.first())
            .expect("pane");
        assert!(model::node_at(&pane.view, "details").is_some());
    }

    #[test]
    fn live_log_search_owns_the_prompt_and_escape_does_not_interrupt() {
        use crossterm::event::KeyEvent;
        let mut runtime = Runtime::default();
        runtime.live.insert(
            "s".into(),
            live_views::LiveViewsState {
                panes: vec![live_views::Pane::opened(json!({"id":"v","nodes":[]}))],
                ..live_views::LiveViewsState::default()
            },
        );
        runtime.live_click(
            "s",
            "v".into(),
            paint::Action::Row(Control::SearchLog("log".into())),
        );
        let key = |code| Event::Key(KeyEvent::new(code, KeyModifiers::NONE));
        assert!(
            runtime
                .live_event("s", Slot::Composer, &Event::Paste("needle".into()), 1)
                .is_some()
        );
        let enter = runtime
            .live_event("s", Slot::Composer, &key(KeyCode::Enter), 1)
            .unwrap();
        assert!(matches!(enter.requests.as_slice(), [Feature::Live {
            sid,
            effect: live_views::Effect::SearchLog { id, node, query, from: 0, request_id: 1 },
        }] if sid == "s" && id == "v" && node == "log" && query == "needle"));
        runtime.live_input(
            "s",
            LiveViewsMsg::LogSearchLoaded {
                id: "v".into(),
                request_id: 1,
                page: json!({"page_offsets":[null, 34]}),
            },
        );
        let next = runtime
            .live_event("s", Slot::Composer, &key(KeyCode::PageDown), 1)
            .unwrap();
        assert!(matches!(
            next.requests.as_slice(),
            [Feature::Live {
                effect: live_views::Effect::SearchLog {
                    from: 34,
                    request_id: 2,
                    ..
                },
                ..
            }]
        ));
        let escape = runtime
            .live_event("s", Slot::Composer, &key(KeyCode::Esc), 1)
            .unwrap();
        assert!(escape.requests.is_empty());
        assert!(runtime.live["s"].panes[0].log_search.is_none());
    }

    #[test]
    fn switching_to_a_live_view_replays_patches_and_close_keeps_its_result() {
        let mut session = SessionState::new(Session {
            id: "session".into(),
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
        });
        session.views.apply(ViewMsg::Open {
            kind: "live".into(),
            data: json!({"view_id":"v","seq":4,"nodes":[]}),
        });
        session.views.apply(ViewMsg::Patch {
            id: "v".into(),
            patch: json!({"view_id":"v","seq":5,"ops":[{"op":"agent-note","text":"Ready"}]}),
            first_seq: Some(5),
            last_seq: Some(5),
            elided: false,
        });
        let mut runtime = Runtime::default();
        runtime.sync_live(&session, 10);
        assert_eq!(runtime.live["session"].panes[0].view["agent_note"], "Ready");

        session.views.apply(ViewMsg::Patch {
            id: "v".into(),
            patch: json!({"view_id":"v","seq":6,"ops":[]}),
            first_seq: Some(6),
            last_seq: Some(6),
            elided: false,
        });
        session.views.apply(ViewMsg::Close {
            id: "v".into(),
            result: json!({"reason":"complete","artifact_id":"a"}),
        });
        runtime.sync_live(&session, 20);
        let pane = &runtime.live["session"].panes[0];
        assert_eq!(pane.view["seq"], 6);
        let result = pane.settlement.as_ref().unwrap();
        assert_eq!(result.reason, "complete");
        assert_eq!(result.artifact_id.as_deref(), Some("a"));

        let area = Rect::new(0, 0, 80, 1);
        let palette = vis_tui_theme::Theme::all().next().unwrap();
        let hit = paint::inline(area, &mut Buffer::empty(area), pane, palette).unwrap();
        runtime.live_click("session", hit.id, hit.action);
        let pane = &runtime.live["session"].panes[0];
        assert!(pane.viewer);
        assert!(!pane.dormant());
        runtime.live_click("session", "v".into(), paint::Action::Close);
        let pane = &runtime.live["session"].panes[0];
        assert!(pane.dormant());
        assert_eq!(
            pane.settlement.as_ref().unwrap().artifact_id.as_deref(),
            Some("a")
        );
    }
}
