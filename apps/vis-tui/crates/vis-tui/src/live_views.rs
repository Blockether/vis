//! Gateway-owned live views, Ask forms, and shell-independent layout.
#[path = "live_views/expr.rs"]
mod expr;
#[path = "live_views/form.rs"]
pub mod form;
#[path = "live_views/layout.rs"]
pub mod layout;
#[path = "live_views/logic.rs"]
mod logic;
#[path = "live_views/model.rs"]
pub mod model;
#[path = "live_views/paint.rs"]
pub mod paint;
#[path = "live_views/pictures.rs"]
mod pictures;
#[path = "live_views/primitives.rs"]
mod primitives;
#[path = "live_views/scene_motion.rs"]
pub mod scene_motion;
#[path = "live_views/scene_raster.rs"]
pub mod scene_raster;
#[path = "live_views/schema.rs"]
mod schema;
#[path = "live_views/time_axis.rs"]
pub mod time_axis;

use model::{count, flag, items, text};
use ratatui::{buffer::Buffer, layout::Rect};
use serde_json::Value;
use std::collections::{BTreeMap, BTreeSet};
use vis_tui_theme::Palette;

#[derive(Clone, Debug, Default)]
pub struct LiveViewsState {
    pub panes: Vec<Pane>,
    pub form: Option<form::FormState>,
    pub panel: PanelState,
    pub now_ms: i64,
}

impl PanelState {
    pub fn shown<'a>(&self, panes: &'a [Pane]) -> (Vec<String>, Vec<&'a Pane>) {
        let open: Vec<_> = panes
            .iter()
            .filter(|p| p.placement() == "panel" && p.settlement.is_none())
            .collect();
        let owner = |pane: &Pane| layout::flat(&pane.view["extension"]);
        let mut tabs = Vec::new();
        for pane in &open {
            let key = owner(pane);
            if !tabs.contains(&key) {
                tabs.push(key);
            }
        }
        let tab = self
            .tab
            .as_ref()
            .filter(|t| tabs.contains(t))
            .or_else(|| tabs.first());
        let shown = open
            .into_iter()
            .filter(|p| tabs.len() < 2 || tab.is_some_and(|t| owner(p) == *t))
            .collect();
        (tabs, shown)
    }

    pub fn selected<'a>(&self, shown: &[&'a Pane]) -> Option<&'a Pane> {
        shown
            .iter()
            .copied()
            .find(|p| self.selected.as_deref() == Some(p.id()))
            .or_else(|| shown.first().copied())
    }
}

#[derive(Clone, Debug, Default)]
pub struct PanelState {
    pub tab: Option<String>,
    pub selected: Option<String>,
    pub folded: BTreeSet<String>,
    pub focused: bool,
}

#[derive(Clone, Debug, Default)]
pub struct Pane {
    pub view: Value,
    logic: Option<logic::Logic>,
    pub offset: usize,
    pub following: bool,
    pub widths: BTreeMap<String, Vec<usize>>,
    table_sorts: BTreeMap<String, model::TableSort>,
    pub expanded: BTreeSet<String>,
    pub groups: BTreeSet<(String, String)>,
    pub disclosures: BTreeMap<String, bool>,
    pub fresh_nodes: BTreeSet<String>,
    pub fresh_items: BTreeMap<String, BTreeSet<String>>,
    pub anchor: Option<layout::Anchor>,
    pub anchor_line: usize,
    pub total: usize,
    pub visible: usize,
    pub stop: Option<String>,
    pub settlement: Option<Settlement>,
    pub reopened: bool,
    pub minimized: bool,
    pub viewer: bool,
    pub log_search: Option<LogSearch>,
    pub log_fill: Option<(String, u64)>,
    pub unread: BTreeSet<String>,
    pub scene_motion: BTreeMap<String, scene_motion::Motion>,
}

pub(crate) enum Activation {
    Local,
    Send(Value),
}

#[derive(Clone, Debug)]
pub struct Settlement {
    pub reason: String,
    pub artifact_id: Option<String>,
    pub ended_at: i64,
}

#[derive(Clone, Debug, Default)]
pub struct LogSearch {
    pub node_id: String,
    pub query: String,
    pub requested: Option<u64>,
    pub page: Option<Value>,
    pub error: bool,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct PanelGeometry {
    pub left: u16,
    pub width: u16,
    pub docked: bool,
    pub chat_cols: u16,
}

pub fn panel_geometry(cols: u16) -> PanelGeometry {
    let width = cols.min(48.max(cols / 2));
    let left = cols - width;
    let docked = left >= 60;
    PanelGeometry {
        left,
        width,
        docked,
        chat_cols: if docked { left } else { cols },
    }
}

impl Pane {
    pub fn opened(view: Value) -> Self {
        let mut pane = Self {
            following: true,
            ..Self::default()
        };
        pane.replace_view(view);
        pane
    }

    pub(crate) fn replace_view(&mut self, view: Value) {
        self.set_source(model::materialize(view));
    }

    fn set_source(&mut self, view: Value) {
        if let Some(logic) = &mut self.logic {
            logic.source = view;
            logic.compile();
            self.view = logic.project(None);
        } else if logic::Logic::needed(&view) {
            let mut logic = logic::Logic::new(view);
            self.view = logic.project(None);
            self.logic = Some(logic);
        } else {
            self.view = view;
        }
    }

    pub(crate) fn press(&mut self, id: &str, now: i64) -> bool {
        if self.settlement.is_some()
            || model::node_at(&self.view, id).is_none_or(|n| flag(&n["is_disabled"]))
        {
            return false;
        }
        if let Some(view) = self.logic.as_mut().and_then(|logic| logic.press(id)) {
            self.view = view;
            self.retarget_scenes(now);
        }
        true
    }

    pub(crate) fn activate(&mut self, id: &str, now: i64) -> Option<Activation> {
        let node = model::node_at(&self.view, id)?;
        let activation = if node.get("is_local").and_then(Value::as_bool) == Some(true) {
            Activation::Local
        } else {
            let body = self
                .logic
                .as_ref()
                .and_then(|logic| logic.activation(id))
                .unwrap_or_else(|| serde_json::json!({"action":"activate", "node_id":id}));
            Activation::Send(body)
        };
        self.press(id, now).then_some(activation)
    }

    pub(crate) fn each_ids(&self, id: &str) -> &[String] {
        self.logic.as_ref().map_or(&[], |logic| logic.each_ids(id))
    }

    fn table_sort(&self, node: &Value) -> Option<&model::TableSort> {
        let id = node.get("id")?.as_str()?;
        self.table_sorts.get(id).filter(|sort| {
            node.get("is_sortable").and_then(Value::as_bool) == Some(true)
                && node
                    .get("columns")
                    .is_some_and(|cols| sort.column(items(cols)).is_some())
        })
    }

    pub(crate) fn cycle_table_sort(&mut self, id: &str) -> bool {
        let Some(sort) = model::node_at(&self.view, id).and_then(|node| self.next_table_sort(node))
        else {
            return false;
        };
        self.table_sorts.insert(id.into(), sort);
        true
    }

    fn next_table_sort(&self, node: &Value) -> Option<model::TableSort> {
        if node.get("type").and_then(Value::as_str) != Some("table")
            || node.get("is_sortable").and_then(Value::as_bool) != Some(true)
        {
            return None;
        }
        let cols = items(node.get("columns")?);
        let authored = model::TableSort::authored(node);
        let current = self.table_sort(node).or(authored.as_ref());
        let (index, descending) =
            match current.and_then(|sort| Some((sort.column(cols)?, sort.descending))) {
                Some((index, false)) => (index, true),
                Some((index, true)) => (index.saturating_add(1) % cols.len(), false),
                None => (0, false),
            };
        Some(model::TableSort {
            by: cols.get(index)?.get("id")?.as_str()?.into(),
            descending,
        })
    }

    pub(crate) fn switch_tab(&mut self, id: &str, child: &str, now: i64) -> bool {
        let Some(view) = self
            .logic
            .as_mut()
            .and_then(|logic| logic.choose(id, child))
        else {
            return false;
        };
        self.view = view;
        self.retarget_scenes(now);
        true
    }

    fn tabs(&self, id: &str) -> Option<&logic::Tabs> {
        self.logic.as_ref()?.tabs(id)
    }

    pub fn id(&self) -> &str {
        text(&self.view["id"])
    }
    pub fn dormant(&self) -> bool {
        self.settlement.is_some() && !self.reopened && !self.viewer
    }
    pub fn placement(&self) -> &str {
        self.view["placement"].as_str().unwrap_or("inline")
    }

    pub fn disclosure(&self, node: &Value) -> bool {
        self.disclosures
            .get(text(&node["id"]))
            .copied()
            .unwrap_or_else(|| self.settlement.is_none() && flag(&node["default_expanded"]))
    }

    /// Keep target poses from the gateway and sample interpolation at paint time.
    fn retarget_scenes(&mut self, now: i64) {
        let mut motion = std::mem::take(&mut self.scene_motion);
        for node in model::walk(&self.view["nodes"]).filter(|n| n["type"] == "scene") {
            let id = text(&node["id"]);
            let mut entry = motion.remove(id).unwrap_or_default();
            entry.retarget(node, now as f64);
            self.scene_motion.insert(id.to_owned(), entry);
        }
    }

    /// Whether a live pane has a frame that depends on the clock.
    pub(crate) fn animates(&self, now: i64) -> bool {
        fn moving_nodes(pane: &Pane, nodes: &Value) -> bool {
            items(nodes).iter().any(|node| match text(&node["type"]) {
                "spinner" => flag(&node["is_active"]),
                "collapsible" if !pane.disclosure(node) => false,
                _ => moving_nodes(pane, &node["children"]),
            })
        }
        !self.minimized
            && self.settlement.is_none()
            && (self.scene_is_moving(now) || moving_nodes(self, &self.view["nodes"]))
    }

    pub fn scene_is_moving(&self, now: i64) -> bool {
        !self.minimized
            && self.settlement.is_none()
            && self.scene_motion.values().any(|m| m.is_moving(now as f64))
    }

    pub fn patch(&mut self, patch: &Value) -> Result<(), model::PatchError> {
        if count(&patch["seq"]) <= count(&self.view["seq"]) {
            return Ok(());
        }
        let source = self
            .logic
            .as_ref()
            .map_or(&self.view, |logic| &logic.source);
        let next = model::apply_patch(source, patch)?;
        self.set_source(next);
        self.fresh_nodes.clear();
        self.fresh_items.clear();
        self.unread.clear();
        for op in items(&patch["ops"]) {
            match text(&op["op"]) {
                "add-node" => {
                    self.fresh_nodes
                        .insert(text(&op["node_spec"]["id"]).to_owned());
                }
                "clear"
                    if self
                        .log_fill
                        .as_ref()
                        .is_some_and(|(node, _)| op["node_id"] == *node) =>
                {
                    self.log_fill = None
                }
                "append" => {
                    if let Some(fields) = op.as_object() {
                        for item in fields.values().flat_map(items) {
                            if let Some(id) = item["id"].as_str() {
                                self.fresh_items
                                    .entry(text(&op["node_id"]).to_owned())
                                    .or_default()
                                    .insert(id.to_owned());
                            }
                        }
                    }
                }
                _ => {}
            }
        }
        Ok(())
    }

    pub fn settle(&mut self, result: &Value, ended_at: i64) {
        if let Some(logic) = &self.logic {
            let mut source = logic.source.clone();
            model::merge(&mut source, &result["view"], &[]);
            self.set_source(source);
        } else if logic::Logic::needed(&result["view"]) {
            let mut source = std::mem::take(&mut self.view);
            model::merge(&mut source, &result["view"], &[]);
            self.set_source(source);
        } else {
            model::merge(&mut self.view, &result["view"], &[]);
        }
        self.stop = None;
        self.minimized = false;
        self.disclosures.clear();
        self.scene_motion.clear();
        self.settlement = Some(Settlement {
            reason: text(&result["reason"]).to_owned(),
            artifact_id: result["artifact_id"].as_str().map(str::to_owned),
            ended_at,
        });
    }

    pub fn reopen(&mut self) {
        self.minimized = false;
        if self.settlement.is_some() {
            self.reopened = !self.reopened;
            self.following = true;
            self.offset = 0;
        }
    }

    pub fn recorded(source: &str, session_id: &str) -> Result<Self, RecordError> {
        let mut open = Value::Null;
        let mut close = Value::Null;
        for line in source.lines().filter(|s| !s.trim().is_empty()) {
            let mut frame: Value = serde_json::from_str(line).map_err(|_| RecordError)?;
            match text(&frame["kind"]) {
                "open" => open = frame["view"].take(),
                "close" => close = frame,
                _ => {}
            }
        }
        let id = open["id"].as_str().ok_or(RecordError)?.to_owned();
        if !close["result"]["view"]["nodes"].is_array() {
            return Err(RecordError);
        }
        let mut pane = Self::opened(open);
        pane.settle(&close["result"], close["at"].as_i64().unwrap_or(0));
        pane.view["id"] = id.into();
        pane.view["session_id"] = session_id.into();
        pane.reopen();
        pane.following = false;
        Ok(pane)
    }

    pub fn scroll(&mut self, delta: isize) {
        let limit = self.total.saturating_sub(self.visible);
        self.offset = self.offset.saturating_add_signed(delta).min(limit);
        self.anchor = None;
        self.following = self.offset == limit && (delta > 0 || self.following);
    }

    pub fn expand(&mut self, id: &str) {
        if let Some(node) = model::node_at(&self.view, id)
            && matches!(text(&node["type"]), "log" | "collapsible")
        {
            self.disclosures
                .insert(id.to_owned(), !self.disclosure(node));
        } else if !self.expanded.remove(id) {
            self.expanded.insert(id.to_owned());
        }
    }

    pub fn log_fill_request(&self) -> Option<(&str, usize, usize)> {
        if self.log_fill.is_some() {
            return None;
        }
        model::walk(&self.view["nodes"])
            .filter(|n| n["type"] == "log")
            .find_map(|node| {
                let id = text(&node["id"]);
                let behind = model::log_total(node).saturating_sub(items(&node["lines"]).len());
                if behind == 0 || self.unread.contains(id) {
                    return None;
                }
                let limit = behind.min(schema::log_page_size());
                Some((id, behind - limit, limit))
            })
    }

    pub fn log_filled(&mut self, request_id: u64, page: Option<&Value>) {
        if self
            .log_fill
            .as_ref()
            .is_none_or(|(_, id)| *id != request_id)
        {
            return;
        }
        if let Some((id, _)) = self.log_fill.take() {
            if let Some(page) = page.filter(|p| !items(&p["lines"]).is_empty()) {
                model::fill_log_head(
                    &mut self.view,
                    &id,
                    items(&page["lines"]),
                    items(&page["line_tones"]),
                );
            } else {
                self.unread.insert(id);
            }
        }
    }

    pub fn offset_for(&self, plan: &layout::Plan, visible: usize) -> usize {
        let limit = plan.rows.len().saturating_sub(visible);
        if self.following {
            return limit;
        }
        let found = self.anchor.as_ref().and_then(|a| {
            plan.rows
                .iter()
                .position(|row| row.anchor.as_ref() == Some(a))
                .map(|first| {
                    let same = plan.rows[first..]
                        .iter()
                        .take_while(|r| r.anchor.as_ref() == Some(a))
                        .count();
                    first + self.anchor_line.min(same.saturating_sub(1))
                })
                .or_else(|| {
                    plan.rows
                        .iter()
                        .position(|row| row.anchor.as_ref().is_some_and(|b| b.node_id == a.node_id))
                })
        });
        found.unwrap_or(self.offset).min(limit)
    }

    pub fn measured(&mut self, plan: &layout::Plan, offset: usize, visible: usize) {
        self.offset = offset;
        self.visible = visible;
        self.total = plan.rows.len();
        self.anchor = plan.rows.get(offset).and_then(|r| r.anchor.clone());
        self.anchor_line = self.anchor.as_ref().map_or(0, |anchor| {
            plan.rows[..offset]
                .iter()
                .rev()
                .take_while(|r| r.anchor.as_ref() == Some(anchor))
                .count()
        });
        self.widths.extend(plan.widths.clone());
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct RecordError;

#[derive(Clone, Debug)]
pub enum LiveViewsMsg {
    Open(Value),
    Patch(Value),
    Close {
        id: String,
        result: Value,
        ended_at: i64,
    },
    Scroll {
        id: String,
        delta: isize,
    },
    Minimize(String),
    Restore(String),
    OpenViewer(String),
    CloseViewer(String),
    Reopen(String),
    Expand {
        id: String,
        node: String,
    },
    ArmStop(String),
    StopKey {
        id: String,
        key: form::FormKey,
    },
    LogFillStarted {
        id: String,
        node: String,
        request_id: u64,
    },
    LogFilled {
        id: String,
        request_id: u64,
        page: Option<Value>,
    },
    LogSearchOpen {
        id: String,
        node: String,
    },
    LogSearchQuery {
        id: String,
        query: String,
    },
    LogSearchRequest {
        id: String,
        request_id: u64,
        from: usize,
    },
    LogSearchLoaded {
        id: String,
        request_id: u64,
        page: Value,
    },
    LogSearchFailed {
        id: String,
        request_id: u64,
    },
    LogSearchClose(String),
    FormOpen(Value),
    FormKey(form::FormKey),
    FormErrors {
        id: String,
        errors: form::Values,
    },
    FormClose(String),
    Panel(PanelState),
    Tick(i64),
}

#[derive(Clone, Debug, PartialEq)]
pub enum Effect {
    Repair(String),
    Stop {
        id: String,
        note: Option<String>,
    },
    SearchLog {
        id: String,
        node: String,
        query: String,
        from: usize,
        request_id: u64,
    },
    Answer {
        id: String,
        answer: form::Answer,
    },
}

pub fn update(state: &mut LiveViewsState, msg: LiveViewsMsg) -> Vec<Effect> {
    use LiveViewsMsg as Msg;
    match msg {
        Msg::Open(view) => {
            let id = text(&view["id"]);
            if let Some(pane) = state.panes.iter_mut().find(|p| p.id() == id) {
                if count(&view["seq"]) >= count(&pane.view["seq"]) {
                    pane.replace_view(view);
                    pane.retarget_scenes(state.now_ms);
                }
            } else {
                let mut pane = Pane::opened(view);
                pane.retarget_scenes(state.now_ms);
                state.panes.push(pane);
            }
        }
        Msg::Patch(patch) => {
            let id = text(&patch["view_id"]);
            if let Some(pane) = state.panes.iter_mut().find(|p| p.id() == id) {
                if pane.patch(&patch).is_err() {
                    return vec![Effect::Repair(id.to_owned())];
                }
                pane.retarget_scenes(state.now_ms);
            }
        }
        Msg::OpenViewer(id) => {
            for pane in &mut state.panes {
                pane.viewer = pane.id() == id;
                pane.log_search = None;
                if pane.viewer {
                    pane.minimized = false;
                }
            }
        }
        Msg::LogSearchOpen { id, node } => {
            update(state, Msg::OpenViewer(id.clone()));
            if let Some(pane) = state.panes.iter_mut().find(|pane| pane.id() == id) {
                pane.log_search = Some(LogSearch {
                    node_id: node,
                    ..LogSearch::default()
                });
            }
        }
        Msg::FormOpen(form) => state.form = Some(form::FormState::new(form)),
        Msg::FormClose(id) => {
            if state.form.as_ref().is_some_and(|f| f.id() == id) {
                state.form = None;
            }
        }
        Msg::FormErrors { id, errors } => {
            if let Some(form) = &mut state.form
                && form.id() == id
            {
                form.set_errors(errors);
            }
        }
        Msg::FormKey(key) => {
            if let Some(form) = &mut state.form
                && let Some(answer) = form.handle(key)
            {
                return vec![Effect::Answer {
                    id: form.id().to_owned(),
                    answer,
                }];
            }
        }
        Msg::Panel(panel) => state.panel = panel,
        Msg::Tick(now) => state.now_ms = now,
        msg => {
            let id = match &msg {
                Msg::Close { id, .. }
                | Msg::Scroll { id, .. }
                | Msg::Expand { id, .. }
                | Msg::StopKey { id, .. }
                | Msg::LogFillStarted { id, .. }
                | Msg::LogFilled { id, .. }
                | Msg::LogSearchQuery { id, .. }
                | Msg::LogSearchRequest { id, .. }
                | Msg::LogSearchLoaded { id, .. }
                | Msg::LogSearchFailed { id, .. }
                | Msg::LogSearchClose(id)
                | Msg::Minimize(id)
                | Msg::Restore(id)
                | Msg::CloseViewer(id)
                | Msg::Reopen(id)
                | Msg::ArmStop(id) => id,
                _ => unreachable!(),
            };
            if let Some(pane) = state.panes.iter_mut().find(|p| p.id() == id) {
                return pane_message(pane, msg);
            }
        }
    }
    vec![]
}

fn pane_message(pane: &mut Pane, msg: LiveViewsMsg) -> Vec<Effect> {
    use LiveViewsMsg as Msg;
    match msg {
        Msg::Close {
            result, ended_at, ..
        } => pane.settle(&result, ended_at),
        Msg::Scroll { delta, .. } => pane.scroll(delta),
        Msg::Expand { node, .. } => pane.expand(&node),
        Msg::Minimize(_) if pane.settlement.is_none() => {
            pane.minimized = true;
            pane.stop = None;
        }
        Msg::Restore(_) => pane.minimized = false,
        Msg::CloseViewer(_) => {
            pane.viewer = false;
            pane.log_search = None;
        }
        Msg::Reopen(_) => pane.reopen(),
        Msg::ArmStop(_) if pane.settlement.is_none() => {
            pane.minimized = false;
            pane.stop.get_or_insert_with(String::new);
        }
        Msg::StopKey { id, key } => {
            if let Some(note) = &mut pane.stop {
                match key {
                    form::FormKey::Cancel | form::FormKey::Enter | form::FormKey::Submit => {
                        let note = (!note.trim().is_empty()).then(|| note.trim().to_owned());
                        pane.stop = None;
                        return vec![Effect::Stop { id, note }];
                    }
                    form::FormKey::Backspace => {
                        if note.trim().is_empty() {
                            pane.stop = None;
                        } else {
                            note.pop();
                        }
                    }
                    form::FormKey::Char(c)
                        if note.encode_utf16().count() + c.len_utf16() <= schema::note_chars() =>
                    {
                        note.push(c)
                    }
                    _ => {}
                }
            }
        }
        Msg::LogFillStarted {
            node, request_id, ..
        } => pane.log_fill = Some((node, request_id)),
        Msg::LogFilled {
            request_id, page, ..
        } => pane.log_filled(request_id, page.as_ref()),
        Msg::LogSearchClose(_) => pane.log_search = None,
        Msg::LogSearchQuery { query, .. } => {
            if let Some(search) = &mut pane.log_search {
                search.query = query;
                search.page = None;
                search.error = false;
                search.requested = None;
            }
        }
        Msg::LogSearchRequest {
            id,
            request_id,
            from,
        } => {
            if let Some(search) = &mut pane.log_search {
                search.requested = Some(request_id);
                return vec![Effect::SearchLog {
                    id,
                    node: search.node_id.clone(),
                    query: search.query.clone(),
                    from,
                    request_id,
                }];
            }
        }
        Msg::LogSearchLoaded {
            request_id, page, ..
        } => {
            if let Some(search) = &mut pane.log_search
                && search.requested == Some(request_id)
            {
                search.page = Some(page);
                search.error = false;
                search.requested = None;
                pane.offset = 0;
                pane.following = false;
                pane.anchor = None;
            }
        }
        Msg::LogSearchFailed { request_id, .. } => {
            if let Some(search) = &mut pane.log_search
                && search.requested == Some(request_id)
            {
                search.error = true;
                search.requested = None;
            }
        }
        _ => {}
    }
    vec![]
}

/// Paint the active Ask form or the newest visible live view into a band.
/// The host supplies the prompt height to keep the band off its input rows.
pub fn render(area: Rect, buffer: &mut Buffer, state: &LiveViewsState, palette: &dyn Palette) {
    render_band(area, buffer, state, palette, 3);
}

pub fn render_band(
    area: Rect,
    buffer: &mut Buffer,
    state: &LiveViewsState,
    palette: &dyn Palette,
    prompt_rows: u16,
) {
    if let Some(form) = &state.form {
        form::render(area, buffer, form, palette, prompt_rows);
    } else {
        paint::band(
            area,
            buffer,
            &state.panes,
            palette,
            prompt_rows,
            state.now_ms,
        );
    }
}

#[cfg(test)]
#[path = "live_views/logic_tests.rs"]
mod logic_tests;
