//! The session browser model and content for the shared modal host.

use std::collections::{BTreeMap, BTreeSet};

use crossterm::event::{KeyCode, KeyEvent, KeyEventKind, KeyModifiers};
use ratatui::{
    buffer::Buffer,
    layout::Rect,
    style::{Color, Modifier},
};
use serde_json::Value;
use vis_tui_theme::{Palette, mix_color};
use vis_tui_width::{ellipsize, truncate_columns, width};
use vis_tui_wire::navigator::{Mutation, Query, SessionSearch};

use crate::dialogs::{Pointer, PointerKind};

use super::{
    Effect, Reply,
    menu::{Dialog, Target},
    model::*,
    paint::{Paint, draw_field, field_cursor, legible, plain, status_ink},
};

pub const PAGE_SIZE: usize = 50;
const SEARCH_PAGE_SIZE: usize = 60;

#[derive(Clone, Debug)]
pub(super) struct SessionRow {
    pub id: String,
    pub title: String,
    pub stamp: String,
    pub status: Status,
    pub active: bool,
    pub project: String,
    pub group_id: Option<String>,
    pub group: String,
    pub root: String,
    pub favorite: bool,
    pub matches: Value,
}

fn stamp(when: Option<i64>, offset: i32) -> String {
    when.and_then(|ms| {
        let t = time::OffsetDateTime::from_unix_timestamp(ms.div_euclid(1000))
            .ok()?
            .to_offset(time::UtcOffset::from_whole_seconds(offset).ok()?);
        Some(format!(
            "{:02}-{:02} {:02}:{:02}",
            u8::from(t.month()),
            t.day(),
            t.hour(),
            t.minute()
        ))
    })
    .unwrap_or_else(|| "-".into())
}

fn recency(session: &Value) -> i64 {
    millis(&session["modified_at"])
        .or_else(|| millis(&session["created_at"]))
        .unwrap_or_default()
}

/// The sort key of a row under the gateway's `session_order`, smallest first.
fn order_key(session: &Value, order: &str) -> (i64, String) {
    match order {
        "created" => (
            millis(&session["created_at"])
                .unwrap_or_default()
                .wrapping_neg(),
            String::new(),
        ),
        "name" => {
            let title = text(session, "title").trim();
            (i64::from(title.is_empty()), title.to_lowercase())
        }
        _ => (recency(session).wrapping_neg(), String::new()),
    }
}

fn untitled(session: &Value) -> bool {
    let title = text(session, "title");
    title.trim().is_empty() || title == "Untitled session"
}

impl SessionRow {
    pub(super) fn new(
        session: &Value,
        draft: Option<&LocalTab>,
        active: bool,
        group: Option<&Value>,
        zone: i32,
    ) -> Self {
        let n = num(session, "unread_answers");
        let status = if yes(session, "is_awaiting_input") {
            Status::Awaiting(session["awaiting_input_count"].as_u64().unwrap_or(1))
        } else if yes(session, "live") {
            Status::Live
        } else if n > 0 && (yes(session, "was_interrupted") || yes(session, "was_failed")) {
            Status::Stopped
        } else if n > 0 {
            Status::New(n)
        } else if draft.is_some_and(LocalTab::dirty) {
            Status::Dirty
        } else {
            Status::Idle
        };
        let mut title = session_title(session, draft);
        if untitled(session)
            && let Some(draft) = draft.filter(|d| d.dirty())
        {
            let mut session = session.clone();
            session["title"] = Value::Null;
            title = session_title(&session, Some(draft));
        }
        let pid = text(session, "project_id");
        let gid = non_blank(text(session, "group_id"));
        Self {
            id: text(session, "id").into(),
            title,
            active,
            status,
            stamp: stamp(
                millis(&session["modified_at"]).or_else(|| millis(&session["created_at"])),
                zone,
            ),
            project: non_blank(text(session, "project_name"))
                .or_else(|| non_blank(pid))
                .unwrap_or("No project")
                .into(),
            group_id: gid.map(str::to_owned),
            group: group
                .and_then(|g| non_blank(text(g, "name")))
                .or(gid)
                .unwrap_or("No group")
                .into(),
            root: ["work-dir", "root"]
                .into_iter()
                .find_map(|k| non_blank(text(session, k)))
                .unwrap_or("No work dir")
                .into(),
            favorite: present(session, "favorite_rank"),
            matches: session["match"].clone(),
        }
    }
}

pub(super) fn draw_session(
    p: &mut Paint<'_>,
    (x, y): (usize, usize),
    columns: usize,
    row: &SessionRow,
    selected: bool,
    bg: Color,
    location: (bool, bool),
) {
    let fg = p.color("dialog-fg");
    let hint = p.color("dialog-hint");
    let title_ink = if matches!(row.status, Status::Awaiting(_)) {
        p.color("warning-fg")
    } else if row.active {
        p.color("dialog-hint-key")
    } else {
        fg
    };
    let status_ink = status_ink(row.status, bg, p.theme);
    let bg = if selected {
        mix_color(bg, p.color("header-active-tab-accent"), 0.22)
    } else {
        bg
    };
    let selected_modifier = if selected {
        Modifier::BOLD
    } else {
        Modifier::empty()
    };
    let style = |ink, bold| {
        plain(
            if selected {
                legible(ink, bg, p.theme)
            } else {
                ink
            },
            bg,
        )
        .add_modifier(if bold {
            Modifier::BOLD
        } else {
            selected_modifier
        })
    };
    let status = match row.status {
        Status::Awaiting(n) if n > 1 => format!("HITL x{n}"),
        Status::New(n) if n > 1 => format!("NEW x{n}"),
        _ => row.status.label().to_uppercase(),
    };
    let tail = match location {
        (true, true) => format!("Project: {} / Group: {}", row.project, row.group),
        (true, false) => format!("Project: {}", row.project),
        (false, true) => format!("Group: {}", row.group),
        (false, false) => String::new(),
    };
    let used =
        width(&row.stamp) + width(&status) + 6 + if tail.is_empty() { 0 } else { 3 + width(&tail) };
    let title_w = width(&row.title)
        .min(16)
        .max(columns.saturating_sub(used))
        .max(1);
    let mut fields = vec![
        (row.stamp.as_str(), hint, true),
        (" / ", hint, false),
        (&status, status_ink, true),
        (" / ", hint, false),
    ];
    let title = ellipsize(&row.title, title_w);
    fields.push((&title, title_ink, row.active));
    if !tail.is_empty() {
        fields.extend([(" · ", hint, false), (&tail, hint, false)]);
    }
    p.fill(x, y, columns, plain(fg, bg).add_modifier(selected_modifier));
    let mut x = x;
    let mut left = columns;
    for (i, (text, ink, bold)) in fields.iter().enumerate() {
        let content = if i + 1 == fields.len() {
            ellipsize(text, left)
        } else {
            truncate_columns(text, left)
        };
        let colors = style(*ink, *bold);
        x = p.put(x, y, &content, colors);
        left = left.saturating_sub(width(&content));
        if left == 0 {
            break;
        }
    }
}

#[derive(Clone, Debug, Default)]
pub struct BrowserState {
    pub open: bool,
    pub sessions: Vec<Value>,
    pub projects: Vec<Value>,
    pub groups: BTreeMap<String, Value>,
    pub drafts: BTreeMap<String, LocalTab>,
    pub active: Option<String>,
    pub project_scope: Option<String>,
    pub selected_groups: BTreeSet<String>,
    pub show_empty: bool,
    pub archived: bool,
    pub utc_offset: i32,
    pub query: Field,
    pub index: usize,
    pub scroll: usize,
    pub next: Option<String>,
    pub loading: bool,
    pub error: Option<String>,
    pub previews: BTreeMap<String, Result<Value, String>>,
    /// The `session_order` setting the last page was sorted by.
    pub order: String,
    preferred_selection: Option<String>,
    generation: u64,
    preview_generation: u64,
    pending_preview: Option<String>,
    merge_head: bool,
    keep_seed: bool,
    // The reference runs a query as a search task, not as a page load, and shows no page label.
    query_head: bool,
    searched: bool,
    after: Option<String>,
    budget: usize,
    dragging_scrollbar: bool,
}

#[derive(Clone, Debug)]
pub enum BrowserMsg {
    Open {
        active: Option<String>,
    },
    Close,
    FleetGap,
    Resize {
        budget: usize,
    },
    Key(KeyEvent),
    Paste(String),
    Project(Option<String>),
    Groups(BTreeSet<String>),
    Page {
        generation: u64,
        result: Result<Value, String>,
    },
    Preview {
        id: String,
        generation: u64,
        result: Result<Value, String>,
    },
    Catalog {
        projects: Vec<Value>,
        groups: BTreeMap<String, Value>,
    },
    Changed {
        id: String,
        row: Value,
        created: bool,
    },
    Deleted(String),
    Select {
        index: usize,
        open: bool,
    },
    ScrollTo {
        start: usize,
        budget: usize,
    },
    PageMore,
}

fn keep_newer_placement(row: &mut Value, cached: &Value) {
    if cached["server_time_ms"].as_i64() > row["server_time_ms"].as_i64() {
        for field in [
            "server_time_ms",
            "project_id",
            "project_name",
            "project_position",
            "group_id",
        ] {
            if let Some(value) = cached.get(field) {
                row[field] = value.clone();
            }
        }
    }
}

impl BrowserState {
    pub fn remember_placement(&mut self, moved: &Value) {
        if let Some(id) = moved["id"].as_str()
            && let Some(row) = self.sessions.iter_mut().find(|row| row["id"] == id)
        {
            keep_newer_placement(row, moved);
        }
    }

    fn rows(&self, query: bool) -> Vec<SessionRow> {
        let needle = self.query.text.trim().to_lowercase();
        let mut sessions: Vec<_> = self
            .sessions
            .iter()
            .filter(|s| {
                let id = text(s, "id");
                let in_project = self
                    .project_scope
                    .as_deref()
                    .is_none_or(|pid| pid == text(s, "project_id"));
                let in_group = self.selected_groups.is_empty()
                    || self.selected_groups.contains(text(s, "group_id"));
                let active = Some(id) == self.active.as_deref();
                let shown = self.show_empty
                    || active
                    || num(s, "turn_count") > 0
                    || !untitled(s)
                    || self.drafts.get(id).is_some_and(LocalTab::dirty);
                let archived = present(s, "archived_at");
                shown && in_project && in_group && (self.archived == archived || active)
            })
            .collect();
        sessions.sort_by(|a, b| {
            order_key(a, &self.order)
                .cmp(&order_key(b, &self.order))
                .then_with(|| text(a, "id").cmp(text(b, "id")))
        });
        sessions
            .into_iter()
            .filter_map(|s| {
                let gid = text(s, "group_id");
                let id = text(s, "id");
                let row = SessionRow::new(
                    s,
                    self.drafts.get(id),
                    Some(id) == self.active.as_deref(),
                    self.groups.get(gid),
                    self.utc_offset,
                );
                let matched = !query
                    || needle.is_empty()
                    || !row.matches.is_null()
                    || [&row.id, &row.title, &row.root, &row.status.label()]
                        .into_iter()
                        .any(|t| t.to_lowercase().contains(&needle));
                matched.then_some(row)
            })
            .collect()
    }

    /// Seed the browser from the same first window the shell already holds.
    pub fn seed(
        sessions: Vec<Value>,
        projects: Vec<Value>,
        groups: BTreeMap<String, Value>,
    ) -> Self {
        Self {
            sessions,
            projects,
            groups,
            ..Self::default()
        }
    }

    pub fn ids(&self) -> Vec<String> {
        self.rows(true).into_iter().map(|r| r.id).collect()
    }

    pub fn selection(&self) -> Option<String> {
        self.rows(true).get(self.index).map(|r| r.id.clone())
    }

    pub fn title(&self) -> &'static str {
        if self.archived {
            "Sessions · archived"
        } else {
            "Sessions"
        }
    }

    pub fn hints(&self) -> [(&'static str, &'static str); 11] {
        [
            ("↑/↓", "move"),
            ("Enter", "open"),
            ("C-n", "new"),
            ("C-f", "fork"),
            ("C-s", "star"),
            ("C-d", "delete"),
            ("C-x", "export"),
            ("C-b", "project"),
            (
                "C-u",
                if self.show_empty {
                    "hide empty"
                } else {
                    "show empty"
                },
            ),
            (
                "C-a",
                if self.archived {
                    "hide archived"
                } else {
                    "show archived"
                },
            ),
            ("Esc", "cancel"),
        ]
    }

    fn scoped_groups(&self) -> Vec<&Value> {
        let pid = self
            .project_scope
            .as_deref()
            .or_else(|| (self.projects.len() == 1).then(|| text(&self.projects[0], "id")));
        let mut groups: Vec<_> = self
            .groups
            .values()
            .filter(|g| pid.is_some_and(|p| p == text(g, "project_id")))
            .collect();
        groups.sort_by_key(|r| (text(r, "name"), text(r, "id")));
        groups
    }

    fn request(&mut self, after: Option<String>, merge_head: bool) -> Effect {
        self.generation = self.generation.wrapping_add(1);
        self.after = after.clone();
        self.merge_head = merge_head;
        self.loading = true;
        self.error = None;
        let mut dirty: Vec<_> = self
            .drafts
            .values()
            .filter(|t| t.dirty())
            .map(|t| t.session_id.clone())
            .collect();
        dirty.sort();
        let searching = !self.query.text.trim().is_empty();
        self.query_head = searching && after.is_none();
        let query = Query::Search(SessionSearch {
            query: self.query.text.clone(),
            limit: if self.searched {
                SEARCH_PAGE_SIZE
            } else {
                PAGE_SIZE
            },
            after,
            project: self.project_scope.clone(),
            groups: (!self.selected_groups.is_empty())
                .then(|| self.selected_groups.iter().cloned().collect()),
            dirty,
            include_archived: searching,
            only_archived: self.archived,
            ..SessionSearch::default()
        });
        Effect::Query {
            query,
            reply: Reply::BrowserPage {
                generation: self.generation,
            },
        }
    }

    fn request_preview(&mut self) -> Option<Effect> {
        let id = self.selection()?;
        if self.previews.contains_key(&id) || self.pending_preview.as_deref() == Some(&id) {
            return None;
        }
        self.preview_generation = self.preview_generation.wrapping_add(1);
        self.pending_preview = Some(id.clone());
        Some(Effect::Query {
            query: Query::Recent {
                session: id.clone(),
            },
            reply: Reply::BrowserPreview {
                session: id,
                generation: self.preview_generation,
            },
        })
    }

    fn sync_selection(&mut self) {
        let ids = self.ids();
        if let Some(i) = self
            .preferred_selection
            .as_ref()
            .and_then(|id| ids.iter().position(|row| row == id))
        {
            self.index = i;
            self.preferred_selection = None;
        } else {
            self.index = self.index.min(ids.len().saturating_sub(1));
        }
        self.scroll = scroll_start(ids.len(), self.index, self.scroll, self.budget);
    }

    fn reset_query(&mut self) -> Effect {
        self.searched = true;
        self.index = 0;
        self.scroll = 0;
        self.preferred_selection = self
            .query
            .text
            .trim()
            .is_empty()
            .then(|| self.active.clone())
            .flatten();
        self.next = None;
        for row in &mut self.sessions {
            if let Some(row) = row.as_object_mut() {
                row.remove("match");
            }
        }
        self.request(None, false)
    }

    fn close(&mut self) {
        self.open = false;
        self.dragging_scrollbar = false;
        self.generation = self.generation.wrapping_add(1);
        self.preview_generation = self.preview_generation.wrapping_add(1);
        self.pending_preview = None;
    }
}

pub fn scroll_start(total: usize, selected: usize, scroll: usize, budget: usize) -> usize {
    let budget = budget.max(1);
    scroll
        .min(selected)
        .max((selected + 1).saturating_sub(budget))
        .min(total.saturating_sub(budget))
}

fn merge_rows(base: &mut Vec<Value>, new: impl IntoIterator<Item = Value>) {
    let positions: BTreeMap<_, _> = base
        .iter()
        .enumerate()
        .map(|(i, r)| (text(r, "id").to_owned(), i))
        .collect();
    for new in new {
        if let Some(&i) = positions.get(text(&new, "id")) {
            base[i] = new;
        } else {
            base.push(new);
        }
    }
}

fn group_target(state: &BrowserState, row: &SessionRow) -> Target {
    let project = state
        .sessions
        .iter()
        .find(|s| text(s, "id") == row.id)
        .map_or("", |s| text(s, "project_id"));
    Target::Session {
        project: project.into(),
        group: row.group_id.clone(),
        id: row.id.clone(),
    }
}

fn browser_key(state: &mut BrowserState, key: KeyEvent) -> Vec<Effect> {
    let reorder = matches!(key.code, KeyCode::Up | KeyCode::Down)
        && key
            .modifiers
            .intersects(KeyModifiers::SHIFT | KeyModifiers::ALT);
    if key.kind == KeyEventKind::Release || (!reorder && key.modifiers.contains(KeyModifiers::ALT))
    {
        return Vec::new();
    }
    let ctrl = key.modifiers.contains(KeyModifiers::CONTROL);
    let rows = state.rows(true);
    let row = rows.get(state.index);
    let delta = if ctrl {
        None
    } else {
        match key.code {
            KeyCode::Up => Some(-1),
            KeyCode::Down => Some(1),
            KeyCode::PageUp => Some(-(state.budget.max(1) as isize)),
            KeyCode::PageDown => Some(state.budget.max(1) as isize),
            _ => None,
        }
    };
    if let Some(delta) = delta {
        if reorder && let Some(row) = row {
            state.close();
            return vec![Effect::ReorderSession {
                id: row.id.clone(),
                delta: delta.signum(),
            }];
        }
        state.preferred_selection = None;
        state.index = state
            .index
            .saturating_add_signed(delta)
            .min(rows.len().saturating_sub(1));
        return Vec::new();
    }
    if ctrl {
        let KeyCode::Char(ch) = key.code else {
            return Vec::new();
        };
        match ch.to_ascii_lowercase() {
            'a' => {
                state.archived = !state.archived;
                state.sessions.clear();
                return vec![state.reset_query()];
            }
            'p' if state.projects.len() > 1 => {
                return vec![Effect::ChooseSearchProject(state.projects.clone())];
            }
            'g' => {
                let groups = state.scoped_groups();
                if groups.len() > 1 || !state.selected_groups.is_empty() {
                    return vec![Effect::ChooseSearchGroups {
                        groups: groups.into_iter().cloned().collect(),
                        selected: state.selected_groups.clone(),
                    }];
                }
            }
            'u' => {
                state.show_empty = !state.show_empty;
                state.index = 0;
                state.scroll = 0;
                state.preferred_selection = state
                    .query
                    .text
                    .trim()
                    .is_empty()
                    .then(|| state.active.clone())
                    .flatten();
            }
            'r' if state.error.is_some() => {
                return vec![state.request(state.after.clone(), state.merge_head)];
            }
            'n' => {
                let group = state.active.as_deref().and_then(|active| {
                    let row = state
                        .sessions
                        .iter()
                        .find(|row| text(row, "id") == active)?;
                    row["group_id"]
                        .as_str()
                        .filter(|id| !id.is_empty())
                        .map(str::to_owned)
                });
                state.close();
                return vec![Effect::NewSession {
                    project: String::new(),
                    root: String::new(),
                    group,
                }];
            }
            'f' | 's' | 'd' | 'x' | 'o' | 'b' => {
                if let Some(row) = row {
                    let target = group_target(state, row);
                    state.close();
                    return vec![match ch.to_ascii_lowercase() {
                        'f' => Effect::Mutate(Mutation::ForkSession {
                            id: row.id.clone(),
                            through: None,
                        }),
                        's' => Effect::SetBrowserFavorite {
                            id: row.id.clone(),
                            favorite: !row.favorite,
                        },
                        'd' => Effect::BrowserDialog(Dialog::Delete {
                            targets: vec![target],
                            label: "this session".into(),
                        }),
                        'x' => Effect::BrowserDialog(Dialog::Export {
                            session: row.id.clone(),
                            title: row.title.clone(),
                        }),
                        'o' => Effect::ChooseSessionGroup(target),
                        _ => Effect::ChooseSessionProject(target),
                    }];
                }
            }
            _ => (),
        }
    } else {
        match key.code {
            KeyCode::Esc => state.close(),
            KeyCode::Enter => {
                if let Some(row) = row {
                    state.close();
                    return vec![Effect::OpenSession(row.id.clone())];
                }
            }
            KeyCode::Backspace | KeyCode::Char(_) if state.query.key(key.code) => {
                return vec![state.reset_query()];
            }
            _ => (),
        }
    }
    Vec::new()
}

pub fn update(state: &mut BrowserState, msg: BrowserMsg) -> Vec<Effect> {
    if !state.open && !matches!(msg, BrowserMsg::Open { .. } | BrowserMsg::Catalog { .. }) {
        return Vec::new();
    }
    let mut effects = match msg {
        BrowserMsg::Open { active } => {
            state.open = true;
            state.active = active.clone();
            state.preferred_selection = active;
            state.index = 0;
            state.scroll = 0;
            state.query = Field::default();
            state.project_scope = None;
            state.selected_groups.clear();
            state.archived = false;
            state.keep_seed = !state.sessions.is_empty();
            state.searched = false;
            vec![state.request(None, false)]
        }
        BrowserMsg::Close => {
            state.close();
            Vec::new()
        }
        BrowserMsg::FleetGap => vec![state.request(None, true)],
        BrowserMsg::Key(key) => browser_key(state, key),
        BrowserMsg::Resize { budget } => {
            state.budget = budget;
            Vec::new()
        }
        BrowserMsg::Paste(text) => {
            if state
                .query
                .insert(&text.split_whitespace().collect::<Vec<_>>().join(" "))
            {
                vec![state.reset_query()]
            } else {
                Vec::new()
            }
        }
        BrowserMsg::Project(project) => {
            state.project_scope = project;
            state.selected_groups.clear();
            state.sessions.clear();
            vec![state.reset_query()]
        }
        BrowserMsg::Groups(groups) => {
            state.selected_groups = groups;
            state.sessions.clear();
            vec![state.reset_query()]
        }
        BrowserMsg::Catalog { projects, groups } => {
            state.projects = projects;
            state.groups = groups;
            Vec::new()
        }
        BrowserMsg::Page { generation, result } if generation == state.generation => {
            state.loading = false;
            state.keep_seed = false;
            state.preferred_selection = state
                .preferred_selection
                .take()
                .or_else(|| state.selection());
            match result {
                Ok(v) => {
                    if let Some(order) = v["order"].as_str() {
                        state.order = order.to_owned();
                    }
                    let mut sessions = v["sessions"].as_array().cloned().unwrap_or_default();
                    // A search started before a move must not undo the accepted placement.
                    for row in &mut sessions {
                        if let Some(cached) = state
                            .sessions
                            .iter()
                            .find(|cached| cached["id"] == row["id"])
                        {
                            keep_newer_placement(row, cached);
                        }
                    }
                    if state.after.is_none() && !state.merge_head {
                        if state.project_scope.is_none()
                            && state.query.text.is_empty()
                            && let Some(id) = &state.active
                            && !sessions.iter().any(|r| text(r, "id") == id)
                            && let Some(row) = state.sessions.iter().find(|r| text(r, "id") == id)
                        {
                            sessions.push(row.clone());
                        }
                        state.sessions = sessions;
                    } else {
                        merge_rows(&mut state.sessions, sessions);
                    }
                    if !state.merge_head {
                        state.next = v["next_cursor"].as_str().map(str::to_owned);
                    }
                }
                Err(error) => state.error = Some(error),
            }
            Vec::new()
        }
        BrowserMsg::Preview {
            id,
            generation,
            result,
        } if generation == state.preview_generation => {
            state.pending_preview = None;
            state.previews.insert(id, result);
            Vec::new()
        }
        BrowserMsg::Changed { id, row, created } => {
            state.preferred_selection = state.selection();
            state.previews.remove(&id);
            if let Some(patch) = row.as_object()
                && let Some(old) = state
                    .sessions
                    .iter_mut()
                    .find(|r| text(r, "id") == id)
                    .and_then(Value::as_object_mut)
            {
                old.extend(patch.iter().map(|(k, v)| (k.clone(), v.clone())));
            }
            if created && state.query.text.trim().is_empty() {
                vec![state.request(None, true)]
            } else {
                Vec::new()
            }
        }
        BrowserMsg::Deleted(id) => {
            state.preferred_selection = state.selection().filter(|s| s != &id);
            state.sessions.retain(|r| text(r, "id") != id);
            state.previews.remove(&id);
            Vec::new()
        }
        BrowserMsg::Select { index, open } => {
            state.preferred_selection = None;
            state.index = index;
            state.sync_selection();
            if open && let Some(id) = state.selection() {
                state.close();
                vec![Effect::OpenSession(id)]
            } else {
                Vec::new()
            }
        }
        BrowserMsg::ScrollTo { start, budget } => {
            state.preferred_selection = None;
            state.budget = budget;
            state.scroll = start;
            state.index = state.index.clamp(start, start + budget - 1);
            Vec::new()
        }
        BrowserMsg::PageMore if !state.loading && state.next.is_some() => {
            vec![state.request(state.next.clone(), false)]
        }
        _ => Vec::new(),
    };
    state.sync_selection();
    if state.open {
        if !state.loading
            && state.error.is_none()
            && state.next.is_some()
            && state.index + 6 >= state.ids().len()
        {
            effects.push(state.request(state.next.clone(), false));
        }
        effects.extend(state.request_preview());
    }
    effects
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct Panes {
    pub divider: usize,
    pub list_x: usize,
    pub list_width: usize,
    pub preview_x: usize,
    pub preview_width: usize,
    pub budget: usize,
}

/// The rectangle is the host content widened by one column on each side.
pub fn panes(area: Rect) -> Panes {
    let inner = usize::from(area.width.saturating_sub(2));
    let list = (inner / 2)
        .max((inner * 3 / 5).min(inner.saturating_sub(40)))
        .clamp(4, inner.saturating_sub(4).max(4));
    let divider = list + 1;
    Panes {
        divider,
        list_x: 2,
        list_width: list.saturating_sub(4).max(1),
        preview_x: divider + 2,
        preview_width: usize::from(area.width).saturating_sub(divider + 4).max(1),
        budget: usize::from(area.height.saturating_sub(2)).max(1),
    }
}

fn thumb_offset(start: usize, budget: usize, max: usize) -> usize {
    ((budget - 1) as f64 * (start as f64 / max as f64)) as usize
}

pub(super) fn scroll_pointer(
    area: Rect,
    state: &mut BrowserState,
    pointer: Pointer,
) -> Option<Vec<Effect>> {
    match pointer.kind {
        PointerKind::Up => {
            return std::mem::take(&mut state.dragging_scrollbar).then(Vec::new);
        }
        PointerKind::Down => state.dragging_scrollbar = false,
        PointerKind::Drag if state.dragging_scrollbar => {}
        _ => return None,
    }

    let pane = panes(area);
    let max = state.ids().len().saturating_sub(pane.budget);
    if max == 0 {
        return None;
    }
    let top = area.y.saturating_add(2);
    let row = pointer.point.y;
    let offset = usize::from(row.saturating_sub(top)).min(pane.budget - 1);
    if pointer.kind == PointerKind::Down {
        let col = area.x.saturating_add(pane.divider.saturating_sub(2) as u16);
        if !(col.saturating_sub(1)..=col).contains(&pointer.point.x)
            || !(top..area.bottom()).contains(&row)
        {
            return None;
        }
        state.dragging_scrollbar = true;
        let start = scroll_start(max + pane.budget, state.index, state.scroll, pane.budget);
        if offset == thumb_offset(start, pane.budget, max) {
            return Some(Vec::new());
        }
    }

    // The thumb is one cell wide, so its grip offset is always zero.
    let span = (pane.budget - 1).max(1);
    let start = (offset as f64 / span as f64 * max as f64).round() as usize;
    Some(update(
        state,
        BrowserMsg::ScrollTo {
            start,
            budget: pane.budget,
        },
    ))
}

struct ScopeControl {
    name: &'static str,
    value: String,
    key: &'static str,
    x: usize,
    w: usize,
}

fn scope_controls(columns: usize, state: &BrowserState) -> Vec<ScopeControl> {
    let mut controls = Vec::new();
    let mut add = |name, value: String, key| {
        let natural = width(name) + 7 + width(&value);
        controls.push(ScopeControl {
            name,
            value,
            key,
            x: 0,
            w: natural,
        });
    };
    if state.projects.len() > 1 {
        let label = state
            .project_scope
            .as_ref()
            .and_then(|id| state.projects.iter().find(|p| text(p, "id") == id))
            .map_or("All projects", project_label);
        add("Project", label.into(), "C-p");
    }
    if state.scoped_groups().len() > 1 || !state.selected_groups.is_empty() {
        let label = if state.selected_groups.is_empty() {
            "All groups".into()
        } else {
            format!("{} selected", state.selected_groups.len())
        };
        add("Groups", label, "C-g");
    }
    let total = controls.iter().map(|c| c.w).sum::<usize>() + controls.len().saturating_sub(1) * 3;
    let mut over = total.saturating_sub(columns);
    let mut x = 0;
    for c in &mut controls {
        let reduction = over.min(width(&c.value).saturating_sub(4));
        over -= reduction;
        c.w = (c.w - reduction).min(columns.saturating_sub(x));
        c.x = x;
        x += c.w + 3;
    }
    controls
        .into_iter()
        .take_while(|c| c.w > width(c.name) + 7)
        .collect()
}

fn control_room(area: Rect, state: &BrowserState) -> (Vec<ScopeControl>, usize, usize) {
    let content = usize::from(area.width.saturating_sub(4)).max(1);
    let controls = scope_controls(content * 2 / 5, state);
    let used = controls.last().map_or(0, |c| c.x + c.w);
    (
        controls,
        content + 1 - used,
        if used > 0 {
            content.saturating_sub(used + 2).max(1)
        } else {
            content
        },
    )
}

pub fn cursor(area: Rect, state: &BrowserState) -> (u16, u16) {
    let (_, _, query_w) = control_room(area, state);
    (
        area.x + field_cursor(1, query_w, &state.query).0 as u16,
        area.y,
    )
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum BrowserHit {
    Row(usize),
    Project,
    Groups,
}

pub fn hit(area: Rect, state: &BrowserState, col: u16, row: u16) -> Option<BrowserHit> {
    if !(area.x..area.right()).contains(&col) || !(area.y..area.bottom()).contains(&row) {
        return None;
    }
    let x = usize::from(col - area.x);
    let y = usize::from(row - area.y);
    let pane = panes(area);
    if y == 0 {
        let (controls, start, _) = control_room(area, state);
        return controls
            .iter()
            .find(|c| (start + c.x..start + c.x + c.w).contains(&x))
            .map(|c| {
                if c.name == "Project" {
                    BrowserHit::Project
                } else {
                    BrowserHit::Groups
                }
            });
    }
    if y < 2 || x < pane.list_x || x >= pane.divider {
        return None;
    }
    let total = state.ids().len();
    let i = scroll_start(total, state.index, state.scroll, pane.budget) + y - 2;
    (i < total).then_some(BrowserHit::Row(i))
}

/// Draw the query, list, preview and their dividers. The caller paints modal chrome.
/// `area` starts at the host's query row, includes the border columns, and ends
/// just before the footer separator row.
pub fn render(area: Rect, buffer: &mut Buffer, state: &BrowserState, palette: &dyn Palette) {
    if area.width < 5 || area.height < 2 {
        return;
    }
    let pane = panes(area);
    let (controls, scope_x, query_w) = control_room(area, state);
    let h = usize::from(area.height);
    let w = usize::from(area.width);
    // Include the connector to the host footer separator, not the rest of the footer.
    let mut p = Paint {
        area: Rect::new(area.x, area.y, area.width, area.height.saturating_add(1)),
        buffer,
        theme: palette,
    };
    let bg = p.color("dialog-bg");
    let fg = p.color("dialog-fg");
    let hint = p.color("dialog-hint");
    let border = p.color("dialog-border");
    let key_ink = p.color("dialog-hint-key");
    let border_style = plain(border, bg);
    for y in 0..h {
        p.fill(1, y, w - 2, plain(fg, bg));
    }
    draw_field(&mut p, 1, 0, query_w, &state.query, "", bg);
    for c in controls {
        let label = format!("{}: ", c.name);
        let mut x = p.put(scope_x + c.x, 0, &label, plain(hint, bg));
        let value = ellipsize(&c.value, c.w.saturating_sub(width(c.name) + 7));
        x = p.put(x, 0, &value, plain(fg, bg).add_modifier(Modifier::BOLD));
        p.put(
            x + 2,
            0,
            c.key,
            plain(key_ink, bg).add_modifier(Modifier::BOLD),
        );
    }
    super::paint::divider(&mut p, 1, border, bg);
    let rows = state.rows(true);
    let total = rows.len();
    let start = scroll_start(total, state.index, state.scroll, pane.budget);
    let status = if state.error.is_some() {
        Some("Could not load sessions · C-r retry")
    } else if state.loading && !state.keep_seed && !state.query_head {
        Some(if state.sessions.is_empty() {
            "Loading sessions…"
        } else {
            "Loading more sessions…"
        })
    } else {
        None
    };
    if total > 0 {
        if let Some(status) = status {
            p.put(
                pane.list_x,
                1,
                &ellipsize(status, pane.list_width),
                plain(hint, bg),
            );
        }
        for (i, row) in rows.iter().enumerate().skip(start).take(pane.budget) {
            let project = state.projects.len() != 1;
            let group =
                (state.projects.is_empty() || state.groups.len() > 1) && row.group_id.is_some();
            draw_session(
                &mut p,
                (pane.list_x, 2 + i - start),
                pane.list_width,
                row,
                i == state.index,
                bg,
                (project, group),
            );
        }
    } else {
        let message = status.unwrap_or_else(|| {
            if !state.query.text.trim().is_empty() {
                "No matches"
            } else if !state.show_empty
                && state
                    .sessions
                    .iter()
                    .any(|r| num(r, "turn_count") == 0 && untitled(r))
            {
                "Only empty untitled sessions hidden"
            } else {
                "No sessions yet"
            }
        });
        p.put(
            pane.list_x + pane.list_width.saturating_sub(width(message)) / 2,
            3,
            &ellipsize(message, pane.list_width),
            plain(hint, bg),
        );
    }
    p.put(pane.divider, 1, "┬", border_style);
    for y in 2..h {
        p.put(pane.divider, y, "│", border_style);
    }
    p.put(pane.divider, h, "┴", border_style);
    if total > pane.budget {
        let track = pane.budget;
        let thumb = thumb_offset(start, track, total - track);
        for i in 0..track {
            p.put(
                pane.divider.saturating_sub(2),
                i + 2,
                if i == thumb { "█" } else { "│" },
                plain(if i == thumb { key_ink } else { border }, bg),
            );
        }
    }
    draw_preview(&mut p, pane, state, rows.get(state.index), bg);
}

fn draw_preview(
    p: &mut Paint<'_>,
    pane: Panes,
    state: &BrowserState,
    row: Option<&SessionRow>,
    bg: Color,
) {
    let Some(row) = row else {
        return;
    };
    let hint = p.color("dialog-hint");
    let fg = p.color("dialog-fg");
    let x = pane.preview_x;
    let cols = pane.preview_width;
    p.put(
        x,
        2,
        &ellipsize(&row.title, cols),
        plain(fg, bg).add_modifier(Modifier::BOLD),
    );
    let mut y = 4;
    let query = state.query.text.trim();
    let matches = super::preview::matches(&row.matches);
    let recent = state.previews.get(&row.id);
    let messages = if !matches.is_empty() {
        matches
    } else {
        let note = if !query.is_empty() {
            Some(if state.loading {
                "Searching messages…"
            } else if row.matches["is_in_title"].as_bool() == Some(true)
                || text(&row.matches, "kind") == "title"
            {
                "The title matches. No message matches."
            } else {
                "No message matches."
            })
        } else if recent.is_some_and(Result::is_err) {
            Some("Could not load messages.")
        } else if state.pending_preview.as_deref() == Some(row.id.as_str()) {
            Some("Loading messages…")
        } else {
            None
        };
        let messages = recent
            .and_then(|r| r.as_ref().ok())
            .map_or_else(Vec::new, super::preview::recents);
        if let Some(note) = note.or_else(|| messages.is_empty().then_some("No messages yet.")) {
            if pane.budget > 2 {
                p.put(x, y, &ellipsize(note, cols), plain(hint, bg));
            }
            y += 2;
        }
        messages
    };
    super::preview::paint(
        p,
        super::preview::Plan {
            x,
            y,
            cols,
            end: pane.budget + 2,
            messages: &messages,
            query,
            zone: state.utc_offset,
            bg,
        },
    );
}

pub(super) fn message_stamp(value: Option<i64>, zone: i32) -> String {
    stamp(value, zone)
}
