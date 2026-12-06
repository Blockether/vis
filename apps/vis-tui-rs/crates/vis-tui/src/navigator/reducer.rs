use std::collections::BTreeSet;

use crossterm::event::{
    KeyCode, KeyEvent, KeyEventKind, KeyModifiers, MouseButton, MouseEvent, MouseEventKind,
};
use ratatui::layout::Rect;
use serde_json::{Value, json};
use vis_tui_wire::navigator::{Mutation, Query, SessionSearch, SessionWindow};

use super::{
    Effect,
    menu::*,
    model::*,
    paint::{folder_matches, folder_window, footer_pairs, position_pairs},
    rows::*,
};

const ARCHIVED_GROUP_PAGE: usize = 15;

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Hit {
    Rail,
    Row(usize),
    Help,
    Back,
    SearchField,
    Folder(usize),
    NewFolder,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum Reply {
    Projects,
    Overview,
    Page {
        project: String,
        generation: u64,
    },
    GroupHead {
        project: String,
        generation: u64,
    },
    Current {
        project: String,
        generation: u64,
    },
    Groups {
        project: String,
        generation: u64,
    },
    Search {
        generation: u64,
    },
    Directory {
        generation: u64,
    },
    Metrics {
        session: String,
    },
    ForkPoints {
        session: String,
    },
    MoveGroups {
        project: String,
        session: String,
    },
    SidebarMoveGroups {
        project: String,
        sessions: Vec<String>,
        index: usize,
    },
    SidebarExport {
        session: String,
        index: usize,
    },
    BrowserPage {
        generation: u64,
    },
    BrowserPreview {
        session: String,
        generation: u64,
    },
}

#[derive(Clone, Debug)]
pub enum NavigatorMsg {
    Open {
        focused: bool,
        height: u16,
    },
    Close,
    Focus(bool),
    Key(KeyEvent, u16),
    Pointer(MouseEvent, Rect),
    Paste(String, u16),
    Wire(Reply, Result<Value, String>),
    Mutation(Mutation, Result<Value, String>, u16),
    SavedSessionDeleted(String),
    SessionsMoved {
        project: String,
        sessions: Vec<String>,
        height: u16,
    },
    Refresh(u16),
    SafetyPoll {
        now: u64,
        dirty: Vec<String>,
    },
    RefreshImportedProject {
        project: Option<String>,
        height: u16,
    },
    Clock {
        now_ms: i64,
        utc_offset: i32,
    },
}

pub fn refresh(state: &mut NavigatorState) -> Vec<Effect> {
    state.loading = true;
    state.error = None;
    vec![
        Effect::Query {
            query: Query::Projects { catalog: false },
            reply: Reply::Projects,
        },
        Effect::Query {
            query: Query::Overview {
                dirty: dirty_ids(state),
            },
            reply: Reply::Overview,
        },
    ]
}

fn next_generation(state: &mut NavigatorState) -> u64 {
    state.generation = state.generation.wrapping_add(1);
    state.generation
}

impl NavigatorState {
    fn ready_for_safety_poll(&self) -> bool {
        self.open
            && !self.loading
            && self.folder.is_none()
            && self.search.is_none()
            && self.removing.is_none()
            && self
                .pages
                .iter()
                .flat_map(|pages| pages.values())
                .all(|page| !page.loading)
    }

    pub(crate) fn safety_poll_deadline<'a>(
        &self,
        now: u64,
        dirty: impl Iterator<Item = &'a str>,
    ) -> Option<u64> {
        self.ready_for_safety_poll().then(|| {
            self.last_safety_poll
                .as_ref()
                .map_or(now, |(last, previous)| {
                    let delay = if previous.iter().map(String::as_str).eq(dirty) {
                        60_000
                    } else {
                        0
                    };
                    last.saturating_add(delay)
                })
        })
    }
}

pub(super) fn dirty_ids(state: &NavigatorState) -> Vec<String> {
    if let Some(dirty) = &state.local_dirty {
        return dirty.clone();
    }
    state
        .tabs
        .iter()
        .chain(state.drafts.values())
        .filter(|t| t.dirty() && !t.session_id.is_empty())
        .map(|t| t.session_id.clone())
        .collect::<BTreeSet<_>>()
        .into_iter()
        .collect()
}

fn move_cursor(state: &mut NavigatorState, step: isize) {
    state.index = state
        .index
        .saturating_add_signed(step)
        .min(entries(state).len());
}

fn toggle<T: Ord + Clone>(set: &mut BTreeSet<T>, id: T) -> bool {
    if set.remove(&id) {
        false
    } else {
        set.insert(id);
        true
    }
}

fn page_query(state: &mut NavigatorState, pid: &str, height: u16) -> Vec<Effect> {
    let generation = next_generation(state);
    state.page_generations.insert(pid.into(), generation);
    let dirty = dirty_ids(state);
    let q = state
        .pages
        .get_or_insert_with(Default::default)
        .entry(pid.into())
        .or_default();
    if dirty != q.dirty {
        q.dirty.clone_from(&dirty);
        q.after = None;
        q.history.clear();
    }
    q.loading = true;
    q.error = None;
    let after = q.after.clone();
    let offset = q.group_offset;
    let archived = state.archived_sessions.contains(pid);
    let archived_groups = state.archived_groups.contains(pid);
    let shelf_limit = state
        .shelf_limits
        .iter()
        .filter(|((p, _), _)| p == pid)
        .map(|(_, &limit)| limit)
        .max();
    let separate_groups = archived != archived_groups || after.is_some();
    let window = SessionWindow {
        limit: usize::from(height.saturating_sub(10).clamp(5, 30)),
        project: Some(pid.into()),
        dirty,
        after,
        grouped: true,
        archived,
        shelf_limit: Some(shelf_limit.unwrap_or(GROUP_SHELF_ROWS)),
        group_limit: archived_groups.then_some(ARCHIVED_GROUP_PAGE),
        group_offset: archived_groups.then_some(offset),
        ..SessionWindow::default()
    };
    let mut effects = vec![Effect::Query {
        query: Query::Sessions(window.clone()),
        reply: Reply::Page {
            project: pid.into(),
            generation,
        },
    }];
    if separate_groups {
        effects.push(Effect::Query {
            query: Query::Sessions(SessionWindow {
                archived: archived_groups,
                limit: 1,
                after: None,
                ..window
            }),
            reply: Reply::GroupHead {
                project: pid.into(),
                generation,
            },
        });
    }
    effects
}

fn show_search_page(search: &mut RailSearch) {
    search.rows = search
        .hits
        .iter()
        .skip(search.offset)
        .take(search.page_size)
        .cloned()
        .collect();
    search.has_more = search.offset + search.rows.len() < search.hits.len();
}

fn search_query(state: &mut NavigatorState, height: u16) -> Vec<Effect> {
    let generation = next_generation(state);
    let Some(search) = state.search.as_mut() else {
        return Vec::new();
    };
    search.generation = generation;
    search.error = None;
    search.hits.clear();
    search.rows.clear();
    search.has_more = false;
    search.page_size = usize::from((height.saturating_sub(8) / 2).clamp(5, 40));
    search.loading = !search.field.text.trim().is_empty();
    if !search.loading {
        return Vec::new();
    }
    let query = Query::Search(SessionSearch {
        query: search.field.text.clone(),
        limit: 200,
        include_archived: true,
        ..SessionSearch::default()
    });
    vec![Effect::Query {
        query,
        reply: Reply::Search { generation },
    }]
}

fn show_page(
    state: &mut NavigatorState,
    pid: &str,
    kind: PageKind,
    next: bool,
    group: Option<String>,
    height: u16,
) -> Vec<Effect> {
    match kind {
        PageKind::Search => {
            let Some(search) = state.search.as_mut() else {
                return Vec::new();
            };
            if next && search.has_more {
                search.offset += search.page_size;
            } else if !next {
                search.offset = search.offset.saturating_sub(search.page_size);
            }
            state.index = 0;
            show_search_page(search);
            Vec::new()
        }
        PageKind::Sessions | PageKind::Groups | PageKind::GroupShelf => {
            let page = state
                .pages
                .get_or_insert_with(Default::default)
                .entry(pid.into())
                .or_default();
            match kind {
                PageKind::Sessions if next => {
                    let Some(next) = page.next.clone() else {
                        return Vec::new();
                    };
                    page.history.push(page.after.replace(next));
                }
                PageKind::Sessions => {
                    if let Some(after) = page.history.pop() {
                        page.after = after;
                    }
                }
                PageKind::Groups => {
                    page.group_offset = if next {
                        page.group_offset + ARCHIVED_GROUP_PAGE
                    } else {
                        page.group_offset.saturating_sub(ARCHIVED_GROUP_PAGE)
                    }
                }
                PageKind::GroupShelf => {
                    if let Some(group) = group {
                        *state
                            .shelf_limits
                            .entry((pid.into(), group))
                            .or_insert(GROUP_SHELF_ROWS) += GROUP_SHELF_ROWS;
                    }
                }
                PageKind::Search => unreachable!(),
            }
            page_query(state, pid, height)
        }
    }
}

fn command(state: &mut NavigatorState, command: Command, height: u16) -> Vec<Effect> {
    let pid = command.target.project().to_owned();
    match command.verb {
        Verb::ShowArchivedSessions => {
            toggle(&mut state.archived_sessions, pid.clone());
            state.expanded.insert(pid.clone());
            let page = state
                .pages
                .get_or_insert_with(Default::default)
                .entry(pid.clone())
                .or_default();
            page.after = None;
            page.next = None;
            page.history.clear();
            page.sessions.clear();
            page_query(state, &pid, height)
        }
        Verb::ShowArchivedGroups => {
            toggle(&mut state.archived_groups, pid.clone());
            state.expanded.insert(pid.clone());
            state.groups_folded.remove(&pid);
            state.groups.remove(&pid);
            let page = state
                .pages
                .get_or_insert_with(Default::default)
                .entry(pid.clone())
                .or_default();
            page.group_offset = 0;
            page.group_total = 0;
            page_query(state, &pid, height)
        }
        Verb::ChangeFolder => open_folder(state, Some(pid)),
        Verb::Refresh => refresh_with_windows(state, height),
        Verb::Select => {
            match command.target {
                Target::Project(pid) => {
                    toggle(&mut state.selected_projects, pid);
                }
                Target::Session { project, id, .. } => {
                    toggle(state.selected_sessions.entry(project).or_default(), id);
                }
                Target::Group { .. } => (),
            }
            Vec::new()
        }
        _ => {
            let nested_group = matches!(command.target, Target::Group { .. })
                && focused_entry(state)
                    .is_some_and(|row| matches!(row.kind, RowKind::Session { .. }));
            command_effects(state, command)
                .into_iter()
                .map(|effect| match effect {
                    Effect::Dialog(dialog) if nested_group => Effect::UnanchoredDialog(dialog),
                    effect => effect,
                })
                .collect()
        }
    }
}

fn activate(state: &mut NavigatorState, row: Row, height: u16) -> Vec<Effect> {
    let pid = row.project;
    match row.kind {
        RowKind::Project if row.fold.is_some() => {
            if toggle(&mut state.expanded, pid.clone())
                && !state.pages.as_ref().is_some_and(|p| p.contains_key(&pid))
            {
                return page_query(state, &pid, height);
            }
        }
        RowKind::Project | RowKind::Group { .. } if row.fold.is_none() => {
            let target = Target::Project(pid.clone());
            return vec![Effect::UseProject {
                id: pid,
                root: root(state, &target),
            }];
        }
        RowKind::Section(Section::Groups) => {
            toggle(&mut state.groups_folded, pid);
        }
        RowKind::Section(Section::Sessions) => {
            toggle(&mut state.sessions_folded, pid);
        }
        RowKind::Group { id } => {
            toggle(&mut state.group_folds, (pid, id));
        }
        RowKind::Session { id, .. } | RowKind::LocalAttention { id, .. } => {
            return vec![Effect::OpenSession(id)];
        }
        RowKind::Page { kind, next, group } => {
            return show_page(state, &pid, kind, next, group, height);
        }
        _ => (),
    }
    Vec::new()
}

fn fold(state: &mut NavigatorState, open: bool, height: u16) -> Vec<Effect> {
    let rows = entries(state);
    let Some(row) = state.index.checked_sub(1).and_then(|i| rows.get(i)) else {
        return Vec::new();
    };
    if row.fold == Some(open) {
        return activate(state, row.clone(), height);
    }
    if !open
        && let Some(parent) =
            rows.iter().take(state.index - 1).rev().find(|r| {
                r.project == row.project && r.depth() < row.depth() && r.fold == Some(false)
            })
    {
        state.index = parent.index;
        return activate(state, parent.clone(), height);
    }
    Vec::new()
}

fn help(state: &mut NavigatorState) -> Vec<Effect> {
    state.help_open = !state.help_open;
    vec![Effect::Help {
        open: state.help_open,
    }]
}

fn add_here(state: &mut NavigatorState, height: u16) -> Vec<Effect> {
    let Some(row) = focused_entry(state) else {
        return open_folder(state, None);
    };
    let desired = match row.kind {
        RowKind::Section(Section::Groups) => Verb::NewGroup,
        RowKind::Section(Section::Sessions) => Verb::NewSession,
        RowKind::Group { .. } | RowKind::Session { .. } if !row.archived => Verb::NewSession,
        _ => return open_folder(state, None),
    };
    row_menu_items(state, &row)
        .into_iter()
        .filter_map(|item| item.command)
        .find(|cmd| cmd.verb == desired)
        .map_or_else(Vec::new, |cmd| command(state, cmd, height))
}

fn initialize_search(state: &mut NavigatorState) {
    state.search = Some(RailSearch {
        return_index: state.index,
        ..RailSearch::default()
    });
    state.index = 0;
}

fn open_folder(state: &mut NavigatorState, moving: Option<String>) -> Vec<Effect> {
    state.index = 0;
    state.folder = Some(Folder {
        moving,
        ..Folder::default()
    });
    browse(state)
}

fn browse(state: &mut NavigatorState) -> Vec<Effect> {
    let Some(folder) = &state.folder else {
        return Vec::new();
    };
    let typed = &folder.field.text;
    let path = typed.rfind('/').map_or("", |slash| &typed[..=slash]);
    if folder.requested.as_deref() == Some(path) {
        return Vec::new();
    }
    let path = path.to_owned();
    let generation = next_generation(state);
    let folder = state.folder.as_mut().expect("open folder field");
    folder.generation = generation;
    folder.requested = Some(path.clone());
    folder.loading = true;
    folder.base.clear();
    folder.rows.clear();
    folder.index = None;
    vec![Effect::Query {
        query: Query::Browse { path },
        reply: Reply::Directory { generation },
    }]
}

fn project_for_folder(moving: Option<&str>, path: &str) -> Mutation {
    match moving {
        Some(id) => Mutation::EditProject {
            id: id.into(),
            edit: json!({"workspace_root": path}),
        },
        None => Mutation::EnsureProject {
            root: path.into(),
            name: None,
        },
    }
}

fn commit_folder(state: &mut NavigatorState, selected: Option<usize>) -> Vec<Effect> {
    let Some(folder) = state.folder.as_ref() else {
        return Vec::new();
    };
    let path = selected
        .or(folder.index)
        .and_then(|i| folder_matches(folder).nth(i).map(|r| r.path.as_str()))
        .unwrap_or(folder.field.text.trim());
    if path.is_empty() || folder.saving {
        return Vec::new();
    }
    vec![Effect::Mutate(project_for_folder(
        folder.moving.as_deref(),
        path,
    ))]
}

fn new_folder(state: &mut NavigatorState) -> Vec<Effect> {
    if let Some(folder) = state.folder.as_ref().filter(|f| !f.saving) {
        if folder.base.is_empty() {
            state.error = Some("Wait for the folder listing".into());
        } else {
            return vec![Effect::Dialog(Dialog::FolderName {
                path: folder.base.clone(),
            })];
        }
    }
    Vec::new()
}

fn move_folder(folder: &mut Folder, delta: isize) {
    let n = folder_matches(folder).count();
    folder.index = if n == 0 {
        None
    } else if let Some(i) = folder.index {
        i.checked_add_signed(delta).filter(|&i| i < n)
    } else {
        Some(if delta < 0 { n - 1 } else { 0 })
    };
}

impl Field {
    pub fn insert(&mut self, text: &str) -> bool {
        let text: String = text
            .chars()
            .filter(|c| !c.is_control() && !matches!(c, '\u{e200}' | '\u{e201}'))
            .collect();
        if text.is_empty() {
            return false;
        }
        self.text.insert_str(self.cursor, &text);
        self.cursor += text.len();
        true
    }

    pub fn key(&mut self, code: KeyCode) -> bool {
        let before = self.text[..self.cursor]
            .char_indices()
            .next_back()
            .map(|(i, _)| i);
        let after = self.text[self.cursor..]
            .chars()
            .next()
            .map(|c| self.cursor + c.len_utf8());
        match code {
            KeyCode::Left => self.cursor = before.unwrap_or(self.cursor),
            KeyCode::Right => self.cursor = after.unwrap_or(self.cursor),
            KeyCode::Home => self.cursor = 0,
            KeyCode::End => self.cursor = self.text.len(),
            KeyCode::Backspace => {
                if let Some(before) = before {
                    self.text.replace_range(before..self.cursor, "");
                    self.cursor = before;
                    return true;
                }
            }
            KeyCode::Delete => {
                if let Some(after) = after {
                    self.text.replace_range(self.cursor..after, "");
                    return true;
                }
            }
            KeyCode::Char(ch) => return self.insert(ch.encode_utf8(&mut [0; 4])),
            _ => (),
        }
        false
    }
}

fn edit_search(state: &mut NavigatorState, height: u16) -> Vec<Effect> {
    let search = state.search.as_mut().expect("active search");
    search.offset = 0;
    state.index = 0;
    search_query(state, height)
}

fn act_char(state: &mut NavigatorState, ch: char, height: u16) -> Vec<Effect> {
    match ch {
        '/' => initialize_search(state),
        '+' => return add_here(state, height),
        'a' => return open_folder(state, None),
        'r' => return refresh_with_windows(state, height),
        _ => {
            let item = focused_entry(state).and_then(|row| {
                row_menu_items(state, &row)
                    .into_iter()
                    .find(|i| i.key == Some(ch))
            });
            if let Some(cmd) = item.and_then(|m| m.command) {
                return command(state, cmd, height);
            }
            if ch == 's' {
                return vec![Effect::Settings(Target::Project(String::new()))];
            }
        }
    }
    Vec::new()
}

fn key(state: &mut NavigatorState, key: KeyEvent, height: u16) -> Vec<Effect> {
    if !state.open || !state.focused || key.kind == KeyEventKind::Release {
        return Vec::new();
    }
    let mut code = key.code;
    let ctrl = key.modifiers.contains(KeyModifiers::CONTROL);
    if key
        .modifiers
        .intersects(KeyModifiers::ALT | KeyModifiers::SUPER)
    {
        return Vec::new();
    }
    if (ctrl && code == KeyCode::Char('h'))
        || (!ctrl
            && code == KeyCode::Char('?')
            && (state.help_open || (state.folder.is_none() && state.search.is_none())))
    {
        return help(state);
    }
    if state.help_open {
        return Vec::new();
    }
    if ctrl {
        code = match code {
            KeyCode::Char('n') if state.folder.is_some() => return new_folder(state),
            KeyCode::Char('n') => KeyCode::Down,
            KeyCode::Char('p') => KeyCode::Up,
            _ => return Vec::new(),
        };
    }
    if let Some(folder) = state.folder.as_mut() {
        match code {
            KeyCode::Esc => state.folder = None,
            KeyCode::Enter => return commit_folder(state, None),
            KeyCode::Down => move_folder(folder, 1),
            KeyCode::Up => move_folder(folder, -1),
            KeyCode::Tab => {
                let candidate = folder_matches(folder)
                    .nth(folder.index.unwrap_or(0))
                    .map(|row| format!("{}/", row.path.trim_end_matches('/')));
                if let Some(text) = candidate {
                    folder.field = Field {
                        cursor: text.len(),
                        text,
                    };
                    folder.index = None;
                    return browse(state);
                }
            }
            _ => {
                if folder.field.key(code) {
                    folder.index = None;
                    return browse(state);
                }
            }
        }
    } else if let Some(search) = state.search.as_mut() {
        match code {
            KeyCode::Esc => {
                state.index = search.return_index;
                state.search = None;
            }
            KeyCode::Down => move_cursor(state, 1),
            KeyCode::Up => move_cursor(state, -1),
            KeyCode::Enter => {
                if let Some(row) = focused_entry(state) {
                    return activate(state, row, height);
                }
            }
            _ => {
                if search.field.key(code) {
                    return edit_search(state, height);
                }
            }
        }
    } else {
        match code {
            KeyCode::Esc | KeyCode::Tab => state.focused = false,
            KeyCode::Up => move_cursor(state, -1),
            KeyCode::Down => move_cursor(state, 1),
            KeyCode::PageUp | KeyCode::PageDown => {
                let pages = visible_entries(state, height)
                    .len()
                    .saturating_sub(1)
                    .max(1) as isize;
                move_cursor(
                    state,
                    if code == KeyCode::PageUp {
                        -pages
                    } else {
                        pages
                    },
                );
            }
            KeyCode::Home => state.index = usize::from(!entries(state).is_empty()),
            KeyCode::End => state.index = entries(state).len(),
            KeyCode::Left | KeyCode::Right => return fold(state, code == KeyCode::Right, height),
            KeyCode::Enter if state.index == 0 => return open_folder(state, None),
            KeyCode::Enter => {
                if let Some(row) = focused_entry(state) {
                    return activate(state, row, height);
                }
            }
            KeyCode::Char(ch) => return act_char(state, ch, height),
            _ => (),
        }
    }
    Vec::new()
}

pub fn hit(area: Rect, state: &NavigatorState, col: u16, row: u16) -> Option<Hit> {
    if !state.open
        || !(area.x..area.right()).contains(&col)
        || !(area.y..area.bottom()).contains(&row)
    {
        return None;
    }
    let x = usize::from(col - area.x);
    let y = usize::from(row - area.y);
    let h = usize::from(area.height);
    let w = usize::from(area.width);
    let inner = x > 0 && x + 1 < w;
    if y + 2 == h && h > 5 {
        let pairs = footer_pairs(state);
        if let Some(hit) = position_pairs(pairs, w)
            .find_map(|(i, at, len)| (at..at + len).contains(&x).then_some(pairs[i].2).flatten())
        {
            return Some(hit);
        }
    }
    if let Some(folder) = &state.folder {
        let error = state.error.is_some();
        let cap = h.saturating_sub(if error { 9 } else { 8 });
        if inner
            && let Some((i, _)) = y
                .checked_sub(4)
                .and_then(|dy| folder_window(folder, cap).nth(dy))
        {
            return Some(Hit::Folder(i));
        }
        let label_columns = if folder.saving { 16 } else { 18 };
        if y == h.saturating_sub(if error { 5 } else { 4 }) && (2..2 + label_columns).contains(&x) {
            return Some(Hit::NewFolder);
        }
    } else {
        if state.search.is_some() && y == 3 && w > 8 && h > 6 {
            return Some(Hit::SearchField);
        }
        if inner
            && let Some(row) = y
                .checked_sub(top(state))
                .and_then(|dy| visible_entries(state, area.height).into_iter().nth(dy))
        {
            return Some(Hit::Row(row.index));
        }
    }
    Some(Hit::Rail)
}

fn pointer(state: &mut NavigatorState, pointer: MouseEvent, area: Rect) -> Vec<Effect> {
    let hit = hit(area, state, pointer.column, pointer.row);
    if pointer.kind == MouseEventKind::Moved {
        state.hover = hit;
    }
    let Some(hit) = hit else {
        if matches!(pointer.kind, MouseEventKind::Down(_)) {
            state.focused = false;
        }
        return Vec::new();
    };
    let height = area.height;
    match pointer.kind {
        MouseEventKind::ScrollDown | MouseEventKind::ScrollUp => {
            let step = if pointer.kind == MouseEventKind::ScrollDown {
                1
            } else {
                -1
            };
            if let Some(folder) = state.folder.as_mut() {
                move_folder(folder, step);
            } else {
                move_cursor(state, step);
            }
        }
        MouseEventKind::Down(button @ (MouseButton::Left | MouseButton::Right)) => {
            state.focused = true;
            if let Hit::Row(index) = hit {
                state.index = index;
            }
            match (button, hit) {
                (MouseButton::Right, Hit::Row(_)) => {
                    if focused_entry(state).is_some_and(|row| {
                        matches!(
                            row.kind,
                            RowKind::Project
                                | RowKind::Group { .. }
                                | RowKind::Section(_)
                                | RowKind::Session { .. }
                        )
                    }) {
                        return vec![Effect::SidebarMenu {
                            anchor: pointer.row,
                        }];
                    }
                }
                (MouseButton::Left, Hit::Help) => return help(state),
                (MouseButton::Left, Hit::Back) => state.focused = false,
                (MouseButton::Left, Hit::Row(_)) => {
                    if let Some(row) = focused_entry(state) {
                        return activate(state, row, height);
                    }
                }
                (MouseButton::Left, Hit::Folder(index)) => {
                    return commit_folder(state, Some(index));
                }
                (MouseButton::Left, Hit::NewFolder) => return new_folder(state),
                _ => (),
            }
        }
        _ => (),
    }
    Vec::new()
}

fn wire_rows(value: &Value, key: &str) -> Vec<Value> {
    value[key].as_array().cloned().unwrap_or_default()
}

fn group_head(
    state: &mut NavigatorState,
    project: &str,
    generation: u64,
    value: &Value,
) -> Vec<Effect> {
    let p = state
        .pages
        .get_or_insert_with(Default::default)
        .entry(project.into())
        .or_default();
    p.grouped = wire_rows(value, "grouped");
    p.grouped_rest = wire_rows(value, "grouped_rest");
    if let Some(page) = value.get("session_group_page").filter(|p| p.is_object()) {
        p.group_total = num(page, "total") as usize;
        state
            .groups
            .insert(project.into(), wire_rows(page, "groups"));
        Vec::new()
    } else {
        let archived = state.archived_groups.contains(project);
        vec![Effect::Query {
            query: Query::Groups {
                project: project.into(),
                archived,
                limit: archived.then_some(ARCHIVED_GROUP_PAGE),
                offset: p.group_offset,
            },
            reply: Reply::Groups {
                project: project.into(),
                generation,
            },
        }]
    }
}

fn apply_reply(
    state: &mut NavigatorState,
    reply: Reply,
    result: Result<Value, String>,
) -> Vec<Effect> {
    let before = focused_entry(state);
    let mut effects = Vec::new();
    match reply {
        Reply::Projects => {
            state.loading = false;
            match result {
                Ok(v) => {
                    state.projects = wire_rows(&v, "projects");
                    if let Some(overview) = &state.overview {
                        with_gateway_counts(&mut state.projects, overview);
                    }
                    if state.pages.is_none() {
                        if state.expanded.is_empty() {
                            let focus = state
                                .active_project
                                .as_deref()
                                .and_then(|id| project(state, id))
                                .or_else(|| state.projects.first());
                            if let Some(row) = focus {
                                state.expanded.insert(text(row, "id").into());
                            }
                        }
                        state.pages = Some(Default::default());
                        for id in state.expanded.clone() {
                            effects.extend(page_query(state, &id, state.height));
                        }
                    }
                    state
                        .expanded
                        .retain(|pid| state.projects.iter().any(|p| text(p, "id") == pid));
                }
                Err(_) => state.error = Some("Load failed · r retry".into()),
            }
        }
        Reply::Overview => match result {
            Ok(value) => {
                with_gateway_counts(&mut state.projects, &value);
                state.overview = Some(value);
            }
            Err(_) => state.error = Some("Load failed · r retry".into()),
        },
        Reply::Page {
            project,
            generation,
        } if state.page_generations.get(&project) == Some(&generation) => {
            let p = state
                .pages
                .get_or_insert_with(Default::default)
                .entry(project.clone())
                .or_default();
            p.loading = false;
            match result {
                Ok(v) => {
                    p.sessions = wire_rows(&v, "sessions");
                    p.awaiting = wire_rows(&v, "awaiting");
                    p.next = v["next_cursor"].as_str().map(str::to_owned);
                    let session_archive = state.archived_sessions.contains(&project);
                    if p.after.is_none()
                        && session_archive == state.archived_groups.contains(&project)
                    {
                        effects.extend(group_head(state, &project, generation, &v));
                    }
                    let p = state
                        .pages
                        .as_mut()
                        .expect("catalog")
                        .get_mut(&project)
                        .expect("page");
                    let active = state
                        .active_session
                        .as_ref()
                        .filter(|_| state.active_project.as_deref() == Some(&project));
                    if let Some(id) = active.filter(|id| {
                        !p.sessions
                            .iter()
                            .chain(&p.awaiting)
                            .chain(&p.grouped)
                            .any(|row| text(row, "id") == *id)
                    }) {
                        effects.push(Effect::Query {
                            query: Query::Sessions(SessionWindow {
                                ids: vec![id.to_string()],
                                archived: session_archive,
                                ..SessionWindow::default()
                            }),
                            reply: Reply::Current {
                                project,
                                generation,
                            },
                        });
                    } else {
                        p.current = Value::Null;
                    }
                }
                Err(error) => p.error = Some(error),
            }
        }
        Reply::GroupHead {
            project,
            generation,
        } if state.page_generations.get(&project) == Some(&generation) => match result {
            Ok(v) => effects.extend(group_head(state, &project, generation, &v)),
            Err(error) => state.error = Some(error),
        },
        Reply::Current {
            project,
            generation,
        } if state.page_generations.get(&project) == Some(&generation) => {
            if let Some(p) = state
                .pages
                .as_mut()
                .and_then(|pages| pages.get_mut(&project))
            {
                p.current = result
                    .ok()
                    .and_then(|v| wire_rows(&v, "sessions").into_iter().next())
                    .unwrap_or_default();
            }
        }
        Reply::Groups {
            project,
            generation,
        } if state.page_generations.get(&project) == Some(&generation) => match result {
            Ok(v) => {
                let p = state
                    .pages
                    .get_or_insert_with(Default::default)
                    .entry(project.clone())
                    .or_default();
                p.group_total = num(&v, "total") as usize;
                state.groups.insert(project, wire_rows(&v, "groups"));
            }
            Err(error) => state.error = Some(error),
        },
        Reply::Search { generation } => {
            if let Some(s) = state.search.as_mut().filter(|s| s.generation == generation) {
                s.loading = false;
                match result {
                    Ok(v) => {
                        s.hits = wire_rows(&v, "sessions")
                            .into_iter()
                            .filter(|row| row["match"].is_object())
                            .collect();
                        show_search_page(s);
                    }
                    Err(error) => s.error = Some(error),
                }
            }
        }
        Reply::Directory { generation } => {
            if let Some(folder) = state.folder.as_mut().filter(|f| f.generation == generation) {
                folder.loading = false;
                match result {
                    Ok(v) => {
                        folder.base = text(&v, "path").into();
                        folder.rows = wire_rows(&v, "entries")
                            .into_iter()
                            .map(|e| FolderEntry {
                                name: text(&e, "name").into(),
                                path: text(&e, "path").into(),
                                branch: e["branch"].as_str().map(str::to_owned),
                            })
                            .collect();
                    }
                    Err(error) => state.error = Some(error),
                }
            }
        }
        Reply::Metrics { session } => {
            return vec![Effect::Metrics {
                session,
                data: result,
            }];
        }
        Reply::ForkPoints { session } => {
            return vec![Effect::ForkPoints {
                session,
                data: result,
            }];
        }
        _ => (),
    }
    preserve_focus(state, before.as_ref());
    effects
}

fn clear_session(state: &mut NavigatorState, id: &str) {
    let before = focused_entry(state);
    for selected in state.selected_sessions.values_mut() {
        selected.remove(id);
    }
    if let Some(pages) = state.pages.as_mut() {
        for p in pages.values_mut() {
            for rows in [&mut p.sessions, &mut p.grouped, &mut p.awaiting] {
                rows.retain(|v| text(v, "id") != id);
            }
            if text(&p.current, "id") == id {
                p.current = Value::Null;
            }
        }
    }
    if let Some(s) = state.search.as_mut() {
        s.rows.retain(|v| text(search_session(v), "id") != id);
        s.hits.retain(|v| text(search_session(v), "id") != id);
    }
    state.drafts.remove(id);
    state.tabs.retain(|t| t.session_id != id);
    preserve_focus(state, before.as_ref());
}

fn refresh_with_windows(state: &mut NavigatorState, height: u16) -> Vec<Effect> {
    state.height = height;
    let mut effects = refresh(state);
    for pid in state.expanded.clone() {
        effects.extend(page_query(state, &pid, height));
    }
    effects
}

pub fn update(state: &mut NavigatorState, msg: NavigatorMsg) -> Vec<Effect> {
    match msg {
        NavigatorMsg::Open { focused, height } => {
            state.open = true;
            state.focused = focused;
            state.index = 0;
            state.folder = None;
            // Opening already reads these windows. Start the safety interval here.
            state.last_safety_poll = Some((state.now_ms.max(0) as u64, dirty_ids(state)));
            return refresh_with_windows(state, height);
        }
        NavigatorMsg::Close => {
            state.open = false;
            state.focused = false;
            state.help_open = false;
            state.opening = None;
            state.hover = None;
        }
        NavigatorMsg::Focus(focused) => state.focused = focused,
        NavigatorMsg::Clock { now_ms, utc_offset } => {
            state.now_ms = now_ms;
            state.utc_offset = utc_offset;
        }
        NavigatorMsg::Key(event, height) => return key(state, event, height),
        NavigatorMsg::Pointer(event, area) => return pointer(state, event, area),
        NavigatorMsg::Refresh(height) => return refresh_with_windows(state, height),
        NavigatorMsg::RefreshImportedProject { project, height } => {
            let Some(project) = project.filter(|id| {
                state
                    .projects
                    .iter()
                    .any(|row| row["id"].as_str() == Some(id))
            }) else {
                return refresh_with_windows(state, height);
            };
            let mut effects = vec![Effect::Query {
                query: Query::Overview {
                    dirty: dirty_ids(state),
                },
                reply: Reply::Overview,
            }];
            if state.expanded.contains(&project) {
                effects.extend(page_query(state, &project, height));
            }
            return effects;
        }
        NavigatorMsg::SafetyPoll { now, dirty } => {
            let due = state.safety_poll_deadline(now, dirty.iter().map(String::as_str));
            state.local_dirty = Some(dirty);
            if due.is_some_and(|at| now >= at) {
                state.last_safety_poll = Some((now, dirty_ids(state)));
                return refresh_with_windows(state, state.height);
            }
        }
        NavigatorMsg::Wire(reply, value) => return apply_reply(state, reply, value),
        NavigatorMsg::Paste(text, height) => {
            if state.focused
                && let Some(folder) = state.folder.as_mut()
                && folder.field.insert(&text)
            {
                folder.index = None;
                return browse(state);
            }
            if state.focused
                && let Some(search) = state.search.as_mut()
                && search.field.insert(&text)
            {
                return edit_search(state, height);
            }
        }
        NavigatorMsg::SavedSessionDeleted(id) => clear_session(state, &id),
        NavigatorMsg::SessionsMoved {
            project,
            sessions,
            height,
        } => {
            if let Some(selected) = state.selected_sessions.get_mut(&project) {
                for id in sessions {
                    selected.remove(&id);
                }
            }
            return refresh_with_windows(state, height);
        }
        NavigatorMsg::Mutation(mutation, result, height) => match result {
            Ok(value) => {
                let mut effects = Vec::new();
                match mutation {
                    Mutation::DeleteSession { id } => {
                        clear_session(state, &id);
                        effects.push(Effect::SessionDeleted(id));
                    }
                    Mutation::DeleteProject { .. } | Mutation::DeleteGroup { .. } => {
                        for id in value["deleted_session_ids"]
                            .as_array()
                            .into_iter()
                            .flatten()
                            .filter_map(Value::as_str)
                        {
                            clear_session(state, id);
                            effects.push(Effect::SessionDeleted(id.to_owned()));
                        }
                    }
                    Mutation::CreateProject { .. }
                    | Mutation::EnsureProject { .. }
                    | Mutation::EditProject { .. } => state.folder = None,
                    Mutation::CreateDirectory { .. } => {
                        if let Some(folder) = state.folder.as_mut() {
                            folder.saving = false;
                            let path = text(&value, "path");
                            if path.is_empty() {
                                state.error = Some(
                                    "Folder failed · Gateway did not return the folder path".into(),
                                );
                            } else {
                                let mutation = project_for_folder(folder.moving.as_deref(), path);
                                state.folder = None;
                                return vec![Effect::Mutate(mutation)];
                            }
                        }
                        return Vec::new();
                    }
                    Mutation::ForkSession { .. } => {
                        if let Some(id) = value["session"]["id"].as_str() {
                            effects.push(Effect::OpenSession(id.into()));
                        }
                    }
                    _ => (),
                }
                effects.extend(refresh_with_windows(state, height));
                return effects;
            }
            Err(error) => {
                state.error = Some(error);
                if let Some(folder) = state.folder.as_mut() {
                    folder.saving = false;
                }
            }
        },
    }
    Vec::new()
}
