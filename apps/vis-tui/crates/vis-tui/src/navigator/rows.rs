use std::collections::{BTreeMap, BTreeSet};

use serde_json::Value;

use super::model::*;

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Section {
    Attention,
    Groups,
    Sessions,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum PageKind {
    Sessions,
    Groups,
    GroupShelf,
    Search,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum RowKind {
    Project,
    Section(Section),
    Group {
        id: String,
    },
    Session {
        id: String,
        nested: bool,
        search: bool,
    },
    LocalAttention {
        id: String,
        waiting: bool,
    },
    Page {
        kind: PageKind,
        next: bool,
        group: Option<String>,
    },
    Notice,
}

#[derive(Clone, Copy, Debug, Default)]
pub struct Counts {
    pub waiting: u64,
    pub stopped: u64,
    pub running: u64,
    pub unread: u64,
}

impl Counts {
    fn project(project: &Value, mut local: Self) -> Self {
        let demand = num(project, "awaiting_count");
        let live = num(project, "live_count");
        let news = local.unread.max(num(project, "unread_count"));
        local.waiting = local.waiting.max(demand);
        local.running = local.running.max(live.saturating_sub(demand));
        local.stopped = news.min(num(project, "stopped_count"));
        local.unread = news - local.stopped;
        local
    }

    fn group<'a>(
        sessions: impl Iterator<Item = &'a Value>,
        rest: Option<&Value>,
        current: Option<&str>,
    ) -> Self {
        let mut counts = Self::default();
        for session in sessions {
            if present(session, "archived_at") {
                continue;
            }
            let waiting = yes(session, "is_awaiting_input");
            let live = yes(session, "live");
            let news = !live
                && current != Some(text(session, "id"))
                && yes(session, "is_unread")
                && num(session, "unread_answers") > 0;
            let stopped = news && (yes(session, "was_interrupted") || yes(session, "was_failed"));
            counts.waiting += u64::from(waiting);
            counts.running += u64::from(live && !waiting);
            counts.stopped += u64::from(stopped);
            counts.unread += u64::from(news && !stopped);
        }
        if let Some(rest) = rest {
            counts.waiting += num(rest, "awaiting");
            counts.running += num(rest, "live");
            counts.stopped += num(rest, "stopped");
            counts.unread += num(rest, "unread");
        }
        counts
    }
}

#[derive(Clone, Debug)]
pub struct Row {
    pub index: usize,
    pub project: String,
    pub kind: RowKind,
    pub label: String,
    pub selected: bool,
    pub fold: Option<bool>,
    pub archived: bool,
    pub color: String,
    pub counts: Counts,
    pub count: u64,
    pub favorite: bool,
    pub status: Status,
    pub changed: Option<i64>,
}

impl Row {
    fn new(project: &str, kind: RowKind, label: impl Into<String>) -> Self {
        Self {
            index: 0,
            project: project.into(),
            kind,
            label: label.into(),
            selected: false,
            fold: None,
            archived: false,
            color: String::new(),
            counts: Counts::default(),
            count: 0,
            favorite: false,
            status: Status::Idle,
            changed: None,
        }
    }

    pub fn session_id(&self) -> Option<&str> {
        match &self.kind {
            RowKind::Session { id, .. } | RowKind::LocalAttention { id, .. } => Some(id),
            _ => None,
        }
    }

    pub(super) fn depth(&self) -> u8 {
        match self.kind {
            RowKind::Project => 0,
            RowKind::Section(_) => 1,
            RowKind::Session { nested: true, .. } => 3,
            _ => 2,
        }
    }
}

pub(super) fn project<'a>(state: &'a NavigatorState, id: &str) -> Option<&'a Value> {
    state.projects.iter().find(|row| text(row, "id") == id)
}

pub(super) fn group<'a>(state: &'a NavigatorState, project: &str, id: &str) -> Option<&'a Value> {
    state
        .groups
        .get(project)?
        .iter()
        .find(|row| text(row, "id") == id)
}

pub(super) fn session<'a>(state: &'a NavigatorState, row: &Row) -> Option<&'a Value> {
    let id = row.session_id()?;
    if matches!(row.kind, RowKind::Session { search: true, .. }) {
        return state
            .search
            .as_ref()?
            .rows
            .iter()
            .map(search_session)
            .find(|s| text(s, "id") == id);
    }
    let page = state.pages.as_ref()?.get(&row.project)?;
    page.sessions
        .iter()
        .chain(&page.grouped)
        .chain(&page.awaiting)
        .chain([&page.current])
        .find(|row| text(row, "id") == id)
}

fn find_group<'a>(state: &'a NavigatorState, project: &str, session: &Value) -> Option<&'a Value> {
    group(state, project, session["group_id"].as_str()?)
}

fn session_row(
    state: &NavigatorState,
    project: &str,
    session: &Value,
    nested: bool,
    search: bool,
) -> Row {
    let sid = text(session, "id");
    let group = find_group(state, project, session);
    let local = local_tab(state, sid);
    let mut row = Row::new(
        project,
        RowKind::Session {
            id: sid.into(),
            nested,
            search,
        },
        session_title(session, local),
    );
    row.selected = !search
        && state
            .selected_sessions
            .get(project)
            .is_some_and(|s| s.contains(sid));
    row.favorite = present(session, "favorite_rank");
    row.archived = group.is_some_and(|g| present(g, "archived_at"));
    row.status = session_status(
        session,
        state.active_session.as_deref() == Some(sid),
        local.is_some_and(LocalTab::dirty),
        row.archived,
    );
    row.count = num(session, "turn_count");
    row.changed = millis(&session["modified_at"]).or_else(|| millis(&session["created_at"]));
    row
}

fn row_page(
    pid: &str,
    kind: PageKind,
    next: bool,
    group: Option<String>,
    label: impl Into<String>,
) -> Row {
    Row::new(pid, RowKind::Page { kind, next, group }, label)
}

fn row_section(pid: &str, kind: Section, label: &str, archived: bool, folded: Option<bool>) -> Row {
    let mut row = Row::new(pid, RowKind::Section(kind), label);
    row.archived = archived;
    row.fold = folded;
    row
}

fn group_rows(
    state: &NavigatorState,
    pid: &str,
    page: &ProjectPage,
    groups: &[Value],
    pinned: &[&Value],
    out: &mut Vec<Row>,
) {
    let mut by_group: BTreeMap<_, Vec<_>> = BTreeMap::new();
    let mut by_status: BTreeMap<_, BTreeMap<_, _>> = BTreeMap::new();
    for session in &page.grouped {
        by_group
            .entry(text(session, "group_id"))
            .or_default()
            .push(session);
    }
    for session in page
        .sessions
        .iter()
        .chain(&page.grouped)
        .chain(pinned.iter().copied())
    {
        by_status
            .entry(text(session, "group_id"))
            .or_default()
            .insert(text(session, "id"), session);
    }
    let leftovers: BTreeMap<_, _> = page
        .grouped_rest
        .iter()
        .map(|r| (text(r, "group_id"), r))
        .collect();
    for group in groups {
        let gid = text(group, "id");
        let pair = (pid.into(), gid.into());
        let shelf = by_group.get(gid).map(Vec::as_slice).unwrap_or_default();
        let rest = leftovers.get(gid).copied();
        let depth = state
            .shelf_limits
            .get(&pair)
            .copied()
            .unwrap_or(GROUP_SHELF_ROWS);
        let hidden =
            shelf.len().saturating_sub(depth) as u64 + rest.map_or(0, |r| num(r, "sessions"));
        let folded = state.group_folds.contains(&pair);
        let mut row = Row::new(
            pid,
            RowKind::Group { id: gid.into() },
            group["name"].as_str().unwrap_or("Untitled group"),
        );
        row.color = text(group, "color").into();
        row.archived = present(group, "archived_at");
        row.fold = Some(folded);
        row.count = num(group, "session_count");
        if !row.archived {
            row.counts = Counts::group(
                by_status
                    .get(gid)
                    .into_iter()
                    .flat_map(|map| map.values().copied()),
                rest,
                state.active_session.as_deref(),
            );
        }
        out.push(row);
        if !folded {
            out.extend(
                shelf
                    .iter()
                    .take(depth)
                    .map(|row| session_row(state, pid, row, true, false)),
            );
            if hidden > 0 {
                out.push(row_page(
                    pid,
                    PageKind::GroupShelf,
                    true,
                    Some(gid.into()),
                    format!("More in group ({hidden})"),
                ));
            }
        }
    }
}

fn append_saved(
    state: &NavigatorState,
    pid: &str,
    page: &ProjectPage,
    groups: &[Value],
    out: &mut Vec<Row>,
) {
    let mut seen: BTreeSet<_> = page
        .sessions
        .iter()
        .chain(&page.grouped)
        .map(|row| text(row, "id"))
        .collect();
    let pinned: Vec<_> = page
        .awaiting
        .iter()
        .chain(
            (state.active_session.as_deref() == page.current["id"].as_str())
                .then_some(&page.current),
        )
        .filter(|s| !s.is_null() && seen.insert(text(s, "id")))
        .collect();
    if !pinned.is_empty() {
        out.push(row_section(
            pid,
            Section::Attention,
            "Attention",
            false,
            None,
        ));
        out.extend(
            pinned
                .iter()
                .map(|s| session_row(state, pid, s, false, false)),
        );
    }
    let group_archive = state.archived_groups.contains(pid);
    let group_fold = state.groups_folded.contains(pid);
    // A project without groups has no Groups row; its own menu creates the first group.
    let has_group_set = group_archive || !groups.is_empty();
    if has_group_set {
        out.push(row_section(
            pid,
            Section::Groups,
            if group_archive {
                "Archived groups"
            } else {
                "Groups"
            },
            group_archive,
            Some(group_fold),
        ));
        if !group_fold {
            group_rows(state, pid, page, groups, &pinned, out);
            if group_archive {
                if page.group_offset > 0 {
                    out.push(row_page(
                        pid,
                        PageKind::Groups,
                        false,
                        None,
                        "Previous groups",
                    ));
                }
                if page.group_offset + groups.len() < page.group_total {
                    out.push(row_page(pid, PageKind::Groups, true, None, "More groups"));
                }
                if !page.loading && page.error.is_none() && page.group_total == 0 {
                    out.push(Row::new(pid, RowKind::Notice, "No archived groups"));
                }
            }
        }
    }
    let archive = state.archived_sessions.contains(pid);
    let session_fold = state.sessions_folded.contains(pid);
    out.push(row_section(
        pid,
        Section::Sessions,
        if archive {
            "Archived sessions"
        } else {
            "Sessions"
        },
        archive,
        Some(session_fold),
    ));
    if !session_fold {
        out.extend(
            page.sessions
                .iter()
                .map(|row| session_row(state, pid, row, false, false)),
        );
        if !page.history.is_empty() {
            out.push(row_page(
                pid,
                PageKind::Sessions,
                false,
                None,
                "Previous sessions",
            ));
        }
        if page.next.is_some() {
            out.push(row_page(
                pid,
                PageKind::Sessions,
                true,
                None,
                "More sessions",
            ));
        }
    }
    if page.loading {
        out.push(Row::new(pid, RowKind::Notice, "Loading sessions…"));
    }
    if let Some(error) = &page.error {
        out.push(Row::new(pid, RowKind::Notice, format!("{error}  r retry")));
    }
    if !page.loading
        && page.error.is_none()
        && page.sessions.is_empty()
        && (archive || groups.is_empty())
    {
        out.push(Row::new(
            pid,
            RowKind::Notice,
            if archive {
                "No archived sessions"
            } else {
                "No saved sessions"
            },
        ));
    }
}

fn append_tab_fallback(
    state: &NavigatorState,
    pid: &str,
    tabs: &[&LocalTab],
    groups: &[Value],
    out: &mut Vec<Row>,
) {
    for group in groups {
        let mut row = Row::new(
            pid,
            RowKind::Group {
                id: text(group, "id").into(),
            },
            group["name"].as_str().unwrap_or("Untitled group"),
        );
        row.color = text(group, "color").into();
        out.push(row);
    }
    for tab in tabs {
        if tab.waiting
            || (tab.unread && Some(tab.session_id.as_str()) != state.active_session.as_deref())
        {
            out.push(Row::new(
                pid,
                RowKind::LocalAttention {
                    id: tab.session_id.clone(),
                    waiting: tab.waiting,
                },
                non_blank(&tab.label).unwrap_or("Untitled session"),
            ));
        }
    }
}

fn saved_rows(state: &NavigatorState) -> Vec<Row> {
    let mut out = Vec::new();
    for project in &state.projects {
        let pid = text(project, "id");
        let open = state.expanded.contains(pid);
        let mut row = Row::new(pid, RowKind::Project, project_label(project));
        row.selected = state.selected_projects.contains(pid);
        row.count = num(project, "session_count");
        let groups = state.groups.get(pid).map(Vec::as_slice).unwrap_or_default();
        if let Some(pages) = &state.pages {
            row.fold = Some(!open);
            row.counts = Counts::project(project, Counts::default());
            out.push(row);
            if open {
                append_saved(
                    state,
                    pid,
                    pages.get(pid).unwrap_or(&ProjectPage::default()),
                    groups,
                    &mut out,
                );
            }
        } else {
            let tabs: Vec<_> = state
                .tabs
                .iter()
                .filter(|tab| tab.project_id == pid)
                .collect();
            if !tabs.is_empty() {
                row.count = tabs.len() as u64;
            }
            let mut local = Counts::default();
            for tab in &tabs {
                local.waiting += u64::from(tab.waiting);
                local.running += u64::from(tab.running && !tab.waiting);
                local.unread += u64::from(
                    tab.unread && Some(tab.session_id.as_str()) != state.active_session.as_deref(),
                );
            }
            row.counts = Counts::project(project, local);
            out.push(row);
            append_tab_fallback(state, pid, &tabs, groups, &mut out);
        }
    }
    out
}

pub(super) fn search_session(row: &Value) -> &Value {
    row.get("session").unwrap_or(row)
}

fn search_rows(state: &NavigatorState, search: &RailSearch) -> Vec<Row> {
    let mut rows = Vec::new();
    if search.offset > 0 {
        rows.push(row_page(
            "",
            PageKind::Search,
            false,
            None,
            "Previous search results",
        ));
    }
    rows.extend(search.rows.iter().map(|v| {
        let row = search_session(v);
        session_row(state, text(row, "project_id"), row, false, true)
    }));
    if search.has_more {
        rows.push(row_page(
            "",
            PageKind::Search,
            true,
            None,
            "More search results",
        ));
    }
    if search.loading {
        rows.push(Row::new("", RowKind::Notice, "Searching sessions…"));
    }
    if let Some(error) = &search.error {
        rows.push(Row::new(
            "",
            RowKind::Notice,
            format!("Search failed · {error}"),
        ));
    }
    if !search.loading
        && search.error.is_none()
        && search.rows.is_empty()
        && !search.has_more
        && !search.field.text.trim().is_empty()
    {
        rows.push(Row::new("", RowKind::Notice, "No saved sessions match"));
    }
    rows
}

pub fn entries(state: &NavigatorState) -> Vec<Row> {
    let mut entries = match &state.search {
        Some(search) => search_rows(state, search),
        None => saved_rows(state),
    };
    for (i, row) in entries.iter_mut().enumerate() {
        row.index = i + 1;
    }
    entries
}

pub(super) fn top(state: &NavigatorState) -> usize {
    if state.search.is_some() { 5 } else { 3 }
}

pub fn visible_entries(state: &NavigatorState, height: u16) -> Vec<Row> {
    if state.folder.is_some() {
        return Vec::new();
    }
    let entries = entries(state);
    let capacity =
        usize::from(height).saturating_sub(top(state) + if state.error.is_some() { 4 } else { 3 });
    let end = entries.len().min(capacity.max(state.index));
    let start = end.saturating_sub(capacity);
    let visible = &entries[start..end];
    if state.search.is_none()
        && capacity > 1
        && visible.first().is_some_and(|r| r.kind != RowKind::Project)
    {
        let tail = &entries[end.saturating_sub(capacity - 1)..end];
        if let Some(child) = tail.first().filter(|r| r.kind != RowKind::Project)
            && let Some(parent) = entries
                .iter()
                .find(|r| r.kind == RowKind::Project && r.project == child.project)
        {
            return std::iter::once(parent).chain(tail).cloned().collect();
        }
    }
    visible.to_vec()
}

pub(super) fn preserve_focus(state: &mut NavigatorState, before: Option<&Row>) {
    if state.index == 0 || state.folder.is_some() {
        return;
    }
    let new = entries(state);
    state.index = before
        .and_then(|before| {
            new.iter()
                .find(|r| {
                    r.project == before.project
                        && match (&r.kind, &before.kind) {
                            (
                                RowKind::Session { id, .. },
                                RowKind::Session { id: previous, .. },
                            ) => id == previous,
                            (now, previous) => now == previous,
                        }
                })
                .or_else(|| {
                    new.iter()
                        .find(|r| r.project == before.project && r.kind == RowKind::Project)
                })
                .map(|r| r.index)
        })
        .unwrap_or(state.index.min(new.len()));
}

pub fn anchor_row(state: &NavigatorState, height: u16) -> Option<u16> {
    let index = visible_entries(state, height)
        .iter()
        .position(|row| row.index == state.index)?;
    u16::try_from(index + top(state)).ok()
}

pub fn focused_entry(state: &NavigatorState) -> Option<Row> {
    entries(state)
        .into_iter()
        .find(|row| row.index == state.index)
}
