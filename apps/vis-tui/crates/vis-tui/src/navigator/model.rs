use std::collections::{BTreeMap, BTreeSet};

use ratatui::layout::Rect;
use serde::Deserialize;
use serde_json::Value;

pub const GROUP_SHELF_ROWS: usize = 30;

#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default)]
pub struct ProjectPage {
    pub sessions: Vec<Value>,
    #[serde(rename = "grouped_sessions", alias = "grouped")]
    pub grouped: Vec<Value>,
    #[serde(
        rename = "grouped_shelf_rest",
        alias = "grouped-rest",
        alias = "grouped_rest"
    )]
    pub grouped_rest: Vec<Value>,
    #[serde(rename = "awaiting_sessions", alias = "awaiting")]
    pub awaiting: Vec<Value>,
    #[serde(rename = "current_session", alias = "current")]
    pub current: Value,
    #[serde(rename = "next_cursor", alias = "next")]
    pub next: Option<String>,
    pub history: Vec<Option<String>>,
    pub after: Option<String>,
    pub loading: bool,
    pub error: Option<String>,
    pub group_offset: usize,
    pub group_total: usize,
    pub(super) dirty: Vec<String>,
}

/// The shell projects local session state into this inventory overlay.
#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default)]
pub struct LocalTab {
    pub project_id: String,
    pub session_id: String,
    pub label: String,
    pub waiting: bool,
    pub running: bool,
    pub unread: bool,
    pub draft: String,
    pub attachments: usize,
    pub queued: usize,
    /// A message on its way to the gateway, which may not count it yet.
    pub sending: bool,
}

impl LocalTab {
    pub fn dirty(&self) -> bool {
        !self.draft.trim().is_empty() || self.attachments > 0 || self.queued > 0 || self.sending
    }
}

#[derive(Clone, Debug, Default, serde::Deserialize)]
#[serde(default)]
pub struct Field {
    pub text: String,
    /// A UTF-8 byte index. Movement always keeps it at a character boundary.
    pub cursor: usize,
}

#[derive(Clone, Debug, Default)]
pub struct RailSearch {
    pub field: Field,
    pub rows: Vec<Value>,
    pub hits: Vec<Value>,
    pub offset: usize,
    pub has_more: bool,
    pub loading: bool,
    pub error: Option<String>,
    pub return_index: usize,
    pub page_size: usize,
    pub generation: u64,
}

#[derive(Clone, Debug, Default, serde::Deserialize)]
#[serde(default)]
pub struct FolderEntry {
    pub name: String,
    pub path: String,
    pub branch: Option<String>,
}

#[derive(Clone, Debug, Default, serde::Deserialize)]
#[serde(default)]
pub struct Folder {
    pub field: Field,
    pub moving: Option<String>,
    pub rows: Vec<FolderEntry>,
    pub index: Option<usize>,
    pub loading: bool,
    pub saving: bool,
    pub base: String,
    pub requested: Option<String>,
    pub generation: u64,
}

#[derive(Clone, Debug, Default)]
pub struct NavigatorState {
    pub open: bool,
    pub focused: bool,
    /// One-based row index. Zero is the header.
    pub index: usize,
    pub projects: Vec<Value>,
    pub groups: BTreeMap<String, Vec<Value>>,
    /// A missing catalog is the tab-only fallback before the first window request.
    pub pages: Option<BTreeMap<String, ProjectPage>>,
    pub tabs: Vec<LocalTab>,
    pub drafts: BTreeMap<String, LocalTab>,
    pub active_session: Option<String>,
    pub active_project: Option<String>,
    pub expanded: BTreeSet<String>,
    pub groups_folded: BTreeSet<String>,
    pub sessions_folded: BTreeSet<String>,
    pub group_folds: BTreeSet<(String, String)>,
    pub archived_sessions: BTreeSet<String>,
    pub archived_groups: BTreeSet<String>,
    pub shelf_limits: BTreeMap<(String, String), usize>,
    pub selected_sessions: BTreeMap<String, BTreeSet<String>>,
    pub selected_projects: BTreeSet<String>,
    pub loading: bool,
    pub error: Option<String>,
    pub opening: Option<String>,
    pub removing: Option<(String, String)>,
    pub hover: Option<super::Hit>,
    pub help_open: bool,
    pub now_ms: i64,
    /// Local UTC offset at paint time, in seconds.
    pub utc_offset: i32,
    pub search: Option<RailSearch>,
    pub folder: Option<Folder>,
    pub(super) height: u16,
    pub(super) local_dirty: Option<Vec<String>>,
    pub(super) last_safety_poll: Option<(u64, Vec<String>)>,
    pub(super) overview: Option<Value>,
    pub(super) page_generations: BTreeMap<String, u64>,
    pub(super) generation: u64,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct Geometry {
    pub rail: Rect,
    pub chat: Rect,
}

pub fn geometry(area: Rect, state: &NavigatorState) -> Option<Geometry> {
    if !state.open {
        return None;
    }
    let min = if state.tabs.iter().any(|tab| tab.waiting || tab.unread) {
        56
    } else {
        40
    };
    let width = ((u32::from(area.width) * 2 / 5) as u16)
        .max(min)
        .min(area.width);
    let remaining = area.width - width;
    Some(Geometry {
        rail: Rect::new(area.x, area.y, width, area.height),
        chat: if remaining >= 60 {
            Rect::new(area.x.saturating_add(width), area.y, remaining, area.height)
        } else {
            area
        },
    })
}

pub fn text<'a>(row: &'a Value, key: &str) -> &'a str {
    row[key].as_str().unwrap_or_default()
}

pub fn num(row: &Value, key: &str) -> u64 {
    row[key].as_u64().unwrap_or_default()
}

pub fn yes(row: &Value, key: &str) -> bool {
    row[key].as_bool() == Some(true)
}

pub fn present(row: &Value, key: &str) -> bool {
    !row[key].is_null()
}

pub fn non_blank(s: &str) -> Option<&str> {
    let s = s.trim();
    (!s.is_empty()).then_some(s)
}

pub fn project_label(project: &Value) -> &str {
    fn folder(path: &str) -> Option<&str> {
        non_blank(
            path.trim()
                .trim_end_matches(['/', '\\'])
                .rsplit(['/', '\\'])
                .next()?,
        )
    }
    let name = text(project, "name").trim();
    let bytes = name.as_bytes();
    if name.is_empty() {
        folder(text(project, "root")).unwrap_or("Untitled project")
    } else if name.starts_with(['/', '~'])
        || matches!(bytes, [a, b':', b'/' | b'\\', ..] if a.is_ascii_alphabetic())
    {
        folder(name).unwrap_or(name)
    } else {
        name
    }
}

pub fn with_gateway_counts(projects: &mut [Value], overview: &Value) {
    let Some(rows) = overview["projects"].as_array() else {
        return;
    };
    let mut ids = BTreeMap::new();
    let mut roots = BTreeMap::new();
    for row in rows {
        if let Some(id) = non_blank(text(row, "project_id")) {
            ids.insert(id, row);
        }
        if let Some(root) = non_blank(text(row, "root")) {
            roots.insert(root, row);
        }
    }
    for project in projects {
        if let Some(row) = ids
            .get(text(project, "id"))
            .or_else(|| roots.get(text(project, "root")))
        {
            for k in [
                "live_count",
                "awaiting_count",
                "unread_count",
                "stopped_count",
            ] {
                project[k] = num(row, k).into();
            }
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Status {
    Archived,
    Awaiting(u64),
    Live,
    Stopped,
    New(u64),
    Waiting,
    Dirty,
    Idle,
}

impl Status {
    pub fn label(self) -> String {
        match self {
            Self::Archived => "Archived",
            Self::Awaiting(n) if n > 1 => return format!("HITL x{n}"),
            Self::Awaiting(_) => "HITL",
            Self::Live => "Live",
            Self::Stopped => "Stopped",
            Self::New(n) if n > 1 => return format!("New x{n}"),
            Self::New(_) => "New",
            Self::Waiting => "Waiting",
            Self::Dirty => "Dirty",
            Self::Idle => "Idle",
        }
        .into()
    }

    pub(super) fn rail_label(self) -> Option<String> {
        Some(
            match self {
                Self::Archived => "archived",
                Self::Awaiting(_) | Self::Waiting => "waiting",
                Self::Live => "running",
                Self::Stopped => "stopped",
                Self::New(n) if n > 1 => return Some(format!("{n} new")),
                Self::New(_) => "new",
                Self::Dirty => "draft",
                Self::Idle => return None,
            }
            .into(),
        )
    }
}

pub fn session_status(session: &Value, current: bool, dirty: bool, group_archived: bool) -> Status {
    let live = yes(session, "live");
    let unread = if live || current || !yes(session, "is_unread") {
        0
    } else {
        num(session, "unread_answers")
    };
    if group_archived || present(session, "archived_at") {
        Status::Archived
    } else if yes(session, "is_awaiting_input") {
        Status::Awaiting(session["awaiting_input_count"].as_u64().unwrap_or(1))
    } else if live {
        Status::Live
    } else if unread > 0 && (yes(session, "was_interrupted") || yes(session, "was_failed")) {
        Status::Stopped
    } else if unread > 0 {
        Status::New(unread)
    } else if text(session, "status") == "suspended" {
        Status::Waiting
    } else if dirty {
        Status::Dirty
    } else {
        Status::Idle
    }
}

pub(super) fn local_tab<'a>(state: &'a NavigatorState, id: &str) -> Option<&'a LocalTab> {
    state
        .tabs
        .iter()
        .find(|tab| tab.session_id == id)
        .or_else(|| state.drafts.get(id))
}

pub(super) fn session_title(session: &Value, local: Option<&LocalTab>) -> String {
    if let Some(title) = crate::view::session_preview(text(session, "title")) {
        return title;
    }
    if let Some(local) = local {
        if let Some(draft) = local.draft.lines().find_map(crate::view::session_preview) {
            return draft;
        }
        match local.attachments {
            0 => (),
            1 => return "1 unsent attachment".into(),
            n => return format!("{n} unsent attachments"),
        }
    }
    "Untitled session".into()
}

pub fn millis(value: &Value) -> Option<i64> {
    value.as_i64().or_else(|| {
        let t = time::OffsetDateTime::parse(
            value.as_str()?,
            &time::format_description::well_known::Rfc3339,
        )
        .ok()?;
        (t.unix_timestamp_nanos() / 1_000_000).try_into().ok()
    })
}

pub fn session_time_label(value: &Value, now_ms: i64, utc_offset: i32) -> Option<String> {
    let then_ms = millis(value)?;
    let mins = now_ms.saturating_sub(then_ms).max(0) / 60_000;
    Some(match mins {
        0 => "now".into(),
        1..60 => format!("{mins} min ago"),
        60..120 => "1 hour ago".into(),
        120..1440 => format!("{} hours ago", mins / 60),
        _ => {
            let offset = time::UtcOffset::from_whole_seconds(utc_offset).ok()?;
            let now = time::OffsetDateTime::from_unix_timestamp(now_ms.div_euclid(1000))
                .ok()?
                .to_offset(offset);
            let then = time::OffsetDateTime::from_unix_timestamp(then_ms.div_euclid(1000))
                .ok()?
                .to_offset(offset);
            let name = then.month().to_string();
            if now.year() == then.year() {
                format!(
                    "{} {} {:02}:{:02}",
                    &name[..3],
                    then.day(),
                    then.hour(),
                    then.minute()
                )
            } else {
                format!("{} {}, {}", &name[..3], then.day(), then.year())
            }
        }
    })
}
