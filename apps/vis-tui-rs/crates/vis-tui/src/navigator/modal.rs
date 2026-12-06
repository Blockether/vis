//! Adapt navigator content and actions to the shared modal stack.

use std::{collections::BTreeSet, sync::OnceLock};

use crossterm::event::{KeyCode, KeyEvent, KeyModifiers};
use ratatui::{
    buffer::Buffer,
    layout::{Position, Rect},
};
use serde_json::{Value, json};
use vis_tui_theme::Palette;
use vis_tui_wire::navigator::{ExportFormat, Mutation};

use crate::dialogs::{
    self, Confirm, DialogResult, HostOptions, Item, Key, Layout, Metrics, Modal, PickMode, Picker,
    PickerOptions, PointerKind, TextInput,
};

use super::{
    Effect,
    browser::{self, BrowserHit, BrowserMsg, BrowserState},
    fork,
    menu::{self, Dialog, MenuItem, Target},
    metrics::{self, MetricsMsg, MetricsState},
    model::{num, text},
    transfer,
};

pub const BROWSER_ID: &str = "navigator/browser";
pub const METRICS_ID: &str = "navigator/metrics";

fn inner(layout: Layout) -> Rect {
    Rect::new(
        layout.bounds.x,
        layout.content.y,
        layout.bounds.width,
        layout.content.height,
    )
}

/// The footer, border and back button belong to the host. The body uses the
/// navigator's query row as its origin and keeps both boundary columns.
pub fn browser_modal(state: &BrowserState, area: Rect) -> Modal {
    let mut modal = Modal::new(BROWSER_ID, state.title(), dialogs::Dialog::Custom);
    let (width, height) = state.host_size(area.width);
    modal.host = HostOptions {
        content_width: Some(width),
        content_height: Some(height),
        extra_rows: browser::HOST_EXTRA_ROWS,
        ..HostOptions::default()
    };
    modal
}

pub fn metrics_modal(state: &MetricsState, area: Rect, key_label: &str) -> Modal {
    let mut modal = Modal::new(
        METRICS_ID,
        format!("Session metrics · {key_label}"),
        dialogs::Dialog::Custom,
    );
    modal.host = HostOptions {
        content_width: Some(usize::from(metrics::content_width(area.width))),
        content_height: Some(usize::from(metrics::content_height(
            state,
            area.width,
            area.height,
        ))),
        ..HostOptions::default()
    };
    modal
}

pub fn paint_browser(
    layout: Layout,
    buffer: &mut Buffer,
    state: &BrowserState,
    palette: &dyn Palette,
) -> Option<Position> {
    let body = inner(layout);
    browser::render(body, buffer, state, palette);
    dialogs::render_hint_bar(layout, buffer, palette, &state.hints());
    let (x, y) = browser::cursor(body, state);
    Some(Position::new(x, y))
}

pub fn paint_metrics(
    layout: Layout,
    buffer: &mut Buffer,
    state: &MetricsState,
    palette: &dyn Palette,
) -> Option<Position> {
    metrics::render(layout.content, buffer, state, palette);
    dialogs::render_hint_bar(
        layout,
        buffer,
        palette,
        &[("↑↓", "scroll"), ("b/f", "details"), ("Esc", "close")],
    );
    None
}

fn terminal_key(key: Key) -> Option<KeyEvent> {
    let code = match key {
        Key::Escape => KeyCode::Esc,
        Key::Enter => KeyCode::Enter,
        Key::Tab => KeyCode::Tab,
        Key::BackTab => KeyCode::BackTab,
        Key::Left => KeyCode::Left,
        Key::Right => KeyCode::Right,
        Key::Up => KeyCode::Up,
        Key::Down => KeyCode::Down,
        Key::Home => KeyCode::Home,
        Key::End => KeyCode::End,
        Key::PageUp => KeyCode::PageUp,
        Key::PageDown => KeyCode::PageDown,
        Key::Backspace => KeyCode::Backspace,
        Key::Delete => KeyCode::Delete,
        Key::Char { ch, ctrl, alt } => {
            return Some(KeyEvent::new(
                KeyCode::Char(ch),
                KeyModifiers::from_bits_truncate(
                    (u8::from(ctrl) * KeyModifiers::CONTROL.bits())
                        | (u8::from(alt) * KeyModifiers::ALT.bits()),
                ),
            ));
        }
        Key::Paste(_) | Key::Pointer(_) => return None,
    };
    Some(KeyEvent::new(code, KeyModifiers::NONE))
}

pub fn resize_browser(state: &mut BrowserState, area: Rect, metrics: Metrics) -> Vec<Effect> {
    let layout = dialogs::measure_dialog(area, browser_modal(state, area).host, metrics);
    browser::update(
        state,
        BrowserMsg::Resize {
            budget: browser::panes(inner(layout)).budget,
        },
    )
}

pub fn browser_key(state: &mut BrowserState, layout: Layout, key: Key) -> Vec<Effect> {
    let message = match key {
        Key::Paste(text) => BrowserMsg::Paste(text),
        Key::Pointer(pointer) => {
            let Position { x, y } = pointer.point;
            let body = inner(layout);
            let key = |code| BrowserMsg::Key(KeyEvent::new(code, KeyModifiers::NONE));
            match pointer.kind {
                PointerKind::Wheel(step) if body.contains(pointer.point) && step != 0 => {
                    key(if step > 0 { KeyCode::Down } else { KeyCode::Up })
                }
                PointerKind::Up => match browser::hit(body, state, x, y) {
                    Some(BrowserHit::Row(index)) => BrowserMsg::Select { index, open: false },
                    Some(BrowserHit::Project) => {
                        BrowserMsg::Key(KeyEvent::new(KeyCode::Char('p'), KeyModifiers::CONTROL))
                    }
                    Some(BrowserHit::Groups) => {
                        BrowserMsg::Key(KeyEvent::new(KeyCode::Char('g'), KeyModifiers::CONTROL))
                    }
                    None => return Vec::new(),
                },
                _ => return Vec::new(),
            }
        }
        key => {
            let Some(key) = terminal_key(key) else {
                return Vec::new();
            };
            BrowserMsg::Key(key)
        }
    };
    browser::update(state, message)
}

pub fn metrics_key(state: &mut MetricsState, layout: Layout, key: Key) {
    let message = match key {
        Key::Pointer(pointer) if layout.content.contains(pointer.point) => match pointer.kind {
            PointerKind::Up => MetricsMsg::Click(usize::from(pointer.point.y - layout.content.y)),
            PointerKind::Wheel(step) => MetricsMsg::Wheel(step),
            _ => return,
        },
        key => {
            let Some(key) = terminal_key(key) else {
                return;
            };
            MetricsMsg::Key(key)
        }
    };
    metrics::update(
        state,
        message,
        usize::from(layout.content.width.saturating_sub(3)).max(1),
        usize::from(layout.content.height),
    );
}

/// The feature retains this intent under the host's modal id. No dialog result
/// can refer to a different target after the selection or active tab moves.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum Intent {
    Action(Dialog),
    GroupColor {
        project: String,
        root: String,
        name: String,
        sessions: Vec<String>,
    },
    MoveNewGroup {
        project: String,
        sessions: Vec<String>,
    },
    Fork {
        session: String,
    },
    Help(Vec<MenuItem>),
    SearchProject,
    SearchGroups,
    AssignProject {
        target: Target,
    },
    AssignGroup {
        project: String,
        session: String,
    },
    AssignNewProject {
        session: String,
    },
}

#[derive(Clone, Debug, PartialEq)]
pub struct Request {
    pub intent: Intent,
    pub modal: Modal,
}

#[derive(Clone, Debug, PartialEq)]
pub enum Outcome {
    Mutate(Mutation),
    MoveSession {
        mutation: Mutation,
        notice: &'static str,
        reopen: bool,
    },
    ReopenBrowser,
    CreateProjectAndAssign {
        name: String,
        session: String,
    },
    CreateGroupAndMove {
        project: String,
        root: String,
        name: String,
        color: Option<String>,
        sessions: Vec<String>,
    },
    Show(Box<Request>),
    Command(menu::Command),
    Export {
        session: String,
        format: ExportFormat,
        file_name: String,
    },
    Import {
        path: String,
        root: String,
        group: Option<String>,
    },
    SearchProject(Option<String>),
    SearchGroups(BTreeSet<String>),
}

fn picker(id: &str, title: &str, items: Vec<Item>, options: PickerOptions) -> Modal {
    Modal::new(
        id,
        title,
        dialogs::Dialog::Picker(Picker::new(items, options)),
    )
}

fn item(id: impl Into<Value>, label: impl Into<String>) -> Item {
    Item {
        id: id.into(),
        label: label.into(),
        ..Item::default()
    }
}

fn content(enter: &str) -> PickerOptions {
    PickerOptions {
        enter_label: Some(enter.into()),
        content_height: true,
        ..Default::default()
    }
}

fn input(id: &str, title: &str, label: &str, initial: &str, body: &[&str]) -> Modal {
    let mut input = TextInput::new(label, initial);
    input.body = body.iter().map(|line| (*line).to_owned()).collect();
    Modal::new(id, title, dialogs::Dialog::Input(input))
}

fn confirm(id: &str, title: &str, message: Vec<String>) -> Modal {
    Modal::new(
        id,
        title,
        dialogs::Dialog::Confirm(Confirm { message, no: false }),
    )
}

fn colors() -> Vec<Item> {
    static COLORS: OnceLock<Vec<Item>> = OnceLock::new();
    COLORS
        .get_or_init(|| {
            let contract: Value = serde_json::from_str(include_str!(
                "../../../../../../packages/vis-contract/resources/vis-contract/schema/gateway.json"
            ))
            .expect("Valid gateway contract");
            contract["$defs"]["session_group_color"]["enum"]
                .as_array()
                .expect("Group colors")
                .iter()
                .filter_map(Value::as_str)
                .map(|name| {
                    let mut label = name.to_owned();
                    label[..1].make_ascii_uppercase();
                    item(name, format!("● {label}"))
                })
                .collect()
        })
        .clone()
}

pub fn action(dialog: Dialog) -> Request {
    let id = "navigator/action";
    let modal = match &dialog {
        Dialog::Rename { target, current } => match target {
            Target::Project(_) => input(id, "Rename project", "Project name", current, &[]),
            Target::Group { .. } => input(id, "Rename group", "Group name", current, &[]),
            Target::Session { .. } => input(id, "Rename session", "Session title", current, &[]),
        },
        Dialog::NewGroup { .. } => input(
            id,
            "New group",
            "Group name",
            "",
            &["A group holds sessions inside this project"],
        ),
        Dialog::Recolor { .. } => picker(id, "Group colour", colors(), PickerOptions::default()),
        Dialog::Delete { targets, label } => match targets.first() {
            Some(Target::Group { .. }) => picker(
                id,
                &format!("Delete group · {label}"),
                vec![
                    item("detach", "Keep its sessions, ungrouped"),
                    item("cascade", "Delete its sessions too"),
                ],
                PickerOptions::default(),
            ),
            Some(Target::Project(_)) => confirm(
                id,
                "Remove project",
                vec![
                    format!("Remove {label} and its saved sessions?"),
                    "This deletes their transcripts and cannot be undone.".into(),
                ],
            ),
            _ => confirm(
                id,
                "Delete session",
                vec![format!(
                    "Permanently delete {label}? This cannot be undone."
                )],
            ),
        },
        Dialog::Move { groups, .. } => picker(
            id,
            "Move to group…",
            groups
                .iter()
                .map(|(id, name)| item(id.clone(), name))
                .chain([
                    item(Value::Bool(true), "New group…"),
                    item(Value::Null, "Remove from group"),
                ])
                .collect(),
            PickerOptions::default(),
        ),
        Dialog::Export { .. } => picker(
            id,
            "Export session as…",
            transfer::FORMATS
                .iter()
                .enumerate()
                .map(|(index, format)| Item {
                    hint: Some(format.key.to_string()),
                    key: Some(format.key),
                    description: Some(format.description.into()),
                    ..item(index, format.label)
                })
                .collect(),
            content("export"),
        ),
        Dialog::Import { .. } => input(
            id,
            "Import session",
            "Session file",
            "",
            &["Enter the path of a snapshot (.vissnap) or ATIF (.json) file."],
        ),
        Dialog::FolderName { .. } => input(id, "New folder", "Folder name", "", &[]),
    };
    Request {
        intent: Intent::Action(dialog),
        modal,
    }
}

pub fn fork_points(session: String, data: &Value) -> Option<Request> {
    let points = fork::points(data);
    if points.is_empty() {
        return None;
    }
    let modal = picker(
        "navigator/fork",
        "Fork session at…",
        points
            .into_iter()
            .map(|point| Item {
                hint: Some(point.hint),
                ..item(point.id, point.label)
            })
            .collect(),
        PickerOptions {
            filter: true,
            placeholder: Some("Filter turns…".into()),
            content_height: true,
            enter_label: Some("fork here".into()),
            ..Default::default()
        },
    );
    Some(Request {
        intent: Intent::Fork { session },
        modal,
    })
}

pub fn help(items: Vec<MenuItem>) -> Request {
    let selected = items
        .iter()
        .position(|row| row.command.is_some())
        .unwrap_or_default();
    let modal = picker(
        "navigator/help",
        "Project rail",
        items
            .iter()
            .enumerate()
            .map(|(i, row)| Item {
                key: row.key,
                hint: row.key.map(|key| key.to_string()),
                section: row.command.is_none(),
                ..item(i, row.label.clone())
            })
            .collect(),
        PickerOptions {
            selected,
            ..content("select")
        },
    );
    Request {
        intent: Intent::Help(items),
        modal,
    }
}

pub fn search_project(projects: &[Value]) -> Request {
    let items = std::iter::once(item(Value::Null, "All projects"))
        .chain(
            projects
                .iter()
                .map(|project| item(text(project, "id"), text(project, "name"))),
        )
        .collect();
    Request {
        intent: Intent::SearchProject,
        modal: picker(
            "navigator/scope-project",
            "Search project",
            items,
            PickerOptions::default(),
        ),
    }
}

pub fn search_groups(groups: &[Value], selected: &BTreeSet<String>) -> Request {
    let items = groups
        .iter()
        .map(|group| {
            let id = text(group, "id");
            let short: String = id.chars().take(8).collect();
            item(id, format!("{} · {short}", text(group, "name")))
        })
        .collect();
    let options = PickerOptions {
        mode: PickMode::Check,
        checked: selected.iter().cloned().map(Value::String).collect(),
        ..content("apply")
    };
    Request {
        intent: Intent::SearchGroups,
        modal: picker(
            "navigator/scope-groups",
            "Search groups (any selected; empty means all)",
            items,
            options,
        ),
    }
}

fn move_picker_options(placeholder: &str) -> PickerOptions {
    PickerOptions {
        filter: true,
        placeholder: Some(placeholder.into()),
        ..content("move")
    }
}

pub fn assign_project(target: Target, projects: &[Value]) -> Request {
    let items = projects
        .iter()
        .map(|project| {
            item(
                text(project, "id"),
                format!(
                    "{}  ({})",
                    super::project_label(project),
                    num(project, "session_count")
                ),
            )
        })
        .chain([
            item(Value::Bool(true), "New project…"),
            item(Value::Null, "Remove from project"),
        ])
        .collect();
    Request {
        intent: Intent::AssignProject { target },
        modal: picker(
            "navigator/assign-project",
            "Move session to project…",
            items,
            move_picker_options("Type to filter projects…"),
        ),
    }
}

pub fn assign_group(target: Target, groups: &[Value]) -> Option<Request> {
    let Target::Session { project, id, .. } = target else {
        return None;
    };
    let items = groups
        .iter()
        .map(|group| {
            item(
                text(group, "id"),
                format!("{}  ({})", text(group, "name"), num(group, "session_count")),
            )
        })
        .chain([
            item(Value::Bool(true), "New group…"),
            item(Value::Null, "Remove from group"),
        ])
        .collect();
    Some(Request {
        intent: Intent::AssignGroup {
            project,
            session: id,
        },
        modal: picker(
            "navigator/assign-group",
            "Move session to group…",
            items,
            move_picker_options("Type to filter groups…"),
        ),
    })
}

fn group_color(project: String, root: String, name: String, sessions: Vec<String>) -> Request {
    Request {
        intent: Intent::GroupColor {
            project,
            root,
            name,
            sessions,
        },
        modal: picker(
            "navigator/group-color",
            "Group colour",
            colors(),
            PickerOptions::default(),
        ),
    }
}

fn move_new_group(project: String, sessions: Vec<String>) -> Request {
    Request {
        intent: Intent::MoveNewGroup { project, sessions },
        modal: input(
            "navigator/group-name",
            "New group",
            "Group name",
            "",
            &["A group holds sessions inside this project"],
        ),
    }
}

/// Turn a host result into effects. The app performs I/O and feeds its result
/// to the reducer; dismissing a confirmation never modifies a saved session.
pub fn finish(intent: Intent, result: DialogResult) -> Vec<Outcome> {
    match (intent, result) {
        (Intent::Action(Dialog::Delete { targets, .. }), DialogResult::Confirmed(true)) => targets
            .into_iter()
            .map(|target| Outcome::Mutate(menu::delete(target, true)))
            .collect(),
        (Intent::Action(Dialog::Delete { targets, .. }), DialogResult::Item(item)) => {
            let Some(choice @ ("detach" | "cascade")) = item.id.as_str() else {
                return Vec::new();
            };
            targets
                .into_iter()
                .map(|target| Outcome::Mutate(menu::delete(target, choice == "cascade")))
                .collect()
        }
        (Intent::Action(Dialog::Rename { target, .. }), DialogResult::Text(name)) => {
            menu::rename(target, &name)
                .into_iter()
                .map(Outcome::Mutate)
                .collect()
        }
        (Intent::Action(Dialog::NewGroup { project, root }), DialogResult::Text(name))
            if !name.is_empty() =>
        {
            vec![Outcome::Show(Box::new(group_color(
                project,
                root,
                name,
                Vec::new(),
            )))]
        }
        (
            Intent::Action(Dialog::Recolor {
                target: Target::Group { id, .. },
            }),
            DialogResult::Item(item),
        ) => vec![Outcome::Mutate(Mutation::EditGroup {
            id,
            edit: json!({"color": item.id}),
        })],
        (
            Intent::GroupColor {
                project,
                root,
                name,
                sessions,
            },
            result,
        ) => {
            let color = match result {
                DialogResult::Item(item) => item.id.as_str().map(str::to_owned),
                DialogResult::Cancelled => None,
                _ => return Vec::new(),
            };
            if sessions.is_empty() {
                vec![Outcome::Mutate(Mutation::CreateGroup {
                    project,
                    root,
                    name,
                    color,
                })]
            } else {
                vec![Outcome::CreateGroupAndMove {
                    project,
                    root,
                    name,
                    color,
                    sessions,
                }]
            }
        }
        (Intent::MoveNewGroup { project, sessions }, DialogResult::Text(name))
            if !name.is_empty() =>
        {
            vec![Outcome::Show(Box::new(group_color(
                project,
                String::new(),
                name,
                sessions,
            )))]
        }
        (
            Intent::Action(Dialog::Move {
                project, sessions, ..
            }),
            DialogResult::Item(item),
        ) => {
            if item.id == Value::Bool(true) {
                return vec![Outcome::Show(Box::new(move_new_group(project, sessions)))];
            }
            sessions
                .into_iter()
                .map(|id| {
                    Outcome::Mutate(Mutation::AssignGroup {
                        id,
                        group: item.id.as_str().map(str::to_owned),
                    })
                })
                .collect()
        }
        (Intent::AssignGroup { project, session }, DialogResult::Item(item)) => {
            if item.id == Value::Bool(true) {
                return vec![Outcome::Show(Box::new(move_new_group(
                    project,
                    vec![session],
                )))];
            }
            let group = item.id.as_str().map(str::to_owned);
            let notice = if group.is_some() {
                "Moved session to group"
            } else {
                "Removed session from group"
            };
            vec![Outcome::MoveSession {
                mutation: Mutation::AssignGroup { id: session, group },
                notice,
                reopen: false,
            }]
        }
        (Intent::Action(Dialog::Export { session, title }), DialogResult::Item(item)) => {
            let Some(format) = item
                .id
                .as_u64()
                .and_then(|i| transfer::FORMATS.get(i as usize))
            else {
                return Vec::new();
            };
            vec![Outcome::Export {
                file_name: transfer::file_name(Some(&title), &session, format.extension),
                session,
                format: format.id,
            }]
        }
        (Intent::Action(Dialog::Import { root, group }), DialogResult::Text(path))
            if !path.is_empty() =>
        {
            vec![Outcome::Import { path, root, group }]
        }
        (Intent::Action(Dialog::FolderName { path }), DialogResult::Text(name))
            if !name.is_empty() =>
        {
            vec![Outcome::Mutate(Mutation::CreateDirectory { path, name })]
        }
        (Intent::Fork { session }, DialogResult::Item(item)) => item
            .id
            .as_str()
            .map(|id| {
                Outcome::Mutate(Mutation::ForkSession {
                    id: session,
                    through: Some(id.into()),
                })
            })
            .into_iter()
            .collect(),
        (Intent::Help(items), DialogResult::Item(item)) => item
            .id
            .as_u64()
            .and_then(|i| items.get(i as usize))
            .and_then(|row| row.command.clone())
            .map(Outcome::Command)
            .into_iter()
            .collect(),
        (Intent::SearchProject, DialogResult::Item(item)) => {
            vec![Outcome::SearchProject(item.id.as_str().map(str::to_owned))]
        }
        (Intent::SearchGroups, DialogResult::Items(items)) => vec![Outcome::SearchGroups(
            items
                .iter()
                .filter_map(|row| row.id.as_str().map(str::to_owned))
                .collect(),
        )],
        (
            Intent::AssignProject {
                target: Target::Session { id, .. },
            },
            DialogResult::Item(item),
        ) => {
            if item.id == Value::Bool(true) {
                return vec![Outcome::Show(Box::new(Request {
                    intent: Intent::AssignNewProject { session: id },
                    modal: input(
                        "navigator/assign-new-project",
                        "New project",
                        "Project name",
                        "",
                        &[],
                    ),
                }))];
            }
            let notice = if item.id.is_null() {
                "Removed session from project"
            } else {
                "Moved session to project"
            };
            vec![Outcome::MoveSession {
                mutation: Mutation::EditSession {
                    id,
                    edit: json!({"project_id": item.id}),
                },
                notice,
                reopen: true,
            }]
        }
        (Intent::AssignProject { .. }, DialogResult::Cancelled) => vec![Outcome::ReopenBrowser],
        (Intent::AssignNewProject { session }, DialogResult::Text(name))
            if !name.trim().is_empty() =>
        {
            vec![Outcome::CreateProjectAndAssign { name, session }]
        }
        (Intent::AssignNewProject { .. }, _) => vec![Outcome::ReopenBrowser],
        _ => Vec::new(),
    }
}
