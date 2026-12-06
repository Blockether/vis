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
    menu::{self, Dialog, ImportPlace, Target},
    metrics::{self, MetricsMsg, MetricsState},
    model::{num, text},
    transfer,
};

pub const BROWSER_ID: &str = "navigator/browser";
pub const METRICS_ID: &str = "navigator/metrics";
pub const SIDEBAR_MENU_ID: &str = "navigator/sidebar-menu";
pub const SIDEBAR_HELP_ID: &str = "navigator/help";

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
    columns: usize,
    palette: &dyn Palette,
) -> Option<Position> {
    metrics::render(layout.content, buffer, state, columns, palette);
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
            if let Some(effects) = browser::scroll_pointer(body, state, pointer) {
                return effects;
            }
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

pub fn metrics_key(state: &mut MetricsState, layout: Layout, columns: usize, key: Key) {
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
    metrics::update(state, message, columns, usize::from(layout.content.height));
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
    SidebarMove {
        project: String,
        sessions: Vec<String>,
    },
    MoveNewGroup {
        project: String,
        sessions: Vec<String>,
    },
    Fork {
        session: String,
    },
    Help(Vec<Option<SidebarCommand>>),
    SearchProject,
    SearchGroups,
    ImportPlace {
        path: String,
        place: ImportPlace,
    },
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
    MoveSidebarSessions {
        project: String,
        sessions: Vec<String>,
        group: Option<String>,
    },
    CreateGroupAndMove {
        project: String,
        root: String,
        name: String,
        color: Option<String>,
        sessions: Vec<String>,
    },
    Show(Box<Request>),
    SidebarCommand(SidebarCommand),
    Export {
        session: String,
        format: ExportFormat,
        file_name: String,
    },
    Import {
        path: String,
        place: ImportPlace,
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

fn move_groups(wire: &Value) -> Vec<(String, String)> {
    wire["groups"]
        .as_array()
        .into_iter()
        .flatten()
        .filter_map(|group| {
            Some((
                group["id"].as_str()?.into(),
                format!("{}  ({})", text(group, "name"), num(group, "session_count")),
            ))
        })
        .collect()
}

pub fn sidebar_move(project: String, sessions: Vec<String>, wire: &Value) -> Request {
    sidebar_action(Dialog::Move {
        project,
        sessions,
        groups: move_groups(wire),
    })
}

pub fn move_session(project: String, session: String, wire: &Value) -> Request {
    action(Dialog::Move {
        project,
        sessions: vec![session],
        groups: move_groups(wire),
    })
}

pub fn sidebar_action(dialog: Dialog) -> Request {
    let moving = matches!(dialog, Dialog::Move { .. });
    let mut request = action(dialog);
    if moving
        && let Intent::Action(Dialog::Move {
            project, sessions, ..
        }) = request.intent
    {
        request.modal.title = "Move sessions to group…".into();
        request.intent = Intent::SidebarMove { project, sessions };
    }
    request
}

pub fn action(dialog: Dialog) -> Request {
    let id = "navigator/action";
    let modal = match &dialog {
        Dialog::Rename { target, current } => match target {
            Target::Project(_) => input(id, "Rename project", "Project name", current, &[]),
            Target::Group { .. } => input(id, "Rename group", "Group name", current, &[]),
            Target::Session { .. } => input(id, "Rename session", "Session name", current, &[]),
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
            "Move session to group…",
            groups
                .iter()
                .map(|(id, name)| item(id.clone(), name))
                .chain([
                    item(Value::Bool(true), "New group…"),
                    item(Value::Null, "Remove from group"),
                ])
                .collect(),
            PickerOptions {
                filter: true,
                placeholder: Some("Type to filter groups…".into()),
                ..content("move")
            },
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
        Dialog::Import(_) => input(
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

pub fn import_place(path: String, place: ImportPlace, groups: &[Value]) -> Request {
    let mut items = vec![Item {
        description: Some("In the project, in no group".into()),
        ..item(Value::Null, "Sessions")
    }];
    for group in groups {
        if let Some(id) = group["id"].as_str() {
            let name = text(group, "name");
            items.push(item(
                serde_json::json!({"id": id, "name": name}),
                format!("Group · {name}"),
            ));
        }
    }
    let selected = place
        .group
        .as_deref()
        .and_then(|id| {
            items
                .iter()
                .position(|item| item.id["id"].as_str() == Some(id))
        })
        .unwrap_or(0);
    Request {
        modal: picker(
            "navigator/import-place",
            "Import session into…",
            items,
            PickerOptions {
                selected,
                ..content("import")
            },
        ),
        intent: Intent::ImportPlace { path, place },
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

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SidebarCommand {
    Key(KeyCode),
    FocusNext,
    Hide,
}

pub fn help() -> Request {
    use KeyCode::{Char, Enter, Esc};
    use SidebarCommand::{FocusNext, Hide, Key};

    // This menu lists commands, not the actions available on the focused row.
    let rows = [
        ("Open the row", "Enter", Some(Key(Enter))),
        ("Start a session here", "", Some(Key(Char('n')))),
        ("Copy the session id", "", Some(Key(Char('y')))),
        ("Create a group", "", Some(Key(Char('G')))),
        ("Add a project", "", Some(Key(Char('a')))),
        ("Use the project", "", Some(Key(Char('p')))),
        ("Change the project folder", "", Some(Key(Char('F')))),
        ("Open settings for the row", "", Some(Key(Char('s')))),
        (
            "Select or clear a session or project",
            "Space",
            Some(Key(Char(' '))),
        ),
        ("Move sessions to a group", "", Some(Key(Char('m')))),
        ("Take sessions out of a group", "", Some(Key(Char('u')))),
        ("Show session details", "", Some(Key(Char('d')))),
        ("Export the session to a file", "", Some(Key(Char('e')))),
        ("Import a session from a snapshot", "", Some(Key(Char('i')))),
        ("Star or unstar a session", "", Some(Key(Char('f')))),
        ("Rename the row", "", Some(Key(Char('R')))),
        ("Change the group colour", "", Some(Key(Char('c')))),
        ("Archive or restore the row", "", Some(Key(Char('A')))),
        ("Show or hide archived sessions", "", Some(Key(Char('v')))),
        ("Show or hide archived groups", "", Some(Key(Char('V')))),
        ("Delete the row", "", Some(Key(Char('D')))),
        ("Rename the session's group", "", Some(Key(Char('N')))),
        (
            "Open the session's group settings",
            "",
            Some(Key(Char('S'))),
        ),
        (
            "Archive or restore the session's group",
            "",
            Some(Key(Char('H'))),
        ),
        ("Delete the session's group", "", Some(Key(Char('X')))),
        (
            "Add a group, session or project here",
            "",
            Some(Key(Char('+'))),
        ),
        ("Search sessions", "", Some(Key(Char('/')))),
        ("Reload projects", "", Some(Key(Char('r')))),
        ("Open this menu", "C-h / ?", None),
        ("Return to the chat", "Esc · Tab", Some(Key(Esc))),
        ("Move to the next area", "C-o", Some(FocusNext)),
        ("Hide the sidebar", "C-x b w", Some(Hide)),
        ("Move between rows", "↑ ↓ · C-p C-n", None),
        ("Fold or unfold the row", "← →", None),
        ("Jump a page or to an end", "PgUp PgDn · Home End", None),
    ];
    let modal = picker(
        SIDEBAR_HELP_ID,
        "Sidebar menu",
        rows.iter()
            .enumerate()
            .map(|(i, &(label, hint, command))| {
                let (key, ctrl_key) = match command {
                    Some(Key(Char(ch))) => (Some(ch), None),
                    None if hint == "C-h / ?" => (Some('?'), Some('h')),
                    _ => (None, None),
                };
                Item {
                    key,
                    ctrl_key,
                    hint: Some(if hint.is_empty() {
                        key.expect("character command").to_string()
                    } else {
                        hint.into()
                    }),
                    ..item(i, label)
                }
            })
            .collect(),
        PickerOptions {
            min_width: 64,
            ..content("run")
        },
    );
    Request {
        intent: Intent::Help(rows.into_iter().map(|(_, _, command)| command).collect()),
        modal,
    }
}

pub fn sidebar_menu() -> Request {
    let mut request = help();
    request.modal.id = SIDEBAR_MENU_ID.into();
    request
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
        (Intent::SidebarMove { project, sessions }, DialogResult::Item(item)) => {
            if item.id == Value::Bool(true) {
                vec![Outcome::Show(Box::new(move_new_group(project, sessions)))]
            } else {
                vec![Outcome::MoveSidebarSessions {
                    project,
                    sessions,
                    group: item.id.as_str().map(str::to_owned),
                }]
            }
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
        (Intent::Action(Dialog::Import(place)), DialogResult::Text(path))
            if !path.trim().is_empty() =>
        {
            vec![Outcome::Import { path, place }]
        }
        (Intent::ImportPlace { path, mut place }, DialogResult::Item(item)) => {
            place.group = item.id["id"].as_str().map(str::to_owned);
            place.group_name = item.id["name"].as_str().map(str::to_owned);
            place.choose = false;
            vec![Outcome::Import { path, place }]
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
        (Intent::Help(commands), DialogResult::Item(item)) => item
            .id
            .as_u64()
            .and_then(|i| commands.get(i as usize).copied().flatten())
            .map(Outcome::SidebarCommand)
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
