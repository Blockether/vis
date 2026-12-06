use serde_json::{Value, json};
use vis_tui_wire::navigator::{Mutation, Query};

use super::{Effect, model::*, rows::*};

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum Target {
    Project(String),
    Group {
        project: String,
        id: String,
    },
    Session {
        project: String,
        group: Option<String>,
        id: String,
    },
}

impl Target {
    pub fn project(&self) -> &str {
        match self {
            Self::Project(id)
            | Self::Group { project: id, .. }
            | Self::Session { project: id, .. } => id,
        }
    }

    pub fn group(&self) -> Option<&str> {
        match self {
            Self::Group { id, .. } => Some(id),
            Self::Session { group, .. } => group.as_deref(),
            _ => None,
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Verb {
    UseProject,
    NewSession,
    Import,
    NewGroup,
    Rename,
    ChangeFolder,
    Settings,
    Refresh,
    Select,
    Delete,
    CopySessionId,
    Details,
    Export,
    Move,
    Ungroup,
    Star,
    Archive,
    Recolor,
    ShowArchivedSessions,
    ShowArchivedGroups,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct MenuItem {
    pub label: String,
    pub key: Option<char>,
    pub command: Option<Command>,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Command {
    pub target: Target,
    pub verb: Verb,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum Dialog {
    Rename {
        target: Target,
        current: String,
    },
    NewGroup {
        project: String,
        root: String,
    },
    Recolor {
        target: Target,
    },
    Delete {
        targets: Vec<Target>,
        label: String,
    },
    Move {
        project: String,
        sessions: Vec<String>,
        groups: Vec<(String, String)>,
    },
    Export {
        session: String,
        title: String,
    },
    Import(ImportPlace),
    FolderName {
        path: String,
    },
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct ImportPlace {
    pub root: String,
    pub project: Option<String>,
    pub group: Option<String>,
    pub group_name: Option<String>,
    pub choose: bool,
}

fn append(
    items: &mut Vec<MenuItem>,
    target: &Target,
    actions: impl IntoIterator<Item = (Verb, char, String)>,
) {
    items.extend(actions.into_iter().map(|(verb, key, label)| MenuItem {
        label,
        key: Some(key),
        command: Some(Command {
            target: target.clone(),
            verb,
        }),
    }));
}

fn common(items: &mut Vec<MenuItem>, target: &Target, here: bool) {
    append(
        items,
        target,
        [
            (
                Verb::NewSession,
                'n',
                if here {
                    "New session here"
                } else {
                    "New session"
                }
                .into(),
            ),
            (
                Verb::Import,
                'i',
                if here {
                    "Import session here…"
                } else {
                    "Import session…"
                }
                .into(),
            ),
        ],
    );
}

fn section(label: impl Into<String>) -> MenuItem {
    MenuItem {
        label: label.into(),
        key: None,
        command: None,
    }
}

fn group_menu(
    items: &mut Vec<MenuItem>,
    target: &Target,
    archived: bool,
    selected: usize,
    as_section: bool,
) {
    if !as_section && !archived {
        common(items, target, true);
    }
    if !archived && selected > 0 {
        append(
            items,
            target,
            [(Verb::Move, 'm', format!("Move {selected} selected here"))],
        );
    }
    append(
        items,
        target,
        [
            (Verb::NewGroup, 'G', "New group…".into()),
            (
                Verb::Rename,
                if as_section { 'N' } else { 'R' },
                "Rename group…".into(),
            ),
            (Verb::Recolor, 'c', "Change group colour…".into()),
            (
                Verb::Settings,
                if as_section { 'S' } else { 's' },
                "Group settings…".into(),
            ),
            (
                Verb::Archive,
                if as_section && !archived { 'H' } else { 'A' },
                if archived {
                    "Unarchive group"
                } else {
                    "Archive group"
                }
                .into(),
            ),
            (
                Verb::Delete,
                if as_section { 'X' } else { 'D' },
                "Delete group".into(),
            ),
        ],
    );
}

fn session_menu(
    items: &mut Vec<MenuItem>,
    state: &NavigatorState,
    target: &Target,
    row: &Row,
    id: &str,
    group: Option<&Value>,
) {
    items.push(section("Session"));
    if !row.archived {
        common(items, target, true);
    }
    let moving = state
        .selected_sessions
        .get(&row.project)
        .filter(|selected| selected.contains(id))
        .map_or(1, |s| s.len());
    append(
        items,
        target,
        [
            (Verb::CopySessionId, 'y', "Copy session id".into()),
            (Verb::Details, 'd', "Show session details".into()),
            (Verb::Export, 'e', "Export session…".into()),
            (
                Verb::Select,
                ' ',
                if row.selected {
                    "Deselect session"
                } else {
                    "Select session"
                }
                .into(),
            ),
            (
                Verb::Move,
                'm',
                if moving > 1 {
                    format!("Move {moving} selected sessions…")
                } else {
                    "Move to group…".into()
                },
            ),
        ],
    );
    if moving > 1 || target.group().is_some() {
        append(
            items,
            target,
            [(
                Verb::Ungroup,
                'u',
                if moving > 1 {
                    format!("Ungroup {moving} selected sessions")
                } else {
                    "Remove from group".into()
                },
            )],
        );
    }
    append(
        items,
        target,
        [
            (
                Verb::Star,
                'f',
                if row.favorite {
                    "Unstar session"
                } else {
                    "Star session"
                }
                .into(),
            ),
            (Verb::Rename, 'R', "Rename session…".into()),
            (Verb::Settings, 's', "Session settings…".into()),
        ],
    );
    if !row.archived {
        let archived = session(state, row).is_some_and(|s| present(s, "archived_at"));
        append(
            items,
            target,
            [(
                Verb::Archive,
                'A',
                if archived {
                    "Unarchive session"
                } else {
                    "Archive session"
                }
                .into(),
            )],
        );
    }
    append(
        items,
        target,
        [(Verb::Delete, 'D', "Delete session…".into())],
    );
    let group_target = group.map(|v| Target::Group {
        project: row.project.clone(),
        id: text(v, "id").into(),
    });
    if let Some((group, group_target)) = group.zip(group_target) {
        items.push(section(format!("Group · {}", text(group, "name"))));
        group_menu(items, &group_target, row.archived, 0, true);
    } else {
        items.push(section("Groups"));
        append(items, target, [(Verb::NewGroup, 'G', "New group…".into())]);
    }
    items.push(section("Archived"));
}

pub fn row_menu_items(state: &NavigatorState, row: &Row) -> Vec<MenuItem> {
    let project = Target::Project(row.project.clone());
    let selected = state
        .selected_sessions
        .get(&row.project)
        .map_or(0, |s| s.len());
    let archived_sessions = (
        Verb::ShowArchivedSessions,
        'v',
        if state.archived_sessions.contains(&row.project) {
            "Hide archived sessions"
        } else {
            "Show archived sessions"
        }
        .into(),
    );
    let archived_groups = (
        Verb::ShowArchivedGroups,
        'V',
        if state.archived_groups.contains(&row.project) {
            "Hide archived groups"
        } else {
            "Show archived groups"
        }
        .into(),
    );
    let mut items = Vec::new();
    match &row.kind {
        RowKind::Session { id, .. } => {
            let gid = session(state, row).and_then(|v| v["group_id"].as_str());
            let group = gid.and_then(|id| group(state, &row.project, id));
            let target = Target::Session {
                project: row.project.clone(),
                group: gid.map(str::to_owned),
                id: id.clone(),
            };
            session_menu(&mut items, state, &target, row, id, group);
        }
        RowKind::Group { id } => {
            let target = Target::Group {
                project: row.project.clone(),
                id: id.clone(),
            };
            group_menu(&mut items, &target, row.archived, selected, false);
        }
        RowKind::Section(Section::Sessions) => {
            append(&mut items, &project, [archived_sessions.clone()]);
            common(&mut items, &project, true);
            append(
                &mut items,
                &project,
                [(Verb::NewGroup, 'G', "New group…".into())],
            );
            if selected > 0 {
                append(
                    &mut items,
                    &project,
                    [(
                        Verb::Ungroup,
                        'u',
                        format!("Ungroup {selected} selected sessions"),
                    )],
                );
            }
            append(
                &mut items,
                &project,
                [(Verb::Settings, 's', "Project settings…".into())],
            );
        }
        RowKind::Section(Section::Groups) => append(
            &mut items,
            &project,
            [
                (Verb::NewGroup, 'G', "New group…".into()),
                archived_groups.clone(),
                (Verb::Settings, 's', "Project settings…".into()),
            ],
        ),
        RowKind::Project | RowKind::Section(Section::Attention) => {
            append(
                &mut items,
                &project,
                [(Verb::UseProject, 'p', "Use project".into())],
            );
            common(&mut items, &project, false);
            let picked = state.selected_projects.contains(&row.project);
            let deleting = if picked {
                state.selected_projects.len()
            } else {
                1
            };
            append(
                &mut items,
                &project,
                [
                    (Verb::NewGroup, 'G', "New group…".into()),
                    (Verb::Rename, 'R', "Rename project…".into()),
                    (Verb::ChangeFolder, 'F', "Change folder…".into()),
                    (Verb::Settings, 's', "Project settings…".into()),
                    (Verb::Refresh, 'r', "Refresh projects".into()),
                    (
                        Verb::Select,
                        ' ',
                        if picked {
                            "Deselect project"
                        } else {
                            "Select project"
                        }
                        .into(),
                    ),
                    (
                        Verb::Delete,
                        'D',
                        if deleting > 1 {
                            format!("Remove {deleting} selected projects and sessions…")
                        } else {
                            "Remove project and sessions…".into()
                        },
                    ),
                ],
            );
        }
        _ => return items,
    }
    for action in [archived_sessions, archived_groups] {
        if !items
            .iter()
            .any(|i| i.command.as_ref().is_some_and(|cmd| cmd.verb == action.0))
        {
            append(&mut items, &project, [action]);
        }
    }
    items
}

fn target_wire<'a>(state: &'a NavigatorState, target: &Target) -> Option<&'a Value> {
    match target {
        Target::Project(id) => project(state, id),
        Target::Group { project, id } => group(state, project, id),
        Target::Session { project, id, .. } => {
            if let Some(row) = state
                .search
                .as_ref()
                .into_iter()
                .flat_map(|s| &s.rows)
                .map(search_session)
                .find(|row| text(row, "id") == id)
            {
                return Some(row);
            }
            let p = state.pages.as_ref()?.get(project)?;
            p.sessions
                .iter()
                .chain(&p.grouped)
                .chain(&p.awaiting)
                .chain([&p.current])
                .find(|row| text(row, "id") == id)
        }
    }
}

pub(crate) fn target_label(state: &NavigatorState, target: &Target) -> String {
    let row = target_wire(state, target).unwrap_or(&Value::Null);
    match target {
        Target::Project(_) => project_label(row).into(),
        Target::Group { .. } => row["name"].as_str().unwrap_or("Untitled group").into(),
        Target::Session { id, .. } => session_title(row, local_tab(state, id)),
    }
}

pub(super) fn selected_sessions(state: &NavigatorState, target: &Target) -> Vec<String> {
    let selected = state.selected_sessions.get(target.project());
    if let Target::Session { id, .. } = target {
        if let Some(selected) = selected.filter(|s| s.contains(id)) {
            return selected.iter().cloned().collect();
        }
        vec![id.clone()]
    } else {
        selected.into_iter().flatten().cloned().collect()
    }
}

pub(super) fn root(state: &NavigatorState, target: &Target) -> String {
    project(state, target.project())
        .map_or("", |p| text(p, "workspace_root"))
        .into()
}

pub(super) fn command_effects(state: &NavigatorState, command: Command) -> Vec<Effect> {
    let Command { verb, target } = command;
    let wire = target_wire(state, &target).unwrap_or(&Value::Null);
    let project = target.project().to_owned();
    let label = target_label(state, &target);
    let root = root(state, &target);
    let group = target.group().map(str::to_owned);
    match (verb, target) {
        (Verb::UseProject, Target::Project(id)) => vec![Effect::UseProject { id, root }],
        (Verb::NewSession, _) => vec![Effect::NewSession {
            project,
            root,
            group,
        }],
        (Verb::Import, _) => vec![Effect::Dialog(Dialog::Import(ImportPlace {
            root,
            group_name: group
                .as_deref()
                .and_then(|id| {
                    target_wire(
                        state,
                        &Target::Group {
                            project: project.clone(),
                            id: id.into(),
                        },
                    )
                })
                .and_then(|row| row["name"].as_str())
                .map(str::to_owned),
            project: Some(project),
            group,
            choose: false,
        }))],
        (Verb::NewGroup, _) => vec![Effect::Dialog(Dialog::NewGroup { project, root })],
        (Verb::Rename, target) => vec![Effect::Dialog(Dialog::Rename {
            target,
            current: label,
        })],
        (Verb::Settings, target) => vec![Effect::Settings(target)],
        (Verb::CopySessionId, Target::Session { id, .. }) => {
            vec![Effect::Copy(format!("vis_session_id#{id}"))]
        }
        (Verb::Details, Target::Session { id, .. }) => vec![Effect::Query {
            query: Query::Usage {
                session: id.clone(),
            },
            reply: super::Reply::Metrics { session: id },
        }],
        (Verb::Export, Target::Session { id, .. }) => vec![Effect::Query {
            query: Query::Inspect {
                session: id.clone(),
            },
            reply: super::Reply::SidebarExport {
                session: id,
                index: state.index,
            },
        }],
        (Verb::Recolor, target @ Target::Group { .. }) => {
            vec![Effect::Dialog(Dialog::Recolor { target })]
        }
        (Verb::Delete, target @ Target::Group { .. }) if wire["session_count"] == 0 => {
            vec![Effect::Mutate(delete(target, false))]
        }
        (Verb::Delete, target) => {
            let targets = match &target {
                Target::Project(id) if state.selected_projects.contains(id) => state
                    .projects
                    .iter()
                    .map(|p| text(p, "id"))
                    .filter(|id| state.selected_projects.contains(*id))
                    .map(|id| Target::Project(id.into()))
                    .collect(),
                _ => vec![target],
            };
            vec![Effect::Dialog(Dialog::Delete { targets, label })]
        }
        (Verb::Move, target @ Target::Group { .. }) => vec![Effect::MoveSessions {
            sessions: selected_sessions(state, &target),
            project,
            group,
        }],
        (Verb::Move, target @ Target::Session { .. }) => vec![Effect::Query {
            query: Query::GroupChoices {
                project: project.clone(),
            },
            reply: super::Reply::SidebarMoveGroups {
                project,
                sessions: selected_sessions(state, &target),
                index: state.index,
            },
        }],
        (Verb::Ungroup, target) => vec![Effect::MoveSessions {
            sessions: selected_sessions(state, &target),
            project,
            group: None,
        }],
        (Verb::Star, Target::Session { id, .. }) => vec![Effect::Mutate(Mutation::EditSession {
            id,
            edit: json!({"is_favorite": !present(wire, "favorite_rank")}),
        })],
        (Verb::Archive, Target::Group { id, .. }) => vec![Effect::Mutate(Mutation::EditGroup {
            id,
            edit: json!({"archived": !present(wire, "archived_at")}),
        })],
        (Verb::Archive, Target::Session { .. })
            if !present(wire, "archived_at")
                && (wire["live"] == true || wire["is_awaiting_input"] == true) =>
        {
            vec![Effect::Warn(
                "This session is still active. Archive it once its turn is done.",
            )]
        }
        (Verb::Archive, Target::Session { id, .. }) => {
            vec![Effect::Mutate(Mutation::EditSession {
                id,
                edit: json!({"archived": !present(wire, "archived_at")}),
            })]
        }
        _ => Vec::new(),
    }
}

pub fn rename(target: Target, name: &str) -> Option<Mutation> {
    let name = non_blank(name)?;
    Some(match target {
        Target::Project(id) => Mutation::EditProject {
            id,
            edit: json!({"name": name}),
        },
        Target::Group { id, .. } => Mutation::EditGroup {
            id,
            edit: json!({"name": name}),
        },
        Target::Session { id, .. } => Mutation::EditSession {
            id,
            edit: json!({"title": name}),
        },
    })
}

pub fn delete(target: Target, cascade: bool) -> Mutation {
    match target {
        Target::Project(id) => Mutation::DeleteProject {
            id,
            recursive: cascade,
        },
        Target::Group { id, .. } => Mutation::DeleteGroup {
            id,
            delete_sessions: cascade,
        },
        Target::Session { id, .. } => Mutation::DeleteSession { id },
    }
}
