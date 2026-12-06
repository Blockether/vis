//! Run palette actions that need session data before they can open a dialog.

use vis_tui_wire::{
    Client, Error,
    navigator::{ExportFormat, Mutation, Query},
};

use crate::{
    agent_team::notifications::{Level, Notice},
    navigator::{
        NavigatorMsg,
        menu::{Dialog, ImportPlace, Target, Verb},
        modal,
    },
    network::Feature,
    state::{App, Message, SessionMsg},
};

use super::runtime::{Input, Runtime};

#[derive(Default)]
pub(super) struct State {
    serial: u64,
    pending: Option<u64>,
    modal: Option<String>,
}

impl State {
    pub(super) fn waiting(&self) -> bool {
        self.pending.is_some()
    }

    pub(super) fn take_modal(&mut self, id: &str) -> bool {
        self.modal.as_deref() == Some(id) && self.modal.take().is_some()
    }
}

pub enum Request {
    Read(Read),
    Mutate(Mutation),
    Import {
        path: String,
        place: ImportPlace,
    },
    Export {
        session: String,
        format: ExportFormat,
        file_name: String,
    },
}

pub struct Read {
    ticket: u64,
    sid: String,
    action: Action,
}

enum Action {
    Rename(Target),
    ForkAtTurn,
    Export,
    Group(Verb),
}

pub enum Reply {
    Read(ReadReply),
    Mutated(Mutation, Result<serde_json::Value, Error>),
    Export(Result<Notice, String>),
    Import(Result<super::transfer::Imported, Notice>),
    ImportGroups {
        path: String,
        place: ImportPlace,
        groups: Vec<serde_json::Value>,
    },
}

pub struct ReadReply {
    read: Read,
    data: serde_json::Value,
    group: Option<serde_json::Value>,
}

impl Request {
    pub(crate) async fn run(self, client: &Client) -> Reply {
        match self {
            Self::Read(read) => Reply::Read(read.run(client).await),
            Self::Mutate(mutation) => {
                let result = client.navigator_mutation(&mutation).await;
                Reply::Mutated(mutation, result)
            }
            Self::Import { path, place } => super::transfer::import(client, path, place).await,
            Self::Export {
                session,
                format,
                file_name,
            } => Reply::Export(super::transfer::export(client, &session, format, file_name).await),
        }
    }
}

impl Read {
    async fn run(self, client: &Client) -> ReadReply {
        let query = match &self.action {
            Action::ForkAtTurn => Query::ForkPoints {
                session: self.sid.clone(),
            },
            _ => Query::Inspect {
                session: self.sid.clone(),
            },
        };
        let data = client.navigator_query(&query).await.unwrap_or_default();
        let group = match (
            &self.action,
            data["project_id"].as_str(),
            data["group_id"].as_str(),
        ) {
            (Action::Group(verb), Some(project), Some(group)) if *verb != Verb::NewGroup => client
                .navigator_groups_including_archived(project)
                .await
                .ok()
                .and_then(|rows| {
                    rows["groups"]
                        .as_array()?
                        .iter()
                        .find(|row| row["id"].as_str() == Some(group))
                        .cloned()
                }),
            _ => None,
        };
        ReadReply {
            read: self,
            data,
            group,
        }
    }
}

pub(super) fn mutate(mutation: Mutation) -> Feature {
    Feature::Palette(Request::Mutate(mutation))
}

impl Runtime {
    fn palette_notice(&mut self, now: u64, mut notice: Notice) {
        notice.id = format!("palette:{now}");
        self.team.notifications.push(notice, now as i64);
    }

    fn palette_warning(&mut self, now: u64, text: &str) {
        self.palette_notice(
            now,
            Notice {
                text: text.into(),
                level: Level::Warn,
                ttl_ms: Some(1500),
                ..Notice::default()
            },
        );
    }

    pub(super) fn palette_action(&mut self, app: &App, verb: &str) -> Option<Input> {
        if verb == "import-session" {
            let project = app
                .active_session()
                .and_then(|s| s.project_id.as_deref())
                .or(self.navigator.active_project.as_deref());
            let root = project
                .and_then(|id| {
                    self.navigator
                        .projects
                        .iter()
                        .chain(&self.browser.projects)
                        .find(|row| row["id"].as_str() == Some(id))
                })
                .and_then(|row| row["workspace_root"].as_str())
                .filter(|root| !root.is_empty())
                .or_else(|| app.active_session()?.workspace_root.as_deref())
                .map(str::to_owned)
                .or_else(|| {
                    std::env::current_dir()
                        .ok()
                        .map(|dir| dir.to_string_lossy().into_owned())
                })
                .unwrap_or_default();
            self.open_navigator_modal(modal::action(Dialog::Import(ImportPlace {
                root,
                project: project.map(str::to_owned),
                group: app.active_session().and_then(|s| s.group_id.clone()),
                group_name: None,
                choose: true,
            })));
            return Some(Input {
                repaint: true,
                ..Input::default()
            });
        }
        let group_verb = match verb {
            "group-new" => Some(Verb::NewGroup),
            "group-rename" => Some(Verb::Rename),
            "group-recolour" => Some(Verb::Recolor),
            "group-archive" => Some(Verb::Archive),
            "group-delete" => Some(Verb::Delete),
            _ => None,
        };
        if group_verb.is_none()
            && !matches!(
                verb,
                "rename-session" | "fork-session" | "fork-at-turn" | "export-session"
            )
        {
            return None;
        }
        let Some(session) = app.active_session() else {
            return Some(Input::default());
        };
        let action = if let Some(verb) = group_verb {
            Action::Group(verb)
        } else {
            match verb {
                "fork-session" => {
                    return Some(Input {
                        requests: vec![mutate(crate::navigator::fork::mutation(&session.id, None))],
                        ..Input::default()
                    });
                }
                "fork-at-turn" => Action::ForkAtTurn,
                "export-session" => Action::Export,
                _ => Action::Rename(Target::Session {
                    project: session.project_id.clone().unwrap_or_default(),
                    group: session.group_id.clone(),
                    id: session.id.clone(),
                }),
            }
        };
        self.palette.serial = self.palette.serial.wrapping_add(1);
        let ticket = self.palette.serial;
        self.palette.pending = Some(ticket);
        Some(Input {
            requests: vec![Feature::Palette(Request::Read(Read {
                ticket,
                sid: session.id.clone(),
                action,
            }))],
            ..Input::default()
        })
    }

    pub(super) fn palette_reply(&mut self, app: &App, reply: Reply, now: u64) -> Input {
        let ReadReply { read, data, group } = match reply {
            Reply::Read(reply) => reply,
            Reply::Mutated(mutation, result) => {
                return self.palette_mutated(mutation, result, now);
            }
            Reply::ImportGroups {
                path,
                place,
                groups,
            } => {
                if !self.dialogs.is_active() {
                    self.open_navigator_modal(modal::import_place(path, place, &groups));
                }
                return Input {
                    repaint: true,
                    ..Input::default()
                };
            }
            Reply::Import(result) => {
                let mut input = Input {
                    repaint: true,
                    ..Input::default()
                };
                match result {
                    Ok(imported) => {
                        if self.navigator.open {
                            input.merge(self.navigator_input(
                                NavigatorMsg::RefreshImportedProject {
                                    project: imported.project,
                                    height: self.dialogs.area.height,
                                },
                            ));
                        }
                        self.palette_notice(now, imported.notice);
                        input.open = Some(imported.id);
                    }
                    Err(notice) => self.palette_notice(now, notice),
                }
                return input;
            }
            Reply::Export(result) => {
                self.palette_notice(
                    now,
                    result.unwrap_or_else(|error| Notice {
                        text: format!("Could not export the session: {error}"),
                        level: Level::Error,
                        ttl_ms: Some(Level::Error.ttl()),
                        ..Notice::default()
                    }),
                );
                return Input {
                    repaint: true,
                    ..Input::default()
                };
            }
        };
        if self.palette.pending != Some(read.ticket) {
            return Input::default();
        }
        self.palette.pending = None;
        if app.active_session().is_some_and(|s| s.id == read.sid) && !self.dialogs.is_active() {
            let title = data["title"].as_str().unwrap_or_default();
            let request = match read.action {
                Action::Rename(target) => Some(modal::action(Dialog::Rename {
                    target,
                    current: title.into(),
                })),
                Action::ForkAtTurn => {
                    let request = modal::fork_points(read.sid.clone(), &data);
                    if request.is_none() {
                        self.palette_warning(now, "No turns to fork from yet");
                    }
                    request
                }
                Action::Export if data["turn_count"].as_u64() == Some(0) => {
                    self.palette_warning(now, "No turns to export yet");
                    None
                }
                Action::Group(verb) => return self.palette_group(verb, &data, group.as_ref(), now),
                Action::Export => Some(modal::action(Dialog::Export {
                    session: read.sid,
                    title: title.into(),
                })),
            };
            if let Some(request) = request {
                self.open_palette_modal(request);
            }
        }
        Input {
            repaint: true,
            ..Input::default()
        }
    }

    pub(super) fn open_palette_modal(&mut self, request: modal::Request) {
        self.palette.modal = Some(request.modal.id.clone());
        self.open_navigator_modal(request);
    }

    fn palette_mutated(
        &mut self,
        mutation: Mutation,
        result: Result<serde_json::Value, Error>,
        now: u64,
    ) -> Input {
        use Mutation::*;
        let archived = |edit: &serde_json::Value| edit["archived"].as_bool();
        let value = match result {
            Ok(value) => value,
            Err(error) => {
                let conflict =
                    matches!(&error, Error::Status { status, .. } if status.as_u16() == 409);
                let text = match &mutation {
                    CreateGroup { .. } => {
                        "Could not create that group - the name may already be taken".into()
                    }
                    EditGroup { edit, .. } if edit["name"].is_string() => {
                        "Could not rename group".into()
                    }
                    EditGroup { edit, .. } if edit["color"].is_string() => {
                        "Could not change group colour".into()
                    }
                    EditGroup { .. } if conflict => {
                        "This group has an active session. Archive it once its turn is done.".into()
                    }
                    EditSession { edit, .. } if archived(edit).is_some() && conflict => {
                        "This session is still active. Archive it once its turn is done.".into()
                    }
                    EditGroup { edit, .. } => format!(
                        "Could not {} group: {error}",
                        if archived(edit) == Some(true) {
                            "archive"
                        } else {
                            "unarchive"
                        }
                    ),
                    EditSession { edit, .. } if archived(edit).is_some() => format!(
                        "Could not {} session: {error}",
                        if archived(edit) == Some(true) {
                            "archive"
                        } else {
                            "unarchive"
                        }
                    ),
                    DeleteGroup { .. } => format!("Could not delete group: {error}"),
                    DeleteSession { .. } => format!("Could not delete session: {error}"),
                    _ => error.to_string(),
                };
                self.palette_warning(now, &text);
                return Input {
                    repaint: true,
                    ..Input::default()
                };
            }
        };
        let mut metadata = Vec::new();
        let notice = match &mutation {
            CreateGroup { .. } => Some("Created group"),
            DeleteGroup {
                delete_sessions, ..
            } => {
                for id in value["scattered_session_ids"]
                    .as_array()
                    .into_iter()
                    .flatten()
                    .filter_map(serde_json::Value::as_str)
                {
                    metadata.push(Message::Session {
                        id: id.into(),
                        action: SessionMsg::Metadata(serde_json::json!({"group_id": null})),
                    });
                }
                Some(if *delete_sessions {
                    "Deleted group and its sessions"
                } else {
                    "Deleted group"
                })
            }
            EditGroup { id, edit } if archived(edit).is_some() => {
                metadata.push(Message::GroupArchived {
                    id: id.clone(),
                    archived: !value["archived_at"].is_null(),
                });
                None
            }
            EditSession { id, edit } if archived(edit).is_some() => {
                metadata.push(Message::Session {
                    id: id.clone(),
                    action: SessionMsg::Metadata(value.clone()),
                });
                Some(if archived(edit) == Some(true) {
                    "Archived session"
                } else {
                    "Unarchived session"
                })
            }
            AssignGroup { id, group } => {
                metadata.push(Message::Session {
                    id: id.clone(),
                    action: SessionMsg::Metadata(value.clone()),
                });
                Some(if group.is_some() {
                    "Moved session to group"
                } else {
                    "Removed session from group"
                })
            }
            DeleteSession { .. } => Some("Deleted session"),
            ForkSession { through, .. } => Some(if through.is_some() {
                "Forked session at turn"
            } else {
                "Forked current session"
            }),
            _ => None,
        };
        if let Some(text) = notice {
            self.palette_notice(
                now,
                Notice {
                    text: text.into(),
                    level: Level::Success,
                    ttl_ms: Some(1500),
                    ..Notice::default()
                },
            );
        }
        let mut input = self.navigator_input(NavigatorMsg::Mutation(
            mutation,
            Ok(value),
            self.dialogs.area.height,
        ));
        input.messages.extend(metadata);
        input
    }

    fn palette_group(
        &mut self,
        verb: Verb,
        soul: &serde_json::Value,
        group: Option<&serde_json::Value>,
        now: u64,
    ) -> Input {
        let mut input = Input {
            repaint: true,
            ..Input::default()
        };
        let Some(project) = soul["project_id"].as_str().filter(|id| !id.is_empty()) else {
            self.palette_warning(
                now,
                "Add this session to a project first - groups live inside one",
            );
            return input;
        };
        let dialog = if verb == Verb::NewGroup {
            Dialog::NewGroup {
                project: project.into(),
                root: String::new(),
            }
        } else {
            let Some((id, row)) = group.and_then(|row| Some((row["id"].as_str()?, row))) else {
                self.palette_warning(now, "This session is in no group");
                return input;
            };
            let target = Target::Group {
                id: id.into(),
                project: project.into(),
            };
            let label = row["name"].as_str().unwrap_or_default().to_owned();
            match verb {
                Verb::Rename => Dialog::Rename {
                    target,
                    current: label,
                },
                Verb::Recolor => Dialog::Recolor { target },
                Verb::Delete => {
                    if row["session_count"].as_u64() == Some(0) {
                        input.requests.push(mutate(Mutation::DeleteGroup {
                            id: id.into(),
                            delete_sessions: false,
                        }));
                        return input;
                    }
                    Dialog::Delete {
                        targets: vec![target],
                        label,
                    }
                }
                Verb::Archive => {
                    input.requests.push(mutate(Mutation::EditGroup {
                        id: id.into(),
                        edit: serde_json::json!({"archived": row["archived_at"].is_null()}),
                    }));
                    return input;
                }
                _ => return input,
            }
        };
        self.open_palette_modal(modal::action(dialog));
        input
    }
}
