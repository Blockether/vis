//! Run palette actions that need session data before they can open a dialog.

use vis_tui_wire::{
    Client,
    navigator::{ExportFormat, Mutation, Query},
};

use crate::{
    agent_team::notifications::{Level, Notice},
    navigator::{
        menu::{Dialog, ImportPlace, Target, Verb},
        modal,
    },
    network::Feature,
    state::App,
};

use super::runtime::{Input, Runtime};

#[derive(Default)]
pub(super) struct State {
    serial: u64,
    pending: Option<u64>,
}

impl State {
    pub(super) fn waiting(&self) -> bool {
        self.pending.is_some()
    }
}

pub enum Request {
    Read(Read),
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
    Export(Result<Notice, String>),
    Import(Result<(String, Notice), Notice>),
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
            let root = self
                .navigator
                .projects
                .iter()
                .find(|row| row["id"].as_str() == project)
                .and_then(|row| row["workspace_root"].as_str())
                .unwrap_or_default()
                .into();
            self.open_navigator_modal(modal::action(Dialog::Import(ImportPlace {
                root,
                project: project.map(str::to_owned),
                group: app.active_session().and_then(|s| s.group_id.clone()),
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
                        requests: vec![Feature::Mutate(crate::navigator::fork::mutation(
                            &session.id,
                            None,
                        ))],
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
                let (open, notice) = match result {
                    Ok((id, notice)) => (Some(id), notice),
                    Err(notice) => (None, notice),
                };
                self.palette_notice(now, notice);
                return Input {
                    open,
                    repaint: true,
                    ..Input::default()
                };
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
                self.open_navigator_modal(request);
            }
        }
        Input {
            repaint: true,
            ..Input::default()
        }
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
            let root = self
                .navigator
                .projects
                .iter()
                .chain(&self.browser.projects)
                .find(|row| row["id"].as_str() == Some(project))
                .and_then(|row| row["workspace_root"].as_str())
                .unwrap_or_default()
                .into();
            Dialog::NewGroup {
                project: project.into(),
                root,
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
                Verb::Delete => Dialog::Delete {
                    targets: vec![target],
                    label,
                },
                Verb::Archive => {
                    input.requests.push(Feature::Mutate(Mutation::EditGroup {
                        id: id.into(),
                        edit: serde_json::json!({"archived": row["archived_at"].is_null()}),
                    }));
                    return input;
                }
                _ => return input,
            }
        };
        self.open_navigator_modal(modal::action(dialog));
        input
    }
}
