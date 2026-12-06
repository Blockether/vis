//! Open the gateway file list and admit marked local files off the input thread.

use std::path::PathBuf;

use serde_json::Value;
use vis_tui_wire::Client;

use crate::{
    agent_team::notifications::{Level, Notice},
    composer::attachments::{self, Admission, Attachment, Capability, PickerItem},
    dialogs::{
        self, Dialog, DialogResult, DialogsMsg, Item, Modal, PickMode, Picker, PickerOptions,
    },
    network::Feature,
    state::App,
};

use super::runtime::{Input, Runtime};

pub(super) const ID: &str = "attachments/picker";
const UNAVAILABLE: &str = "Attachment capabilities are unavailable from the gateway.";

#[derive(Default)]
pub(super) struct State {
    seq: u64,
    pending: Option<u64>,
    open: Option<Source>,
}

impl State {
    pub(super) fn waiting(&self) -> bool {
        self.pending.is_some()
    }
}

#[derive(Clone)]
pub struct Source {
    seq: u64,
    sid: String,
    root: PathBuf,
    home: PathBuf,
    cap: Capability,
}

pub enum Request {
    Open {
        seq: u64,
        sid: String,
        root: PathBuf,
    },
    Typed(Source, String),
    Admit {
        source: Source,
        paths: Vec<PathBuf>,
        current: Vec<Attachment>,
    },
}

pub enum Reply {
    Open {
        seq: u64,
        sid: String,
        loaded: Option<(Source, Vec<PickerItem>)>,
    },
    Typed {
        seq: u64,
        query: String,
        items: Vec<PickerItem>,
    },
    Admit {
        sid: String,
        admission: Admission,
    },
}

impl Request {
    pub(crate) async fn run(self, client: &Client) -> Reply {
        match self {
            Self::Open { seq, sid, root } => {
                let loaded = load(client, seq, sid.clone(), root).await;
                Reply::Open { seq, sid, loaded }
            }
            Self::Typed(source, query) => {
                let seq = source.seq;
                let text = query.clone();
                let items = tokio::task::spawn_blocking(move || {
                    attachments::typed_path_items(
                        Some(&source.cap),
                        &text,
                        &source.root,
                        &source.home,
                    )
                })
                .await
                .unwrap_or_default();
                Reply::Typed { seq, query, items }
            }
            Self::Admit {
                source,
                paths,
                current,
            } => {
                let sid = source.sid;
                let admission = tokio::task::spawn_blocking(move || {
                    attachments::snapshot_files(attachments::admit(
                        Some(&source.cap),
                        &current,
                        &paths,
                    ))
                })
                .await
                .unwrap_or_else(|_| Admission {
                    rejected: vec!["Could not read the attachment.".into()],
                    ..Admission::default()
                });
                Reply::Admit { sid, admission }
            }
        }
    }
}

async fn load(
    client: &Client,
    seq: u64,
    sid: String,
    root: PathBuf,
) -> Option<(Source, Vec<PickerItem>)> {
    let cap = Capability::from_wire(&client.capabilities().await.ok()?)?;
    let paths = client
        .suggest_files(&sid, "", 1000)
        .await
        .unwrap_or_default();
    let home = std::env::var_os("HOME")
        .map(PathBuf::from)
        .unwrap_or_default();
    tokio::task::spawn_blocking(move || {
        let items = attachments::picker_items(
            Some(&cap),
            paths.iter().map(|row| row.name.as_str()),
            &root,
            &home,
        );
        (
            Source {
                seq,
                sid,
                root,
                home,
                cap,
            },
            items,
        )
    })
    .await
    .ok()
}

fn items(rows: Vec<PickerItem>) -> Vec<Item> {
    rows.into_iter()
        .map(|row| Item {
            id: Value::String(row.id.to_string_lossy().into_owned()),
            label: row.label,
            hint: Some(row.hint),
            ..Item::default()
        })
        .collect()
}

fn request(effect: Request) -> Input {
    Input {
        requests: vec![Feature::AttachPicker(effect)],
        ..Input::default()
    }
}

impl Runtime {
    pub(super) fn command_notice(&mut self, text: String, level: Level) -> Input {
        let now = self.now_ms;
        self.team.notifications.push(
            Notice {
                id: format!("command:{now}"),
                text,
                level,
                ttl_ms: Some(level.ttl()),
                ..Notice::default()
            },
            now as i64,
        );
        Input {
            repaint: true,
            ..Input::default()
        }
    }

    pub(super) fn open_attachment_picker(&mut self, app: &App) -> Input {
        let Some(session) = app.active_session() else {
            return Input::default();
        };
        self.attach_picker.seq = self.attach_picker.seq.wrapping_add(1);
        let seq = self.attach_picker.seq;
        self.attach_picker.pending = Some(seq);
        request(Request::Open {
            seq,
            sid: session.id.clone(),
            root: session
                .workspace_root
                .as_deref()
                .map(PathBuf::from)
                .unwrap_or_else(|| std::env::current_dir().unwrap_or_default()),
        })
    }

    pub(super) fn query_attachment_picker(&self, query: String) -> Input {
        let Some(source) = self.attach_picker.open.as_ref() else {
            return Input::default();
        };
        if ["/", "~", "./", "../", "file://"]
            .iter()
            .any(|prefix| query.trim_start().starts_with(prefix))
        {
            request(Request::Typed(source.clone(), query))
        } else {
            Input::default()
        }
    }

    pub(super) fn finish_attachment_picker(&mut self, result: DialogResult) -> Input {
        let Some(source) = self.attach_picker.open.take() else {
            return Input::default();
        };
        let selected = match result {
            DialogResult::Item(item) => vec![item],
            DialogResult::Items(items) => items,
            _ => return Input::default(),
        };
        let paths = selected
            .into_iter()
            .filter_map(|item| item.id.as_str().map(PathBuf::from))
            .collect();
        let current = self
            .prompt
            .editor
            .attachments
            .iter()
            .map(|a| Attachment {
                id: a.id.clone(),
                ..Attachment::default()
            })
            .collect();
        request(Request::Admit {
            source,
            paths,
            current,
        })
    }

    pub(super) fn attachment_picker_reply(&mut self, app: &App, reply: Reply) -> Input {
        let active = app.active_session().map(|s| s.id.as_str());
        match reply {
            Reply::Open { seq, sid, loaded } if self.attach_picker.pending == Some(seq) => {
                self.attach_picker.pending = None;
                if active != Some(&sid) || self.dialogs.is_active() {
                    return Input::default();
                }
                let Some((source, rows)) = loaded else {
                    return self.command_notice(UNAVAILABLE.into(), Level::Warn);
                };
                self.attach_picker.open = Some(source);
                let picker = Picker::new(
                    items(rows),
                    PickerOptions {
                        filter: true,
                        mode: PickMode::Mark,
                        enter_label: Some("attach".into()),
                        placeholder: Some(
                            "Find a file, or type a path like ~/Downloads/a.png".into(),
                        ),
                        content_height: true,
                        max_rows: Some(30),
                        ..PickerOptions::default()
                    },
                );
                dialogs::update(
                    &mut self.dialogs,
                    DialogsMsg::Open(Modal::new(ID, "Attach Files", Dialog::Picker(picker))),
                );
                Input {
                    repaint: true,
                    ..Input::default()
                }
            }
            Reply::Typed {
                seq,
                query,
                items: rows,
            } if self
                .attach_picker
                .open
                .as_ref()
                .is_some_and(|s| s.seq == seq) =>
            {
                dialogs::update(
                    &mut self.dialogs,
                    DialogsMsg::QueryItems {
                        id: ID.into(),
                        query,
                        items: items(rows),
                    },
                );
                Input {
                    repaint: true,
                    ..Input::default()
                }
            }
            Reply::Admit { sid, admission } if active == Some(&sid) => {
                let mut out = if admission.rejected.is_empty() {
                    Input {
                        repaint: true,
                        ..Input::default()
                    }
                } else {
                    self.command_notice(admission.rejected.join("; "), Level::Warn)
                };
                out.messages = self.prompt.add_files(admission.added, self.now_ms).messages;
                out
            }
            _ => Input::default(),
        }
    }
}
