//! Attach files from the gateway workspace index or an explicit local path.

use std::{collections::HashSet, path::PathBuf};

use serde_json::{Value, json};

use super::runtime::{Input, Runtime};
use crate::{
    composer::attachments::{self, Admission, Attachment, Capability, PickerItem},
    dialogs::{
        self, Dialog, DialogResult, DialogsMsg, Item, Key, Modal, PickMode, Picker, PickerOptions,
    },
    media::{
        self, MediaMsg, Surface,
        artifact_inspector::{InspectorAction, InspectorMsg, Source},
    },
    network::Feature,
    state::{App, SessionState},
};

pub(super) const ID: &str = "attachments/files";

pub struct FilePicker {
    sid: String,
    capability: Capability,
    root: PathBuf,
    home: PathBuf,
    rows: Vec<PickerItem>,
}

pub struct Selection {
    pub sid: String,
    capability: Capability,
    current: Vec<Attachment>,
    files: Vec<PathBuf>,
}

impl Selection {
    pub(crate) async fn admit(self) -> Admission {
        tokio::task::spawn_blocking(move || {
            attachments::snapshot_files(attachments::admit(
                Some(&self.capability),
                &self.current,
                &self.files,
            ))
        })
        .await
        .unwrap_or_else(|_| Admission {
            rejected: vec!["Could not read the attachment.".into()],
            ..Admission::default()
        })
    }
}

pub(crate) async fn load(
    client: &vis_tui_wire::Client,
    sid: &str,
    root: PathBuf,
) -> Option<FilePicker> {
    let capability = Capability::from_wire(&client.capabilities().await.ok()?)?;
    let files = client
        .suggest_files(sid, "", 1000)
        .await
        .unwrap_or_default();
    let home = std::env::var_os("HOME")
        .map(PathBuf::from)
        .unwrap_or_default();
    let sid = sid.to_owned();
    tokio::task::spawn_blocking(move || {
        let rows = attachments::picker_items(
            Some(&capability),
            files.iter().map(|file| file.name.as_str()),
            &root,
            &home,
        );
        FilePicker {
            sid,
            capability,
            root,
            home,
            rows,
        }
    })
    .await
    .ok()
}

fn row(item: PickerItem) -> Item {
    Item {
        id: item.id.to_string_lossy().into_owned().into(),
        label: item.label,
        hint: Some(item.hint),
        ..Item::default()
    }
}

impl Runtime {
    pub(super) fn pick_files(&self, session: Option<&SessionState>) -> Input {
        let Some(session) = session else {
            return Input::default();
        };
        let root = self
            .navigator
            .projects
            .iter()
            .find_map(|p| {
                (p["id"].as_str() == session.project_id.as_deref())
                    .then(|| p["workspace_root"].as_str())
                    .flatten()
            })
            .map(PathBuf::from)
            .unwrap_or_else(|| std::env::current_dir().unwrap_or_default());
        Input {
            requests: vec![Feature::PickFiles {
                sid: session.id.clone(),
                root,
            }],
            ..Input::default()
        }
    }

    pub(super) fn show_file_picker(
        &mut self,
        app: &App,
        sid: &str,
        result: Option<FilePicker>,
    ) -> Input {
        if self.dialogs.is_active() || app.active_session().is_none_or(|session| session.id != sid)
        {
            return Input::default();
        }
        if let Some(mut files) = result {
            let rows = std::mem::take(&mut files.rows)
                .into_iter()
                .map(row)
                .collect();
            let picker = Picker::new(
                rows,
                PickerOptions {
                    filter: true,
                    mode: PickMode::Mark,
                    placeholder: Some("Find a file, or type a path like ~/Downloads/a.png".into()),
                    enter_label: Some("attach".into()),
                    content_height: true,
                    max_rows: Some(30),
                    ..PickerOptions::default()
                },
            );
            self.file_picker = Some(files);
            dialogs::update(
                &mut self.dialogs,
                DialogsMsg::Open(Modal::new(ID, "Attach Files", Dialog::Picker(picker))),
            );
        } else {
            self.info_notice(
                "Attachment capabilities are unavailable from the gateway.",
                4000,
            );
        }
        Input {
            repaint: true,
            ..Input::default()
        }
    }

    pub(super) fn attachment_query(&mut self, query: String) {
        if let Some(files) = &self.file_picker {
            let items = attachments::typed_path_items(
                Some(&files.capability),
                &query,
                &files.root,
                &files.home,
            )
            .into_iter()
            .map(row)
            .collect();
            dialogs::update(
                &mut self.dialogs,
                DialogsMsg::QueryItems {
                    id: ID.into(),
                    query,
                    items,
                },
            );
        }
    }

    pub(super) fn finish_file_picker(&mut self, result: DialogResult) -> Input {
        let Some(files) = self.file_picker.take() else {
            return Input::default();
        };
        let picked = match result {
            DialogResult::Item(item) => vec![item],
            DialogResult::Items(items) => items,
            _ => return Input::default(),
        };
        let paths = picked
            .iter()
            .filter_map(|item| item.id.as_str())
            .map(PathBuf::from)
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
        Input {
            requests: vec![Feature::AttachFiles(Selection {
                sid: files.sid,
                capability: files.capability,
                current,
                files: paths,
            })],
            ..Input::default()
        }
    }

    pub(super) fn files_attached(
        &mut self,
        app: &App,
        sid: &str,
        result: Admission,
        now: u64,
    ) -> Input {
        if app.active_session().is_none_or(|session| session.id != sid) {
            return Input::default();
        }
        if !result.rejected.is_empty() {
            self.info_notice(&result.rejected.join("; "), 4000);
        }
        Input {
            messages: self.prompt.add_files(result.added, now).messages,
            repaint: true,
            ..Input::default()
        }
    }
}

impl Runtime {
    pub(super) fn inspect_picture_session(&self, session: Option<&SessionState>) -> Input {
        Input {
            requests: session
                .map(|session| Feature::AttachmentIndex(session.id.clone()))
                .into_iter()
                .collect(),
            ..Input::default()
        }
    }

    pub(super) fn show_picture_inspector(
        &mut self,
        app: &App,
        sid: &str,
        result: Result<Vec<Value>, String>,
    ) -> Input {
        let Some(session) = app.active_session().filter(|s| s.id == sid) else {
            return Input::default();
        };
        if self.dialogs.is_active() {
            return Input::default();
        }
        let (mut produced, error) = match result {
            Ok(rows) => (rows, None),
            Err(_) => (Vec::new(), Some("Artifact index unavailable".into())),
        };
        produced.retain(|row| row["media_type"] != "application/vnd.vis.mcp-app+json");
        let sent = session_pictures(session, self.transcript.get(sid), true);
        media::update(
            &mut self.media,
            MediaMsg::ShowInspector {
                staged: session.draft.attachments.clone(),
                sent,
                produced,
                error,
            },
        );
        if let Surface::Inspector(state) = &self.media.surface {
            let mut modal = Modal::new("media", "Attachments", Dialog::Custom);
            let area = self.dialogs.area;
            modal.host.content_width = Some(self.dialogs.metrics.default_width(area.width));
            modal.host.content_height = Some(
                state
                    .content_height()
                    .min(usize::from(area.height.saturating_sub(8).max(3))),
            );
            self.inspector_session = Some(sid.into());
            dialogs::update(&mut self.dialogs, DialogsMsg::Open(modal));
        }
        Input {
            repaint: true,
            ..Input::default()
        }
    }

    pub(super) fn media_key(&mut self, key: Key, now: u64) -> Input {
        let msg = match key {
            Key::Up => InspectorMsg::Up,
            Key::Down => InspectorMsg::Down,
            Key::PageUp => InspectorMsg::PageUp,
            Key::PageDown => InspectorMsg::PageDown,
            Key::Home => InspectorMsg::Home,
            Key::End => InspectorMsg::End,
            Key::Enter => InspectorMsg::Read,
            Key::Char {
                ch: 'o',
                ctrl: false,
                alt: false,
            } => InspectorMsg::External,
            Key::Delete | Key::Backspace => InspectorMsg::Remove,
            _ => return Input::default(),
        };
        let height = self.painted.footprint.height.saturating_sub(7);
        let mut input = Input {
            repaint: true,
            ..Input::default()
        };
        for effect in media::update(&mut self.media, MediaMsg::Inspector { msg, height }) {
            let media::Effect::Inspector(action) = effect else {
                continue;
            };
            let sid = self.inspector_session.take();
            dialogs::update(&mut self.dialogs, DialogsMsg::Close(DialogResult::Closed));
            match action {
                InspectorAction::Remove(row) => {
                    if let Some(id) = row.value["id"].as_str() {
                        input
                            .messages
                            .extend(self.prompt.remove(id.into(), now).messages);
                    }
                    input.requests.extend(sid.map(Feature::AttachmentIndex));
                }
                InspectorAction::Open(row) if row.source == Source::Produced => {
                    if let Some(sid) = sid {
                        input.requests.push(Feature::OpenArtifact { sid, row });
                    }
                }
                InspectorAction::Open(row) if row.source == Source::Staged => {
                    input.requests.push(Feature::OpenMedia {
                        node: json!({"data": row.value["base64"], "media_type": row.media_type}),
                        before: false,
                    });
                }
                InspectorAction::View(row) | InspectorAction::Open(row) => {
                    input.requests.extend(picture_request(&row.value));
                }
                InspectorAction::Close => {}
            }
        }
        input
    }

    pub(super) fn image_key(&mut self, session: Option<&SessionState>, verb: &str) -> Input {
        let newest = session.and_then(|session| {
            session_pictures(session, self.transcript.get(&session.id), false).pop()
        });
        if let Some(image) = newest {
            if verb == "open-newest-image" {
                return Input {
                    requests: picture_request(&image).into_iter().collect(),
                    ..Input::default()
                };
            }
            let key = self
                .prompt
                .editor
                .keymap()
                .chord("open-newest-image")
                .unwrap_or_else(|| "C-x a o".into());
            self.global_info_notice(
                &format!("This terminal cannot show pictures. Press {key} to open the newest one."),
                3000,
            );
        } else {
            self.global_info_notice("No pictures in this session", 2000);
        }
        Input {
            repaint: true,
            ..Input::default()
        }
    }
}

pub(crate) async fn open_picture(path: PathBuf) -> Result<Value, String> {
    let path = tokio::task::spawn_blocking(move || {
        if !path.is_file()
            || !media::attachments::sniff_file(&path)
                .ok()
                .flatten()
                .is_some_and(|kind| kind.starts_with("image/"))
        {
            return None;
        }
        Some(path)
    })
    .await
    .ok()
    .flatten()
    .ok_or("Picture file is unavailable.")?;
    media::external_opener::open_local(&path, false)
        .await
        .map(|_| Value::Null)
        .map_err(|_| "Cannot open the picture.".into())
}

pub(crate) async fn open_saved_picture(
    client: &vis_tui_wire::Client,
    source: vis_tui_wire::Attachment,
    filename: &str,
) -> Result<Value, String> {
    open_picture(media::saved_picture::file(client, source, filename).await?).await
}

fn picture_request(image: &Value) -> Option<Feature> {
    if let Some(path) = image["path"].as_str() {
        return Some(Feature::OpenSessionImage(path.into()));
    }
    let source = vis_tui_wire::Attachment::Turn {
        session: image["session"].as_str()?.into(),
        turn: image["turn"].as_str()?.into(),
        id: image["id"].as_str()?.into(),
    };
    Some(Feature::OpenSavedImage {
        source,
        filename: image["name"].as_str()?.into(),
    })
}

fn saved_picture(session: &str, turn: &str, row: &Value) -> Option<Value> {
    let mime = row["media_type"].as_str()?;
    if row["source"] != "user" || !mime.starts_with("image/") || !row["reference"].is_null() {
        return None;
    }
    let id = row["id"].as_str()?;
    let name = row["filename"].as_str().unwrap_or("picture");
    let kind = name
        .rsplit_once('.')
        .map(|(_, ext)| ext.to_ascii_uppercase());
    let size = row["size"].as_u64().map(media::attachments::format_bytes);
    let label = kind.into_iter().chain(size).collect::<Vec<_>>().join(" · ");
    Some(
        json!({"session": session, "turn": turn, "id": id, "name": name, "mime": mime, "label": label}),
    )
}

fn session_pictures(
    session: &SessionState,
    transcript: Option<&crate::transcript::TranscriptState>,
    sent_only: bool,
) -> Vec<Value> {
    let mut paths = HashSet::new();
    let mut saved = HashSet::new();
    let mut pictures = Vec::new();
    for turn in &session.turns {
        let local = turn
            .request_preview
            .as_deref()
            .into_iter()
            .chain(std::iter::once(turn.request.as_str()))
            .flat_map(markdown_pictures)
            .collect::<Vec<_>>();
        if let Some(turn_id) = &turn.id {
            for row in &turn.attachments {
                if let Some(mut image) = saved_picture(&session.id, turn_id, row)
                    && !local.iter().any(|local| local["name"] == image["name"])
                    && saved.insert(image["id"].clone())
                {
                    if let Some(picture) = image["id"]
                        .as_str()
                        .and_then(|id| transcript?.saved_picture(id))
                    {
                        let geometry = picture.geometry();
                        let size = media::attachments::format_bytes(picture.bytes);
                        let kind = picture
                            .mime
                            .trim_start_matches("image/")
                            .to_ascii_uppercase();
                        let label = if geometry.is_empty() {
                            format!("{kind} · {size}")
                        } else {
                            format!("{kind} · {geometry} · {size}")
                        };
                        image["label"] = json!(label);
                        image["path"] = json!(picture.path);
                    }
                    pictures.push(image);
                }
            }
        }
        pictures.extend(
            local
                .into_iter()
                .filter(|row| paths.insert(row["path"].clone())),
        );
        if !sent_only {
            pictures.extend(
                turn.content
                    .iter()
                    .filter_map(|row| row["markdown"].as_str().or_else(|| row["text"].as_str()))
                    .flat_map(markdown_pictures)
                    .filter(|row| paths.insert(row["path"].clone())),
            );
        }
    }
    pictures
}

fn markdown_pictures(markdown: &str) -> Vec<Value> {
    let mut pictures = Vec::new();
    let mut body = None;
    for line in markdown.lines() {
        let marker = line.trim_end_matches([' ', '\t']);
        if let Some(lines) = body.as_mut() {
            if marker == "````" {
                let lines: Vec<&str> = body.take().unwrap_or_default();
                if let Some(path) = lines.get(1).filter(|path| !path.trim().is_empty()) {
                    let name = path
                        .rsplit('/')
                        .next()
                        .filter(|s| !s.is_empty())
                        .unwrap_or("Image");
                    let mime = lines.get(2).copied().unwrap_or("image/png");
                    let kind = name
                        .rsplit_once('.')
                        .map(|(_, ext)| ext.to_ascii_uppercase());
                    let label = kind
                        .as_deref()
                        .into_iter()
                        .chain(lines.iter().copied().skip(3).take(2))
                        .filter(|s| !s.is_empty())
                        .collect::<Vec<_>>()
                        .join(" · ");
                    pictures
                        .push(json!({"path": path, "name": name, "mime": mime, "label": label}));
                }
            } else if line.starts_with("````") {
                body = None;
            } else {
                lines.push(line);
            }
        }
        if marker == "````vis-image" {
            body = Some(Vec::new());
        }
    }
    pictures
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn pictures_require_a_complete_four_backtick_fence_and_a_path() {
        let markdown = "```vis-image\n[Image]\n/skip.png\n```\n````vis-image  \n[Image]\n/a.png\nimage/png\n1x1\n68 B\n```` \n````vis-image\n[Image]\n\n````\n````vis-image\n[Image]\n/unfinished.png";
        assert_eq!(
            markdown_pictures(markdown),
            [
                json!({"path":"/a.png", "name":"a.png", "mime":"image/png", "label":"PNG · 1x1 · 68 B"})
            ]
        );
    }
}
