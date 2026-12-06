//! Attachment picker and file admission for the active prompt.

use std::path::PathBuf;

use serde_json::Value;

use crate::{
    clock::now_ms,
    composer::attachments::{self, Admission, Attachment, Capability, PickerItem},
    dialogs::{
        self, Dialog, DialogResult, DialogsMsg, Item, Modal, PickMode, Picker, PickerOptions,
    },
    network::Feature,
    state::{App, Message},
};

use super::runtime::{Input, Runtime};

pub(super) const PICKER: &str = "attach-files";
const UNAVAILABLE: &str = "Attachment capabilities are unavailable from the gateway.";

pub struct PickerSession {
    pub sid: String,
    workspace: PathBuf,
    home: PathBuf,
    capabilities: Option<Capability>,
    items: Vec<Item>,
}

impl PickerSession {
    pub fn new(sid: String, workspace: PathBuf, capabilities: &Value, paths: Vec<String>) -> Self {
        let home = std::env::var_os("HOME")
            .map(PathBuf::from)
            .unwrap_or_default();
        let capabilities = Capability::from_wire(capabilities);
        let items = attachments::picker_items(
            capabilities.as_ref(),
            paths.iter().map(String::as_str),
            &workspace,
            &home,
        )
        .into_iter()
        .map(item)
        .collect();
        Self {
            sid,
            workspace,
            home,
            capabilities,
            items,
        }
    }
}

pub struct Stage {
    pub picker: PickerSession,
    pub current: Vec<Attachment>,
    pub paths: Vec<PathBuf>,
}

impl Stage {
    pub fn run(self) -> Admission {
        let mut result = attachments::admit(
            self.picker.capabilities.as_ref(),
            &self.current,
            &self.paths,
        );
        result
            .added
            .retain_mut(|attachment| match attachment.inline_payload() {
                Ok(payload) => {
                    attachment.restored_base64 = payload["base64"].as_str().map(str::to_owned);
                    true
                }
                Err(_) => {
                    result
                        .rejected
                        .push(format!("{}: file is not readable", attachment.filename));
                    false
                }
            });
        result
    }
}

fn item(row: PickerItem) -> Item {
    let id = row.id.to_string_lossy().into_owned();
    Item {
        id: Value::String(id),
        label: row.label,
        hint: Some(row.hint),
        ..Item::default()
    }
}

fn warning(text: String) -> Message {
    Message::TimedNotice {
        text,
        level: "warn",
        ttl_ms: 5000,
        now_ms: now_ms(),
    }
}

impl Runtime {
    pub(super) fn pick_attachments(&self, app: &App) -> Input {
        let Some(session) = app.active_session() else {
            return Input::default();
        };
        let workspace = session.workspace["root"]
            .as_str()
            .map(PathBuf::from)
            .or_else(|| std::env::current_dir().ok())
            .unwrap_or_default();
        Input {
            requests: vec![Feature::AttachmentPicker {
                sid: session.id.clone(),
                workspace,
            }],
            ..Input::default()
        }
    }

    pub(super) fn attachment_picker_reply(&mut self, picker: Option<PickerSession>) -> Input {
        let Some(mut picker) = picker else {
            return Input {
                messages: vec![warning(UNAVAILABLE.into())],
                repaint: true,
                ..Input::default()
            };
        };
        let options = PickerOptions {
            filter: true,
            mode: PickMode::Mark,
            placeholder: Some("Find a file, or type a path like ~/Downloads/a.png".into()),
            enter_label: Some("attach".into()),
            content_height: true,
            max_rows: Some(30),
            ..PickerOptions::default()
        };
        let items = std::mem::take(&mut picker.items);
        self.attachment_picker = Some(picker);
        dialogs::update(
            &mut self.dialogs,
            DialogsMsg::Open(Modal::new(
                PICKER,
                "Attach Files",
                Dialog::Picker(Picker::new(items, options)),
            )),
        );
        Input {
            repaint: true,
            ..Input::default()
        }
    }

    pub(super) fn attachment_query(&mut self, query: String) -> Input {
        if let Some(picker) = &self.attachment_picker {
            let items = attachments::typed_path_items(
                picker.capabilities.as_ref(),
                &query,
                &picker.workspace,
                &picker.home,
            )
            .into_iter()
            .map(item)
            .collect();
            dialogs::update(
                &mut self.dialogs,
                DialogsMsg::QueryItems {
                    id: PICKER.into(),
                    query,
                    items,
                },
            );
        }
        Input {
            repaint: true,
            ..Input::default()
        }
    }

    pub(super) fn attachment_selection(&mut self, result: DialogResult) -> Input {
        let Some(picker) = self.attachment_picker.take() else {
            return Input::default();
        };
        let rows = match result {
            DialogResult::Item(row) => vec![row],
            DialogResult::Items(rows) => rows,
            _ => return Input::default(),
        };
        let paths = rows
            .iter()
            .filter_map(|row| row.id.as_str().map(PathBuf::from))
            .collect();
        Input {
            requests: vec![Feature::StageAttachments(Stage {
                picker,
                current: self.prompt.editor.attachments.clone(),
                paths,
            })],
            ..Input::default()
        }
    }

    pub(super) fn attachment_admission(&mut self, admission: Admission) -> Input {
        let mut input = Input {
            messages: self
                .prompt
                .add_files(admission.added, crate::clock::now_ms())
                .messages,
            repaint: true,
            ..Input::default()
        };
        if !admission.rejected.is_empty() {
            input.messages.push(warning(admission.rejected.join("; ")));
        }
        input
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn capability_failure_does_not_open_a_picker_and_success_limits_rows() {
        let mut runtime = Runtime::default();
        let unavailable = runtime.attachment_picker_reply(None);
        assert!(!runtime.dialogs.is_active());
        assert!(
            matches!(unavailable.messages.as_slice(), [Message::TimedNotice { text, level: "warn", ttl_ms: 5000, .. }] if text == UNAVAILABLE)
        );
        let dir = tempfile::tempdir().unwrap();
        std::fs::write(dir.path().join("sample.pdf"), b"%PDF-1.6").unwrap();
        let picker = PickerSession::new(
            "s".into(),
            dir.path().into(),
            &json!({"features":{"attachments":{"max_files":1,"media_types":["application/pdf"],"max_file_bytes":128}}}),
            vec!["sample.pdf".into()],
        );
        assert_eq!(picker.items.len(), 1);
        runtime.attachment_picker_reply(Some(picker));
        assert_eq!(runtime.dialogs.top().unwrap().title, "Attach Files");
    }
}
