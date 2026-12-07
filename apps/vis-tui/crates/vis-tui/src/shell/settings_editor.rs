//! Open setting editors in the shared dialog host and submit by row ID.

use serde_json::Value;

use crate::{
    dialogs::{
        self, Dialog, DialogResult, DialogsMsg, Item, Modal, Picker, PickerOptions, TextInput,
        TextView,
    },
    settings::{Editor, Row, SettingsMsg},
};

use super::runtime::{Input, Runtime};

pub(super) const ID: &str = "settings/editor";

pub(super) enum Intent {
    Submit(Row),
    Choice(Row),
    Json(Row),
    Secret(Row),
}

fn choose(choices: impl IntoIterator<Item = (String, Value)>, selected: usize) -> Dialog {
    Dialog::Picker(Picker::new(
        choices
            .into_iter()
            .map(|(label, value)| Item {
                label,
                value,
                ..Item::default()
            })
            .collect(),
        PickerOptions {
            selected,
            content_height: true,
            ..PickerOptions::default()
        },
    ))
}

fn text(label: &str, initial: String, secret: bool) -> Dialog {
    let mut field = TextInput::new(label, initial);
    field.mask = secret.then_some('•');
    Dialog::Input(field)
}

fn details(lines: Vec<String>) -> Dialog {
    Dialog::Text(TextView::new(lines, false, false))
}

impl Runtime {
    pub(super) fn settings_editor(&mut self, editor: Editor) {
        let (title, dialog, intent) = match editor {
            Editor::Text {
                row,
                initial,
                secret,
            } => (
                row.label.clone(),
                text(&row.label, initial, secret),
                Some(Intent::Submit(row)),
            ),
            Editor::Choice {
                row,
                choices,
                initial,
            } => (
                row.label.clone(),
                choose(
                    choices
                        .into_iter()
                        .map(|label| (label.clone(), Value::String(label))),
                    initial,
                ),
                Some(Intent::Choice(row)),
            ),
            Editor::SecretAction { row, may_remove } => (
                row.label.clone(),
                choose(
                    [("Replace", "replace"), ("Remove", "inherit")]
                        .into_iter()
                        .take(if may_remove { 2 } else { 1 })
                        .map(|(label, verb)| (label.into(), Value::String(verb.into()))),
                    0,
                ),
                Some(Intent::Secret(row)),
            ),
            Editor::Structured { row } => (
                row.label.clone(),
                text("JSON value", row.data["value"].to_string(), false),
                Some(Intent::Json(row)),
            ),
            Editor::Message { title, body } => (
                title,
                details(body.lines().map(str::to_owned).collect()),
                None,
            ),
            _ => return,
        };
        self.settings_edit = intent;
        dialogs::update(
            &mut self.dialogs,
            DialogsMsg::Open(Modal::new(ID, title, dialog)),
        );
    }

    pub(super) fn finish_settings_editor(&mut self, result: DialogResult) -> Input {
        let msg = match (self.settings_edit.take(), result) {
            (Some(Intent::Submit(row)), DialogResult::Text(value)) => SettingsMsg::Submit {
                row: Box::new(row),
                value,
            },
            (Some(Intent::Choice(row)), DialogResult::Item(item)) => SettingsMsg::SetValue {
                row: Box::new(row),
                value: item.value,
            },
            (Some(Intent::Json(row)), DialogResult::Text(text)) => {
                match serde_json::from_str::<Value>(&text) {
                    Ok(value)
                        if (row.data["type"] == "array" && value.is_array())
                            || (row.data["type"] == "object" && value.is_object()) =>
                    {
                        SettingsMsg::SetValue {
                            row: Box::new(row),
                            value,
                        }
                    }
                    _ => {
                        self.settings_editor(Editor::Message {
                            title: "Invalid JSON".into(),
                            body: "Enter a valid JSON value of the required type.".into(),
                        });
                        return Input {
                            repaint: true,
                            ..Input::default()
                        };
                    }
                }
            }
            (Some(Intent::Secret(row)), DialogResult::Item(item)) if item.value == "replace" => {
                SettingsMsg::ReplaceSecret { row: Box::new(row) }
            }
            (Some(Intent::Secret(row)), DialogResult::Item(item)) if item.value == "inherit" => {
                SettingsMsg::Inherit { row: Box::new(row) }
            }
            _ => return Input::default(),
        };
        self.settings_input(msg)
    }
}
