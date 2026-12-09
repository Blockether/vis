//! Open setting editors in the shared dialog host and submit by row ID.

use serde_json::{Value, json};

use crate::{
    dialogs::{
        self, Dialog, DialogResult, DialogsMsg, Item, Modal, Picker, PickerOptions, TextInput,
        TextView,
    },
    network::Feature,
    settings::{self, AuthOp, Editor, Effect, Owner, Role, Route, Row, SettingsMsg},
};

use super::runtime::{Input, Runtime};

pub(super) const ID: &str = "settings/editor";

pub(super) enum Intent {
    Submit(Row),
    Choice(Row),
    Json(Row),
    Secret(Row),
    Provider(Row, Vec<settings::provider::Verb>),
    Mcp(Row, Vec<settings::mcp::Verb>),
    Models(Row, Role),
    Thinking(Row, String),
    Confirm(Box<Effect>),
    Auth {
        owner: Owner,
        flow_id: String,
        redirect: bool,
        prompt: settings::oauth::KeyPrompt,
    },
    McpForm(Row, Box<settings::mcp::Form>),
    McpField(Row, Box<settings::mcp::Form>, settings::mcp::Field),
    /// Closing the instructions cancels the sign-in.
    Login(tokio::sync::watch::Sender<bool>),
}

/// Commands in their groups. The value of each item is its position in the verb list.
fn commands<'a>(actions: impl IntoIterator<Item = (&'a str, char, String)>) -> Dialog {
    let mut items = Vec::new();
    let mut group = "";
    for (i, (name, key, label)) in actions.into_iter().enumerate() {
        if name != group {
            group = name;
            items.push(Item {
                label: name.into(),
                section: true,
                ..Item::default()
            });
        }
        items.push(Item {
            label,
            hint: Some(key.to_string()),
            key: Some(key),
            value: json!(i),
            ..Item::default()
        });
    }
    Dialog::Picker(Picker::new(
        items,
        PickerOptions {
            selected: 1,
            content_height: true,
            ..PickerOptions::default()
        },
    ))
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
            Editor::ProviderActions { row, actions } => (
                row.label.clone(),
                commands(actions.iter().map(|a| (a.group, a.key, a.label.clone()))),
                Some(Intent::Provider(
                    row,
                    actions.iter().map(|a| a.id).collect(),
                )),
            ),
            Editor::McpActions { row, actions } => (
                row.label.clone(),
                commands(actions.iter().map(|a| (a.group, a.key, a.label.to_owned()))),
                Some(Intent::Mcp(row, actions.iter().map(|a| a.id).collect())),
            ),
            Editor::Models {
                row,
                role,
                models,
                current,
            } => {
                let selected = models
                    .iter()
                    .position(|m| Some(m) == current.as_ref())
                    .unwrap_or_default();
                let title = format!(
                    "{} {} model",
                    row.label,
                    if role == Role::Primary {
                        "default"
                    } else {
                        "fallback"
                    }
                );
                (
                    title,
                    choose(
                        models.into_iter().map(|m| {
                            let label = if Some(&m) == current.as_ref() {
                                format!("{m} (current)")
                            } else {
                                m.clone()
                            };
                            (label, Value::String(m))
                        }),
                        selected,
                    ),
                    Some(Intent::Models(row, role)),
                )
            }
            Editor::Thinking {
                row,
                setting,
                choices,
                current,
            } => {
                let selected = choices
                    .iter()
                    .position(|c| Some(c) == current.as_ref())
                    .unwrap_or_default();
                let items = choices
                    .into_iter()
                    .map(|c| {
                        let label = if Some(&c) == current.as_ref() {
                            format!("{c} (current)")
                        } else {
                            c.clone()
                        };
                        (label, Value::String(c))
                    })
                    .chain([("Use the built-in default".to_owned(), Value::Null)]);
                (
                    format!("{} thinking level", row.label),
                    choose(items, selected),
                    Some(Intent::Thinking(row, setting)),
                )
            }
            Editor::Confirm {
                title,
                body,
                yes,
                no,
                effect,
            } => {
                let mut picker = Picker::new(
                    vec![
                        Item {
                            label: yes,
                            description: Some(body),
                            value: json!(true),
                            ..Item::default()
                        },
                        Item {
                            label: no,
                            value: json!(false),
                            ..Item::default()
                        },
                    ],
                    PickerOptions {
                        selected: 1,
                        content_height: true,
                        ..PickerOptions::default()
                    },
                );
                picker.options.enter_label = Some("choose".into());
                (title, Dialog::Picker(picker), Some(Intent::Confirm(effect)))
            }
            Editor::AuthInput {
                owner,
                flow_id,
                redirect,
                hint,
                prompt,
            } => {
                let (label, mask, title) = match prompt.current() {
                    Some(extra) => (
                        extra.label.clone(),
                        extra.is_secret,
                        if extra.is_optional {
                            format!("{} (optional, Enter skips)", extra.label)
                        } else {
                            extra.label.clone()
                        },
                    ),
                    None if redirect => ("Redirect URL".into(), false, hint),
                    None => ("API key".into(), true, hint),
                };
                let mut field = TextInput::new(&label, String::new());
                field.mask = mask.then_some('•');
                let title = if title.is_empty() { label } else { title };
                (
                    title,
                    Dialog::Input(field),
                    Some(Intent::Auth {
                        owner,
                        flow_id,
                        redirect,
                        prompt,
                    }),
                )
            }
            Editor::McpForm { row, form } => {
                use settings::mcp::Form;
                let mut items: Vec<Item> = form
                    .fields()
                    .into_iter()
                    .map(|field| {
                        let value = form.value(field);
                        let shown = match field {
                            settings::mcp::Field::Bearer if !form.bearer.is_empty() => {
                                "(new value)".to_owned()
                            }
                            _ if value.is_empty() => "—".to_owned(),
                            _ => value,
                        };
                        Item {
                            label: Form::label(field).into(),
                            description: Some(shown),
                            value: json!(format!("{field:?}")),
                            ..Item::default()
                        }
                    })
                    .collect();
                items.push(Item {
                    label: "Save".into(),
                    description: Some("Write the server and reconnect it".into()),
                    value: json!("save"),
                    ..Item::default()
                });
                let selected = items.len() - 1;
                (
                    format!("Edit {}", row.label),
                    Dialog::Picker(Picker::new(
                        items,
                        PickerOptions {
                            selected,
                            content_height: true,
                            ..PickerOptions::default()
                        },
                    )),
                    Some(Intent::McpForm(row, Box::new(form))),
                )
            }
            Editor::McpField { row, form, field } => {
                use settings::mcp::{Field, Form};
                if field == Field::Transport {
                    let choices = ["stdio", "streamable_http", "sse"];
                    let selected = choices
                        .iter()
                        .position(|c| *c == form.transport)
                        .unwrap_or_default();
                    (
                        Form::label(field).into(),
                        choose(
                            choices
                                .into_iter()
                                .map(|c| (c.to_owned(), Value::String(c.into()))),
                            selected,
                        ),
                        Some(Intent::McpField(row, Box::new(form), field)),
                    )
                } else {
                    let hint = match field {
                        Field::Env | Field::Headers => {
                            " (NAME=value, comma separated; ••• keeps the saved value)"
                        }
                        _ => "",
                    };
                    let label = format!("{}{hint}", Form::label(field));
                    (
                        Form::label(field).into(),
                        text(&label, form.value(field), field == Field::Bearer),
                        Some(Intent::McpField(row, Box::new(form), field)),
                    )
                }
            }
            Editor::Login { .. } | Editor::Provider { .. } | Editor::Action { .. } => return,
        };
        self.settings_edit = intent;
        dialogs::update(
            &mut self.dialogs,
            DialogsMsg::Open(Modal::new(ID, title, dialog)),
        );
    }

    /// Open an editor that a gateway reply asked for. A sign-in also starts its wait.
    pub(super) fn settings_reply_editor(&mut self, editor: Editor) -> Input {
        let mut input = Input {
            repaint: true,
            ..Input::default()
        };
        if let Editor::Login { owner, title, flow } = editor {
            let notice = settings::oauth::Flow::new(flow.clone())
                .map(|f| f.notice(None))
                .unwrap_or_default();
            let (cancel, wait) = tokio::sync::watch::channel(false);
            self.settings_edit = Some(Intent::Login(cancel));
            dialogs::update(
                &mut self.dialogs,
                DialogsMsg::Open(Modal::new(ID, title, details(notice))),
            );
            input.requests.push(Feature::SettingsLogin {
                target: self.settings.target.clone(),
                session: self.settings.session.clone(),
                owner,
                flow,
                cancel: wait,
            });
        } else {
            self.settings_editor(editor);
        }
        input
    }

    /// Close a sign-in notice that is still open. Its result replaces it.
    pub(super) fn close_settings_login(&mut self) {
        if matches!(self.settings_edit, Some(Intent::Login(_)))
            && self.dialogs.top().is_some_and(|m| m.id == ID)
        {
            self.settings_edit = None;
            dialogs::update(&mut self.dialogs, DialogsMsg::Close(DialogResult::Closed));
        }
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
            (Some(Intent::Provider(row, verbs)), DialogResult::Item(item)) => {
                let Some(&verb) = item.value.as_u64().and_then(|i| verbs.get(i as usize)) else {
                    return Input::default();
                };
                SettingsMsg::ProviderVerb {
                    row: Box::new(row),
                    verb,
                }
            }
            (Some(Intent::Mcp(row, verbs)), DialogResult::Item(item)) => {
                let Some(&verb) = item.value.as_u64().and_then(|i| verbs.get(i as usize)) else {
                    return Input::default();
                };
                SettingsMsg::McpVerb {
                    row: Box::new(row),
                    verb,
                }
            }
            (Some(Intent::Models(row, role)), DialogResult::Item(item)) => {
                let Some(model) = item.value.as_str().map(str::to_owned) else {
                    return Input::default();
                };
                SettingsMsg::Route {
                    row: Box::new(row),
                    route: if role == Role::Primary {
                        Route::Primary(model)
                    } else {
                        Route::Fallback(Some(model))
                    },
                }
            }
            (Some(Intent::Thinking(row, setting)), DialogResult::Item(item)) => {
                SettingsMsg::Route {
                    row: Box::new(row),
                    route: Route::Thinking {
                        setting,
                        value: item.value.as_str().map(str::to_owned),
                    },
                }
            }
            (Some(Intent::Confirm(effect)), DialogResult::Item(item)) if item.value == true => {
                SettingsMsg::Run(effect)
            }
            (
                Some(Intent::Auth {
                    owner,
                    flow_id,
                    redirect,
                    prompt,
                }),
                result,
            ) => {
                use settings::oauth::KeyStep;
                let target = self.settings.target.clone();
                let text = match result {
                    DialogResult::Text(text) => text,
                    _ => String::new(),
                };
                let step = if redirect {
                    let url = text.trim();
                    if url.is_empty() {
                        KeyStep::Cancel
                    } else {
                        KeyStep::Done {
                            key: url.to_owned(),
                            fields: Vec::new(),
                        }
                    }
                } else {
                    prompt.answer(&text)
                };
                let op = match step {
                    KeyStep::Ask(prompt) => {
                        self.settings_editor(Editor::AuthInput {
                            owner,
                            flow_id,
                            redirect,
                            hint: String::new(),
                            prompt,
                        });
                        return Input {
                            repaint: true,
                            ..Input::default()
                        };
                    }
                    // Tell the gateway to forget a sign-in that the user left.
                    KeyStep::Cancel => AuthOp::Cancel { flow_id },
                    KeyStep::Done { key, .. } if redirect => AuthOp::Redirect { flow_id, url: key },
                    KeyStep::Done { key, fields } => AuthOp::Key {
                        flow_id,
                        key,
                        fields,
                    },
                };
                if let AuthOp::Cancel { .. } = op {
                    return Input {
                        requests: vec![Feature::Settings(
                            Effect::Auth { target, owner, op },
                            self.settings.session.clone(),
                        )],
                        ..Input::default()
                    };
                }
                SettingsMsg::Run(Box::new(Effect::Auth { target, owner, op }))
            }
            (Some(Intent::McpForm(row, form)), DialogResult::Item(item)) => {
                if item.value == "save" {
                    SettingsMsg::SaveMcp {
                        row: Box::new(row),
                        form,
                    }
                } else {
                    let Some(field) = form
                        .fields()
                        .into_iter()
                        .find(|f| item.value == format!("{f:?}"))
                    else {
                        return Input::default();
                    };
                    self.settings_editor(Editor::McpField {
                        row,
                        form: *form,
                        field,
                    });
                    return Input {
                        repaint: true,
                        ..Input::default()
                    };
                }
            }
            (Some(Intent::McpField(row, mut form, field)), result) => {
                match result {
                    DialogResult::Text(text) => form.set(field, text.trim().to_owned()),
                    DialogResult::Item(item) => {
                        if let Some(value) = item.value.as_str() {
                            form.set(field, value.to_owned());
                        }
                    }
                    // Escape goes back to the form without a change.
                    _ => {}
                }
                self.settings_editor(Editor::McpForm { row, form: *form });
                return Input {
                    repaint: true,
                    ..Input::default()
                };
            }
            (Some(Intent::Login(cancel)), _) => {
                let _ = cancel.send(true);
                return Input::default();
            }
            _ => return Input::default(),
        };
        self.settings_input(msg)
    }
}
