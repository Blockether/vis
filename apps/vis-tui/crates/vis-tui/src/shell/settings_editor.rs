//! Open setting editors in the shared dialog host and submit by row ID.

use serde_json::{Value, json};

use crate::{
    dialogs::{
        self, Dialog, DialogResult, DialogsMsg, Item, Modal, Picker, PickerOptions, TextInput,
        TextView,
    },
    network::Feature,
    settings::{self, AuthOp, Editor, Effect, Owner, Row, SettingsMsg, models},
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
    Priority {
        row: Row,
        priority: models::Priority,
        available: Option<Vec<models::Pick>>,
        step: models::Step,
        choices: Vec<PriorityChoice>,
    },
    Thinking(Row, String),
    Confirm(Box<Effect>),
    SameAccount {
        owner: Owner,
        flow_id: String,
    },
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

/// What one model priority item does.
#[derive(Clone)]
pub(super) enum PriorityChoice {
    Preset(models::Preset),
    Order,
    Entry(usize),
    MoveUp(usize),
    MoveDown(usize),
    Remove(usize),
    Add,
    Pick(models::Pick),
    Save,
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

fn push(items: &mut Vec<Item>, label: String, hint: Option<String>, section: bool, value: usize) {
    items.push(Item {
        label,
        hint,
        section,
        value: json!(value),
        ..Item::default()
    });
}

/// The steps of a model priority editor: the presets, the order, one entry, and the models to add.
fn priority_dialog(
    row: &Row,
    priority: &models::Priority,
    available: Option<&[models::Pick]>,
    step: models::Step,
) -> (String, Dialog, Option<Vec<PriorityChoice>>) {
    let mut items = Vec::new();
    let mut choices = Vec::new();
    let mut selected = 0;
    let title = match step {
        models::Step::Mode => format!("{} priority", row.label),
        models::Step::Order => format!("{} order", row.label),
        models::Step::Entry(index) => format!("Model {}", index + 1),
        models::Step::Add => "Add model".into(),
    };
    match step {
        models::Step::Mode => {
            push(&mut items, "Recommended".into(), None, true, 0);
            for preset in models::Preset::ALL {
                let current =
                    priority.mode == models::Mode::Recommended && priority.preset == preset;
                if current {
                    selected = items.len();
                }
                let label = if current {
                    format!("{} (current)", preset.label())
                } else {
                    preset.label().into()
                };
                push(
                    &mut items,
                    label,
                    Some(preset.hint().into()),
                    false,
                    choices.len(),
                );
                choices.push(PriorityChoice::Preset(preset));
            }
            push(&mut items, "Custom".into(), None, true, 0);
            if priority.mode == models::Mode::Custom {
                selected = items.len();
            }
            push(
                &mut items,
                "Edit the model order…".into(),
                Some(format!("{} models", priority.seeded().len())),
                false,
                choices.len(),
            );
            choices.push(PriorityChoice::Order);
        }
        models::Step::Order => {
            for (index, pick) in priority.seeded().iter().enumerate() {
                push(
                    &mut items,
                    format!("{}. {}", index + 1, pick.model),
                    Some(pick.provider.clone()),
                    false,
                    choices.len(),
                );
                choices.push(PriorityChoice::Entry(index));
            }
            push(&mut items, "Order".into(), None, true, 0);
            if priority.seeded().is_empty() {
                selected = items.len();
            }
            let hint = if available.is_some_and(<[models::Pick]>::is_empty) {
                "No models available"
            } else {
                "From the provider fleet"
            };
            push(
                &mut items,
                "Add model…".into(),
                Some(hint.into()),
                false,
                choices.len(),
            );
            choices.push(PriorityChoice::Add);
            push(
                &mut items,
                "Save order".into(),
                Some("Vis tries the first model with quota left".into()),
                false,
                choices.len(),
            );
            choices.push(PriorityChoice::Save);
        }
        models::Step::Entry(index) => {
            push(&mut items, "Model".into(), None, true, 0);
            selected = 1;
            for (label, key, choice) in [
                ("Move up", 'u', PriorityChoice::MoveUp(index)),
                ("Move down", 'n', PriorityChoice::MoveDown(index)),
                ("Remove", 'r', PriorityChoice::Remove(index)),
            ] {
                items.push(Item {
                    label: label.into(),
                    hint: Some(key.to_string()),
                    key: Some(key),
                    value: json!(choices.len()),
                    ..Item::default()
                });
                choices.push(choice);
            }
        }
        models::Step::Add => {
            let used = priority.seeded();
            let free: Vec<&models::Pick> = available
                .unwrap_or(&[])
                .iter()
                .filter(|pick| !used.contains(pick))
                .collect();
            if free.is_empty() {
                return (
                    title,
                    details(vec![
                        "No model left to add.".into(),
                        "Every chat model of the fleet is already in this order.".into(),
                    ]),
                    None,
                );
            }
            for pick in free {
                push(
                    &mut items,
                    pick.model.clone(),
                    Some(pick.provider.clone()),
                    false,
                    choices.len(),
                );
                choices.push(PriorityChoice::Pick(pick.clone()));
            }
        }
    }
    let options = PickerOptions {
        selected,
        content_height: matches!(step, models::Step::Mode | models::Step::Entry(_)),
        ..PickerOptions::default()
    };
    (
        title,
        Dialog::Picker(Picker::new(items, options)),
        Some(choices),
    )
}

impl Runtime {
    /// Reopen a model priority editor one step further, using the value that this dialog holds.
    fn priority_editor(
        &mut self,
        row: Row,
        priority: models::Priority,
        available: Option<Vec<models::Pick>>,
        step: models::Step,
    ) -> Input {
        self.settings_editor(Editor::ModelPriority {
            row,
            priority,
            available,
            step,
        });
        Input {
            repaint: true,
            ..Input::default()
        }
    }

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
            Editor::ModelPriority {
                row,
                priority,
                available,
                step,
            } => {
                let (title, dialog, choices) =
                    priority_dialog(&row, &priority, available.as_deref(), step);
                let intent = choices.map(|choices| Intent::Priority {
                    row,
                    priority,
                    available,
                    step,
                    choices,
                });
                (title, dialog, intent)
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
            Editor::SameAccount {
                owner,
                flow_id,
                account,
            } => {
                let mut picker = Picker::new(
                    vec![
                        Item {
                            label: format!("Same account as {account}"),
                            description: Some(format!("Update the sign-in of {account}.")),
                            value: json!("same"),
                            ..Item::default()
                        },
                        Item {
                            label: "A new account".into(),
                            description: Some("Keep both accounts apart.".into()),
                            value: json!("new"),
                            ..Item::default()
                        },
                    ],
                    PickerOptions {
                        content_height: true,
                        ..PickerOptions::default()
                    },
                );
                picker.options.enter_label = Some("choose".into());
                (
                    format!("Is this the same account as {account}?"),
                    Dialog::Picker(picker),
                    Some(Intent::SameAccount { owner, flow_id }),
                )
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
            (
                Some(Intent::Priority {
                    row,
                    priority,
                    available,
                    step,
                    choices,
                }),
                result,
            ) => {
                let picked = match result {
                    DialogResult::Item(item) => item
                        .value
                        .as_u64()
                        .and_then(|index| choices.get(index as usize))
                        .cloned(),
                    _ => None,
                };
                match picked {
                    Some(PriorityChoice::Preset(preset)) => SettingsMsg::SetValue {
                        row: Box::new(row),
                        value: models::Priority {
                            mode: models::Mode::Recommended,
                            preset,
                            custom: priority.custom.clone(),
                        }
                        .value(),
                    },
                    Some(PriorityChoice::Order) => {
                        let next = models::Priority {
                            mode: models::Mode::Custom,
                            preset: priority.preset,
                            custom: Some(priority.seeded()),
                        };
                        return self.priority_editor(row, next, available, models::Step::Order);
                    }
                    Some(PriorityChoice::Entry(index)) => {
                        return self.priority_editor(
                            row,
                            priority,
                            available,
                            models::Step::Entry(index),
                        );
                    }
                    Some(PriorityChoice::MoveUp(index)) => {
                        let next = models::edit(&priority, models::Edit::MoveUp(index))
                            .unwrap_or(priority);
                        return self.priority_editor(row, next, available, models::Step::Order);
                    }
                    Some(PriorityChoice::MoveDown(index)) => {
                        let next = models::edit(&priority, models::Edit::MoveDown(index))
                            .unwrap_or(priority);
                        return self.priority_editor(row, next, available, models::Step::Order);
                    }
                    Some(PriorityChoice::Remove(index)) => {
                        let next = models::edit(&priority, models::Edit::Remove(index))
                            .unwrap_or(priority);
                        return self.priority_editor(row, next, available, models::Step::Order);
                    }
                    Some(PriorityChoice::Add) => {
                        return self.priority_editor(row, priority, available, models::Step::Add);
                    }
                    Some(PriorityChoice::Pick(pick)) => {
                        let next =
                            models::edit(&priority, models::Edit::Add(pick)).unwrap_or(priority);
                        return self.priority_editor(row, next, available, models::Step::Order);
                    }
                    Some(PriorityChoice::Save) => SettingsMsg::SetValue {
                        row: Box::new(row),
                        value: priority.value(),
                    },
                    // Escape goes back to the order from its entry and add steps.
                    None if matches!(step, models::Step::Entry(_) | models::Step::Add) => {
                        return self.priority_editor(row, priority, available, models::Step::Order);
                    }
                    None => return Input::default(),
                }
            }
            (Some(Intent::Thinking(row, setting)), DialogResult::Item(item)) => {
                SettingsMsg::Thinking {
                    row: Box::new(row),
                    setting,
                    value: item.value.as_str().map(str::to_owned),
                }
            }
            (Some(Intent::Confirm(effect)), DialogResult::Item(item)) if item.value == true => {
                SettingsMsg::Run(effect)
            }
            (Some(Intent::SameAccount { owner, flow_id }), result) => {
                let target = self.settings.target.clone();
                let same = match &result {
                    DialogResult::Item(item) => item.value.as_str(),
                    _ => None,
                };
                let Some(same) = same.map(|answer| answer == "same") else {
                    // Escape: the gateway forgets the sign-in and saves nothing.
                    return Input {
                        requests: vec![Feature::Settings(
                            Effect::Auth {
                                target,
                                owner,
                                op: AuthOp::Cancel { flow_id },
                            },
                            self.settings.session.clone(),
                        )],
                        ..Input::default()
                    };
                };
                SettingsMsg::Run(Box::new(Effect::Auth {
                    target,
                    owner,
                    op: AuthOp::Confirm { flow_id, same },
                }))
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
