//! Host the gateway's automation list and its action dialogs.

use serde_json::Value;
use time::{OffsetDateTime, UtcOffset};
use vis_tui_wire::{Client, settings::AutomationAction};

use crate::{
    agent_team::notifications::Level,
    dialogs::{
        self, Confirm, Dialog, DialogResult, DialogsMsg, Item, Modal, Picker, PickerOptions,
        TextView,
    },
    network::Feature,
    settings::automations::{self, Verb},
};

use super::runtime::{Input, Runtime};

const LIST: &str = "automation/list";
const MENU: &str = "automation/menu";
const DETAIL: &str = "automation/detail";
const CONFIRM: &str = "automation/confirm";

pub(super) fn owns(id: &str) -> bool {
    matches!(id, LIST | MENU | DETAIL | CONFIRM)
}

#[derive(Default)]
pub(super) struct State {
    serial: u64,
    pending: Option<u64>,
    confirmation: Option<(Value, Verb)>,
}

impl State {
    pub(super) fn waiting(&self) -> bool {
        self.pending.is_some()
    }
}

pub struct Request {
    serial: u64,
    action: Option<(Value, Verb)>,
}

pub struct Reply {
    request: Request,
    result: Result<Value, String>,
}

impl Request {
    pub(crate) async fn run(self, client: &Client) -> Reply {
        let result = if let Some((row, verb)) = &self.action {
            let action = match verb {
                Verb::Run => AutomationAction::Run,
                Verb::Toggle => AutomationAction::Enable(row["enabled"] != true),
                Verb::Runs => AutomationAction::Runs,
                Verb::WebhookSecret => AutomationAction::Secret("webhook"),
                Verb::CallbackSecret => AutomationAction::Secret("callback"),
                Verb::Delete => AutomationAction::Delete,
                Verb::Details => unreachable!("Details do not use the gateway"),
            };
            client.automation(value(row, "id"), action).await
        } else {
            client.automations().await
        }
        .map_err(|error| {
            if self
                .action
                .as_ref()
                .and_then(|(_, verb)| secret_kind(*verb))
                .is_some()
            {
                "Could not rotate the automation secret.".into()
            } else {
                error.to_string()
            }
        });
        Reply {
            request: self,
            result,
        }
    }
}

fn value<'a>(row: &'a Value, key: &str) -> &'a str {
    row[key].as_str().unwrap_or_default()
}

fn secret_kind(verb: Verb) -> Option<&'static str> {
    match verb {
        Verb::WebhookSecret => Some("webhook"),
        Verb::CallbackSecret => Some("callback"),
        _ => None,
    }
}

fn offset() -> UtcOffset {
    UtcOffset::local_offset_at(OffsetDateTime::now_utc()).unwrap_or(UtcOffset::UTC)
}

fn painted() -> Input {
    Input {
        repaint: true,
        ..Input::default()
    }
}

impl Runtime {
    pub(super) fn open_automations(&mut self) -> Input {
        self.read_automation(None)
    }

    fn read_automation(&mut self, action: Option<(Value, Verb)>) -> Input {
        self.automation.serial = self.automation.serial.wrapping_add(1);
        let serial = self.automation.serial;
        self.automation.pending = Some(serial);
        Input {
            requests: vec![Feature::Automations(Request { serial, action })],
            repaint: true,
            ..Input::default()
        }
    }

    fn automation_modal(&mut self, id: &str, title: &str, dialog: Dialog) -> Input {
        dialogs::update(
            &mut self.dialogs,
            DialogsMsg::Open(Modal::new(id, title, dialog)),
        );
        painted()
    }

    fn automation_list(&mut self, data: &Value) -> Input {
        let offset = offset();
        let mut items: Vec<_> = data["automations"]
            .as_array()
            .into_iter()
            .flatten()
            .map(|row| Item {
                id: row["id"].clone(),
                label: value(row, "name").into(),
                hint: Some(automations::hint(row, offset)),
                value: row.clone(),
                ..Item::default()
            })
            .collect();
        if items.is_empty() {
            items.push(Item {
                label: "No automations. Create one in the Companion app.".into(),
                ..Item::default()
            });
        }
        let filter = items.len() > 8;
        let picker = Picker::new(
            items,
            PickerOptions {
                content_height: true,
                filter,
                enter_label: Some("open".into()),
                ..PickerOptions::default()
            },
        );
        self.automation_modal(LIST, "Automations", Dialog::Picker(picker))
    }

    fn automation_menu(&mut self, row: &Value) -> Input {
        let items = automations::actions(row)
            .into_iter()
            .enumerate()
            .map(|(index, (_, label))| Item {
                id: Value::from(index),
                label,
                value: row.clone(),
                ..Item::default()
            })
            .collect();
        let picker = Picker::new(items, PickerOptions::default());
        self.automation_modal(MENU, value(row, "name"), Dialog::Picker(picker))
    }

    fn automation_action(&mut self, row: Value, verb: Verb) -> Input {
        let name = value(&row, "name");
        let confirmation = match verb {
            Verb::Details => {
                return self.automation_modal(
                    DETAIL,
                    name,
                    Dialog::Text(TextView::markdown(automations::detail_markdown(
                        &row,
                        offset(),
                    ))),
                );
            }
            Verb::Delete => {
                let mut body = "Vis deletes the automation and its run history.".to_owned();
                if let Some(extension) = row["owner"]["extension"].as_str() {
                    body.push_str(&format!(
                        " The automation comes back when the extension {extension} loads again."
                    ));
                }
                Some((format!("Delete {name}?"), body))
            }
            _ => secret_kind(verb)
                .filter(|kind| row["secrets"][*kind] == true)
                .map(|kind| {
                    (
                        format!("Replace the {kind} secret?"),
                        "The current secret stops working at once.".into(),
                    )
                }),
        };
        if let Some((title, body)) = confirmation {
            self.automation.confirmation = Some((row, verb));
            self.automation_modal(
                CONFIRM,
                &title,
                Dialog::Confirm(Confirm {
                    message: vec![body],
                    no: false,
                }),
            )
        } else {
            self.read_automation(Some((row, verb)))
        }
    }

    pub(super) fn finish_automation(&mut self, id: &str, result: DialogResult) -> Input {
        match (id, result) {
            (LIST, DialogResult::Item(item)) if item.id.is_string() => {
                self.automation_menu(&item.value)
            }
            (LIST, DialogResult::Item(_)) => self.open_automations(),
            (LIST, _) => painted(),
            (MENU, DialogResult::Item(item)) => {
                let verb = item.id.as_u64().and_then(|i| {
                    automations::actions(&item.value)
                        .get(i as usize)
                        .map(|(verb, _)| *verb)
                });
                verb.map_or_else(painted, |verb| self.automation_action(item.value, verb))
            }
            (CONFIRM, DialogResult::Confirmed(true)) => {
                let confirmed = self.automation.confirmation.take();
                self.read_automation(confirmed)
            }
            _ => {
                self.automation.confirmation = None;
                self.open_automations()
            }
        }
    }

    pub(super) fn automation_reply(&mut self, reply: Reply) -> Input {
        if self.automation.pending != Some(reply.request.serial) {
            return Input::default();
        }
        self.automation.pending = None;
        if self.dialogs.is_active() {
            return Input::default();
        }
        let Some((row, verb)) = reply.request.action else {
            return match reply.result {
                Ok(data) => self.automation_list(&data),
                Err(error) => self
                    .command_notice(format!("Could not read automations: {error}"), Level::Error),
            };
        };
        let name = value(&row, "name");
        let data = match reply.result {
            Ok(data) => data,
            Err(error) => {
                let mut out = self.command_notice(error, Level::Error);
                out.merge(self.open_automations());
                return out;
            }
        };
        match verb {
            Verb::Runs => {
                let runs = data["runs"]
                    .as_array()
                    .map(Vec::as_slice)
                    .unwrap_or_default();
                self.automation_modal(
                    DETAIL,
                    &format!("{name} · Runs"),
                    Dialog::Text(TextView::markdown(automations::runs_markdown(
                        runs,
                        offset(),
                    ))),
                )
            }
            Verb::WebhookSecret | Verb::CallbackSecret => self.automation_secret(&row, &data, verb),
            _ => {
                let action = match verb {
                    Verb::Run => "Started",
                    Verb::Toggle if row["enabled"] == true => "Paused",
                    Verb::Toggle => "Resumed",
                    _ => "Deleted",
                };
                let mut out = self.command_notice(format!("{action} {name}"), Level::Info);
                out.merge(self.open_automations());
                out
            }
        }
    }

    fn automation_secret(&mut self, row: &Value, data: &Value, verb: Verb) -> Input {
        let Some(secret) = data["secret"].as_str().filter(|s| !s.is_empty()) else {
            return self
                .command_notice("The gateway did not return a secret.".into(), Level::Error);
        };
        let kind = secret_kind(verb).unwrap_or_default();
        let title = format!("{} · New {kind} secret", value(row, "name"));
        let note = if kind == "webhook" {
            format!(
                "Sign each webhook to `{}` with this secret. The old secret no longer works.",
                value(&row["webhook"], "path")
            )
        } else {
            "Check the `webhook-signature` header of each callback with this secret.".into()
        };
        let mut out = self.automation_modal(
            DETAIL,
            &title,
            Dialog::Text(TextView::markdown(format!(
                "Vis shows this secret only once. Store it now.\n\n`{secret}`\n\n{note}"
            ))),
        );
        out.copy = Some(secret.into());
        out
    }
}
