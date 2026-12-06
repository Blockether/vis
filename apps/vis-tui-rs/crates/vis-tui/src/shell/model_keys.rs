//! Session model and thinking shortcuts.

use serde_json::Value;
use vis_tui_wire::{
    Client, Error,
    settings::{Scope, SettingWrite},
};

use super::runtime::{Input, Runtime};
use crate::{
    dialogs::{self, Dialog, DialogResult, DialogsMsg, Item, Modal, Picker, PickerOptions},
    network::Feature,
    state::{App, Message},
};

pub(super) const REASONING_PREFIX: &str = "session-reasoning:";

#[derive(Clone, Debug)]
pub enum ModelKey {
    Cycle,
    Reasoning,
    Speed,
    Verbosity,
    ThinkingSummary,
    SetReasoning(Value),
}

#[derive(Debug)]
pub enum ResultRow {
    NoChange,
    Model,
    Setting(&'static str, Value),
    ReasoningPicker {
        title: String,
        items: Vec<Item>,
        selected: usize,
    },
}

fn rows<'a>(value: &'a Value, key: &str) -> &'a [Value] {
    value[key].as_array().map_or(&[], Vec::as_slice)
}

fn pair(value: &Value) -> Option<(&str, &str)> {
    Some((value["provider"].as_str()?, value["model"].as_str()?))
}

fn effective(value: &Value) -> Option<(&str, &str)> {
    pair(&value["model"])
        .or_else(|| pair(&value["session_choice"]))
        .or_else(|| pair(&value["default"]))
}

async fn write(
    client: &Client,
    scope: Scope<'_>,
    id: &'static str,
    change: SettingWrite<'_>,
) -> Result<ResultRow, Error> {
    let answer = client.change_setting(scope, id, change).await?;
    let row = answer.get("setting").unwrap_or(&answer);
    Ok(row
        .get("value")
        .cloned()
        .map_or(ResultRow::NoChange, |value| ResultRow::Setting(id, value)))
}

impl ModelKey {
    pub async fn run(self, client: &Client, sid: &str) -> Result<ResultRow, Error> {
        let scope = Scope {
            name: "session",
            target_id: Some(sid),
        };
        if let Self::SetReasoning(value) = self {
            return write(
                client,
                scope,
                "reasoning_effort",
                SettingWrite::Value(&value),
            )
            .await;
        }
        let (fleet, session) = tokio::try_join!(
            client.settings_router(Some(sid), false),
            client.session_model(sid)
        )?;
        let current = effective(&session);
        if matches!(self, Self::Cycle) {
            let entries: Vec<_> = rows(&fleet, "providers")
                .iter()
                .flat_map(|row| {
                    let provider = row["id"].as_str();
                    rows(row, "models")
                        .iter()
                        .filter_map(move |model| Some((provider?, model.as_str()?)))
                })
                .collect();
            if entries.is_empty() {
                return Ok(ResultRow::NoChange);
            }
            let next = entries
                .iter()
                .position(|&entry| Some(entry) == current)
                .map_or(0, |i| (i + 1) % entries.len());
            client
                .change_session_model(sid, Some(entries[next]))
                .await?;
            return Ok(ResultRow::Model);
        }
        let Some((provider, model)) = current else {
            return Ok(ResultRow::NoChange);
        };
        if matches!(self, Self::Speed) && provider == "openai-codex" {
            return write(client, scope, "codex_fast_mode", SettingWrite::Cycle).await;
        }
        let detail = rows(&fleet, "providers")
            .iter()
            .find(|row| row["id"] == provider)
            .and_then(|row| {
                rows(row, "model_details")
                    .iter()
                    .find(|row| row["name"] == model)
            });
        let Some(detail) = detail else {
            return Ok(ResultRow::NoChange);
        };
        match self {
            Self::Verbosity if !detail["verbosity_style"].is_null() => {
                write(client, scope, "verbosity", SettingWrite::Cycle).await
            }
            Self::ThinkingSummary if !detail["thinking_display_style"].is_null() => {
                write(client, scope, "thinking_summary", SettingWrite::Toggle).await
            }
            Self::Reasoning if detail["is_reasoning_effort_configurable"] == true => {
                let options = rows(detail, "reasoning_effort_options");
                if options.is_empty()
                    || client
                        .setting(Scope::default(), "simplified_thinking_modes")
                        .await?["value"]
                        != false
                {
                    return write(client, scope, "reasoning_level", SettingWrite::Cycle).await;
                }
                let setting = client.setting(scope, "reasoning_effort").await?;
                let known = rows(&setting, "choices");
                let current = &setting["value"];
                let index = options.iter().position(|v| v == current).or_else(|| {
                    let desired = known.iter().position(|v| v == current)?;
                    options
                        .iter()
                        .enumerate()
                        .filter_map(|(i, v)| {
                            Some((known.iter().position(|k| k == v)?.abs_diff(desired), i))
                        })
                        .min()
                        .map(|(_, i)| i)
                });
                Ok(ResultRow::ReasoningPicker {
                    title: setting["label"]
                        .as_str()
                        .unwrap_or("Reasoning effort")
                        .into(),
                    items: options
                        .iter()
                        .enumerate()
                        .filter_map(|(i, v)| {
                            Some(Item {
                                id: v.clone(),
                                value: v.clone(),
                                label: v.as_str()?.into(),
                                hint: (index == Some(i)).then(|| "current".into()),
                                ..Item::default()
                            })
                        })
                        .collect(),
                    selected: index.unwrap_or_default(),
                })
            }
            _ => Ok(ResultRow::NoChange),
        }
    }
}

fn request(sid: &str, key: ModelKey) -> Input {
    Input {
        requests: vec![Feature::ModelKey {
            sid: sid.into(),
            key,
        }],
        ..Input::default()
    }
}

impl Runtime {
    pub(super) fn model_key(&mut self, sid: Option<&str>, verb: &str) -> Input {
        let Some(sid) = sid else {
            return Input::default();
        };
        let key = match verb {
            "cycle-model" => ModelKey::Cycle,
            "pick-reasoning" => ModelKey::Reasoning,
            "cycle-codex-speed" => ModelKey::Speed,
            "cycle-verbosity" => ModelKey::Verbosity,
            "toggle-thinking-summary" => ModelKey::ThinkingSummary,
            _ => return Input::default(),
        };
        request(sid, key)
    }

    pub(super) fn finish_model_key(&self, id: &str, result: DialogResult) -> Input {
        match (id.strip_prefix(REASONING_PREFIX), result) {
            (Some(sid), DialogResult::Item(item)) => {
                request(sid, ModelKey::SetReasoning(item.value))
            }
            _ => Input::default(),
        }
    }

    pub(super) fn model_key_reply(
        &mut self,
        app: &App,
        sid: String,
        result: Result<ResultRow, String>,
    ) -> Input {
        match result {
            Ok(ResultRow::NoChange) => Input::default(),
            Ok(ResultRow::Model) => {
                self.model_settings.remove(&sid);
                Input {
                    messages: vec![Message::SettingsChanged],
                    repaint: true,
                    ..Input::default()
                }
            }
            Ok(ResultRow::Setting(id, value)) => {
                let settings = self.model_settings.entry(sid).or_default();
                match id {
                    "reasoning_level" => {
                        settings.remove("reasoning_effort");
                    }
                    "reasoning_effort" => {
                        settings.remove("reasoning_level");
                    }
                    _ => {}
                }
                settings.insert(id.into(), value);
                Input {
                    repaint: true,
                    ..Input::default()
                }
            }
            Ok(ResultRow::ReasoningPicker {
                title,
                items,
                selected,
            }) => {
                if self.dialogs.is_active() || app.active_session().is_none_or(|s| s.id != sid) {
                    return Input::default();
                }
                let mut picker = Picker::new(
                    items,
                    PickerOptions {
                        content_height: true,
                        ..PickerOptions::default()
                    },
                );
                picker.selected = selected;
                dialogs::update(
                    &mut self.dialogs,
                    DialogsMsg::Open(Modal::new(
                        format!("{REASONING_PREFIX}{sid}"),
                        title,
                        Dialog::Picker(picker),
                    )),
                );
                Input {
                    repaint: true,
                    ..Input::default()
                }
            }
            Err(error) => {
                self.info_notice(&error, 4000);
                Input {
                    repaint: true,
                    ..Input::default()
                }
            }
        }
    }
}
