//! Session model and thinking shortcuts.

use serde_json::{Value, json};
use vis_tui_wire::{
    Client, Error,
    settings::{Scope, SettingWrite},
};

use super::runtime::{Input, Runtime};
use crate::{
    dialogs::{self, Dialog, DialogResult, DialogsMsg, Item, Modal, Picker, PickerOptions},
    network::Feature,
    settings::{dialog::ModelSelection, provider::ModelPick},
    state::{App, Message, SessionMsg},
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
    Model(Value),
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

fn entries(fleet: &Value) -> Vec<(&str, &str)> {
    rows(fleet, "providers")
        .iter()
        .flat_map(|row| {
            let provider = row["id"].as_str();
            rows(row, "models")
                .iter()
                .filter_map(move |model| Some((provider?, model.as_str()?)))
        })
        .collect()
}

fn details<'a>(provider: &'a Value, model: &str) -> Option<&'a Value> {
    rows(provider, "model_details")
        .iter()
        .find(|row| row["name"] == model)
}

fn project_route(route: &mut Value, fleet: &Value) {
    let Some((provider, model)) = pair(route) else {
        return;
    };
    let Some(provider) = rows(fleet, "providers")
        .iter()
        .find(|row| row["id"] == provider)
    else {
        return;
    };
    let detail = details(provider, model);
    let controls = detail.map(|detail| {
        json!({
            "reasoning": detail["is_reasoning_effort_configurable"],
            "verbosity": !detail["verbosity_style"].is_null(),
            "thinking_summary": !detail["thinking_display_style"].is_null(),
        })
    });
    if let Some(controls) = controls {
        route["controls"] = controls;
    }
    if let Some(limits) = provider.get("limits") {
        route["limits"] = limits.clone();
    }
}

pub(crate) async fn select_model(
    client: &Client,
    sid: &str,
    choice: Option<(&str, &str)>,
) -> Result<Value, Error> {
    let mut answer = client.change_session_model(sid, choice).await?;
    let mut route = if pair(&answer["model"]).is_some() {
        answer["model"].take()
    } else {
        answer["default"].take()
    };
    if let Ok(fleet) = client.settings_router(Some(sid), false).await {
        project_route(&mut route, &fleet);
    }
    Ok(route)
}

pub(crate) async fn refresh_model(client: &Client, sid: &str) -> Result<Value, Error> {
    let mut answer = client.state_session_model(sid).await?;
    if effective(&answer).is_some()
        && let Ok(fleet) = client.settings_router(Some(sid), false).await
    {
        for field in ["model", "default"] {
            if let Some(route) = answer.get_mut(field) {
                project_route(route, &fleet);
            }
        }
        if pair(&answer["model"])
            .or_else(|| pair(&answer["default"]))
            .is_some()
        {
            let field = if pair(&answer["model"]).is_some() {
                "model"
            } else {
                "default"
            };
            if answer[field]["controls"]["thinking_summary"] == true {
                let scope = Scope {
                    name: "session",
                    target_id: Some(sid),
                };
                if let Ok(row) = client.setting(scope, "thinking_summary").await
                    && let Some(enabled) =
                        row["value"].as_bool().or_else(|| row["enabled"].as_bool())
                {
                    answer[field]["thinking_summary"] = json!(enabled);
                }
            }
        }
    }
    Ok(answer)
}

async fn write(
    client: &Client,
    scope: Scope<'_>,
    id: &'static str,
    change: SettingWrite<'_>,
) -> Result<ResultRow, Error> {
    let answer = client.change_setting(scope, id, change).await?;
    let row = answer.get("setting").unwrap_or(&answer);
    let value = match id {
        "thinking_summary" => row["enabled"].as_bool().map(Value::Bool),
        "codex_fast_mode" => row["enabled"]
            .as_bool()
            .map(|on| json!(if on { "fast" } else { "normal" })),
        _ => None,
    }
    .or_else(|| row.get("value").filter(|value| !value.is_null()).cloned());
    Ok(value.map_or(ResultRow::NoChange, |value| ResultRow::Setting(id, value)))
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
            let entries = entries(&fleet);
            if entries.is_empty() {
                return Ok(ResultRow::NoChange);
            }
            let next = entries
                .iter()
                .position(|&entry| Some(entry) == current)
                .map_or(0, |i| (i + 1) % entries.len());
            let mut answer = client
                .change_session_model(sid, Some(entries[next]))
                .await?;
            let mut route = answer["model"].take();
            if pair(&route).is_none() {
                return Ok(ResultRow::NoChange);
            }
            project_route(&mut route, &fleet);
            return Ok(ResultRow::Model(route));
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
            .and_then(|row| details(row, model));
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
                let simplified = if options.is_empty() {
                    true
                } else {
                    let row = client
                        .setting(Scope::default(), "simplified_thinking_modes")
                        .await?;
                    row["enabled"].as_bool().or_else(|| row["value"].as_bool()) != Some(false)
                };
                if simplified {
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

#[derive(Debug)]
struct ModelTarget {
    choice: Option<ModelPick>,
    router_default: Option<ModelPick>,
}

/// One write at a time per session, with only the latest unsent choice kept.
#[derive(Debug)]
pub(super) struct PendingModel {
    writing: ModelTarget,
    queued: Option<ModelTarget>,
}

fn confirmed_model(sid: String, route: Value, input: &mut Input) {
    input.messages.extend([
        Message::Session {
            id: sid,
            action: SessionMsg::Model(route),
        },
        Message::SettingsChanged,
    ]);
}

impl Runtime {
    pub(crate) fn model_preview(&self, sid: &str) -> Option<(Option<&str>, &str)> {
        let pending = self.pending_models.get(sid)?;
        let target = pending.queued.as_ref().unwrap_or(&pending.writing);
        Some(
            match target.choice.as_ref().or(target.router_default.as_ref()) {
                Some(pick) => (Some(pick.provider.as_str()), pick.model.as_str()),
                None => (None, "router default"),
            },
        )
    }

    pub(super) fn choose_model(&mut self, selected: ModelSelection<'_>) -> Input {
        let ModelSelection {
            session,
            choice,
            router_default,
        } = selected;
        let mut input = Input {
            repaint: true,
            ..Input::default()
        };
        let target = ModelTarget {
            choice,
            router_default,
        };
        if let Some(pending) = self.pending_models.get_mut(session) {
            pending.queued = Some(target);
        } else {
            input
                .requests
                .push(Feature::SelectModel(session.into(), target.choice.clone()));
            self.pending_models.insert(
                session.into(),
                PendingModel {
                    writing: target,
                    queued: None,
                },
            );
        }
        input
    }

    pub(super) fn model_selected(&mut self, sid: String, result: Result<Value, String>) -> Input {
        let Some(pending) = self.pending_models.remove(&sid) else {
            return Input::default();
        };
        let mut input = Input {
            repaint: true,
            ..Input::default()
        };
        match result {
            Ok(route) => confirmed_model(sid.clone(), route, &mut input),
            Err(error) if pending.queued.is_none() => {
                self.keyboard_notice(
                    &format!("Could not change model: {error}"),
                    4000,
                    Some(sid.clone()),
                );
            }
            Err(_) => {}
        }
        if let Some(target) = pending.queued {
            input.merge(self.choose_model(ModelSelection {
                session: &sid,
                choice: target.choice,
                router_default: target.router_default,
            }));
        }
        input
    }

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
            Ok(ResultRow::Model(route)) => {
                let mut input = Input {
                    repaint: true,
                    ..Input::default()
                };
                confirmed_model(sid, route, &mut input);
                input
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
