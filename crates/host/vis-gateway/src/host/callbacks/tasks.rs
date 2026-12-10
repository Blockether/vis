//! The package Task door accepts only handles issued to this guest.

use super::{task, task_mode};
use crate::store::guest_files::Active;
use serde_json::{Value, json};
use std::{cell::RefCell, collections::BTreeMap};
use vis_core::{ApiError, Gateway, agents};
use vis_guest::HostArguments;

pub(super) const DOOR: &str = "session.council_task_operation";
const MAX_REQUESTS: usize = 256;

#[derive(Clone, Copy, PartialEq, Eq)]
enum Wait {
    Council,
    Agents(usize),
}

impl Wait {
    fn phrase(self) -> String {
        match self {
            Self::Council => "waiting for Council messages".into(),
            Self::Agents(1) => "waiting for a subagent".into(),
            Self::Agents(count) => format!("waiting for {count} subagents"),
        }
    }
}

#[derive(Default)]
struct Waits {
    waiting: bool,
    settled: bool,
    agents: usize,
}

impl Waits {
    fn note(&mut self, arg: &Value, subagent: bool, value: &Value) {
        let token = &arg["token"];
        if !(token.is_i64() || token.is_u64()) || arg["leave"] == true || arg["observation"] == true
        {
            return;
        }
        self.waiting = true;
        self.settled |= value["state"] != "running";
        self.agents += usize::from(subagent);
    }

    fn update(self) -> Option<Option<Wait>> {
        self.waiting.then(|| {
            (!self.settled).then_some(match self.agents {
                0 => Wait::Council,
                n => Wait::Agents(n),
            })
        })
    }
}

pub(in crate::host) struct Ticker {
    active: Active,
    language: String,
    shown: RefCell<Option<(vis_engine::driver::Run, u64, usize, Wait)>>,
}

impl Ticker {
    pub(in crate::host) fn new(active: Active, language: String) -> Self {
        Self {
            active,
            language,
            shown: RefCell::new(None),
        }
    }

    async fn show(&self, gw: &Gateway, sid: &str, activation: &str, wait: Option<Wait>) {
        let Some((run, iteration, index)) = self.active.form(sid) else {
            return;
        };
        if run.turn_id != activation || !gw.services().turns.active_activation(sid, activation) {
            return;
        }
        let fields = {
            let mut shown = self.shown.borrow_mut();
            let current = shown.as_ref().and_then(|(owner, i, f, phrase)| {
                (owner == &run && *i == iteration && *f == index).then_some(*phrase)
            });
            if current == wait {
                return;
            }
            *shown = wait.map(|phrase| (run, iteration, index, phrase));
            let mut fields = serde_json::Map::new();
            fields.insert("turn_id".into(), activation.into());
            fields.insert("iteration".into(), iteration.into());
            if let Some(wait) = wait {
                fields.insert("progress".into(), "tool".into());
                fields.insert("phrase".into(), wait.phrase().into());
            } else {
                fields.insert("progress".into(), "running-block".into());
                fields.insert("display_language".into(), self.language.clone().into());
            }
            fields
        };
        let _ = gw
            .services()
            .events
            .publish_view(
                Some(sid),
                vis_events::Kind::TurnProgress,
                gw.ports().clock.wall_ms(),
                fields,
                false,
            )
            .await;
    }
}

#[derive(Default)]
pub(in crate::host) struct Handles(RefCell<BTreeMap<String, Value>>);

impl Handles {
    pub(super) fn issue(&self, gw: &Gateway, mut row: Value) -> Result<Value, ApiError> {
        let token = gw.ports().random.uuid().ok_or_else(|| {
            ApiError::new(
                500,
                "internal-error",
                "Cannot allocate a Council Task token.",
            )
        })?;
        let id = row["id"].as_str().ok_or_else(invalid)?.to_owned();
        let mut handles = self.0.borrow_mut();
        if handles.len() >= 4 * MAX_REQUESTS && !handles.contains_key(&id) {
            return Err(ApiError::new(
                409,
                "task-limit",
                "Too many active Council Task handles.",
            ));
        }
        row["restore_key"] = token.into();
        handles.insert(id, row.clone());
        Ok(row)
    }

    pub(super) fn resolve(&self, handle: &Value) -> Option<Value> {
        let handles = self.0.borrow();
        let row = handles.get(handle["id"].as_str()?)?;
        (handle["token"].is_string() && row["restore_key"] == handle["token"]).then(|| row.clone())
    }

    pub(super) fn resolve_specs(&self, args: &mut Value) -> Result<(), ApiError> {
        let child = |value: &mut Value| -> Result<(), ApiError> {
            if let Some(handle) = value.get("__vis_handle__") {
                let row = self.resolve(handle).ok_or_else(missing)?;
                *value = row.get("child_session_id").cloned().ok_or_else(missing)?;
            }
            Ok(())
        };
        let spec = |row: &mut Value| -> Result<(), ApiError> {
            if let Some(value) = row.get_mut("child") {
                child(value)?;
            }
            if let Some(values) = row.get_mut("after").and_then(Value::as_array_mut) {
                for value in values {
                    child(value)?;
                }
            }
            Ok(())
        };
        let tasks = &mut args["tasks"];
        if let Some(rows) = tasks.as_array_mut() {
            for row in rows {
                spec(row)?;
            }
        } else {
            spec(tasks)?;
        }
        Ok(())
    }

    pub(super) async fn call(
        &self,
        gw: &Gateway,
        sid: &str,
        activation: &str,
        args: HostArguments,
        ticker: Option<&Ticker>,
    ) -> Result<Value, ApiError> {
        let fields = args
            .kwargs
            .as_ref()
            .filter(|v| args.args.is_empty() && v.len() == 2)
            .ok_or_else(invalid)?;
        let operation = fields
            .get("operation")
            .and_then(Value::as_str)
            .ok_or_else(invalid)?;
        let rows = fields
            .get("requests")
            .and_then(Value::as_array)
            .filter(|r| r.len() <= MAX_REQUESTS)
            .ok_or_else(invalid)?;
        if operation == "list" && rows.is_empty() {
            return Ok(Value::Array(self.0.borrow().values().cloned().collect()));
        }
        let mut output = Vec::with_capacity(rows.len());
        let mut waits = Waits::default();
        for row in rows {
            let handle = self.resolve(&row["handle"]);
            let subagent = handle.as_ref().is_some_and(|row| row["kind"] == "subagent");
            let id = handle.as_ref().and_then(|row| task(&row["id"]));
            let value = match (operation, id) {
                ("restore", _) => handle.unwrap_or_default(),
                ("await", Some(id)) => {
                    let mut answer =
                        agents::guest_task(gw, sid, activation, id, task_mode(&row["argument"]))
                            .await?;
                    if row["argument"]["read"] != true
                        && let Some(fields) = answer.as_object_mut()
                    {
                        fields.remove("value");
                    }
                    answer
                }
                ("await", None) => json!({"state":"missing"}),
                ("record", Some(id)) => {
                    agents::guest_task(gw, sid, activation, id, agents::GuestTask::Snapshot).await?
                        ["value"]
                        .clone()
                }
                ("cancel", Some(id)) => agents::host_call(
                    gw,
                    sid,
                    activation,
                    "subagent.cancel",
                    json!({"task_id":id}),
                )
                .await?["cancelled"]
                    .clone(),
                ("rename", Some(_)) => {
                    if let Some(name) = row["argument"].as_str().filter(|name| name.len() <= 256)
                        && let Some(saved) = self
                            .0
                            .borrow_mut()
                            .get_mut(row["handle"]["id"].as_str().unwrap_or_default())
                    {
                        saved["name"] = name.into();
                    }
                    Value::Null
                }
                ("cancel", None) => json!(false),
                ("cancelling" | "uncancel", _) => json!(0),
                ("ack" | "record" | "rename", _) => Value::Null,
                _ => return Err(invalid()),
            };
            if operation == "await" && ticker.is_some() {
                waits.note(&row["argument"], subagent, &value);
            }
            output.push(value);
        }
        if let (Some(ticker), Some(wait)) = (ticker, waits.update()) {
            ticker.show(gw, sid, activation, wait).await;
        }
        Ok(Value::Array(output))
    }
}

fn invalid() -> ApiError {
    ApiError::new(400, "invalid-request", "Invalid Council Task operation.")
}

fn missing() -> ApiError {
    ApiError::new(
        404,
        "task-not-found",
        "This Council Task does not belong to this session.",
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn only_foreground_council_waits_change_the_ticker() {
        let mut waits = Waits::default();
        let running = json!({"state":"running"});
        waits.note(&json!({"token":1,"observation":true}), true, &running);
        waits.note(&json!({"token":2,"leave":true}), true, &running);
        waits.note(&json!({"token":"3"}), true, &running);
        assert!(waits.update().is_none());

        let mut waits = Waits::default();
        waits.note(&json!({"token":1}), false, &running);
        assert!(waits.update() == Some(Some(Wait::Council)));
        let mut waits = Waits::default();
        waits.note(&json!({"token":2}), true, &running);
        waits.note(&json!({"token":3}), false, &running);
        assert!(waits.update() == Some(Some(Wait::Agents(1))));
        let mut waits = Waits::default();
        waits.note(&json!({"token":4}), true, &running);
        waits.note(&json!({"token":5}), true, &running);
        assert!(waits.update() == Some(Some(Wait::Agents(2))));
        let mut waits = Waits::default();
        waits.note(&json!({"token":6}), true, &running);
        waits.note(&json!({"token":7}), true, &json!({"state":"done"}));
        assert!(waits.update() == Some(None));
        assert_eq!(Wait::Council.phrase(), "waiting for Council messages");
        assert_eq!(Wait::Agents(1).phrase(), "waiting for a subagent");
        assert_eq!(Wait::Agents(2).phrase(), "waiting for 2 subagents");
    }

    #[test]
    fn council_task_references_require_the_bound_handle() {
        let handles = Handles(RefCell::new(BTreeMap::from([(
            "council:t1".into(),
            json!({
                "restore_key":"owned-token", "child_session_id":"owned-child"
            }),
        )])));
        let mut foreign = json!({"tasks":[{"after":[{"__vis_handle__":{
            "id":"council:t1", "token":"other-token", "child_session_id":"other-child"
        }}]}]});
        assert!(handles.resolve_specs(&mut foreign).is_err());
        let mut owned = foreign;
        owned["tasks"][0]["after"][0]["__vis_handle__"]["token"] = "owned-token".into();
        handles.resolve_specs(&mut owned).unwrap();
        assert_eq!(owned["tasks"][0]["after"][0], "owned-child");
    }
}
