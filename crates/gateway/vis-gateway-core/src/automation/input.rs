//! Makes a definition from the input of a person or of an extension.

use super::{invalid, schedule};
use crate::{ApiError, views::Sent};
use serde::Deserialize;
use serde_json::Value;
use vis_contract::{
    automations::{
        AutomationInput, AutomationPatch, Definition, Delivery, DeliveryInput, Target,
        TargetPersistent, TargetTemporary, Trigger,
    },
    foreign,
    nullable::Nullable,
};

const PROMPT_BYTES: usize = 16384;

/// The definition that a person sends, with the defaults of the absent fields.
pub(crate) fn definition(input: AutomationInput, now: u64) -> Result<Definition, ApiError> {
    let blank = Definition::new(input.name, input.triggers, input.prompt, input.target);
    let definition = Definition {
        enabled: input.enabled.unwrap_or(true),
        deliver_only: input.deliver_only.unwrap_or_default(),
        model: input.model.into_value(),
        delivery: input.delivery.map(delivery).unwrap_or_default(),
        ..blank
    };
    check(definition, now)
}

fn delivery(input: DeliveryInput) -> Delivery {
    Delivery {
        push: input.push.unwrap_or(true),
        callback: input.callback.into_value(),
    }
}

/// The rules that a shape cannot say.
fn check(mut definition: Definition, now: u64) -> Result<Definition, ApiError> {
    definition.name = definition.name.trim().to_owned();
    if definition.prompt.len() > PROMPT_BYTES {
        return Err(invalid(format!(
            "Prompt is larger than {PROMPT_BYTES} bytes"
        )));
    }
    let mut webhooks = 0;
    for trigger in &definition.triggers {
        match trigger {
            Trigger::Cron(cron) => {
                let next = schedule::next_fire(trigger, now, now).map_err(invalid)?;
                if next.is_none() {
                    let expression = &cron.expression;
                    return Err(invalid(format!(
                        "Cron expression never fires: {expression}"
                    )));
                }
            }
            Trigger::Webhook(_) => webhooks += 1,
            Trigger::Every { .. } | Trigger::Once { .. } => {}
        }
    }
    if webhooks > 1 {
        return Err(invalid("An automation can have only one webhook trigger"));
    }
    Ok(definition)
}

/// The definition with the fields of `patch` in the place of the stored ones.
pub(crate) fn patched(
    stored: &Definition,
    patch: AutomationPatch,
    now: u64,
) -> Result<Definition, ApiError> {
    let stored = stored.clone();
    let definition = Definition {
        name: patch.name.unwrap_or(stored.name),
        prompt: patch.prompt.unwrap_or(stored.prompt),
        triggers: patch.triggers.unwrap_or(stored.triggers),
        target: patch.target.unwrap_or(stored.target),
        enabled: patch.enabled.unwrap_or(stored.enabled),
        deliver_only: patch.deliver_only.unwrap_or(stored.deliver_only),
        delivery: patch.delivery.map_or(stored.delivery, delivery),
        model: match patch.model {
            Nullable::Absent => stored.model,
            model @ (Nullable::Null | Nullable::Value(_)) => model.into_value(),
        },
    };
    check(definition, now)
}

#[derive(Clone, Copy, Debug, Default, Deserialize)]
#[serde(rename_all = "snake_case")]
enum DeclaredSession {
    #[default]
    Temporary,
    Persistent,
}

/// An automation of an extension declaration (`extension.json` `/$defs/automation`).
#[derive(Debug, Deserialize)]
pub struct Declared {
    pub key: String,
    name: String,
    #[serde(default)]
    doc: String,
    triggers: Vec<Trigger>,
    #[serde(default)]
    session: DeclaredSession,
    #[serde(default = "yes")]
    push: bool,
    #[serde(default = "yes")]
    enabled: bool,
}

const fn yes() -> bool {
    true
}

/// The automations of a reviewed extension declaration.
#[must_use]
pub fn declared(extension: &Value) -> Vec<Declared> {
    #[derive(Default, Deserialize)]
    #[serde(default)]
    struct Extension {
        automations: Sent<Vec<Sent<Declared>>>,
    }
    let Extension { automations } = foreign::view(extension);
    let rows = automations.into_value().into_iter().flatten();
    rows.filter_map(Sent::into_value).collect()
}

/// The definition of an automation that an extension of the project `root` declares.
pub fn owned_definition(row: Declared, root: &str, now: u64) -> Result<Definition, ApiError> {
    if row.doc.is_empty() {
        return Err(invalid(
            "The automation has no text that tells what it does",
        ));
    }
    let root = Some(root.to_owned()).filter(|root| !root.is_empty());
    let target = match row.session {
        DeclaredSession::Persistent => Target::Persistent(TargetPersistent { root }),
        DeclaredSession::Temporary => Target::Temporary(TargetTemporary { root }),
    };
    let name = row.name.trim().to_owned();
    let mut definition = Definition::new(name, row.triggers, row.doc, target);
    definition.enabled = row.enabled;
    definition.delivery.push = row.push;
    check(definition, now)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{Request, rules::Shape};
    use serde_json::json;

    fn body() -> Value {
        json!({
            "name": " Report ", "prompt": "Go",
            "triggers": [{"kind": "every", "seconds": 60}],
            "target": {"mode": "new"},
        })
    }

    /// The definition of a request body, or the text of the refusal.
    fn sent(body: &Value) -> Result<Definition, String> {
        let request = Request::new("POST", "/v1/automations").with_body(body.to_string().into());
        let read = crate::testing::ready(request.checked(Shape::AutomationInput));
        read.and_then(|input| definition(input, 0))
            .map_err(|error| error.message().to_owned())
    }

    #[test]
    fn a_wrong_body_names_the_place() {
        for (key, value, message) in [
            ("name", json!(" "), "name: the string is blank"),
            ("other", json!(1), "other is not a known field"),
            ("enabled", json!(1), "enabled must be a boolean"),
            ("prompt", json!(""), "prompt: the string is blank"),
            (
                "triggers",
                json!([]),
                "triggers: the array has 0 items, the minimum is 1",
            ),
            ("triggers", json!([7]), "triggers[0] must be an object"),
            (
                "triggers",
                json!([{"kind": "every", "seconds": 59}]),
                "triggers[0].seconds: the number is less than the minimum 60",
            ),
            (
                "triggers",
                json!([{"kind": "once", "at": -1}]),
                "triggers[0].at must be a whole number of at least 0",
            ),
            (
                "triggers",
                json!([{"kind": "webhook", "signature": "none"}]),
                "triggers[0].signature must be one of `github`, `standard`, `generic`, `token`",
            ),
            (
                "triggers",
                json!([{"kind": "webhook", "signature": "token", "filters": [{"field": "a"}]}]),
                "triggers[0].filters[0]: the object has 1 fields, the minimum is 2",
            ),
            (
                "target",
                json!({"mode": "session"}),
                "target.session_id is missing",
            ),
            (
                "delivery",
                json!({"callback": {"url": "https://a.invalid", "events": ["run.lost"]}}),
                "delivery.callback.events[0] must be one of `run.completed`, `run.failed`, `run.cancelled`, `run.skipped`, `run.unknown`",
            ),
            ("model", json!([]), "model must be an object"),
        ] {
            let mut body = body();
            body[key] = value;
            assert_eq!(sent(&body).unwrap_err(), format!("{message}."), "{body}");
        }
        assert_eq!(sent(&json!({})).unwrap_err(), "name is missing.");
    }

    #[test]
    fn a_rule_that_is_no_shape_has_its_own_text() {
        let hook = json!({"kind": "webhook", "signature": "token"});
        for (key, value, message) in [
            (
                "triggers",
                json!([{"kind": "cron", "expression": "0 0 31 FEB *"}]),
                "Cron expression never fires: 0 0 31 FEB *",
            ),
            (
                "triggers",
                json!([{"kind": "cron", "expression": "@daily", "timezone": "Mars/Base"}]),
                "Time zone is not known: Mars/Base",
            ),
            (
                "triggers",
                json!([hook, hook]),
                "An automation can have only one webhook trigger",
            ),
            (
                "prompt",
                json!("ż".repeat(16000)),
                "Prompt is larger than 16384 bytes",
            ),
            (
                "delivery",
                json!({"callback": {"url": "https:///path"}}),
                "delivery.callback.url: the string is not a valid HTTP address.",
            ),
        ] {
            let mut body = body();
            body[key] = value;
            assert_eq!(sent(&body).unwrap_err(), message);
        }
    }

    #[test]
    fn a_patch_replaces_whole_fields_of_the_definition() {
        let mut first = body();
        first["delivery"] = json!({"push": false, "callback": {"url": "https://a.invalid/"}});
        first["model"] = json!({"model": "m"});
        let stored = sent(&first).unwrap();
        assert_eq!(stored.name, "Report");
        let patch = json!({"delivery": {"callback": null}, "enabled": false});
        let patch = serde_json::from_value(patch).unwrap();
        let new = patched(&stored, patch, 0).unwrap();
        assert_eq!(new.delivery, Delivery::default());
        assert!(!new.enabled);
        assert_eq!(new.model, stored.model);
        assert_eq!(new.triggers, stored.triggers);
    }

    #[test]
    fn a_filter_keeps_null_apart_from_an_absent_test() {
        let mut body = body();
        body["triggers"] = json!([{"kind": "webhook", "signature": "token", "filters": [
            {"field": "a", "equals": null}, {"field": "b", "equals": 1.50}, {"field": "c", "in": ["x"]},
        ]}]);
        let read = sent(&body).unwrap();
        assert_eq!(json!(read.triggers), body["triggers"]);
    }
}
