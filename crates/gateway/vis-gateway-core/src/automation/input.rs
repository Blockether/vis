//! Reads the body of a request into a definition. An error names the place of the wrong value.

use super::{invalid, schedule};
use crate::{ApiError, views::Sent};
use serde::Deserialize;
use serde_json::{Value, json};
use std::fmt::Display;
use vis_contract::{
    automations::{
        Callback, Definition, Delivery, ModelPin, RunEventType, SecretKind, Target, TargetNew,
        TargetPersistent, TargetTemporary, Trigger, TriggerCron, TriggerWebhook, WebhookFilter,
        WebhookTriggerSignature,
    },
    foreign,
    nullable::Nullable,
};

const PROMPT_BYTES: usize = 16384;

/// One value of a body and its place.
struct Part<'a> {
    value: &'a Value,
    path: String,
}

impl<'a> Part<'a> {
    const fn whole(value: &'a Value) -> Self {
        Self {
            value,
            path: String::new(),
        }
    }

    fn error(&self, message: impl Display) -> ApiError {
        let at = if self.path.is_empty() { "" } else { " at " };
        invalid(format!(
            "Automation is not valid{at}{}: {message}",
            self.path
        ))
    }

    /// The field `key`. An absent one reads as null.
    fn field(&self, key: &str) -> Self {
        Self {
            value: self.value.get(key).unwrap_or(&Value::Null),
            path: format!("{}/{key}", self.path),
        }
    }

    /// Read the field `key` when the body has it.
    fn given<T>(
        &self,
        key: &str,
        read: impl FnOnce(Self) -> Result<T, ApiError>,
    ) -> Result<Option<T>, ApiError> {
        let field = self.value.get(key).map(|_| self.field(key));
        field.map(read).transpose()
    }

    /// An object with these fields and no others.
    fn shape(&self, required: &[&str], optional: &[&str]) -> Result<(), ApiError> {
        let Some(fields) = self.value.as_object() else {
            return Err(self.error("object expected"));
        };
        if let Some(key) = required.iter().find(|key| !fields.contains_key(**key)) {
            return Err(self.error(format!("required property '{key}' not found")));
        }
        let is_known = |key: &str| required.contains(&key) || optional.contains(&key);
        match fields.keys().find(|key| !is_known(key)) {
            Some(key) => Err(self.field(key).error("property is not allowed")),
            None => Ok(()),
        }
    }

    fn text(&self, max: usize) -> Result<String, ApiError> {
        let text = self.value.as_str();
        text.filter(|text| (1..=max).contains(&text.chars().count()))
            .map(str::to_owned)
            .ok_or_else(|| self.error(format!("expected a string of 1 to {max} characters")))
    }

    fn flag(&self) -> Result<bool, ApiError> {
        let flag = self.value.as_bool();
        flag.ok_or_else(|| self.error("boolean expected"))
    }

    fn items<T>(
        &self,
        min: usize,
        max: usize,
        read: impl Fn(Self) -> Result<T, ApiError>,
    ) -> Result<Vec<T>, ApiError> {
        let items = self.value.as_array();
        let Some(items) = items.filter(|items| (min..=max).contains(&items.len())) else {
            return Err(self.error(format!("expected an array of {min} to {max} items")));
        };
        let parts = items.iter().enumerate().map(|(index, value)| Self {
            value,
            path: format!("{}/{index}", self.path),
        });
        parts.map(read).collect()
    }

    fn word<T>(&self, from_wire: fn(&str) -> Option<T>, words: &str) -> Result<T, ApiError> {
        let word = self.value.as_str().and_then(from_wire);
        word.ok_or_else(|| self.error(format!("use one of {words}")))
    }

    fn trigger(self) -> Result<Trigger, ApiError> {
        let kind = self.field("kind");
        Ok(match kind.value.as_str() {
            Some("cron") => {
                self.shape(&["kind", "expression"], &["timezone"])?;
                Trigger::Cron(TriggerCron {
                    expression: self.field("expression").text(128)?,
                    timezone: self.given("timezone", |zone| zone.text(64))?,
                })
            }
            Some("every") => {
                self.shape(&["kind", "seconds"], &[])?;
                let seconds = self.field("seconds");
                let number = seconds.value.as_u64();
                Trigger::Every {
                    seconds: number
                        .filter(|n| (60..=31_536_000).contains(n))
                        .ok_or_else(|| seconds.error("expected an integer from 60 to 31536000"))?,
                }
            }
            Some("once") => {
                self.shape(&["kind", "at"], &[])?;
                let at = self.field("at");
                Trigger::Once {
                    at: at
                        .value
                        .as_u64()
                        .ok_or_else(|| at.error("expected an epoch timestamp in milliseconds"))?,
                }
            }
            Some("webhook") => {
                self.shape(&["kind", "signature"], &["events", "filters"])?;
                Trigger::Webhook(TriggerWebhook {
                    signature: self.field("signature").word(
                        WebhookTriggerSignature::from_wire,
                        "github, standard, generic, token",
                    )?,
                    events: self.given("events", |events| {
                        events.items(0, 32, |event| event.text(128))
                    })?,
                    filters: self.given("filters", |filters| filters.items(0, 16, Self::filter))?,
                })
            }
            _ => return Err(kind.error("use one of cron, every, once, webhook")),
        })
    }

    fn filter(self) -> Result<WebhookFilter, ApiError> {
        self.shape(&["field"], &["equals", "contains", "in"])?;
        let field = self.field("field").text(256)?;
        if self
            .value
            .as_object()
            .is_none_or(|fields| fields.len() != 2)
        {
            return Err(self.error("give exactly one of equals, contains or in"));
        }
        let equals = self.given("equals", |value| {
            Ok(Some(value.value.clone()).filter(|value| !value.is_null()))
        })?;
        Ok(WebhookFilter {
            field,
            equals: equals.map_or(Nullable::Absent, Nullable::from),
            contains: self.given("contains", |text| text.text(256))?,
            r#in: self.given("in", |list| {
                list.items(1, 32, |item| Ok(item.value.clone()))
            })?,
        })
    }

    fn target(self) -> Result<Target, ApiError> {
        let mode = self.field("mode");
        let root = || self.given("root", |root| root.text(4096));
        Ok(match mode.value.as_str() {
            Some("session") => {
                self.shape(&["mode", "session_id"], &[])?;
                Target::Session {
                    session_id: self.field("session_id").text(128)?.into(),
                }
            }
            Some("new") => {
                self.shape(&["mode"], &["root", "space_id"])?;
                Target::New(TargetNew {
                    root: root()?,
                    space_id: self.given("space_id", |space| space.text(4096))?,
                })
            }
            Some("persistent") => {
                self.shape(&["mode"], &["root"])?;
                Target::Persistent(TargetPersistent { root: root()? })
            }
            Some("temporary") => {
                self.shape(&["mode"], &["root"])?;
                Target::Temporary(TargetTemporary { root: root()? })
            }
            _ => return Err(mode.error("use one of session, new, temporary, persistent")),
        })
    }

    fn model(self) -> Result<Option<ModelPin>, ApiError> {
        if self.value.is_null() {
            return Ok(None);
        }
        self.shape(&["model"], &["provider"])?;
        Ok(Some(ModelPin {
            model: self.field("model").text(256)?,
            provider: self.given("provider", |provider| provider.text(128))?,
        }))
    }

    fn delivery(self) -> Result<Delivery, ApiError> {
        self.shape(&[], &["push", "callback"])?;
        Ok(Delivery {
            push: self.given("push", |push| push.flag())?.unwrap_or(true),
            callback: self.given("callback", Self::callback)?.flatten(),
        })
    }

    fn callback(self) -> Result<Option<Callback>, ApiError> {
        if self.value.is_null() {
            return Ok(None);
        }
        self.shape(&["url"], &["events"])?;
        let url = self.field("url").text(2048)?;
        if url.chars().any(|c| c.is_whitespace() || c.is_control()) {
            return Err(invalid("Callback URL is not valid"));
        }
        let host = url
            .strip_prefix("https://")
            .or_else(|| url.strip_prefix("http://"))
            .and_then(|rest| rest.split(['/', '?', '#']).next());
        if host.is_none_or(str::is_empty) {
            return Err(invalid("Callback URL needs a host"));
        }
        let events = self.given("events", |events| {
            events.items(1, RunEventType::ALL.len(), |event| {
                event.word(
                    RunEventType::from_wire,
                    "run.completed, run.failed, run.cancelled, run.skipped, run.unknown",
                )
            })
        })?;
        Ok(Some(Callback { url, events }))
    }
}

const REQUIRED: &[&str] = &["name", "prompt", "triggers", "target"];
const OPTIONAL: &[&str] = &["enabled", "delivery", "model", "deliver_only"];

/// Read a whole definition and fill in the defaults.
pub(crate) fn definition(body: &Value, now: u64) -> Result<Definition, ApiError> {
    let body = Part::whole(body);
    body.shape(REQUIRED, OPTIONAL)?;
    let name = body.field("name").text(512)?.trim().to_owned();
    if name.is_empty() {
        return Err(body.field("name").error("name must not be blank"));
    }
    let definition = Definition {
        name,
        prompt: body.field("prompt").text(PROMPT_BYTES)?,
        enabled: body.given("enabled", |flag| flag.flag())?.unwrap_or(true),
        deliver_only: body
            .given("deliver_only", |flag| flag.flag())?
            .unwrap_or(false),
        triggers: body.field("triggers").items(1, 8, Part::trigger)?,
        target: body.field("target").target()?,
        model: body.given("model", Part::model)?.flatten(),
        delivery: body.given("delivery", Part::delivery)?.unwrap_or_default(),
    };
    check(definition, now)
}

/// The rules that a shape cannot say.
fn check(definition: Definition, now: u64) -> Result<Definition, ApiError> {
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

/// Check the names of the fields before the automation is read.
pub(crate) fn patch_shape(patch: &Value) -> Result<(), ApiError> {
    Part::whole(patch).shape(&[], &[REQUIRED, OPTIONAL].concat())
}

/// Put the fields of `patch` in the place of the stored ones, and check the whole.
pub(crate) fn patched(stored: &Definition, patch: Value, now: u64) -> Result<Definition, ApiError> {
    let mut body = json!(stored);
    if let (Value::Object(fields), Value::Object(mut patch)) = (&mut body, patch) {
        fields.append(&mut patch);
    }
    definition(&body, now)
}

pub(crate) fn secret_kind(body: &Value) -> Result<SecretKind, ApiError> {
    let kind = Part::whole(body).field("kind");
    kind.word(SecretKind::from_wire, "webhook, callback")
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

    fn body() -> Value {
        json!({
            "name": " Report ", "prompt": "Go",
            "triggers": [{"kind": "every", "seconds": 60}],
            "target": {"mode": "new"},
        })
    }

    #[test]
    fn a_wrong_body_names_the_place() {
        for (key, value, message) in [
            ("name", json!(" "), " at /name: name must not be blank"),
            ("other", json!(1), " at /other: property is not allowed"),
            ("enabled", json!(1), " at /enabled: boolean expected"),
            (
                "prompt",
                json!(""),
                " at /prompt: expected a string of 1 to 16384 characters",
            ),
            (
                "triggers",
                json!([]),
                " at /triggers: expected an array of 1 to 8 items",
            ),
            (
                "triggers",
                json!([7]),
                " at /triggers/0/kind: use one of cron, every, once, webhook",
            ),
            (
                "triggers",
                json!([{"kind": "every", "seconds": 59}]),
                " at /triggers/0/seconds: expected an integer from 60 to 31536000",
            ),
            (
                "triggers",
                json!([{"kind": "once", "at": -1}]),
                " at /triggers/0/at: expected an epoch timestamp in milliseconds",
            ),
            (
                "triggers",
                json!([{"kind": "webhook", "signature": "none"}]),
                " at /triggers/0/signature: use one of github, standard, generic, token",
            ),
            (
                "triggers",
                json!([{"kind": "webhook", "signature": "token", "filters": [{"field": "a"}]}]),
                " at /triggers/0/filters/0: give exactly one of equals, contains or in",
            ),
            (
                "target",
                json!({"mode": "session"}),
                " at /target: required property 'session_id' not found",
            ),
            (
                "delivery",
                json!({"callback": {"url": "https://a.invalid", "events": ["run.lost"]}}),
                " at /delivery/callback/events/0: use one of run.completed, run.failed, run.cancelled, run.skipped, run.unknown",
            ),
            ("model", json!([]), " at /model: object expected"),
        ] {
            let mut body = body();
            body[key] = value;
            let error = definition(&body, 0).unwrap_err();
            assert_eq!(
                error.message(),
                format!("Automation is not valid{message}"),
                "{body}"
            );
        }
        let error = definition(&json!({}), 0).unwrap_err();
        assert_eq!(
            error.message(),
            "Automation is not valid: required property 'name' not found"
        );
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
                "Callback URL needs a host",
            ),
        ] {
            let mut body = body();
            body[key] = value;
            assert_eq!(definition(&body, 0).unwrap_err().message(), message);
        }
    }

    #[test]
    fn a_patch_replaces_whole_fields_of_the_definition() {
        let mut first = body();
        first["delivery"] = json!({"push": false, "callback": {"url": "https://a.invalid/"}});
        first["model"] = json!({"model": "m"});
        let stored = definition(&first, 0).unwrap();
        assert_eq!(stored.name, "Report");
        let patch = json!({"delivery": {"callback": null}, "enabled": false});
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
        let read = definition(&body, 0).unwrap();
        assert_eq!(json!(read.triggers), body["triggers"]);
    }
}
