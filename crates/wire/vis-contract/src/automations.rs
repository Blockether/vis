//! Automations, their triggers and runs. `vis-gen` writes the types from
//! `contract/schema/automations.json`.

include!("automations_gen.rs");

use crate::open::or_default;
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::fmt;

impl Trigger {
    /// The kind of the runs that this trigger starts.
    #[must_use]
    pub const fn kind(&self) -> RunTriggerKind {
        match self {
            Self::Cron(_) => RunTriggerKind::Cron,
            Self::Every { .. } => RunTriggerKind::Every,
            Self::Once { .. } => RunTriggerKind::Once,
            Self::Webhook(_) => RunTriggerKind::Webhook,
        }
    }
}

/// A new session for each run.
impl Default for Target {
    fn default() -> Self {
        Self::New(TargetNew {
            root: None,
            space_id: None,
        })
    }
}

impl Target {
    /// The project of a new session.
    #[must_use]
    pub fn root(&self) -> Option<&str> {
        match self {
            Self::Session { .. } => None,
            Self::New(TargetNew { root, .. })
            | Self::Temporary(TargetTemporary { root })
            | Self::Persistent(TargetPersistent { root }) => root.as_deref(),
        }
    }
}

impl Default for Delivery {
    fn default() -> Self {
        Self {
            push: true,
            callback: None,
        }
    }
}

impl Callback {
    /// Without a list of events, the callback gets each one.
    #[must_use]
    pub fn wants(&self, event: RunEventType) -> bool {
        let events = self.events.as_deref().unwrap_or_default();
        events.is_empty() || events.contains(&event)
    }
}

impl RunStatus {
    /// The event of a run that ended. `None` for a run that waits or works.
    #[must_use]
    pub const fn event(self) -> Option<RunEventType> {
        match self {
            Self::Queued | Self::Running => None,
            Self::Completed => Some(RunEventType::RunCompleted),
            Self::Failed => Some(RunEventType::RunFailed),
            Self::Cancelled => Some(RunEventType::RunCancelled),
            Self::Skipped => Some(RunEventType::RunSkipped),
            Self::Unknown => Some(RunEventType::RunUnknown),
        }
    }
}

/// What an automation does: `automation_input` with its defaults. The store keeps it as JSON.
#[derive(Clone, Debug, Eq, PartialEq, Serialize)]
pub struct Definition {
    pub name: String,
    pub enabled: bool,
    pub triggers: Vec<Trigger>,
    pub prompt: String,
    pub target: Target,
    pub delivery: Delivery,
    pub model: Option<ModelPin>,
    pub deliver_only: bool,
}

/// The JSON of a stored definition. The name and the state have their own columns.
#[derive(Default, Deserialize)]
#[serde(default)]
struct StoredDefinition {
    #[serde(deserialize_with = "or_default")]
    triggers: Vec<Value>,
    #[serde(deserialize_with = "or_default")]
    prompt: String,
    #[serde(deserialize_with = "or_default")]
    target: Target,
    #[serde(deserialize_with = "or_default")]
    delivery: StoredDelivery,
    #[serde(deserialize_with = "or_default")]
    model: Option<ModelPin>,
    #[serde(deserialize_with = "or_default")]
    deliver_only: bool,
}

#[derive(Default, Deserialize)]
struct StoredDelivery {
    push: Option<bool>,
    callback: Option<Callback>,
}

impl Definition {
    /// Each other field has its default.
    #[must_use]
    pub fn new(name: String, triggers: Vec<Trigger>, prompt: String, target: Target) -> Self {
        Self {
            name,
            enabled: true,
            triggers,
            prompt,
            target,
            delivery: Delivery::default(),
            model: None,
            deliver_only: false,
        }
    }

    /// Read a definition that an older gateway stored. A field that does not have the present
    /// shape gets its default, so that one bad field never hides the automation.
    #[must_use]
    pub fn read(stored: Value, name: String, enabled: bool) -> Self {
        let stored: StoredDefinition = serde_json::from_value(stored).unwrap_or_default();
        let triggers = stored.triggers.into_iter();
        Self {
            enabled,
            delivery: Delivery {
                push: stored.delivery.push.unwrap_or(true),
                callback: stored.delivery.callback,
            },
            model: stored.model,
            deliver_only: stored.deliver_only,
            ..Self::new(
                name,
                triggers
                    .filter_map(|trigger| serde_json::from_value(trigger).ok())
                    .collect(),
                stored.prompt,
                stored.target,
            )
        }
    }

    #[must_use]
    pub fn webhook(&self) -> Option<&TriggerWebhook> {
        self.triggers.iter().find_map(|trigger| match trigger {
            Trigger::Webhook(webhook) => Some(webhook),
            Trigger::Cron(_) | Trigger::Every { .. } | Trigger::Once { .. } => None,
        })
    }
}

/// An automation as the store keeps it.
#[derive(Clone, Eq, PartialEq)]
pub struct AutomationRecord {
    pub id: String,
    pub definition: Definition,
    pub webhook_secret: Option<String>,
    pub callback_secret: Option<String>,
    pub created_at: u64,
    pub updated_at: u64,
    pub owner: Option<AutomationOwner>,
}

impl AutomationRecord {
    /// An automation of a person, without secrets.
    #[must_use]
    pub const fn new(id: String, definition: Definition, created_at: u64) -> Self {
        Self {
            id,
            definition,
            webhook_secret: None,
            callback_secret: None,
            created_at,
            updated_at: created_at,
            owner: None,
        }
    }
}

impl Run {
    /// A run that waits for its start.
    #[must_use]
    pub const fn queued(
        id: String,
        automation_id: String,
        automation_name: String,
        trigger: RunTriggerKind,
        created_at: u64,
    ) -> Self {
        Self {
            id,
            automation_id,
            automation_name,
            trigger,
            status: RunStatus::Queued,
            reason: None,
            scheduled_at: None,
            created_at,
            started_at: None,
            finished_at: None,
            session_id: None,
            turn_id: None,
            answer: None,
            error: None,
            is_silent: false,
        }
    }
}

/// The gateway process that claimed a run.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct RunOwner {
    pub pid: i64,
    pub started_at: Option<i64>,
}

/// A run as the store keeps it.
#[derive(Clone, Eq, PartialEq)]
pub struct RunRecord {
    pub run: Run,
    /// One automation has only one run with the same key.
    pub key: String,
    /// The prompt of this run.
    pub request: Option<String>,
    /// The store sets it when it claims the run.
    pub owner: Option<RunOwner>,
}

crate::vocab::vocabulary! {
    /// The state of a stored callback request.
    CallbackStatus {
        Pending => "pending",
        Delivered => "delivered",
        Failed => "failed",
    }
}

/// One callback request as the store keeps it.
#[derive(Clone, Eq, PartialEq)]
pub struct CallbackRecord {
    pub id: String,
    pub run_id: String,
    pub event: RunEventType,
    /// The JSON of a `RunEvent`.
    pub payload: String,
    pub status: CallbackStatus,
    pub attempts: u64,
    pub next_attempt_at: u64,
    pub last_error: Option<String>,
    pub created_at: u64,
    pub updated_at: u64,
}

/// A callback request whose time came, with the URL and the secret of now.
#[derive(Clone, Eq, PartialEq)]
pub struct DueCallback {
    pub request: CallbackRecord,
    pub url: Option<String>,
    pub secret: Option<String>,
}

/// A record has secrets and private text, so its debug text is only its id.
macro_rules! only_id {
    ($($name:ident: $($id:ident).+;)*) => {$(
        impl fmt::Debug for $name {
            fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
                f.debug_struct(stringify!($name))
                    .field("id", &self.$($id).+)
                    .finish_non_exhaustive()
            }
        }
    )*};
}

only_id! {
    AutomationRecord: id;
    RunRecord: run.id;
    CallbackRecord: id;
    DueCallback: request.id;
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn a_stored_definition_keeps_each_field_that_fits() {
        let whole = json!({
            "name": "Report", "enabled": true,
            "triggers": [
                {"kind": "cron", "expression": "@daily", "timezone": "Europe/Warsaw"},
                {"kind": "webhook", "signature": "standard", "events": [],
                    "filters": [{"field": "a.b", "equals": null}, {"field": "n", "in": [1, 2.50]}]},
            ],
            "prompt": "Report {a}",
            "target": {"mode": "temporary", "root": "/project"},
            "delivery": {"push": false, "callback": {"url": "https://a.invalid/"}},
            "model": {"model": "m"}, "deliver_only": false,
        });
        let read = |stored| Definition::read(stored, "Report".into(), true);
        assert_eq!(json!(read(whole.clone())), whole);

        let mut old = whole.clone();
        old["triggers"][0] = json!({"kind": "sunrise"});
        old["target"] = json!({"mode": "moon"});
        old["delivery"] = json!({"callback": {"url": "https://a.invalid/"}});
        old.as_object_mut().unwrap().remove("model");
        let old = read(old);
        assert_eq!(old.triggers.len(), 1);
        assert!(old.webhook().is_some());
        assert_eq!(old.target, Target::default());
        assert!(old.delivery.push && old.delivery.callback.is_some());
        assert_eq!((old.prompt.as_str(), old.model), ("Report {a}", None));

        let empty = Definition::new(
            "Report".into(),
            Vec::new(),
            String::new(),
            Target::default(),
        );
        assert_eq!(read(Value::Null), empty);
    }

    #[test]
    fn the_debug_text_of_a_record_has_no_secret() {
        let definition = Definition::new(
            "Report".into(),
            Vec::new(),
            String::new(),
            Target::default(),
        );
        let mut row = AutomationRecord::new("a1".into(), definition, 1);
        row.webhook_secret = Some("whsec_1".into());
        assert_eq!(format!("{row:?}"), "AutomationRecord { id: \"a1\", .. }");
    }
}
