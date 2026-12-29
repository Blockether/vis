//! Automations, their triggers and runs. `vis-gen` writes the types from
//! `contract/schema/automations.json`.

include!("automations_gen.rs");

use serde::{Deserialize, Serialize};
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
#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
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
