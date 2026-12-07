use crate::prelude::*;

#[derive(Clone, Debug, Default, PartialEq, Deserialize, Serialize)]
pub struct Automation {
    pub id: String,
    pub name: String,
    pub enabled: bool,
    pub definition: Value,
    pub webhook_secret: Option<String>,
    pub callback_secret: Option<String>,
    pub created_at: i64,
    pub updated_at: i64,
    pub owner: Option<AutomationOwner>,
}

#[derive(Clone, Debug, PartialEq, Eq, Deserialize, Serialize)]
pub struct AutomationOwner {
    pub extension: String,
    pub key: String,
    pub root: String,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CallbackTurn {
    pub turn_id: String,
    /// A replay has no attempt ID and cannot call the extension again.
    pub attempt_id: Option<String>,
}

#[derive(Clone, Copy, Debug, Default)]
pub struct AutomationRunFilter<'a> {
    pub automation_id: Option<&'a str>,
    pub statuses: &'a [&'a str],
    pub session_id: Option<&'a str>,
    pub limit: Option<i64>,
}

#[derive(Clone, Debug, Default, PartialEq, Eq, Deserialize, Serialize)]
pub struct AutomationRun {
    pub id: String,
    pub automation_id: String,
    pub trigger_kind: String,
    pub trigger_key: String,
    pub status: String,
    pub reason: Option<String>,
    pub request: Option<String>,
    pub scheduled_at: Option<i64>,
    pub created_at: i64,
    pub started_at: Option<i64>,
    pub finished_at: Option<i64>,
    pub session_id: Option<String>,
    pub turn_id: Option<String>,
    pub answer: Option<String>,
    pub error: Option<String>,
    pub is_silent: bool,
    pub owner_pid: Option<i64>,
    pub owner_started_at: Option<i64>,
    pub automation_name: Option<String>,
}

#[derive(Clone, Debug, Default, PartialEq, Eq, Deserialize, Serialize)]
pub struct AutomationDelivery {
    pub id: String,
    pub run_id: String,
    pub event: String,
    pub payload: String,
    pub status: String,
    pub attempts: i64,
    pub next_attempt_at: i64,
    pub last_error: Option<String>,
    pub created_at: i64,
    pub updated_at: i64,
    pub callback_url: Option<String>,
    pub callback_secret: Option<String>,
}

/// A change to a run. A `None` field keeps the stored value.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct AutomationRunPatch {
    pub status: Option<String>,
    pub reason: Option<Option<String>>,
    pub request: Option<Option<String>>,
    pub scheduled_at: Option<Option<i64>>,
    pub started_at: Option<Option<i64>>,
    pub finished_at: Option<Option<i64>>,
    pub session_id: Option<Option<String>>,
    pub turn_id: Option<Option<String>>,
    pub answer: Option<Option<String>>,
    pub error: Option<Option<String>>,
    pub is_silent: Option<bool>,
    pub owner_pid: Option<Option<i64>>,
    pub owner_started_at: Option<Option<i64>>,
}

/// A change to a delivery. A `None` field keeps the stored value.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct AutomationDeliveryPatch {
    pub status: Option<String>,
    pub attempts: Option<i64>,
    pub next_attempt_at: Option<i64>,
    pub last_error: Option<Option<String>>,
    pub updated_at: Option<i64>,
}
