use crate::prelude::*;

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct Agent {
    pub session_id: String,
    pub parent_id: String,
    pub leader_id: String,
    pub team_id: String,
    pub task: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub role: Option<String>,
    pub status: String,
    pub iteration_budget: i64,
    pub iterations_used: i64,
    pub inherited_turns: i64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub files: Option<Value>,
    pub spawn_key: String,
    pub spawn_fingerprint: String,
    pub created_at: i64,
    pub resumed_turns: i64,
    pub resumed_at: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub title: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub result: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub outcome: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub finished_at: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub id: Option<String>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub after: Vec<String>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub runs: Vec<AgentRun>,
    pub worked_ms: i64,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub turn_ids: Vec<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub started_at: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub busy_started_at: Option<i64>,
    /// `worked_ms` plus the time of the work that runs now, read when the row was read.
    #[serde(default)]
    pub elapsed_ms: i64,
    // Keep this as metadata, not on the wire.
    #[serde(skip)]
    pub spawn_files: Option<Value>,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct AgentRun {
    pub start: Option<i64>,
    pub end: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub status: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub outcome: Option<String>,
}

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct TeamClock {
    pub worked_ms: i64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub busy_started_at: Option<i64>,
    /// `worked_ms` plus the time of the work that runs now, read when the clock was read.
    #[serde(default)]
    pub elapsed_ms: i64,
}

/// The work time at `now`: the ended work plus the work that started at `busy_started_at`.
pub fn elapsed_ms(worked_ms: i64, busy_started_at: Option<i64>, now: i64) -> i64 {
    worked_ms.saturating_add(busy_started_at.map_or(0, |from| now.saturating_sub(from).max(0)))
}

#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
pub struct AgentPatch {
    pub expected_status: Option<String>,
    pub status: Option<String>,
    pub resumed_turns: Option<i64>,
    #[serde(default, deserialize_with = "nullable", skip_serializing_if = "none")]
    pub resumed_at: Option<Option<i64>>,
    #[serde(default, deserialize_with = "nullable", skip_serializing_if = "none")]
    pub started_at: Option<Option<i64>>,
    #[serde(default, deserialize_with = "nullable", skip_serializing_if = "none")]
    pub finished_at: Option<Option<i64>>,
    #[serde(default, deserialize_with = "nullable", skip_serializing_if = "none")]
    pub result: Option<Option<String>>,
    #[serde(default, deserialize_with = "nullable", skip_serializing_if = "none")]
    pub outcome: Option<Option<String>>,
    #[serde(default, deserialize_with = "nullable", skip_serializing_if = "none")]
    pub files: Option<Option<serde_json::Map<String, Value>>>,
    pub runs: Option<Vec<AgentRun>>,
    pub turn_ids: Option<Vec<String>>,
    pub worked_ms: Option<i64>,
    pub budget_attempt: Option<BudgetAttempt>,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct BudgetAttempt {
    pub status: String,
    pub resumed_at: Option<i64>,
    pub resumed_turns: i64,
    pub started_at: Option<i64>,
    pub iterations_used: i64,
}

/// The answer to a child that wants to start its next step.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum AgentClaim {
    Granted,
    /// The leader cancelled the child.
    Cancelled,
    /// The store has no such child.
    Missing,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct AgentCreate {
    pub id: String,
    pub state_id: String,
    pub parent: String,
    pub turn: String,
    pub task: String,
    pub session_title: String,
    pub title: Option<String>,
    pub role: String,
    pub status: String,
    pub model: String,
    pub provider: String,
    pub budget: i64,
    pub inherited_turns: i64,
    pub files: Option<Value>,
    pub key: String,
    pub fingerprint: String,
    pub checkpoint: Value,
    pub created_at: i64,
    pub after: Option<Vec<i64>>,
}
