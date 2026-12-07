use crate::prelude::*;

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct TurnStats {
    pub turn_count: i64,
    pub answer_count: i64,
    pub is_latest_turn_interrupted: bool,
    pub is_latest_turn_failed: bool,
    pub latest_turn_at: Option<i64>,
}

#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
pub struct SessionUsage {
    pub turn_count: i64,
    pub iteration_count: i64,
    pub duration_ms: i64,
    pub input_tokens: i64,
    pub input_regular_tokens: i64,
    pub input_cache_write_tokens: i64,
    pub input_cache_read_tokens: i64,
    pub output_tokens: i64,
    pub output_reasoning_tokens: i64,
    pub cost_usd: f64,
    pub prompt_cache_reusable_tokens: i64,
    pub prompt_cache_reused_tokens: i64,
    pub prompt_cache_sample_count: i64,
    pub prompt_cache_estimated_sample_count: i64,
    pub prompt_cache_rebuild_count: i64,
    pub prompt_cache_expired_count: i64,
    pub tool_call_count: i64,
    pub tool_failure_count: i64,
    pub fold_count: i64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub first_turn_at: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub last_turn_at: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub provider: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub model: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub health: Option<RequestHealth>,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct RequestHealth {
    pub last_request_tokens: i64,
    pub call: i64,
    pub turn: i64,
    pub iteration: i64,
    pub measured_at: i64,
    pub stale: bool,
    #[serde(flatten)]
    pub details: BTreeMap<String, Value>,
}

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct RequestUsage {
    pub position: i64,
    pub input_tokens: i64,
}

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct PreviousRequestUsage {
    pub last_request_tokens: i64,
    pub last_request_turn_id: String,
    pub last_request_turn_position: i64,
    pub last_request_iteration: i64,
}

#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
pub struct SubagentUsage {
    pub agent_count: i64,
    pub active_count: i64,
    pub iteration_count: i64,
    pub input_tokens: i64,
    pub output_tokens: i64,
    pub cost_usd: f64,
}

#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
pub struct ExtensionUsage {
    pub session_count: i64,
    pub iteration_count: i64,
    pub input_tokens: i64,
    pub output_tokens: i64,
    pub cost_usd: f64,
}
