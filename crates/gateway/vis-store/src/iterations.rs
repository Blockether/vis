use crate::prelude::*;

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct ModelRoute {
    pub provider: Option<String>,
    pub model: Option<String>,
}

#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
pub struct Routing {
    pub selected: Option<ModelRoute>,
    pub actual: Option<ModelRoute>,
    #[serde(default)]
    pub fallback: bool,
}

#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
pub struct NewIteration {
    pub id: Option<String>,
    pub turn_id: String,
    pub code: String,
    #[serde(default)]
    pub forms: Vec<Value>,
    pub thinking: Option<String>,
    pub assistant_prose: Option<String>,
    pub answer: Option<Value>,
    pub error: Option<Value>,
    pub duration_ms: Option<i64>,
    pub llm_full_duration_ms: Option<i64>,
    pub tokens: Option<Tokens>,
    pub cost_usd: Option<f64>,
    pub llm_routing: Option<Routing>,
    /// Vis account UUID of the actual route; None is the primary account.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub llm_account: Option<String>,
    pub user_input: Option<Value>,
    pub council_publications: Option<Value>,
    pub request_health: Option<Value>,
    pub prompt_cache_reusable_tokens: Option<i64>,
    pub prompt_cache_continuity: Option<String>,
    #[serde(default)]
    pub returned_empty_code: bool,
    #[serde(default)]
    pub attachments: Vec<NewAttachment>,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct Iteration {
    pub id: String,
    #[serde(rename = "type")]
    pub kind: String,
    pub position: i64,
    pub status: TurnStatus,
    pub created_at: i64,
    pub code: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub forms: Option<Vec<Value>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub thinking: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub assistant_prose: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub duration_ms: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub llm_full_duration_ms: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub finished_at: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub user_input: Option<Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub council_publications: Option<Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub request_health: Option<Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub provider: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub model: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub llm_selected_provider: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub llm_selected_model: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub llm_actual_provider: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub llm_actual_model: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub llm_routing: Option<Routing>,
    pub is_llm_fallback: bool,
    pub is_returned_empty_code: bool,
    pub input_tokens: i64,
    pub input_regular_tokens: i64,
    pub input_cache_write_tokens: i64,
    pub input_cache_read_tokens: i64,
    pub output_tokens: i64,
    pub output_reasoning_tokens: i64,
    pub cost_usd: f64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub prompt_cache_reusable_tokens: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub prompt_cache_continuity: Option<String>,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct IterationUsage {
    pub id: String,
    pub position: i64,
    pub status: TurnStatus,
    pub input_tokens: i64,
    pub input_cache_write_tokens: i64,
    pub input_cache_read_tokens: i64,
    pub output_tokens: i64,
    pub output_reasoning_tokens: i64,
    pub cost_usd: f64,
    /// Cache warms priced beside this step.
    pub cache_warm_cost_usd: f64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub llm_routing: Option<Routing>,
}

/// One step as `read_session` shows it: its forms, no answer or trace.
#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct HistoryStep {
    pub id: String,
    pub position: i64,
    pub status: TurnStatus,
    pub duration_ms: Option<i64>,
    pub provider: Option<String>,
    pub model: Option<String>,
    pub forms: Vec<serde_json::Value>,
}

/// Blocks of a turn's latest attempt, counted without reading them.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct BlockCounts {
    pub blocks: i64,
    pub failed: i64,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct IterationMeta {
    pub id: String,
    pub position: i64,
    pub status: TurnStatus,
    pub created_at: i64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub provider: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub model: Option<String>,
    pub is_local_command_candidate: bool,
    pub replay_revision: String,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct TurnTrace {
    pub iterations: Vec<Iteration>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub prefix_revision: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub trace_revision: Option<String>,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct TranscriptRow {
    #[serde(flatten)]
    pub turn: Turn,
    pub iterations: Vec<Iteration>,
}

#[derive(Clone, Copy, Debug, Deserialize, Serialize)]
pub struct IterationReadOptions {
    pub request_health: bool,
}

impl Default for IterationReadOptions {
    fn default() -> Self {
        Self {
            request_health: true,
        }
    }
}

/// The fields a later model request can replay. Trace and usage readers use `Iteration`.
#[derive(Debug)]
pub struct ReplayIteration {
    pub position: i64,
    pub forms: Vec<Value>,
    pub assistant_prose: Option<String>,
}
