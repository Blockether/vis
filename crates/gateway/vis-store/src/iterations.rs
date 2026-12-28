use crate::prelude::*;
pub use vis_contract::turns::ModelRoute;
use vis_contract::{
    calls::StoredCall,
    content::Block,
    council::CouncilPublication,
    steps::{Step, StepError, StepRevision, StepUserInput},
    usage::StoredHealth,
};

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
    pub forms: Vec<StoredCall>,
    pub thinking: Option<String>,
    pub assistant_prose: Option<String>,
    pub answer: Option<Vec<Block>>,
    pub error: Option<StepError>,
    pub duration_ms: Option<i64>,
    pub llm_full_duration_ms: Option<i64>,
    pub tokens: Option<Tokens>,
    pub cost_usd: Option<f64>,
    pub llm_routing: Option<Routing>,
    /// Vis account UUID of the actual route; None is the primary account.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub llm_account: Option<String>,
    pub user_input: Option<Vec<StepUserInput>>,
    /// The Council entries that this step published.
    #[serde(default)]
    pub council_publications: Vec<CouncilPublication>,
    pub request_health: Option<StoredHealth>,
    pub prompt_cache_reusable_tokens: Option<i64>,
    pub prompt_cache_continuity: Option<String>,
    #[serde(default)]
    pub returned_empty_code: bool,
    /// The position of the transcript step that this model call made.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub step_position: Option<i64>,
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
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub forms: Vec<StoredCall>,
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
    pub user_input: Option<Vec<StepUserInput>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub request_health: Option<StoredHealth>,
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
    pub finished_at: Option<i64>,
    pub llm_full_duration_ms: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub llm_routing: Option<Routing>,
}

/// The measured numbers of a turn's latest attempt.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct TurnMeasures {
    /// The input of all model calls.
    pub input_tokens: u64,
    /// The time of the model calls whose time is known, and their output.
    pub model_ms: u64,
    pub model_output_tokens: u64,
    /// The input and the request health of the last model call with a measured input.
    pub last: Option<(u64, StoredHealth)>,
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

/// One stored transcript step of the latest attempt of a turn.
#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct StoredStep {
    /// The model call of this step, once it is saved.
    pub iteration_id: Option<String>,
    pub revision: StepRevision,
    /// The step as the gateway sends it. An earlier step of a limited read has none.
    pub step: Option<Step>,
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
#[derive(Debug, Default)]
pub struct ReplayIteration {
    /// The step that a scope such as `t1/i2` names.
    pub position: i64,
    /// The stored tool calls. A call that did not end has `unfinished`: `interrupted` when
    /// it ran, `not_run` when it never started.
    pub forms: Vec<StoredCall>,
    pub assistant_prose: Option<String>,
    /// The messages that the user sent into the turn and this step received.
    pub user_input: Vec<StepUserInput>,
    /// The turn stopped before the model call was saved. The data is from the step view.
    pub is_unfinished: bool,
}
