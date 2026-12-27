use crate::prelude::*;
use vis_contract::{
    content::Block,
    gateway::{RequestKind, StepError, TurnCouncil},
};

#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum TurnStatus {
    Running,
    #[default]
    #[serde(alias = "success")]
    Done,
    Error,
    #[serde(alias = "cancelled")]
    Interrupted,
}

impl TurnStatus {
    pub fn as_str(self) -> &'static str {
        match self {
            Self::Running => "running",
            Self::Done => "done",
            Self::Error => "error",
            Self::Interrupted => "interrupted",
        }
    }
}

impl std::str::FromStr for TurnStatus {
    type Err = Error;

    fn from_str(text: &str) -> Result<Self> {
        match text {
            "running" => Ok(Self::Running),
            "done" => Ok(Self::Done),
            "error" => Ok(Self::Error),
            "interrupted" => Ok(Self::Interrupted),
            _ => Err(Error::Invalid("Unknown turn status.")),
        }
    }
}

/// What a run did, when the status of its turn does not say it.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum PriorOutcome {
    /// The answer is complete and the session waits for the user.
    Complete,
    /// A person, or the leader of a subagent, stopped the turn.
    Cancelled,
}

impl PriorOutcome {
    pub fn as_str(self) -> &'static str {
        match self {
            Self::Complete => "complete",
            Self::Cancelled => "cancelled",
        }
    }
}

impl std::str::FromStr for PriorOutcome {
    type Err = Error;

    fn from_str(text: &str) -> Result<Self> {
        match text {
            "complete" => Ok(Self::Complete),
            "cancelled" => Ok(Self::Cancelled),
            _ => Err(Error::Invalid("Unknown outcome of a run.")),
        }
    }
}

#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
pub struct NewTurn {
    /// Set from trusted admission, never from a serialized client turn.
    #[serde(skip)]
    pub author_person_id: Option<String>,
    pub id: Option<String>,
    pub session_id: String,
    pub user_request: Option<String>,
    /// The request with each paste folded, when it differs from `user_request`.
    #[serde(default)]
    pub display_request: Option<String>,
    pub status: Option<TurnStatus>,
    #[serde(default)]
    pub request_kind: RequestKind,
    pub council_entry_id: Option<i64>,
    #[serde(default)]
    pub council_later_entry_ids: Vec<i64>,
    #[serde(default)]
    pub attachments: Vec<NewAttachment>,
}

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct Tokens {
    pub input: Option<i64>,
    pub input_regular: Option<i64>,
    pub cache_created: Option<i64>,
    pub cached: Option<i64>,
    pub output: Option<i64>,
    pub reasoning: Option<i64>,
}

impl Tokens {
    pub fn regular(&self) -> i64 {
        self.input_regular.unwrap_or_else(|| {
            self.input
                .unwrap_or_default()
                .saturating_sub(self.cache_created.unwrap_or_default())
                .saturating_sub(self.cached.unwrap_or_default())
                .max(0)
        })
    }
}

#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
pub struct TurnCost {
    pub total_cost: Option<f64>,
    pub provider: Option<String>,
    /// Vis account UUID; None is the primary account of `provider`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub account: Option<String>,
    pub model: Option<String>,
}

#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
pub struct FinishTurn {
    pub status: Option<TurnStatus>,
    pub iteration_count: Option<i64>,
    pub duration_ms: Option<i64>,
    pub tokens: Option<Tokens>,
    pub cost: Option<TurnCost>,
    pub content: Option<Vec<Block>>,
    pub error: Option<StepError>,
    pub prior_outcome: Option<PriorOutcome>,
}

#[derive(Clone, Debug, PartialEq)]
pub struct FoldFacts {
    pub revision: u64,
    pub intents: Value,
}

impl Default for FoldFacts {
    fn default() -> Self {
        Self {
            revision: 0,
            intents: Value::Array(Vec::new()),
        }
    }
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct PressureFacts {
    pub measurement: Option<Value>,
    pub stale: bool,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct TurnMeta {
    pub id: String,
    pub position: i64,
    pub status: TurnStatus,
    pub created_at: i64,
    pub request_kind: RequestKind,
}

/// What a session list shows of the turns of one session. `TurnStats` differs: it counts all
/// branches, and its time is the time of the last reply.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub struct TurnSummary {
    pub turn_count: i64,
    /// The turns of a person that do not run.
    pub answer_count: i64,
    /// The status of the last turn of a person.
    pub last_status: Option<TurnStatus>,
    /// The time when the newest turn was created.
    pub newest_turn_at: Option<i64>,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct Turn {
    #[serde(flatten)]
    pub meta: TurnMeta,
    #[serde(rename = "type")]
    pub kind: String,
    pub session_state_id: SessionStateId,
    pub user_request: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub display_request: Option<String>,
    pub iteration_count: i64,
    pub duration_ms: i64,
    pub input_tokens: i64,
    pub input_regular_tokens: i64,
    pub input_cache_write_tokens: i64,
    pub input_cache_read_tokens: i64,
    pub output_tokens: i64,
    pub output_reasoning_tokens: i64,
    pub total_cost: f64,
    #[serde(deserialize_with = "vis_contract::content::stored")]
    pub content: Vec<Block>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub error: Option<StepError>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub council: Option<TurnCouncil>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub provider: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub model: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub prior_outcome: Option<PriorOutcome>,
}

impl Turn {
    /// True when a person, or the leader of a subagent, stopped the turn. An interrupted
    /// turn that is not cancelled ended with its gateway.
    pub fn is_cancelled(&self) -> bool {
        self.meta.status == TurnStatus::Interrupted
            && self.prior_outcome == Some(PriorOutcome::Cancelled)
    }
}

/// The ID of the text that Vis writes when a goal ends the turn.
pub fn goal_note_id(turn: &str) -> String {
    format!("{turn}:goal")
}

/// The Markdown that a model wrote as its whole answer. `None` when the answer has other
/// blocks, or when Vis wrote it.
pub fn final_answer<'a>(turn: &str, content: &'a [Block]) -> Option<&'a str> {
    let [Block::Prose { id, markdown }] = content else {
        return None;
    };
    let is_model = !id.is_empty() && *id != goal_note_id(turn);
    (is_model && !markdown.trim().is_empty()).then_some(markdown)
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct TurnState {
    pub state_id: TurnStateId,
    pub version: i64,
    pub forked_from_session_turn_state_id: Option<TurnStateId>,
    pub status: TurnStatus,
    pub prior_outcome: Option<PriorOutcome>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub provider: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub model: Option<String>,
    pub created_at: i64,
    pub iteration_count: i64,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct TurnId {
    pub id: String,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct TurnWindow {
    pub total: i64,
    pub offset: i64,
    pub turns: Vec<TurnId>,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct TurnHistory {
    #[serde(skip)]
    pub request_kind: RequestKind,
    /// The Council entry that started the turn, and the session that wrote it.
    #[serde(skip)]
    pub council: Option<(i64, String)>,
    /// Vis ran the request itself, as `/cd`.
    #[serde(skip)]
    pub is_local_command: bool,
    pub turn_pos: usize,
    pub session_turn_id: String,
    pub created_at: i64,
    pub user_request: Option<String>,
    pub status: TurnStatus,
    pub iteration_count: i64,
    /// Absent for a turn without an answer.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub content: Option<Vec<Block>>,
}

impl TurnHistory {
    /// The model does not see a local command. It sees each goal command: in older turns
    /// these also ended a goal.
    pub fn is_hidden_from_model(&self) -> bool {
        let command = self.user_request.as_deref().unwrap_or_default();
        self.is_local_command && command.split_whitespace().next() != Some("/goal")
    }
}

/// The route of a session's newest turn that started after the last model choice.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct TurnRoute {
    pub provider: String,
    /// Vis account UUID; None is the primary account of `provider`.
    pub account: Option<String>,
    pub model: String,
}

/// The latest turn's context scope and served model, without a transcript count.
#[derive(Debug)]
pub struct ContextTail {
    pub position: i64,
    pub iteration: i64,
    pub provider: Option<String>,
    pub model: Option<String>,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct LatestChildTurn {
    pub total: i64,
    pub turn: Option<ChildTurn>,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct ChildTurn {
    pub id: String,
    pub created_at: i64,
    pub status: TurnStatus,
    #[serde(deserialize_with = "vis_contract::content::stored")]
    pub content: Vec<Block>,
    pub duration_ms: i64,
    pub provider: Option<String>,
    pub model: Option<String>,
}
