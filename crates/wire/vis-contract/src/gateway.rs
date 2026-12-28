//! Sessions, turns and steps. `vis-gen` writes the types from `contract/schema/gateway.json`.

include!("gateway_gen.rs");

use crate::{
    event::{StepTextField, TurnFile},
    open::{Object, fitting},
};
use serde::{Deserialize, Deserializer, Serialize};
use serde_json::Value;

/// A file of a turn request, with its bytes. The queue keeps it until the turn starts.
#[derive(Clone, Debug, Default, Eq, PartialEq, Serialize)]
pub struct RequestFile {
    #[serde(flatten)]
    pub file: TurnFile,
    /// The bytes in base64.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub base64: Option<String>,
    /// A client does not list a queued file that is for the model alone.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub audience: Option<AttachmentAudience>,
}

/// A client writes the row. A field that does not fit counts as absent, and another key is dropped.
impl<'de> Deserialize<'de> for RequestFile {
    fn deserialize<D: Deserializer<'de>>(from: D) -> Result<Self, D::Error> {
        let mut fields = Object::deserialize(from)?;
        let base64 = match fields.remove("base64") {
            Some(Value::String(text)) => Some(text),
            _ => None,
        };
        let audience = fields.remove("audience");
        Ok(Self {
            file: fitting(fields, &[]).unwrap_or_default(),
            base64,
            audience: audience.and_then(|word| serde_json::from_value(word).ok()),
        })
    }
}

impl GoalStatus {
    /// Work can go on, now or after the user resumes the goal.
    #[must_use]
    pub const fn is_open(self) -> bool {
        matches!(
            self,
            Self::Active | Self::Paused | Self::Blocked | Self::BudgetLimited
        )
    }
}

impl From<&Step> for StepRevision {
    fn from(step: &Step) -> Self {
        Self {
            id: step.id.clone(),
            position: step.position,
            revision: step.revision,
            status: step.status,
        }
    }
}

/// A person starts a turn, unless the caller names an entry of the Council.
impl Default for RequestKind {
    fn default() -> Self {
        Self::User
    }
}

/// A model is not in memory until something loads it.
impl Default for DecisionModelResidency {
    fn default() -> Self {
        Self::Cold
    }
}

/// A queued message waits for its own turn, unless its sender asks for the next step.
impl Default for TurnDelivery {
    fn default() -> Self {
        Self::TurnEnd
    }
}

impl ModelRoute {
    /// `provider/model`, or the model alone.
    #[must_use]
    pub fn label(&self) -> Option<String> {
        let given = |text: &Option<String>| text.clone().filter(|text| !text.is_empty());
        let model = given(&self.model)?;
        Some(match given(&self.provider) {
            Some(provider) => format!("{provider}/{model}"),
            None => model,
        })
    }
}

impl StepError {
    #[must_use]
    pub fn new(message: impl Into<String>) -> Self {
        Self {
            message: Some(message.into()),
            ..Self::default()
        }
    }
}

impl Step {
    /// The text of a field, or an empty one.
    #[must_use]
    pub fn text(&self, field: StepTextField) -> &str {
        let text = match field {
            StepTextField::Thinking => &self.thinking,
            StepTextField::AssistantProse => &self.assistant_prose,
        };
        text.as_deref().unwrap_or_default()
    }

    pub fn set_text(&mut self, field: StepTextField, text: String) {
        match field {
            StepTextField::Thinking => self.thinking = Some(text),
            StepTextField::AssistantProse => self.assistant_prose = Some(text),
        }
    }

    /// Put one whole block in the place of the block with its index, or at the end.
    pub fn put_block(&mut self, block: StepBlock) {
        match self
            .blocks
            .iter_mut()
            .find(|held| held.index == block.index)
        {
            Some(held) => *held = block,
            None => self.blocks.push(block),
        }
    }

    /// Give the step and its blocks the ids of the turn `turn`.
    pub fn move_to(&mut self, turn: &str) {
        self.id = crate::ids::StepId::at(turn, self.position);
        for block in &mut self.blocks {
            block.id = crate::ids::BlockId::at(&self.id, block.index);
        }
    }

    /// Read a step that an older gateway stored. A field that does not have the present shape
    /// is left out, so that one bad field never hides the step.
    #[must_use]
    pub fn read(value: Value) -> Option<Self> {
        if let Ok(step) = <Self as serde::Deserialize>::deserialize(&value) {
            return Some(step);
        }
        let Value::Object(mut fields) = value else {
            return None;
        };
        let blocks = match fields.remove("blocks") {
            Some(Value::Array(blocks)) => blocks,
            _ => Vec::new(),
        };
        fields.insert("blocks".into(), Value::Array(Vec::new()));
        let mut step: Self = fitting(fields, &["id", "position", "revision", "status", "blocks"])?;
        step.blocks = blocks.into_iter().filter_map(StepBlock::read).collect();
        Some(step)
    }
}

impl StepBlock {
    /// Read a block that an older gateway stored, as `Step::read`.
    #[must_use]
    pub fn read(value: Value) -> Option<Self> {
        if let Ok(block) = <Self as serde::Deserialize>::deserialize(&value) {
            return Some(block);
        }
        let Value::Object(fields) = value else {
            return None;
        };
        fitting(fields, &["id", "index", "status"])
    }
}

impl StepUserInput {
    /// Read a message that an older gateway stored, as `Step::read`.
    #[must_use]
    pub fn read(value: Value) -> Option<Self> {
        let Value::Object(fields) = value else {
            return None;
        };
        fitting(fields, &["queued_turn_id", "request"])
    }
}

impl SessionGoal {
    /// Read a goal that an older gateway stored, as `Step::read`.
    #[must_use]
    pub fn read(value: Value) -> Option<Self> {
        let Value::Object(fields) = value else {
            return None;
        };
        let needed = [
            "id",
            "objective",
            "status",
            "tokens_used",
            "time_used_ms",
            "revision",
            "version",
            "created_at",
            "updated_at",
            "iterations_used",
        ];
        fitting(fields, &needed)
    }
}

/// A step as the store keeps it.
#[derive(Clone, Debug, PartialEq, serde::Serialize)]
pub struct StepRecord {
    #[serde(flatten)]
    pub step: Step,
    /// The calls of the complete reply that did not start, so that a gateway stop does not lose
    /// them. They become blocks when the step closes. No client gets them before that.
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub waiting: Vec<StepBlock>,
}

impl From<Step> for StepRecord {
    fn from(step: Step) -> Self {
        Self {
            step,
            waiting: Vec::new(),
        }
    }
}

impl StepRecord {
    /// Read a stored record, as `Step::read`.
    #[must_use]
    pub fn read(mut value: Value) -> Option<Self> {
        let waiting = value.get_mut("waiting").map(Value::take);
        let calls = match waiting {
            Some(Value::Array(calls)) => calls,
            _ => Vec::new(),
        };
        Some(Self {
            step: Step::read(value)?,
            waiting: calls
                .into_iter()
                .filter_map(|mut call| {
                    // Older rows name no state for a call that did not start.
                    call.as_object_mut()?
                        .entry("status")
                        .or_insert_with(|| StepStatus::Cancelled.wire().into());
                    StepBlock::read(call)
                })
                .collect(),
        })
    }

    /// Close the step with `status`. A block that still runs takes the same state. A call of the
    /// complete reply that never started stays, as `interrupted` after a gateway stop, else as
    /// `cancelled`. The start of a call whose reply did not complete goes away. With `now`, the
    /// step and each block that ran get their length.
    pub fn close(&mut self, status: StepStatus, now: Option<u64>) {
        let step = &mut self.step;
        let length = |started: Option<u64>| Some(now?.saturating_sub(started?));
        step.status = status;
        step.duration_ms = length(step.started_at).or(step.duration_ms);
        let is_open = |block: &StepBlock| block.status == StepStatus::Running;
        step.blocks
            .retain(|block| !is_open(block) || block.started_at.is_some());
        for block in step.blocks.iter_mut().filter(|block| is_open(block)) {
            block.status = status;
            block.duration_ms = length(block.started_at).or(block.duration_ms);
        }
        let never_ran = if status == StepStatus::Interrupted {
            status
        } else {
            StepStatus::Cancelled
        };
        step.blocks.extend(self.waiting.drain(..).map(|mut call| {
            call.status = never_ran;
            call
        }));
    }
}
