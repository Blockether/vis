//! Steps: one model call of a turn, its text, its blocks and its files. `vis-gen` writes the types from
//! `contract/schema/gateway.json`.

include!("steps_gen.rs");

use crate::{event::StepTextField, open::fitting};
use serde_json::Value;

/// One file of a session with the turn that made it: `session_artifact_row` in `gateway.json`.
#[derive(Clone, Debug, PartialEq, serde::Serialize)]
pub struct SessionArtifact {
    #[serde(flatten)]
    pub file: IterationAttachment,
    /// The number of the turn, from 1.
    pub turn: u64,
    pub turn_id: crate::ids::TurnId,
    /// Who sent the file from another session.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub origin: Option<crate::turns::AttachmentOrigin>,
}

/// The newest steps of each turn that a read takes in full.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct StepLimit {
    pub steps: usize,
    /// The JSON of these steps together. The step that passes it is left out, and each one
    /// before it.
    pub bytes: usize,
}

/// The steps of a turn that a read takes in full. Another step has only its revision.
#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub enum StepRead {
    #[default]
    All,
    Newest(StepLimit),
    /// The steps at these positions.
    At(Vec<u64>),
}

impl StepRead {
    /// Only the revisions.
    pub const NONE: Self = Self::At(Vec::new());
}

impl From<Option<StepLimit>> for StepRead {
    fn from(limit: Option<StepLimit>) -> Self {
        limit.map_or(Self::All, Self::Newest)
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

    /// The text of a field, to change it in place. It starts empty.
    pub fn text_mut(&mut self, field: StepTextField) -> &mut String {
        let text = match field {
            StepTextField::Thinking => &mut self.thinking,
            StepTextField::AssistantProse => &mut self.assistant_prose,
        };
        text.get_or_insert_default()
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

    /// Read the JSON of a stored step. Only a step of an older shape goes through `read`.
    pub fn from_json(text: &[u8]) -> serde_json::Result<Option<Self>> {
        if let Ok(step) = serde_json::from_slice(text) {
            return Ok(Some(step));
        }
        serde_json::from_slice(text).map(Self::read)
    }

    /// Read a step that an older gateway stored. A field that does not have the present shape
    /// is left out, so that one bad field never hides the step.
    #[must_use]
    pub fn read(mut value: Value) -> Option<Self> {
        if let Some(Value::Array(blocks)) = value.get_mut("blocks") {
            blocks.iter_mut().for_each(read_older_block);
        }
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

fn read_older_block(block: &mut Value) {
    if let Some(activity) = block.get_mut("activity") {
        crate::activity::read_older(activity);
    }
}

impl StepBlock {
    /// Read a block that an older gateway stored, as `Step::read`.
    #[must_use]
    pub fn read(mut value: Value) -> Option<Self> {
        read_older_block(&mut value);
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
    /// Read the JSON of a stored record. Only a record of an older shape goes through `read`.
    pub fn from_json(text: &[u8]) -> serde_json::Result<Option<Self>> {
        #[derive(Default, serde::Deserialize)]
        struct Rest {
            #[serde(default)]
            waiting: Vec<StepBlock>,
        }
        if let Ok(step) = serde_json::from_slice::<Step>(text) {
            // `close` turns each waiting call into a block.
            let rest = if step.status == StepStatus::Running {
                serde_json::from_slice(text)
            } else {
                Ok(Rest::default())
            };
            if let Ok(Rest { waiting }) = rest {
                return Ok(Some(Self { step, waiting }));
            }
        }
        serde_json::from_slice(text).map(Self::read)
    }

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
