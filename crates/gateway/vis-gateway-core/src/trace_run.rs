//! Put the steps of one turn into runs.
//!
//! A run is a sequence of steps that a client shows as one digest (for example
//! `▸ 2 mutations · 1 failed`). The gateway owns this rule. Each step on the wire has
//! `run: {"head": <position of the first step of the run>, "kind": "steps" | "error"}`.
//! A run of kind `error` also has the `error` that it shows. A client puts adjacent
//! steps with the same `head` together and has no rule of its own.
//!
//! The rule (`contract/fixtures/trace-runs.json`):
//! - A step opens a run when it has a note (`assistant_prose`), a visible presentation, or
//!   a message that the human sent into the turn (`user_input`).
//! - A step that has only an error is an isolated error. It is a run of kind `error`.
//!   Adjacent isolated errors with the same type, message and raw data are one run.
//! - The step after an isolated error opens a run. Other steps join the open run.

use serde_json::Value;
use vis_contract::{
    content::Block,
    gateway::{Step, StepError, StepStatus, TraceRun, TraceRunKind},
};

fn has_text(text: Option<&String>) -> bool {
    text.is_some_and(|text| !text.trim().is_empty())
}

fn items<T>(rows: Option<&Vec<T>>) -> &[T] {
    rows.map_or(&[], Vec::as_slice)
}

/// Whether a step opens a run.
pub fn opens(step: &Step) -> bool {
    let shown = |block: &Block| !matches!(block, Block::Silence { .. });
    has_text(step.assistant_prose.as_ref())
        || items(step.presentation_content.as_ref()).iter().any(shown)
        || !items(step.user_input.as_ref()).is_empty()
}

/// The error of a step that has only an error, else `None`.
pub fn isolated_error(step: &Step) -> Option<StepError> {
    if opens(step)
        || has_text(step.thinking.as_ref())
        || !items(step.attachments.as_ref()).is_empty()
    {
        return None;
    }
    let is_failed = step.status == StepStatus::Failed;
    let error = step.error.clone();
    let error = error.or_else(|| is_failed.then(|| StepError::new("The step failed.")));
    let [block] = step.blocks.as_slice() else {
        return error.filter(|_| step.blocks.is_empty());
    };
    let is_quiet = !has_text(block.code.value())
        && !has_text(block.stdout.as_ref())
        && block.activity.is_none();
    let message = block.error.as_ref().filter(|_| is_quiet);
    let message = message.filter(|text| !text.trim().is_empty())?;
    error.or_else(|| Some(StepError::new(message)))
}

/// What two errors of one run have in common.
#[derive(Clone, Debug, PartialEq)]
struct Signature {
    kind: Option<String>,
    message: Option<String>,
    raw: Option<Value>,
}

impl Signature {
    fn of(error: &StepError) -> Self {
        let raw = error.data.as_ref().and_then(|data| data.get("raw_data"));
        Self {
            kind: error.r#type.clone(),
            message: error.message.clone(),
            raw: raw.cloned(),
        }
    }
}

/// Places steps into runs, one step after the other.
#[derive(Clone, Debug, Default)]
pub struct Runs {
    /// The head of the last run and the signature of its error.
    last: Option<(u64, Option<Signature>)>,
}

impl Runs {
    /// The run of `step`, given the steps placed before.
    pub fn peek(&self, step: &Step) -> TraceRun {
        self.next(step).0
    }

    /// Place `step` and return its run.
    pub fn place(&mut self, step: &Step) -> TraceRun {
        let (run, signature) = self.next(step);
        self.last = Some((run.head, signature));
        run
    }

    fn next(&self, step: &Step) -> (TraceRun, Option<Signature>) {
        if let Some(error) = isolated_error(step) {
            let signature = Signature::of(&error);
            let head = match &self.last {
                Some((head, Some(last))) if *last == signature => *head,
                _ => step.position,
            };
            let mut run = TraceRun::new(head, TraceRunKind::Error);
            run.error = Some(error);
            return (run, Some(signature));
        }
        let head = match &self.last {
            Some((head, None)) if !opens(step) => *head,
            _ => step.position,
        };
        (TraceRun::new(head, TraceRunKind::Steps), None)
    }
}

/// Give the last failed step of a failed turn the error of the turn. The store keeps
/// only the status of a failed step, so without it the step says only that it failed.
pub fn stamp_turn_error(steps: &mut [Step], turn_error: Option<StepError>) {
    if let Some(step) = steps.last_mut()
        && step.status == StepStatus::Failed
        && step.error.is_none()
    {
        step.error = turn_error;
    }
}

/// Write `run` into each step of one turn, in order.
pub fn assign(steps: &mut [Step]) {
    let mut runs = Runs::default();
    for step in steps {
        step.run = Some(runs.place(step));
    }
}
