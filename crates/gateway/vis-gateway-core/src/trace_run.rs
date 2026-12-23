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

use serde_json::{Value, json};

fn text(value: &Value, key: &str) -> bool {
    value
        .get(key)
        .and_then(Value::as_str)
        .is_some_and(|text| !text.trim().is_empty())
}

fn items<'a>(value: &'a Value, key: &str) -> &'a [Value] {
    value
        .get(key)
        .and_then(Value::as_array)
        .map_or(&[], Vec::as_slice)
}

/// Whether a step opens a run.
pub fn opens(step: &Value) -> bool {
    let shown = |block: &Value| block.get("type").and_then(Value::as_str) != Some("silence");
    text(step, "assistant_prose")
        || items(step, "presentation_content").iter().any(shown)
        || !items(step, "user_input").is_empty()
}

/// An error as an object. A block keeps its error as text.
fn error_object(value: Option<&Value>) -> Option<Value> {
    let value = value.filter(|value| value.is_object() || value.is_string())?;
    let message = value.as_str().filter(|text| !text.trim().is_empty());
    value
        .is_object()
        .then(|| value.clone())
        .or_else(|| Some(json!({ "message": message? })))
}

/// The error of a step that has only an error, else `None`.
pub fn isolated_error(step: &Value) -> Option<Value> {
    if opens(step) || text(step, "thinking") || !items(step, "attachments").is_empty() {
        return None;
    }
    let failed = step.get("status").and_then(Value::as_str) == Some("failed");
    let error = error_object(step.get("error"))
        .or_else(|| failed.then(|| json!({"message": "The step failed."})));
    let [block] = items(step, "blocks") else {
        return error.filter(|_| items(step, "blocks").is_empty());
    };
    let quiet = !["code", "stdout"].iter().any(|key| text(block, key))
        && block.get("activity").is_none_or(Value::is_null);
    let block_error = error_object(block.get("error")).filter(|_| quiet)?;
    error.or(Some(block_error))
}

fn signature(error: &Value) -> Value {
    let raw = error.get("data").and_then(|data| data.get("raw_data"));
    json!([error.get("type"), error.get("message"), raw])
}

/// Places steps into runs, one step after the other.
#[derive(Clone, Debug, Default)]
pub struct Runs {
    /// The last run and the signature of its error.
    last: Option<(u64, Option<Value>)>,
}

impl Runs {
    /// The run of `step` at `position`, given the steps placed before.
    pub fn peek(&self, position: u64, step: &Value) -> Value {
        self.next(position, step).0
    }

    /// Place `step` at `position` and return its run.
    pub fn place(&mut self, position: u64, step: &Value) -> Value {
        let (run, head, key) = self.next(position, step);
        self.last = Some((head, key));
        run
    }

    fn next(&self, position: u64, step: &Value) -> (Value, u64, Option<Value>) {
        if let Some(error) = isolated_error(step) {
            let key = signature(&error);
            let head = match &self.last {
                Some((head, Some(last))) if *last == key => *head,
                _ => position,
            };
            let run = json!({"head": head, "kind": "error", "error": error});
            return (run, head, Some(key));
        }
        let head = match &self.last {
            Some((head, None)) if !opens(step) => *head,
            _ => position,
        };
        (json!({"head": head, "kind": "steps"}), head, None)
    }
}

/// Give the last failed step of a failed turn the error of the turn. The store keeps
/// only the status of a failed step, so without it the step says only that it failed.
pub fn stamp_turn_error(steps: &mut [Value], turn_error: Option<&Value>) {
    let Some(error) = error_object(turn_error) else {
        return;
    };
    let Some(fields) = steps.last_mut().and_then(Value::as_object_mut) else {
        return;
    };
    let failed = fields.get("status").and_then(Value::as_str) == Some("failed");
    if failed && error_object(fields.get("error")).is_none() {
        fields.insert("error".into(), error);
    }
}

/// Write `run` into each step of one turn, in order.
pub fn assign(steps: &mut [Value]) {
    let mut runs = Runs::default();
    for (index, step) in (1..).zip(steps.iter_mut()) {
        let position = step
            .get("position")
            .and_then(Value::as_u64)
            .unwrap_or(index);
        let run = runs.place(position, step);
        if let Some(fields) = step.as_object_mut() {
            fields.insert("run".into(), run);
        }
    }
}
