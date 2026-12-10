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

use serde_json::{Map, Value, json};

/// The events that belong to one step of the running turn. Each gets `run`.
pub const STEP_EVENTS: [&str; 11] = [
    "content.block.started",
    "content.block.delta",
    "content.block.completed",
    "block.preview",
    "block.started",
    "block.activity",
    "block.output",
    "iteration.completed",
    "iteration.error",
    "turn.input",
    "turn.progress",
];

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

/// An error as an object. A saved form keeps its error as text.
fn error_object(value: Option<&Value>) -> Option<Value> {
    let value = value.filter(|value| value.is_object() || value.is_string())?;
    let message = value.as_str().filter(|text| !text.trim().is_empty());
    value
        .is_object()
        .then(|| value.clone())
        .or_else(|| Some(json!({ "message": message? })))
}

/// The error of a step that has only an error, else `None`. The store keeps only the
/// status of a failed step, not its message.
pub fn isolated_error(step: &Value) -> Option<Value> {
    if opens(step) || text(step, "thinking") || !items(step, "attachments").is_empty() {
        return None;
    }
    let failed = step.get("status").and_then(Value::as_str) == Some("error");
    let error = error_object(step.get("error"))
        .or_else(|| failed.then(|| json!({"message": "The step failed."})));
    let [form] = items(step, "forms") else {
        return error.filter(|_| items(step, "forms").is_empty());
    };
    let quiet = !["src", "source", "code", "stdout"]
        .iter()
        .any(|key| text(form, key))
        && form.get("activity").is_none_or(Value::is_null);
    let form_error = error_object(form.get("error")).filter(|_| quiet)?;
    error.or(Some(form_error))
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
    let failed = fields.get("status").and_then(Value::as_str) == Some("error");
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

/// Follows the live events of one turn and gives the run of the step that an event names.
/// It keeps a small copy of the open step in the wire shape, so the live run and the saved
/// run come from the same rule.
#[derive(Clone, Debug, Default)]
pub struct Live {
    turn: String,
    runs: Runs,
    open: Option<(u64, Value)>,
}

impl Live {
    /// Note the facts of the event `kind`, and return the run of its step. Returns `None`
    /// for an event that names no step of a turn.
    pub fn observe(&mut self, kind: &str, payload: &Value) -> Option<Value> {
        let turn = payload.get("turn_id").and_then(Value::as_str)?;
        let iteration = payload.get("iteration").and_then(Value::as_u64)?;
        if !STEP_EVENTS.contains(&kind) || iteration == 0 {
            return None;
        }
        if self.turn != turn {
            *self = Self {
                turn: turn.to_owned(),
                ..Self::default()
            };
        }
        let open = self.open.as_ref().map_or(0, |(open, _)| *open);
        if open > iteration {
            return None;
        }
        if open < iteration {
            if let Some((open, step)) = self.open.take() {
                self.runs.place(open, &step);
            }
            self.open = Some((iteration, Value::Object(Map::new())));
        }
        let (_, step) = self.open.as_mut()?;
        note(step.as_object_mut()?, kind, payload);
        Some(self.runs.peek(iteration, step))
    }
}

/// Copy the facts of one event into the open step.
fn note(step: &mut Map<String, Value>, kind: &str, payload: &Value) {
    let field = |key: &str| payload.get(key).filter(|value| !value.is_null()).cloned();
    let block = payload
        .get("block_id")
        .and_then(Value::as_str)
        .unwrap_or("");
    let (key, value) = match kind {
        "content.block.delta" if payload.get("field").and_then(Value::as_str) == Some("text") => {
            ("thinking", field("text"))
        }
        "content.block.delta" if block.contains(":assistant-prose:") => {
            ("assistant_prose", field("text"))
        }
        "content.block.started" => {
            let shown = |block: &Value| {
                let kind = block.get("type").and_then(Value::as_str);
                matches!(kind, Some("conversation" | "visual"))
            };
            let block = field("block").filter(shown);
            ("presentation_content", block.map(|block| json!([block])))
        }
        "turn.input" => ("user_input", field("messages")),
        "block.started" | "block.output" | "block.activity" => {
            ("forms", Some(note_form(step.remove("forms"), payload)))
        }
        "iteration.error" => {
            let error = field("error_data")
                .filter(Value::is_object)
                .or_else(|| field("error"));
            (
                "error",
                error.map(|error| error_object(Some(&error)).unwrap_or(error)),
            )
        }
        _ => ("", None),
    };
    if let Some(value) = value.filter(|value| !value.as_str().is_some_and(|t| t.trim().is_empty()))
    {
        step.insert(key.into(), value);
    }
    if kind == "iteration.completed" || kind == "iteration.error" {
        for key in [
            "thinking",
            "assistant_prose",
            "presentation_content",
            "attachments",
        ] {
            if let Some(value) = field(key) {
                step.insert(key.into(), value);
            }
        }
    }
}

/// Merge the fields of a block event into its form.
fn note_form(forms: Option<Value>, payload: &Value) -> Value {
    let field = |key: &str| payload.get(key).filter(|value| !value.is_null()).cloned();
    let index = payload
        .get("form_index")
        .and_then(Value::as_u64)
        .unwrap_or(0);
    let form: Map<String, Value> = ["code", "source", "stdout", "error", "activity"]
        .into_iter()
        .filter_map(|key| Some((key.to_owned(), field(key)?)))
        .collect();
    let mut forms = forms.unwrap_or_else(|| json!([]));
    if let Some(forms) = forms.as_array_mut() {
        let at = usize::try_from(index)
            .unwrap_or(usize::MAX)
            .min(forms.len());
        match forms.get_mut(at).and_then(Value::as_object_mut) {
            Some(old) => old.extend(form),
            None => forms.push(Value::Object(form)),
        }
    }
    forms
}
