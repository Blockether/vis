//! The one step of the transcript: live events, attach and storage share it.
//!
//! The builder owns the step, its revision and its run (docs/TRANSCRIPT.md). Each change
//! gives the event to send and, at the points that the journal keeps, the step to store
//! before it.

use crate::{
    queue::Event,
    reducer::bounded,
    transcript::{Form, Step, Unfinished},
};
use serde_json::{Map, Value, json};
use std::sync::Arc;
use vis_codec::lock::Lock;
use vis_gateway_core::trace_run::Runs;

/// The builder of a run. The host keeps it for Activity that arrives while a tool runs.
pub type Steps = Arc<Lock<StepViews>>;

/// One change of the open step.
#[derive(Debug)]
pub struct Change {
    pub event: Event,
    /// The whole step. The journal keeps it before the event goes out. Its `waiting` has
    /// the calls that did not start, so that a gateway stop does not lose them. The store
    /// moves them to the blocks when it closes the step, and no read gives them before that.
    pub store: Option<Value>,
}

#[derive(Debug)]
pub struct StepViews {
    turn_id: String,
    /// Runs of the closed steps.
    runs: Runs,
    /// Revisions of the closed steps, by position.
    closed: Vec<Value>,
    open: Option<Open>,
}

#[derive(Debug)]
struct Open {
    position: u64,
    started_at: u64,
    step: Map<String, Value>,
    /// Blank text that starts a field; it goes out with the first other text.
    blank: Map<String, Value>,
    /// The calls of the complete reply that did not start, as blocks without a status.
    waiting: Vec<Value>,
}

/// The identity and state of a step, without its data.
pub fn revision_of(step: &Value) -> Value {
    json!({"id":step["id"],"position":step["position"],"revision":step["revision"],"status":step["status"]})
}

fn utf16(text: &str) -> usize {
    text.encode_utf16().count()
}

fn blank(text: &str) -> bool {
    text.trim().is_empty()
}

impl StepViews {
    /// `prior` has the stored steps of this turn from earlier runs, by position.
    pub fn new(turn_id: String, prior: &[Value]) -> Self {
        let mut views = Self {
            turn_id,
            runs: Runs::default(),
            closed: Vec::new(),
            open: None,
        };
        for step in prior {
            views.adopt(step);
        }
        views
    }

    /// Count a closed step that the host saved itself.
    pub fn adopt(&mut self, step: &Value) {
        self.runs
            .place(step["position"].as_u64().unwrap_or(0), step);
        self.closed.push(revision_of(step));
    }

    /// The position of the last step, open or closed.
    pub fn position(&self) -> u64 {
        self.open.as_ref().map_or_else(
            || {
                self.closed
                    .last()
                    .and_then(|step| step["position"].as_u64())
                    .unwrap_or(0)
            },
            |open| open.position,
        )
    }

    /// The revision of every step, in order.
    pub fn revisions(&self) -> Vec<Value> {
        let mut all = self.closed.clone();
        if let Some(open) = &self.open {
            all.push(revision_of(&Value::Object(open.step.clone())));
        }
        all
    }

    /// The open step, whole.
    pub fn current(&self) -> Option<Value> {
        self.open
            .as_ref()
            .map(|open| Value::Object(open.step.clone()))
    }

    pub fn is_open(&self) -> bool {
        self.open.is_some()
    }

    /// Open the step at `position`. The step before it must be closed.
    pub fn open(&mut self, position: u64, now: u64, user_input: Vec<Value>) -> Change {
        debug_assert!(self.open.is_none());
        let mut step = Map::new();
        step.insert("id".into(), json!(format!("{}:{position}", self.turn_id)));
        step.insert("position".into(), json!(position));
        step.insert("revision".into(), json!(0));
        step.insert("status".into(), json!("running"));
        step.insert("started_at".into(), json!(now));
        if !user_input.is_empty() {
            step.insert("user_input".into(), Value::Array(user_input));
        }
        step.insert("blocks".into(), json!([]));
        self.open = Some(Open {
            blank: Map::new(),
            waiting: Vec::new(),
            position,
            started_at: now,
            step,
        });
        self.bump();
        self.updated()
    }

    /// Add `delta` to `thinking` or `assistant_prose`. Blank text does not start a field.
    pub fn append(&mut self, field: &'static str, delta: &str) -> Option<Change> {
        if delta.is_empty() {
            return None;
        }
        let held = self.text(field);
        if !held.is_empty() {
            let offset = utf16(held);
            let text = format!("{held}{delta}");
            return self.set_text(field, text, offset, delta);
        }
        let open = self.open.as_mut()?;
        let start = open
            .blank
            .get(field)
            .and_then(Value::as_str)
            .unwrap_or_default();
        let text = format!("{start}{delta}");
        if blank(&text) {
            open.blank.insert(field.into(), Value::String(text));
            return None;
        }
        open.blank.shift_remove(field);
        self.set_text(field, text.clone(), 0, &text)
    }

    /// Replace the text of a field. The event has the text after the common start.
    pub fn replace(&mut self, field: &'static str, text: &str) -> Option<Change> {
        let held = self.text(field);
        if held == text || (held.is_empty() && blank(text)) {
            return None;
        }
        let common: usize = held
            .chars()
            .zip(text.chars())
            .take_while(|(a, b)| a == b)
            .map(|(a, _)| a.len_utf8())
            .sum();
        let offset = utf16(text.get(..common)?);
        let tail = text.get(common..)?;
        self.set_text(field, text.to_owned(), offset, tail)
    }

    fn text(&self, field: &str) -> &str {
        self.open
            .as_ref()
            .and_then(|open| open.step.get(field))
            .and_then(Value::as_str)
            .unwrap_or_default()
    }

    fn set_text(
        &mut self,
        field: &'static str,
        text: String,
        offset: usize,
        tail: &str,
    ) -> Option<Change> {
        self.open
            .as_mut()?
            .step
            .insert(field.into(), Value::String(text));
        let (base, revision) = self.bump();
        let payload = json!({"turn_id":self.turn_id,"step_id":self.step_id(),
            "base_revision":base,"revision":revision,"field":field,"offset":offset,"text":tail,
            "run":self.run()});
        Some(Change {
            event: Event::new("step.text", payload),
            store: None,
        })
    }

    /// Name the calls of the complete reply, by index. A call leaves this list when its
    /// block arrives. The calls that are left when the step closes never ran.
    pub fn wait(&mut self, calls: impl IntoIterator<Item = (usize, Value)>) {
        let step = self.step_id();
        if let Some(open) = self.open.as_mut() {
            open.waiting = calls
                .into_iter()
                .map(|(index, mut call)| {
                    call["id"] = json!(format!("{step}:{index}"));
                    call["index"] = json!(index);
                    call
                })
                .collect();
        }
    }

    /// Put one whole block at `index`. `is_stored` for a start or a settled block.
    pub fn block(&mut self, index: usize, fields: Value, is_stored: bool) -> Option<Change> {
        let id = format!("{}:{index}", self.step_id());
        let mut block = json!({"id":id,"index":index,"status":"running"});
        if let (Some(block), Value::Object(fields)) = (block.as_object_mut(), fields) {
            block.extend(fields.into_iter().filter(|(_, value)| !value.is_null()));
        }
        if let Some(open) = self.open.as_mut() {
            open.waiting.retain(|call| call["index"] != index);
        }
        let blocks = self.blocks()?;
        match blocks.iter_mut().find(|old| old["index"] == index) {
            Some(old) => *old = block.clone(),
            None => blocks.push(block.clone()),
        }
        let (base, revision) = self.bump();
        let payload = json!({"turn_id":self.turn_id,"step_id":self.step_id(),
            "base_revision":base,"revision":revision,"block":block,"run":self.run()});
        Some(Change {
            event: Event::new("block.updated", payload),
            store: is_stored.then(|| self.stored()).flatten(),
        })
    }

    /// New Activity of a running block. Returns `None` when that block does not run.
    pub fn activity(&mut self, position: u64, index: usize, activity: Value) -> Option<Change> {
        if self.open.as_ref()?.position != position {
            return None;
        }
        let mut block = self
            .blocks()?
            .iter()
            .find(|block| block["index"] == index && block["status"] == "running")?
            .clone();
        block["activity"] = activity;
        self.block(index, block, false)
    }

    /// Set a fact of the open step that the next change of the whole step sends.
    pub fn set(&mut self, key: &'static str, value: Option<Value>) {
        if let Some(open) = self.open.as_mut() {
            match value {
                Some(value) => {
                    open.step.insert(key.into(), value);
                }
                None => {
                    open.step.shift_remove(key);
                }
            }
        }
    }

    /// Send the open step whole, with the facts of `set`.
    pub fn send(&mut self) -> Option<Change> {
        self.open.as_ref()?;
        self.bump();
        Some(self.updated())
    }

    /// Drop the text and the blocks of a request that is sent again.
    pub fn clear(&mut self) -> Option<Change> {
        let open = self.open.as_mut()?;
        let mut held = false;
        open.blank.clear();
        open.waiting.clear();
        for key in ["thinking", "assistant_prose"] {
            if let Some(text) = open.step.get_mut(key).filter(|text| **text != "") {
                *text = json!("");
                held = true;
            }
        }
        let blocks = self.blocks()?;
        held |= !blocks.is_empty();
        blocks.clear();
        held.then(|| self.send()).flatten()
    }

    /// Close the open step as `done`, `failed`, `cancelled` or `interrupted`. A block that
    /// still runs takes the same state. A call of the complete reply that never started stays,
    /// as `interrupted` after a gateway stop, else as `cancelled`. The start of a call whose
    /// reply did not complete goes away.
    pub fn close(&mut self, status: &str, now: u64) -> Option<Change> {
        let open = self.open.as_mut()?;
        let started_at = open.started_at;
        let waiting = std::mem::take(&mut open.waiting);
        let blocks = self.blocks()?;
        blocks.retain(|block| block["status"] != "running" || block.get("started_at").is_some());
        for block in blocks
            .iter_mut()
            .filter(|block| block["status"] == "running")
        {
            block["status"] = json!(status);
            if let Some(started) = block["started_at"].as_u64() {
                block["duration_ms"] = json!(now.saturating_sub(started));
            }
        }
        let never_ran = if status == "interrupted" {
            status
        } else {
            "cancelled"
        };
        blocks.extend(waiting.into_iter().map(|mut call| {
            call["status"] = json!(never_ran);
            call
        }));
        self.set("status", Some(json!(status)));
        self.set("duration_ms", Some(json!(now.saturating_sub(started_at))));
        let change = self.send()?;
        let open = self.open.take()?;
        let step = Value::Object(open.step);
        self.runs.place(open.position, &step);
        self.closed.push(revision_of(&step));
        Some(change)
    }

    /// The open step as the journal keeps it.
    fn stored(&self) -> Option<Value> {
        let mut step = self.current()?;
        if let Some(open) = self.open.as_ref().filter(|open| !open.waiting.is_empty()) {
            step["waiting"] = json!(open.waiting);
        }
        Some(step)
    }

    fn blocks(&mut self) -> Option<&mut Vec<Value>> {
        self.open
            .as_mut()?
            .step
            .get_mut("blocks")
            .and_then(Value::as_array_mut)
    }

    fn step_id(&self) -> String {
        format!("{}:{}", self.turn_id, self.position())
    }

    fn run(&self) -> Value {
        self.open.as_ref().map_or(Value::Null, |open| {
            self.runs
                .peek(open.position, &Value::Object(open.step.clone()))
        })
    }

    /// Count one change. Gives the revision before and after it.
    fn bump(&mut self) -> (u64, u64) {
        let run = self.run();
        let Some(open) = self.open.as_mut() else {
            return (0, 0);
        };
        let base = open.step["revision"].as_u64().unwrap_or(0);
        open.step.insert("revision".into(), json!(base + 1));
        open.step.insert("run".into(), run);
        (base, base + 1)
    }

    fn updated(&self) -> Change {
        let step = self.current().unwrap_or_default();
        let mut payload = json!({"turn_id":self.turn_id,"step":step});
        if let Some(previous) = self.closed.last() {
            payload["previous"] = previous.clone();
        }
        Change {
            event: Event::new("step.updated", payload),
            store: self.stored(),
        }
    }
}

/// Set each field that has a value. A later field wins over an equal key.
pub(crate) fn put<const N: usize>(row: &mut Value, fields: [(&str, Option<Value>); N]) {
    if let Some(row) = row.as_object_mut() {
        for (key, value) in fields {
            if let Some(value) = value {
                row.insert(key.into(), value);
            }
        }
    }
}

/// The block fields of a settled tool call.
pub fn form_block(form: &Form, scope: Option<String>, model: Option<&str>) -> Value {
    let mut block =
        crate::reducer::form_payload(&form.call.id, &form.code, form.display_language.as_deref());
    form.result.display_fields(&mut block);
    let result = &form.result;
    let stdout = result.display_stdout();
    // Clients hide a silent block. An error, a stop or Activity is something to show.
    let is_silent = stdout.is_none()
        && result.error.is_none()
        && result.unfinished.is_none()
        && result.activity.is_none();
    let status = match (&result.error, result.unfinished) {
        (Some(_), _) => "failed",
        (None, None) => "done",
        (None, Some(Unfinished::Interrupted)) => "interrupted",
        (None, Some(Unfinished::NotRun)) => "cancelled",
    };
    let duration = form
        .started_at
        .map(|started| form.finished_at.saturating_sub(started));
    put(
        &mut block,
        [
            ("silent", Some(json!(is_silent))),
            ("stdout", stdout.map(|text| json!(text))),
            ("status", Some(json!(status))),
            ("error", result.error.as_deref().map(|e| json!(bounded(e)))),
            ("started_at", form.started_at.map(Value::from)),
            ("duration_ms", duration.map(Value::from)),
            ("activity", result.activity.clone()),
            ("scope", scope.map(Value::from)),
            ("llm_model", model.map(Value::from)),
        ],
    );
    block
}

/// The whole closed step of a saved `Step`: a step that the host saved without a run, and a
/// stored row from before steps had revisions. The caller sets the runs of the turn.
pub fn from_step(turn_id: &str, step: &Step) -> Value {
    let id = format!("{turn_id}:{}", step.position);
    let model = step
        .assistant
        .origin
        .as_ref()
        .map(|route| route.model.as_str());
    let blocks: Vec<_> = step
        .forms
        .iter()
        .enumerate()
        .map(|(index, form)| {
            let scope = step
                .turn_position
                .map(|turn| format!("t{turn}/i{}/f{}", step.position, index + 1));
            let mut block = form_block(form, scope, model);
            block["id"] = json!(format!("{id}:{index}"));
            block["index"] = json!(index);
            if let Value::Object(fields) = &mut block {
                fields.retain(|_, value| !value.is_null());
            }
            block
        })
        .collect();
    let mut view = json!({"id":id,"position":step.position,"revision":1,
        "status":if step.error.is_some() { "failed" } else { "done" },"blocks":blocks});
    let attachments: Vec<_> = step
        .forms
        .iter()
        .flat_map(|form| form.result.attachments.iter())
        .collect();
    let error = step.error.as_deref();
    put(
        &mut view,
        [
            ("thinking", step.thinking().map(Value::from)),
            (
                "assistant_prose",
                step.assistant_prose.as_ref().map(|prose| json!(prose)),
            ),
            (
                "presentation_content",
                step.presentation.as_ref().map(|content| json!(content)),
            ),
            ("error", error.map(|e| json!({"message":bounded(e)}))),
            ("llm_model", model.map(Value::from)),
            ("duration_ms", step.duration_ms.map(Value::from)),
            (
                "attachments",
                (!attachments.is_empty()).then(|| json!(attachments)),
            ),
        ],
    );
    view
}
