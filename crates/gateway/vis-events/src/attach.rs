//! Bounded state of a running turn for attach.

use crate::{Event, Kind};

#[cfg(test)]
mod fixtures;
use serde::Deserialize;
use serde_json::{Value, json};
use std::sync::Arc;
use vis_codec::wire::canonical_json_len;
use vis_contract::{
    gateway::{
        BlockUpdated, Step, StepBlock, StepRevision, StepStatus, StepText, StepTextField,
        StepUpdated, TraceRun,
    },
    ids::StepId,
};

pub use crate::attach_limits::{
    ATTACH_CONTROL_BODY_BYTES, ATTACH_MATERIALIZE_MS, ATTACH_MATERIALIZE_READS,
    ATTACH_MAX_SESSIONS, ATTACH_MAX_WIRE_INTEGER,
};

#[derive(Clone, Copy, Debug)]
pub struct AttachLimits {
    pub max_step_bytes: usize,
    pub max_seed_bytes: usize,
    pub max_missed_events: usize,
    pub max_missed_bytes: usize,
    pub max_sse_frame_bytes: usize,
}

impl Default for AttachLimits {
    fn default() -> Self {
        use crate::attach_limits::*;
        Self {
            max_step_bytes: ATTACH_MAX_STEP_BYTES,
            max_seed_bytes: ATTACH_MAX_SEED_BYTES,
            max_missed_events: ATTACH_MAX_MISSED_EVENTS,
            max_missed_bytes: ATTACH_MAX_MISSED_BYTES,
            max_sse_frame_bytes: vis_codec::sse::MAX_FRAME_BYTES,
        }
    }
}

fn frame_kind(frame: &Value) -> &str {
    let key = if frame["type"] == "event.elided" {
        "event_type"
    } else {
        "type"
    };
    frame[key].as_str().unwrap_or_default()
}

fn stream_kind(kind: &str) -> bool {
    Kind::from_name(kind).is_some_and(Kind::is_turn_stream)
}

pub(crate) fn stream_frame(frame: &Value) -> bool {
    let kind = frame_kind(frame);
    stream_kind(kind) || kind.starts_with("chunk.")
}

pub(crate) fn bytes(frame: &Value) -> usize {
    canonical_json_len(frame)
}

/// The HTTP turn request must fit the scalar bounds on the emitted start.
/// The model request and its display text have no limit here.
pub fn valid_attach_start_input(input: &Value) -> bool {
    use crate::attach_limits::{
        ATTACH_DATA_KEY_CHARS, ATTACH_DATA_VALUE_CHARS, ATTACH_START_KEY_CHARS,
    };
    fn fits(text: &str, limit: usize) -> bool {
        text.len() <= limit || text.chars().take(limit.saturating_add(1)).count() <= limit
    }
    fn data(value: &Value) -> bool {
        match value {
            Value::String(text) => fits(text, ATTACH_DATA_VALUE_CHARS),
            Value::Object(map) => map
                .iter()
                .all(|(key, value)| fits(key, ATTACH_DATA_KEY_CHARS) && data(value)),
            Value::Array(values) => values.iter().all(data),
            Value::Null | Value::Bool(_) | Value::Number(_) => true,
        }
    }
    input["idempotency_key"]
        .as_str()
        .is_none_or(|key| !key.is_empty() && fits(key, ATTACH_START_KEY_CHARS))
        && data(&input["attachments"])
}

const IDENTITY: [&str; 7] = [
    "schema",
    "seq",
    "ts",
    "session_id",
    "type",
    "turn_id",
    "created_at",
];

fn keep_identity(frame: &Value, correlation: bool) -> Value {
    Value::Object(
        IDENTITY
            .into_iter()
            .chain(["started_at"])
            .chain(correlation.then_some("idempotency_key"))
            .filter_map(|key| frame.get(key).map(|value| (key.into(), value.clone())))
            .collect(),
    )
}

fn prefix_len(text: &str, budget: usize) -> usize {
    text.floor_char_boundary(budget)
}

fn escaped_width(ch: char) -> usize {
    match ch {
        '"' | '\\' | '/' | '\u{8}' | '\t' | '\n' | '\u{c}' | '\r' => 2,
        ch if ch < ' ' => 6,
        ch if ch.is_ascii() => 1,
        ch if ch.len_utf16() == 1 => 6,
        _ => 12,
    }
}

fn cut_prefix(value: &mut Value, budget: usize) {
    let Some(text) = value.as_str() else { return };
    let mut used = 0_usize;
    let end = text
        .char_indices()
        .find_map(|(i, ch)| {
            used = used.saturating_add(escaped_width(ch));
            (used > budget).then_some(i)
        })
        .unwrap_or(text.len());
    if end < text.len()
        && let Some(prefix) = text.get(..end)
    {
        *value = Value::String(prefix.into());
    }
}

fn seed(frame: &Arc<Event>, cap: usize) -> Option<(Arc<Event>, usize, bool)> {
    let size = bytes(frame.as_wire());
    if size <= cap {
        return Some((frame.clone(), size, false));
    }
    let mut value = frame.as_wire().clone();
    let size = drop_inline_media(&mut value, size);
    let size = drop_council_entries(&mut value, size, cap);
    let size = cut_texts(&mut value, size, cap);
    let size = drop_attachments(&mut value, size, cap);
    let mut size = cut_other_fields(&mut value, size, cap)?;
    if size > cap {
        value = keep_identity(frame.as_wire(), true);
        size = bytes(&value);
    }
    if size > cap {
        value = keep_identity(frame.as_wire(), false);
        size = bytes(&value);
    }
    Some((Arc::new(Event::from_wire(value)?), size, true))
}

fn drop_inline_media(value: &mut Value, size: usize) -> usize {
    let Some(items) = value.get_mut("attachments").and_then(Value::as_array_mut) else {
        return size;
    };
    for item in items.iter_mut().filter_map(Value::as_object_mut) {
        item.shift_remove("base64");
        item.shift_remove("data_url");
    }
    bytes(value)
}

fn drop_council_entries(value: &mut Value, size: usize, cap: usize) -> usize {
    if size <= cap {
        return size;
    }
    let Some(council) = value.get_mut("council").and_then(Value::as_object_mut) else {
        return size;
    };
    council.shift_remove("entries");
    bytes(value)
}

fn cut_texts(value: &mut Value, mut size: usize, cap: usize) -> usize {
    for (parent, key) in [
        (Some("council"), "content"),
        (Some("council"), "title"),
        (None, "request"),
        (None, "display_request"),
    ] {
        if size <= cap {
            break;
        }
        let parent = match parent {
            Some(parent) => value.get_mut(parent),
            None => Some(&mut *value),
        };
        let Some(text) = parent.and_then(|parent| parent.get_mut(key)) else {
            continue;
        };
        let available = bytes(text)
            .saturating_add(cap)
            .saturating_sub(size.saturating_add(2));
        cut_prefix(text, available);
        size = bytes(value);
    }
    size
}

fn drop_attachments(value: &mut Value, mut size: usize, cap: usize) -> usize {
    if size <= cap {
        return size;
    }
    let Some(items) = value.get_mut("attachments").and_then(Value::as_array_mut) else {
        return size;
    };
    while size > cap
        && let Some(item) = items.pop()
    {
        size = size.saturating_sub(bytes(&item).saturating_add(usize::from(!items.is_empty())));
    }
    size
}

fn cut_long_strings(value: &mut Value) {
    match value {
        Value::String(s) => s.truncate(prefix_len(s, 1024)),
        Value::Object(map) => map.values_mut().for_each(cut_long_strings),
        Value::Array(values) => values.iter_mut().for_each(cut_long_strings),
        Value::Null | Value::Bool(_) | Value::Number(_) => (),
    }
}

fn cut_other_fields(value: &mut Value, size: usize, cap: usize) -> Option<usize> {
    if size <= cap {
        return Some(size);
    }
    for (key, field) in value.as_object_mut()? {
        let kept = IDENTITY.contains(&key.as_str())
            || matches!(
                key.as_str(),
                "started_at" | "idempotency_key" | "council" | "attachments"
            );
        if !kept {
            cut_long_strings(field);
        }
    }
    Some(bytes(value))
}

/// The fields of an event without its envelope.
fn payload(frame: &Value) -> Value {
    let mut payload = frame.clone();
    if let Some(fields) = payload.as_object_mut() {
        for key in ["schema", "type", "seq", "session_id", "ts"] {
            fields.shift_remove(key);
        }
    }
    payload
}

/// Put the revision of one step at its position.
fn place(steps: &mut Vec<StepRevision>, row: StepRevision) {
    match steps.binary_search_by_key(&row.position, |held| held.position) {
        Ok(at) => {
            if let Some(held) = steps.get_mut(at) {
                *held = row;
            }
        }
        Err(at) => steps.insert(at, row),
    }
}

/// The running turn as `session.attached` gives it: its start, the revision of every step
/// and the open step, whole.
#[derive(Clone, Debug)]
pub struct LiveTurn {
    turn_id: String,
    start: Value,
    is_start_truncated: bool,
    steps: Vec<StepRevision>,
    /// The open step, or the last closed one. `None` after a change that did not fit it.
    step: Option<Step>,
    progress: Option<Value>,
    max_step_bytes: usize,
}

impl LiveTurn {
    pub fn turn_id(&self) -> &str {
        &self.turn_id
    }

    /// The open step of the turn, or its last closed one.
    pub fn step(&self) -> Option<&Step> {
        self.step.as_ref()
    }

    /// Add the revisions of steps that an earlier run of this turn stored.
    pub fn seed_steps(&mut self, revisions: Vec<StepRevision>) {
        for row in revisions {
            if !self.steps.iter().any(|held| held.position == row.position) {
                place(&mut self.steps, row);
            }
        }
    }

    fn start(event: &Arc<Event>, limits: AttachLimits) -> Option<Self> {
        let turn = event.as_wire()["turn_id"].as_str()?;
        let (seeded, _, is_start_truncated) = seed(event, limits.max_seed_bytes)?;
        Some(Self {
            turn_id: turn.into(),
            start: payload(seeded.as_wire()),
            is_start_truncated,
            steps: Vec::new(),
            step: None,
            progress: None,
            max_step_bytes: limits.max_step_bytes,
        })
    }

    pub fn apply(state: &mut Option<Arc<Self>>, event: &Arc<Event>, limits: AttachLimits) {
        if event.kind() == Some(Kind::TurnStarted) {
            if let Some(turn) = Self::start(event, limits) {
                *state = Some(Arc::new(turn));
            }
            return;
        }
        if event.kind() == Some(Kind::SessionDeleted) {
            *state = None;
            return;
        }
        let value = event.as_wire();
        let turn = value["turn_id"].as_str();
        let Some(held) = state.as_mut().filter(|s| Some(s.turn_id.as_str()) == turn) else {
            return;
        };
        match event.kind() {
            Some(kind) if kind.is_terminal() => *state = None,
            Some(Kind::StepUpdated) => {
                if let Ok(event) = StepUpdated::deserialize(value) {
                    Arc::make_mut(held).updated(event);
                }
            }
            Some(Kind::BlockUpdated) => {
                if let Ok(event) = BlockUpdated::deserialize(value) {
                    Arc::make_mut(held).changed(Change::from(event));
                }
            }
            Some(Kind::StepText) => {
                if let Ok(event) = StepText::deserialize(value) {
                    Arc::make_mut(held).changed(Change::from(event));
                }
            }
            Some(Kind::TurnProgress)
                if !["silent_ms", "busy_ms", "deadline_in_ms"]
                    .into_iter()
                    .any(|k| value.get(k).is_some()) =>
            {
                Arc::make_mut(held).progress = Some(payload(value));
            }
            _ => {}
        }
    }

    fn updated(&mut self, event: StepUpdated) {
        if let Some(previous) = event.previous {
            place(&mut self.steps, previous);
        }
        place(&mut self.steps, StepRevision::from(&event.step));
        self.step = Some(event.step);
    }

    /// Apply a change to the step that has its base revision.
    fn changed(&mut self, change: Change) {
        let (id, revision) = (change.step_id.clone(), change.revision);
        let held = self.step.take_if(|step| step.id == id);
        let base = change.base_revision;
        let step = held.filter(|step| step.revision == base);
        if let Some(step) = step.and_then(|step| change.apply(step)) {
            place(&mut self.steps, StepRevision::from(&step));
            self.step = Some(step);
        } else if let Some(row) = self.steps.iter_mut().find(|row| row.id == id) {
            row.revision = revision;
        }
    }

    /// The `attach_transcript` of this turn.
    pub fn wire(&self) -> Value {
        let mut wire = json!({"turn_id":self.turn_id,"start":self.start,"steps":self.steps});
        let open_step = self
            .step
            .as_ref()
            .filter(|step| step.status == StepStatus::Running)
            .map(|step| json!(step))
            .filter(|step| bytes(step) <= self.max_step_bytes);
        let optional = [
            (
                "is_start_truncated",
                self.is_start_truncated.then_some(Value::Bool(true)),
            ),
            ("open_step", open_step),
            ("progress", self.progress.clone()),
        ];
        if let Some(fields) = wire.as_object_mut() {
            fields.extend(
                optional
                    .into_iter()
                    .filter_map(|(key, value)| Some((key.to_owned(), value?))),
            );
        }
        wire
    }
}

/// One change of the open step, from `block.updated` or `step.text`.
struct Change {
    step_id: StepId,
    base_revision: u64,
    revision: u64,
    run: Option<TraceRun>,
    data: ChangeData,
}

enum ChangeData {
    Block(Box<StepBlock>),
    Text {
        field: StepTextField,
        offset: u64,
        tail: String,
    },
}

impl From<BlockUpdated> for Change {
    fn from(event: BlockUpdated) -> Self {
        Self {
            step_id: event.step_id,
            base_revision: event.base_revision,
            revision: event.revision,
            run: event.run,
            data: ChangeData::Block(Box::new(event.block)),
        }
    }
}

impl From<StepText> for Change {
    fn from(event: StepText) -> Self {
        Self {
            step_id: event.step_id,
            base_revision: event.base_revision,
            revision: event.revision,
            run: event.run,
            data: ChangeData::Text {
                field: event.field,
                offset: event.offset,
                tail: event.text,
            },
        }
    }
}

impl Change {
    /// The step with this change, or `None` when the text does not start in the held one.
    fn apply(self, mut step: Step) -> Option<Step> {
        match self.data {
            ChangeData::Block(block) => step.put_block(*block),
            ChangeData::Text {
                field,
                offset,
                tail,
            } => {
                let held = step.text(field);
                let prefix = held.get(..utf16_position(held, offset)?)?;
                step.set_text(field, format!("{prefix}{tail}"));
            }
        }
        step.revision = self.revision;
        step.run = self.run.or(step.run);
        Some(step)
    }
}

fn utf16_position(text: &str, offset: u64) -> Option<usize> {
    let mut units = 0_u64;
    for (byte, ch) in text.char_indices() {
        if units == offset {
            return Some(byte);
        }
        units = units.saturating_add(if ch.len_utf16() == 1 { 1 } else { 2 });
        if units > offset {
            return None;
        }
    }
    (units == offset).then_some(text.len())
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct AttachRequest {
    pub session_id: String,
    pub attach_id: u64,
    pub resume: Option<(u64, String)>,
}

impl AttachRequest {
    pub(crate) fn after(&self, epoch: &str, floor: u64, head: u64) -> Option<u64> {
        self.resume.as_ref().and_then(|(seq, known)| {
            (*seq >= floor && *seq <= head && known == epoch).then_some(*seq)
        })
    }
}

pub fn attached_frame(
    limits: AttachLimits,
    request: &AttachRequest,
    epoch: &str,
    head: u64,
    ts: u64,
    state: Value,
    missed: Option<Vec<Value>>,
) -> Value {
    let is_live = !state.is_null();
    let prefix = format!("id: {head}\nevent: session.attached\ndata: \n\n");
    let fits =
        |frame: &Value| bytes(frame).saturating_add(prefix.len()) <= limits.max_sse_frame_bytes;
    let mut frame = Value::Object(serde_json::Map::from_iter([
        ("type".into(), json!("session.attached")),
        ("session_id".into(), json!(request.session_id)),
        ("attach_id".into(), json!(request.attach_id)),
        ("epoch".into(), json!(epoch)),
        ("seq".into(), json!(head)),
        ("is_live".into(), json!(is_live)),
        ("reset".into(), json!(true)),
        ("turn".into(), state),
        ("server_time_ms".into(), json!(ts)),
    ]));
    if let Some(mut rows) = missed {
        rows.retain(|e| {
            !stream_frame(e)
                && request.resume.as_ref().is_some_and(|(after, _)| {
                    e["seq"].as_u64().is_some_and(|s| s > *after && s <= head)
                })
        });
        if rows.len() <= limits.max_missed_events
            && rows.iter().map(bytes).sum::<usize>() <= limits.max_missed_bytes
        {
            rows.sort_unstable_by_key(|e| e["seq"].as_u64());
            if let Some(fields) = frame.as_object_mut() {
                fields.insert("reset".into(), json!(false));
                fields.insert("missed".into(), json!(rows));
            }
            if !fits(&frame)
                && let Some(fields) = frame.as_object_mut()
            {
                fields.shift_remove("missed");
                fields.insert("reset".into(), json!(true));
            }
        }
    }
    // A long turn has many revisions. The client reads an open step that is absent.
    if !fits(&frame)
        && let Some(turn) = frame.get_mut("turn").and_then(Value::as_object_mut)
    {
        turn.shift_remove("open_step");
    }
    frame
}
