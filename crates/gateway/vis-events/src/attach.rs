//! Bounded state of a running turn for attach.

use crate::{Event, Frame, Kind, Payload, event::is_tick};

#[cfg(test)]
mod fixtures;
use serde_json::{Value, json};
use std::sync::Arc;
use vis_codec::wire::json_len;
use vis_contract::{
    event::{
        BlockUpdated, SessionAttached, StepText, StepTextField, StepUpdated, TurnProgress,
        TurnStarted,
    },
    ids::StepId,
    sessions::AttachTranscript,
    steps::{Step, StepBlock, StepRevision, StepStatus, TraceRun},
};

pub use crate::attach_limits::{
    ATTACH_CONTROL_BODY_BYTES, ATTACH_MAX_SESSIONS, ATTACH_MAX_WIRE_INTEGER,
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

/// An event of a running turn. A client reads the turn instead of a lost one.
pub(crate) fn is_turn_stream(payload: &Payload) -> bool {
    let kind = if let Payload::EventElided(marker) = payload {
        Kind::from_wire(&marker.event_type)
    } else {
        Some(payload.kind())
    };
    kind.is_some_and(Kind::is_turn_stream)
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
    input
        .get("idempotency_key")
        .and_then(Value::as_str)
        .is_none_or(|key| !key.is_empty() && fits(key, ATTACH_START_KEY_CHARS))
        && input.get("attachments").is_none_or(data)
}

/// The width of a character in a JSON text.
fn escaped_width(ch: char) -> usize {
    match ch {
        '"' | '\\' | '\u{8}' | '\t' | '\n' | '\u{c}' | '\r' => 2,
        ch if ch < ' ' => 6,
        ch => ch.len_utf8(),
    }
}

fn cut_prefix(text: &mut String, budget: usize) {
    let mut used = 0_usize;
    let end = text.char_indices().find_map(|(at, ch)| {
        used = used.saturating_add(escaped_width(ch));
        (used > budget).then_some(at)
    });
    if let Some(end) = end {
        text.truncate(end);
    }
}

type SeedText = fn(&mut TurnStarted) -> Option<&mut String>;
/// The long texts of a start, in the order in which `seed` cuts them.
const SEED_TEXTS: [SeedText; 4] = [
    |start| Some(&mut start.council.value_mut()?.content),
    |start| start.council.value_mut()?.title.value_mut(),
    |start| start.request.value_mut(),
    |start| start.display_request.value_mut(),
];

/// The start of a turn in at most `cap` bytes, and whether that needed a cut.
fn seed(start: &TurnStarted, cap: usize) -> (TurnStarted, bool) {
    let mut size = json_len(start);
    let mut seed = start.clone();
    if size <= cap {
        return (seed, false);
    }
    if let Some(council) = seed.council.value_mut() {
        council.entries = None;
        size = json_len(&seed);
    }
    for text in SEED_TEXTS {
        if size <= cap {
            break;
        }
        if let Some(text) = text(&mut seed) {
            let room = json_len(text).saturating_add(cap);
            cut_prefix(text, room.saturating_sub(size.saturating_add(2)));
            size = json_len(&seed);
        }
    }
    while size > cap
        && let Some(files) = &mut seed.attachments
        && let Some(file) = files.pop()
    {
        let comma = usize::from(!files.is_empty());
        size = size.saturating_sub(json_len(&file).saturating_add(comma));
    }
    if size > cap {
        seed = TurnStarted {
            created_at: start.created_at,
            started_at: start.started_at,
            idempotency_key: start.idempotency_key.clone(),
            ..TurnStarted::new(start.turn_id.clone())
        };
    }
    if json_len(&seed) > cap {
        seed.idempotency_key = None;
    }
    (seed, true)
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
    start: TurnStarted,
    is_start_truncated: bool,
    steps: Vec<StepRevision>,
    /// The open step, or the last closed one. `None` after a change that did not fit it.
    step: Option<Step>,
    /// The text of `step` that grew last and its UTF-16 length.
    grown: Option<(StepTextField, u64)>,
    progress: Option<TurnProgress>,
    max_step_bytes: usize,
}

impl LiveTurn {
    pub fn turn_id(&self) -> &str {
        self.start.turn_id.as_str()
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

    fn start(start: &TurnStarted, limits: AttachLimits) -> Self {
        let (start, is_start_truncated) = seed(start, limits.max_seed_bytes);
        Self {
            start,
            is_start_truncated,
            steps: Vec::new(),
            step: None,
            grown: None,
            progress: None,
            max_step_bytes: limits.max_step_bytes,
        }
    }

    pub fn apply(state: &mut Option<Arc<Self>>, event: &Event, limits: AttachLimits) {
        let payload = event.payload();
        if let Payload::TurnStarted(start) = payload {
            *state = Some(Arc::new(Self::start(start, limits)));
        } else if let Payload::SessionDeleted(_) = payload {
            *state = None;
        } else if let Some(held) = state
            && payload.turn_id() == Some(&held.start.turn_id)
        {
            if payload.turn_end().is_some() {
                *state = None;
            } else if payload.kind().is_turn_stream() {
                Arc::make_mut(held).follow(payload);
            }
        }
    }

    fn follow(&mut self, payload: &Payload) {
        if let Payload::StepUpdated(event) = payload {
            self.updated((**event).clone());
        } else if let Payload::BlockUpdated(event) = payload {
            self.changed(&Change::from(&**event));
        } else if let Payload::StepText(event) = payload {
            self.changed(&Change::from(event));
        } else if let Payload::TurnProgress(progress) = payload
            && !is_tick(progress)
        {
            self.progress = Some((**progress).clone());
        }
    }

    fn updated(&mut self, event: StepUpdated) {
        if let Some(previous) = event.previous {
            place(&mut self.steps, previous);
        }
        place(&mut self.steps, StepRevision::from(&event.step));
        self.step = Some(event.step);
        self.grown = None;
    }

    /// Apply a change to the step that has its base revision.
    fn changed(&mut self, change: &Change<'_>) {
        let held = self.step.as_mut().filter(|step| step.id == *change.step_id);
        if let Some(step) = held
            && !change.apply(step, &mut self.grown)
        {
            self.step = None;
        }
        let mut rows = self.steps.iter_mut();
        if let Some(row) = rows.rfind(|row| row.id == *change.step_id) {
            row.revision = change.revision;
        }
    }

    pub fn transcript(&self) -> AttachTranscript {
        let running = |step: &&Step| step.status == StepStatus::Running;
        let fits = |step: &&Step| json_len(step) <= self.max_step_bytes;
        AttachTranscript {
            is_start_truncated: self.is_start_truncated.then_some(true),
            open_step: self.step.as_ref().filter(running).filter(fits).cloned(),
            progress: self.progress.clone(),
            ..AttachTranscript::new(
                self.start.turn_id.clone(),
                self.start.clone(),
                self.steps.clone(),
            )
        }
    }
}

/// One change of the open step, from `block.updated` or `step.text`.
struct Change<'a> {
    step_id: &'a StepId,
    base_revision: u64,
    revision: u64,
    run: Option<&'a TraceRun>,
    data: ChangeData<'a>,
}

enum ChangeData<'a> {
    Block(&'a StepBlock),
    Text {
        field: StepTextField,
        offset: u64,
        tail: &'a str,
    },
}

impl<'a> From<&'a BlockUpdated> for Change<'a> {
    fn from(event: &'a BlockUpdated) -> Self {
        Self {
            step_id: &event.step_id,
            base_revision: event.base_revision,
            revision: event.revision,
            run: event.run.as_ref(),
            data: ChangeData::Block(&event.block),
        }
    }
}

impl<'a> From<&'a StepText> for Change<'a> {
    fn from(event: &'a StepText) -> Self {
        Self {
            step_id: &event.step_id,
            base_revision: event.base_revision,
            revision: event.revision,
            run: event.run.as_ref(),
            data: ChangeData::Text {
                field: event.field,
                offset: event.offset,
                tail: &event.text,
            },
        }
    }
}

impl Change<'_> {
    /// Change the step in place. False when the step has another revision, or when the text
    /// does not start in the held one: then the step stays as it is.
    fn apply(&self, step: &mut Step, grown: &mut Option<(StepTextField, u64)>) -> bool {
        if step.revision != self.base_revision {
            return false;
        }
        match self.data {
            ChangeData::Block(block) => step.put_block(block.clone()),
            ChangeData::Text {
                field,
                offset,
                tail,
            } => {
                let held = step.text(field);
                // Most texts go to the end. The search for their place reads the whole text.
                let last = (*grown == Some((field, offset))).then_some(held.len());
                let Some(at) = last.or_else(|| utf16_position(held, offset)) else {
                    return false;
                };
                let text = step.text_mut(field);
                text.truncate(at);
                text.push_str(tail);
                let end = tail.chars().map(units).fold(offset, u64::saturating_add);
                *grown = Some((field, end));
            }
        }
        step.revision = self.revision;
        if self.run.is_some() && step.run.as_ref() != self.run {
            step.run = self.run.cloned();
        }
        true
    }
}

/// The width of a character in UTF-16.
const fn units(ch: char) -> u64 {
    if ch.len_utf16() == 1 { 1 } else { 2 }
}

fn utf16_position(text: &str, offset: u64) -> Option<usize> {
    let mut before = 0_u64;
    for (byte, ch) in text.char_indices() {
        if before == offset {
            return Some(byte);
        }
        before = before.saturating_add(units(ch));
        if before > offset {
            return None;
        }
    }
    (before == offset).then_some(text.len())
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

/// The first frame of an attached session. `missed` has the number of each row.
pub fn attached_frame(
    limits: AttachLimits,
    request: &AttachRequest,
    epoch: &str,
    head: u64,
    ts: u64,
    turn: Option<AttachTranscript>,
    missed: Option<Vec<(u64, Frame)>>,
) -> SessionAttached {
    let around =
        format!("id: {head}\nevent: session.attached\ndata: ,\"type\":\"session.attached\"\n\n");
    let fits = |attached: &SessionAttached| {
        json_len(attached).saturating_add(around.len()) <= limits.max_sse_frame_bytes
    };
    let mut attached = SessionAttached {
        session_id: request.session_id.as_str().into(),
        attach_id: request.attach_id,
        epoch: epoch.to_owned(),
        seq: head,
        reset: true,
        is_live: turn.is_some(),
        server_time_ms: ts,
        missed: None,
        turn,
    };
    if let Some(mut rows) = missed {
        let after = request.resume.as_ref().map(|(after, _)| *after);
        rows.retain(|(seq, row)| {
            !is_turn_stream(row.payload())
                && after.is_some_and(|after| *seq > after && *seq <= head)
        });
        if rows.len() <= limits.max_missed_events
            && rows.iter().map(|(_, row)| json_len(row)).sum::<usize>() <= limits.max_missed_bytes
        {
            rows.sort_unstable_by_key(|(seq, _)| *seq);
            attached.missed = Some(rows.iter().map(|(_, row)| json!(row)).collect());
            attached.reset = false;
            if !fits(&attached) {
                attached.missed = None;
                attached.reset = true;
            }
        }
    }
    // A long turn has many revisions. The client reads an open step that is absent.
    if !fits(&attached)
        && let Some(turn) = &mut attached.turn
    {
        turn.open_step = None;
    }
    attached
}
