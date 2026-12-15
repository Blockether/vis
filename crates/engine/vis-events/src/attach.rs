//! Bounded state for the open step of a running turn.

use crate::{Event, Kind};

#[cfg(test)]
mod fixtures;
use serde_json::{Value, json};
use std::{collections::HashMap, rc::Rc};
use vis_codec::wire::canonical_json_len;

pub use crate::attach_limits::{
    ATTACH_CONTROL_BODY_BYTES, ATTACH_MATERIALIZE_MS, ATTACH_MATERIALIZE_READS,
    ATTACH_MAX_SESSIONS, ATTACH_MAX_WIRE_INTEGER,
};

#[derive(Clone, Copy, Debug)]
pub struct AttachLimits {
    pub max_step_bytes: usize,
    pub max_seed_bytes: usize,
    pub max_delta_text_bytes: usize,
    pub max_step_keys: usize,
    pub max_frame_bytes: usize,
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
            max_delta_text_bytes: ATTACH_MAX_DELTA_TEXT_BYTES,
            max_step_keys: ATTACH_MAX_STEP_KEYS,
            max_frame_bytes: ATTACH_MAX_FRAME_BYTES,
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

fn seed(frame: &Rc<Event>, cap: usize) -> Option<(Rc<Event>, usize, bool)> {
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
    Some((Rc::new(Event::from_wire(value)?), size, true))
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

#[derive(Clone, Debug, Eq, Hash, PartialEq)]
enum Key {
    Turn,
    Progress,
    Block(String, String),
    Form(u64, Option<u64>, KindKey),
    Step(u64, KindKey),
    Raw(u64),
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
struct KindKey(&'static str);

#[derive(Clone, Debug)]
struct Frame(Rc<Event>, usize);

#[derive(Clone, Debug)]
pub struct OpenStep {
    turn_id: String,
    iteration: u64,
    bytes: usize,
    seed_truncated: bool,
    truncated: bool,
    keys: HashMap<Key, Frame>,
}

impl OpenStep {
    pub fn turn_id(&self) -> &str {
        &self.turn_id
    }

    fn start(state: &mut Option<Rc<Self>>, event: &Rc<Event>, limits: AttachLimits) {
        let value = event.as_wire();
        let Some(turn) = value["turn_id"].as_str() else {
            return;
        };
        let Some((seeded, bytes, cut)) = seed(event, limits.max_seed_bytes) else {
            return;
        };
        *state = Some(Rc::new(Self {
            turn_id: turn.into(),
            iteration: value["iteration"].as_u64().unwrap_or(1),
            bytes,
            seed_truncated: cut,
            truncated: cut,
            keys: HashMap::from([(Key::Turn, Frame(seeded, bytes))]),
        }));
    }

    /// Progress timers and frames that do not stream stay out of the step.
    fn ignored(event: &Event) -> bool {
        let value = event.as_wire();
        !stream_kind(frame_kind(value))
            || (event.kind() == Some(Kind::TurnProgress)
                && ["silent_ms", "busy_ms", "deadline_in_ms"]
                    .into_iter()
                    .any(|k| value.get(k).is_some()))
    }

    /// The key of a frame in the step. A text delta has no key here: it merges.
    fn key(event: &Event, iteration: u64) -> Option<Key> {
        let value = event.as_wire();
        let block_key = |id: Option<&Value>, field: &str| {
            Key::Block(
                id.and_then(Value::as_str).unwrap_or_default().into(),
                field.into(),
            )
        };
        Some(match event.kind() {
            Some(Kind::ContentBlockDelta) => return None,
            Some(Kind::ContentBlockStarted) => block_key(value.pointer("/block/id"), ":started"),
            Some(Kind::ContentBlockCompleted) => block_key(value.get("block_id"), ":completed"),
            Some(
                kind @ (Kind::BlockPreview
                | Kind::BlockStarted
                | Kind::BlockOutput
                | Kind::BlockActivity),
            ) => Key::Form(
                iteration,
                value["form_index"].as_u64(),
                KindKey(kind.name()),
            ),
            Some(
                kind @ (Kind::IterationCompleted | Kind::IterationError | Kind::ProviderRetry),
            ) => Key::Step(iteration, KindKey(kind.name())),
            Some(Kind::TurnProgress) => Key::Progress,
            _ => Key::Raw(event.seq()),
        })
    }

    /// Keep a frame, or a size stub when the frame is over the limit.
    fn keep(&mut self, key: Key, event: &Rc<Event>, limits: AttachLimits) {
        let value = event.as_wire();
        let size = bytes(value);
        if size <= limits.max_frame_bytes {
            self.put(key, event.clone(), size, false);
            return;
        }
        let mut fields = crate::Fields::new();
        for k in ["turn_id", "view_id", "scope", "cursor"] {
            if let Some(v) = value.get(k) {
                fields.insert(k.into(), v.clone());
            }
        }
        fields.insert("reason".into(), json!("frame_size"));
        fields.insert("event_type".into(), value["type"].clone());
        let stub = Event::new(
            Kind::EventElided,
            event.sid(),
            event.seq(),
            value["ts"].as_u64().unwrap_or(0),
            fields,
        );
        let size = bytes(stub.as_wire());
        self.put(key, Rc::new(stub), size, true);
    }

    pub fn apply(state: &mut Option<Rc<Self>>, event: &Rc<Event>, limits: AttachLimits) {
        if event.kind() == Some(Kind::TurnStarted) {
            Self::start(state, event, limits);
            return;
        }
        if event.kind() == Some(Kind::SessionDeleted) {
            *state = None;
            return;
        }
        let value = event.as_wire();
        let turn = value["turn_id"].as_str();
        let Some(step) = state.as_mut().filter(|s| Some(s.turn_id.as_str()) == turn) else {
            return;
        };
        if event.kind().is_some_and(Kind::is_terminal) {
            *state = None;
            return;
        }
        if Self::ignored(event) {
            return;
        }
        let iteration = value["iteration"].as_u64().unwrap_or(step.iteration);
        if iteration < step.iteration {
            return;
        }
        let step = Rc::make_mut(step);
        if iteration > step.iteration {
            step.iteration = iteration;
            step.keys.retain(|key, _| *key == Key::Turn);
            step.bytes = step.keys.get(&Key::Turn).map_or(0, |frame| frame.1);
            step.truncated = step.seed_truncated;
        }
        if let Some(key) = Self::key(event, iteration) {
            step.keep(key, event, limits);
        } else {
            let key = Key::Block(
                value["block_id"].as_str().unwrap_or_default().into(),
                value["field"].as_str().unwrap_or_default().into(),
            );
            step.delta(key, event, limits);
        }
        step.trim(limits);
    }

    fn put(&mut self, key: Key, event: Rc<Event>, bytes: usize, cut: bool) {
        self.bytes = self.bytes.saturating_add(bytes);
        if let Some(old) = self.keys.insert(key, Frame(event, bytes)) {
            self.bytes = self.bytes.saturating_sub(old.1);
        }
        self.truncated |= cut;
    }

    fn trim(&mut self, limits: AttachLimits) {
        while self.keys.len() > limits.max_step_keys || self.bytes > limits.max_step_bytes {
            self.truncated = true;
            let Some(old) = self
                .keys
                .iter()
                .filter(|(k, _)| **k != Key::Turn && **k != Key::Progress)
                .min_by_key(|(_, f)| f.0.seq())
                .map(|(k, _)| k.clone())
            else {
                break;
            };
            if let Some(frame) = self.keys.remove(&old) {
                self.bytes = self.bytes.saturating_sub(frame.1);
            }
        }
    }

    fn delta(&mut self, key: Key, event: &Event, limits: AttachLimits) {
        let value = event.as_wire();
        let offset = value["offset"].as_u64().unwrap_or(0);
        let tail = value["text"].as_str().unwrap_or_default();
        let (base, prior) = self
            .keys
            .get(&key)
            .and_then(|old| joined_prefix(old.0.as_wire(), offset))
            .unwrap_or((offset, ""));
        // Scan only the retained suffix and reserve the maximum offset width.
        let total_units = prior
            .encode_utf16()
            .count()
            .saturating_add(tail.encode_utf16().count());
        let mut frame = value.clone();
        let Some(fields) = frame.as_object_mut() else {
            return;
        };
        let at = |units| json!(base.saturating_add(u64::try_from(units).unwrap_or(u64::MAX)));
        fields.insert("offset".into(), at(total_units));
        fields.insert("text".into(), json!(""));
        let encoded_cap = limits.max_frame_bytes.saturating_sub(bytes(&frame));
        let (utf8, units) = kept_suffix(prior, tail, limits.max_delta_text_bytes, encoded_cap);
        let cut = prior.len().saturating_add(tail.len()).saturating_sub(utf8);
        let text = if let Some(cut_in_tail) = cut.checked_sub(prior.len()) {
            let Some(suffix) = tail.get(cut_in_tail..) else {
                return;
            };
            suffix.to_owned()
        } else {
            let Some(suffix) = prior.get(cut..) else {
                return;
            };
            let mut text = String::with_capacity(utf8);
            text.push_str(suffix);
            text.push_str(tail);
            text
        };
        let Some(fields) = frame.as_object_mut() else {
            return;
        };
        fields.insert("offset".into(), at(total_units.saturating_sub(units)));
        fields.insert("text".into(), json!(text));
        let size = bytes(&frame);
        if let Some(frame) = Event::from_wire(frame) {
            self.put(key, Rc::new(frame), size, cut > 0);
        }
    }

    pub fn wire(&self) -> Value {
        let mut frames: Vec<_> = self.keys.values().map(|f| f.0.as_ref()).collect();
        frames.sort_unstable_by_key(|event| event.seq());
        json!({"turn_id":self.turn_id,"iteration":self.iteration,"is_truncated":self.truncated,
            "frames":frames.into_iter().map(Event::as_wire).collect::<Vec<_>>()})
    }
}

/// The start offset and the text prefix of a retained delta that the next delta extends.
fn joined_prefix(old: &Value, offset: u64) -> Option<(u64, &str)> {
    let start = old["offset"].as_u64().unwrap_or(0);
    let text = old["text"].as_str().unwrap_or_default();
    let end = offset
        .checked_sub(start)
        .and_then(|at| utf16_position(text, at))?;
    Some((start, text.get(..end)?))
}

/// UTF-8 bytes and UTF-16 units of the longest suffix of `prior` + `tail` in the limits.
fn kept_suffix(prior: &str, tail: &str, max_bytes: usize, encoded_cap: usize) -> (usize, usize) {
    let mut utf8 = 0_usize;
    let mut encoded = 0_usize;
    let mut units = 0_usize;
    for ch in tail.chars().rev().chain(prior.chars().rev()) {
        let next = utf8.saturating_add(ch.len_utf8());
        encoded = encoded.saturating_add(escaped_width(ch));
        if next > max_bytes || encoded > encoded_cap {
            break;
        }
        utf8 = next;
        units = units.saturating_add(ch.len_utf16());
    }
    (utf8, units)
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
            let prefix = format!("id: {head}\nevent: session.attached\ndata: \n\n");
            if bytes(&frame).saturating_add(prefix.len()) > limits.max_sse_frame_bytes
                && let Some(fields) = frame.as_object_mut()
            {
                fields.shift_remove("missed");
                fields.insert("reset".into(), json!(true));
            }
        }
    }
    frame
}
