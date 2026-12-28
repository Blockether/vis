use crate::Kind;
use serde::Deserialize;
use serde_json::{Value, json};
use std::{
    borrow::Cow,
    collections::{HashMap, HashSet},
};
use vis_contract::{foreign, sessions::AttachTranscript, view::Placement};

const APP_ELIDE_CHARS: usize = 16_384;
const STEP_LIMIT: usize = 64;
const SUMMARY_OMITS: [&str; 4] = ["nodes", "log", "submissions", "agent_note"];

/// Session, turn and step.
type Held = (Option<String>, Option<String>, Option<String>);
type Rows = HashMap<String, Value>;

/// What the stream already gave of one step.
#[derive(Debug, Default)]
struct Sent {
    revision: u64,
    /// The Activity rows of its blocks, by block id.
    rows: HashMap<String, Rows>,
}

#[derive(Debug, Default)]
pub(crate) struct Outbound {
    steps: HashMap<Held, Sent>,
    seen_apps: HashSet<(Option<String>, String)>,
}

fn chars_above<'a>(values: impl IntoIterator<Item = &'a Value>) -> bool {
    fn used(x: &Value, left: &mut usize) -> bool {
        match x {
            Value::String(s) => {
                let size = s.encode_utf16().take(*left + 1).count();
                if size > *left {
                    return true;
                }
                *left -= size;
                false
            }
            Value::Object(m) => m.values().any(|v| used(v, left)),
            Value::Array(a) => a.iter().any(|v| used(v, left)),
            Value::Null | Value::Bool(_) | Value::Number(_) => false,
        }
    }
    let mut left = APP_ELIDE_CHARS;
    values.into_iter().any(|v| used(v, &mut left))
}

/// What the stream reads of a frame. A frame of an older gateway can have another shape.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Frame<'a> {
    #[serde(borrow, rename = "type", deserialize_with = "foreign::text")]
    name: Cow<'a, str>,
    #[serde(deserialize_with = "foreign::filled")]
    session_id: Option<String>,
    #[serde(deserialize_with = "foreign::filled")]
    turn_id: Option<String>,
    #[serde(deserialize_with = "foreign::filled")]
    step_id: Option<String>,
    #[serde(deserialize_with = "foreign::filled")]
    view_id: Option<String>,
    #[serde(deserialize_with = "foreign::count")]
    base_revision: Option<u64>,
    #[serde(deserialize_with = "foreign::count")]
    revision: Option<u64>,
    #[serde(deserialize_with = "foreign::object")]
    step: FrameStep,
    #[serde(deserialize_with = "foreign::object")]
    block: FrameBlock,
    #[serde(borrow, deserialize_with = "foreign::object")]
    view: FrameView<'a>,
    #[serde(deserialize_with = "foreign::object")]
    patch: FramePatch,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct FrameStep {
    #[serde(deserialize_with = "foreign::filled")]
    id: Option<String>,
    #[serde(deserialize_with = "foreign::count")]
    revision: Option<u64>,
    #[serde(deserialize_with = "foreign::rows")]
    blocks: Vec<FrameBlock>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct FrameBlock {
    #[serde(deserialize_with = "foreign::filled")]
    id: Option<String>,
    #[serde(deserialize_with = "foreign::object")]
    activity: FrameActivity,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct FrameActivity {
    #[serde(deserialize_with = "foreign::list")]
    rows: Option<Vec<Value>>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct FrameView<'a> {
    #[serde(borrow, deserialize_with = "foreign::text")]
    placement: Cow<'a, str>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct FramePatch {
    #[serde(deserialize_with = "foreign::count")]
    seq: Option<u64>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Row<'a> {
    #[serde(borrow, deserialize_with = "foreign::text")]
    id: Cow<'a, str>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Closed<'a> {
    #[serde(borrow, rename = "type", deserialize_with = "foreign::text")]
    name: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "foreign::text")]
    kind: Cow<'a, str>,
}

impl Outbound {
    pub(crate) fn forget_session(&mut self, sid: &str) {
        self.steps
            .retain(|(session, _, _), _| session.as_deref() != Some(sid));
        self.seen_apps
            .retain(|(session, _)| session.as_deref() != Some(sid));
    }

    pub(crate) fn prime_session(&mut self, sid: &str, turn: &AttachTranscript) {
        if let Some(step) = &turn.open_step {
            let turn = turn.turn_id.as_str().to_owned();
            self.whole_step(Some(sid.into()), Some(turn), foreign::view(json!(step)));
        }
    }

    pub fn reset_forms(&mut self) {
        self.steps.clear();
    }

    /// A whole step replaces what the client held of it.
    fn whole_step(&mut self, sid: Option<String>, turn: Option<String>, step: FrameStep) {
        let blocks = step.blocks.into_iter();
        let sent = Sent {
            revision: step.revision.unwrap_or(0),
            rows: blocks
                .filter_map(|block| Some((block.id?, stream_rows(block.activity)?)))
                .collect(),
        };
        self.hold((sid, turn, step.id), sent);
    }

    fn hold(&mut self, key: Held, sent: Sent) {
        if self.steps.len() >= STEP_LIMIT {
            self.steps.clear();
        }
        self.steps.insert(key, sent);
    }

    /// The state of the step `key`, moved from revision `base` to `revision`. The held rows
    /// stay only when the event continues from what was sent.
    fn advance(&mut self, key: &Held, base: Option<u64>, revision: Option<u64>) -> Sent {
        let mut sent = self.steps.remove(key).unwrap_or_default();
        if Some(sent.revision) != base {
            sent.rows.clear();
        }
        sent.revision = revision.unwrap_or(0);
        sent
    }

    pub fn transform(
        &mut self,
        mut event: Value,
        summary: bool,
        elide_patches: bool,
        is_app: impl Fn(Option<&str>, &str) -> bool,
    ) -> Value {
        let frame: Frame<'_> = foreign::view(&event);
        let Some(kind) = Kind::from_wire(&frame.name) else {
            return event;
        };
        let (sid, view_id) = (frame.session_id, frame.view_id);
        match kind {
            Kind::ViewOpen if frame.view.placement == Placement::Attachment.wire() => {
                if let Some(id) = view_id {
                    self.seen_apps.insert((sid, id));
                }
                if summary {
                    summarize(&mut event);
                }
            }
            Kind::ViewClose => {
                strip_live_close_picture(&mut event);
                if let Some(id) = view_id {
                    self.seen_apps.remove(&(sid, id));
                }
            }
            Kind::ViewPatch if elide_patches && chars_above(event.pointer("/patch/ops")) => {
                let seq = frame.patch.seq;
                if let Some(id) = view_id
                    && (is_app(sid.as_deref(), &id) || self.seen_apps.contains(&(sid, id)))
                    && let Some(fields) = event.as_object_mut()
                {
                    fields.shift_remove("patch");
                    fields.insert("is_elided".into(), json!(true));
                    fields.insert("last_seq".into(), json!(seq));
                    crate::event::hash_map_order(fields);
                }
            }
            Kind::BlockUpdated => {
                let key = (sid, frame.turn_id, frame.step_id);
                let mut sent = self.advance(&key, frame.base_revision, frame.revision);
                sent.block(frame.block, &mut event);
                self.hold(key, sent);
            }
            Kind::StepText => {
                let key = (sid, frame.turn_id, frame.step_id);
                let sent = self.advance(&key, frame.base_revision, frame.revision);
                self.hold(key, sent);
            }
            Kind::StepUpdated => self.whole_step(sid, frame.turn_id, frame.step),
            kind if kind.is_terminal() => {
                self.steps
                    .retain(|(session, turn, _), _| *session != sid || *turn != frame.turn_id);
            }
            _ => (),
        }
        event
    }
}

impl Sent {
    /// Send only the changed Activity rows when the client has the others.
    fn block(&mut self, block: FrameBlock, event: &mut Value) {
        let Some(id) = block.id else {
            return;
        };
        let previous = self.rows.remove(&id);
        if let Some(rows) = stream_rows(block.activity) {
            if let Some(previous) = previous {
                keep_changed(event, &previous);
            }
            self.rows.insert(id, rows);
        }
    }
}

/// Leave out the long parts of an app. The client reads them when it shows the app.
fn summarize(event: &mut Value) {
    let Some(view) = event.get_mut("view").and_then(Value::as_object_mut) else {
        return;
    };
    if chars_above(SUMMARY_OMITS.iter().filter_map(|key| view.get(*key))) {
        for key in SUMMARY_OMITS {
            view.shift_remove(key);
        }
        view.insert("is_summary".into(), json!(true));
    }
}

fn row_id(row: &Value) -> Cow<'_, str> {
    foreign::view::<Row<'_>>(row).id
}

/// Keep the Activity rows that differ from `previous`, and give the ids of all rows in order.
fn keep_changed(event: &mut Value, previous: &Rows) {
    let rows = event.pointer_mut("/block/activity/rows");
    let Some(rows) = rows.and_then(Value::as_array_mut) else {
        return;
    };
    let ids: Vec<_> = rows.iter().map(|row| row_id(row).into_owned()).collect();
    rows.retain(|row| previous.get(&*row_id(row)) != Some(row));
    if let Some(fields) = event.as_object_mut() {
        fields.insert("row_ids".into(), json!(ids));
        crate::event::hash_map_order(fields);
    }
}

/// The rows by id. `None` when a row has no id of its own.
fn stream_rows(activity: FrameActivity) -> Option<Rows> {
    let rows = activity.rows?;
    let mut map = HashMap::with_capacity(rows.len());
    for row in rows {
        let id = row_id(&row).into_owned();
        if id.is_empty() || map.insert(id, row).is_some() {
            return None;
        }
    }
    Some(map)
}

// SSE clients rebuild the live view from its preceding frames.
pub(crate) fn strip_live_close_picture(event: &mut Value) {
    let closed: Closed<'_> = foreign::view(&*event);
    if closed.name == Kind::ViewClose.wire()
        && closed.kind == "live"
        && let Some(result) = event.get_mut("result").and_then(Value::as_object_mut)
    {
        result.shift_remove("view");
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn update(sid: &str, base: u64, activity: &Value) -> Value {
        json!({"type":"block.updated","session_id":sid,"turn_id":"turn","step_id":"turn:1",
            "base_revision":base,"revision":base + 1,
            "block":{"id":"turn:1:0","index":0,"status":"running","activity":activity}})
    }

    #[test]
    fn forgetting_one_session_keeps_only_the_sibling_activity_baseline() {
        let mut outbound = Outbound::default();
        let activity = vis_testkit::load_fixture("activity");
        for sid in ["A", "B"] {
            outbound.transform(update(sid, 1, &activity), false, false, |_, _| false);
        }
        assert_eq!(outbound.steps.len(), 2);
        outbound.forget_session("A");
        assert_eq!(outbound.steps.len(), 1);
        assert_eq!(
            outbound.steps.keys().next().unwrap().0.as_deref(),
            Some("B")
        );
        let mut changed = activity;
        changed["rows"][1]["summary"] = json!("Working");
        let sibling = outbound.transform(update("B", 2, &changed), false, false, |_, _| false);
        assert_eq!(
            sibling["block"]["activity"]["rows"],
            json!([changed["rows"][1]])
        );
        assert_eq!(
            sibling["row_ids"].as_array().map(Vec::len),
            changed["rows"].as_array().map(Vec::len)
        );
    }

    #[test]
    fn a_missed_change_sends_every_row() {
        let mut outbound = Outbound::default();
        let activity = vis_testkit::load_fixture("activity");
        outbound.transform(update("A", 1, &activity), false, false, |_, _| false);
        let after = outbound.transform(update("A", 5, &activity), false, false, |_, _| false);
        assert_eq!(after["block"]["activity"], activity);
        assert!(after.get("row_ids").is_none());
    }

    #[test]
    fn a_client_that_joins_the_rows_holds_every_whole_activity() {
        let row = |id: &str, state: &str| json!({"id":id,"state":state});
        let mut outbound = Outbound::default();
        let mut held: Vec<Value> = Vec::new();
        for (base, (rows, sent)) in (1..).zip([
            (vec![row("a", "running"), row("b", "running")], None),
            // One row changed and one is new.
            (
                vec![row("a", "done"), row("b", "running"), row("c", "running")],
                Some(2),
            ),
            (
                vec![row("a", "done"), row("b", "running"), row("c", "running")],
                Some(0),
            ),
            // A row went away and the order changed.
            (vec![row("c", "done"), row("a", "done")], Some(1)),
            // Rows without their own id go out whole, and so do the next ones.
            (vec![row("x", "running"), row("x", "running")], None),
            (vec![row("x", "running"), row("y", "running")], None),
            (vec![row("x", "done"), row("y", "running")], Some(1)),
        ]) {
            let event = update("A", base, &json!({"rows":rows}));
            let frame = outbound.transform(event, false, false, |_, _| false);
            let given = frame["block"]["activity"]["rows"].as_array().unwrap();
            if let Some(ids) = frame["row_ids"].as_array() {
                assert_eq!(Some(given.len()), sent);
                let find = |id: &Value| given.iter().chain(&held).find(|row| row["id"] == *id);
                held = ids.iter().map(|id| find(id).unwrap().clone()).collect();
            } else {
                assert_eq!(sent, None);
                held.clone_from(given);
            }
            assert_eq!(held, rows);
        }
    }
}
