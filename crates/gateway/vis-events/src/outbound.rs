use crate::{Frame, Payload};
use serde_json::{Value, json};
use std::{
    collections::{HashMap, HashSet},
    sync::Arc,
};
use vis_contract::{
    activity::{Projection, Row},
    event::{BlockUpdated, ViewClosed, ViewClosedLive, ViewOpened, ViewPatched},
    ids::{BlockId, StepId, TurnId},
    sessions::AttachTranscript,
    steps::Step,
    view::LiveView,
};

const APP_ELIDE_CHARS: usize = 16_384;
const STEP_LIMIT: usize = 64;

/// A session, when the event names one.
type Sid = Option<Arc<str>>;
type Held = (Sid, TurnId, StepId);
type Rows = HashMap<String, Row>;

/// What the stream already gave of one step.
#[derive(Debug, Default)]
struct Sent {
    revision: u64,
    /// The Activity rows of its blocks, by block id.
    rows: HashMap<BlockId, Rows>,
}

#[derive(Debug, Default)]
pub(crate) struct Outbound {
    steps: HashMap<Held, Sent>,
    seen_apps: HashSet<(Sid, String)>,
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

/// The body of an app is long. The client reads it when it shows the app.
fn is_long(view: &LiveView) -> bool {
    let rest = json!([view.log, view.submissions, view.agent_note]);
    chars_above(view.nodes.iter().chain([&rest]))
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
            self.whole_step(Some(sid.into()), turn.turn_id.clone(), step);
        }
    }

    pub fn reset_forms(&mut self) {
        self.steps.clear();
    }

    /// A whole step replaces what the client held of it.
    fn whole_step(&mut self, sid: Sid, turn: TurnId, step: &Step) {
        let rows = step.blocks.iter().filter_map(|block| {
            let rows = stream_rows(block.activity.as_ref()?)?;
            Some((block.id.clone(), rows))
        });
        let sent = Sent {
            revision: step.revision,
            rows: rows.collect(),
        };
        self.hold((sid, turn, step.id.clone()), sent);
    }

    fn hold(&mut self, key: Held, sent: Sent) {
        if self.steps.len() >= STEP_LIMIT {
            self.steps.clear();
        }
        self.steps.insert(key, sent);
    }

    /// The state of the step `key`, moved from revision `base` to `revision`. The held rows
    /// stay only when the event continues from what was sent.
    fn advance(&mut self, key: &Held, base: u64, revision: u64) -> Sent {
        let mut sent = self.steps.remove(key).unwrap_or_default();
        if sent.revision != base {
            sent.rows.clear();
        }
        sent.revision = revision;
        sent
    }

    /// The frame as this client gets it.
    pub fn transform(
        &mut self,
        mut frame: Frame,
        summary: bool,
        elide_patches: bool,
        is_app: impl Fn(Option<&str>, &str) -> bool,
    ) -> Frame {
        let sid = frame.sid().cloned();
        match frame.payload() {
            Payload::ViewOpen(opened) => {
                let has_long_app = self.open_app(sid, opened);
                if summary && has_long_app {
                    frame.summarize();
                }
            }
            Payload::ViewClose(closed) => {
                let (ViewClosed::Input { view_id, .. }
                | ViewClosed::Live(ViewClosedLive { view_id, .. })) = &**closed;
                self.seen_apps.remove(&(sid, view_id.clone()));
                strip_live_close_picture(&mut frame);
            }
            Payload::ViewPatch(event) if elide_patches => {
                let is_known = is_app(sid.as_deref(), &event.view_id)
                    || self.seen_apps.contains(&(sid, event.view_id.clone()));
                if is_known && let Some(short) = elided(event) {
                    *frame.payload_mut() = Payload::ViewPatch(short);
                }
            }
            Payload::BlockUpdated(event) => {
                let key = (sid, event.turn_id.clone(), event.step_id.clone());
                let mut sent = self.advance(&key, event.base_revision, event.revision);
                if let Some(short) = sent.block(event) {
                    *frame.payload_mut() = Payload::BlockUpdated(short.into());
                }
                self.hold(key, sent);
            }
            Payload::StepText(event) => {
                let key = (sid, event.turn_id.clone(), event.step_id.clone());
                let sent = self.advance(&key, event.base_revision, event.revision);
                self.hold(key, sent);
            }
            Payload::StepUpdated(event) => {
                self.whole_step(sid, event.turn_id.clone(), &event.step);
            }
            payload => {
                if let Some(end) = payload.turn_end() {
                    self.steps
                        .retain(|(session, turn, _), _| *session != sid || *turn != end.turn_id);
                }
            }
        }
        frame
    }

    /// Remember an app that opens. True when its view is long.
    fn open_app(&mut self, sid: Sid, opened: &ViewOpened) -> bool {
        let ViewOpened::Live { view_id, view } = opened else {
            return false;
        };
        if !view.is_app() {
            return false;
        }
        self.seen_apps.insert((sid, view_id.clone()));
        is_long(view)
    }
}

impl Sent {
    /// The event with only the changed Activity rows, when the client has the others.
    fn block(&mut self, event: &BlockUpdated) -> Option<BlockUpdated> {
        let block = &event.block;
        let previous = self.rows.remove(&block.id);
        let activity = block.activity.as_ref()?;
        let rows = stream_rows(activity)?;
        let short = previous.map(|previous| {
            let mut short = event.clone();
            short.row_ids = Some(activity.rows.iter().map(|row| row.id.clone()).collect());
            if let Some(activity) = &mut short.block.activity {
                activity
                    .rows
                    .retain(|row| previous.get(&row.id) != Some(row));
            }
            short
        });
        self.rows.insert(block.id.clone(), rows);
        short
    }
}

/// The patch of an app without its operations, when they are long.
fn elided(event: &ViewPatched) -> Option<ViewPatched> {
    let patch = event.patch.as_ref()?;
    chars_above(&patch.ops).then(|| ViewPatched {
        patch: None,
        is_elided: Some(true),
        last_seq: Some(patch.seq),
        ..event.clone()
    })
}

/// The rows by id. `None` when a row has no id of its own.
fn stream_rows(activity: &Projection) -> Option<Rows> {
    let mut map = HashMap::with_capacity(activity.rows.len());
    for row in &activity.rows {
        if row.id.is_empty() || map.insert(row.id.clone(), row.clone()).is_some() {
            return None;
        }
    }
    Some(map)
}

// SSE clients rebuild the live view from its preceding frames.
pub(crate) fn strip_live_close_picture(frame: &mut Frame) {
    if let Payload::ViewClose(closed) = frame.payload()
        && let ViewClosed::Live(closed) = &**closed
        && closed.result.view.is_some()
        && let Payload::ViewClose(closed) = frame.payload_mut()
        && let ViewClosed::Live(closed) = &mut **closed
    {
        closed.result.view = None;
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{Event, Kind};

    fn update(sid: &str, base: u64, activity: &Value) -> Frame {
        let body = json!({"turn_id":"turn","step_id":"turn:1","base_revision":base,"revision":base + 1,
            "block":{"id":"turn:1:0","index":0,"status":"running","activity":activity}});
        let payload = Payload::read(Kind::BlockUpdated, &body).unwrap();
        Frame::from(&Event::new(sid, base, 1, payload))
    }

    fn sent(outbound: &mut Outbound, frame: Frame) -> Value {
        json!(outbound.transform(frame, false, false, |_, _| false))
    }

    #[test]
    fn forgetting_one_session_keeps_only_the_sibling_activity_baseline() {
        let mut outbound = Outbound::default();
        let activity = vis_testkit::load_fixture("activity");
        for sid in ["A", "B"] {
            sent(&mut outbound, update(sid, 1, &activity));
        }
        assert_eq!(outbound.steps.len(), 2);
        outbound.forget_session("A");
        let held: Vec<_> = outbound.steps.keys().map(|key| key.0.as_deref()).collect();
        assert_eq!(held, [Some("B")]);
        let mut changed = activity;
        changed["rows"][1]["summary"] = json!("Working");
        let sibling = sent(&mut outbound, update("B", 2, &changed));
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
        sent(&mut outbound, update("A", 1, &activity));
        let after = sent(&mut outbound, update("A", 5, &activity));
        assert_eq!(after["block"]["activity"], activity);
        assert!(after.get("row_ids").is_none());
    }

    #[test]
    fn a_client_that_joins_the_rows_holds_every_whole_activity() {
        let whole = vis_testkit::load_fixture("activity");
        let row = |id: &str, summary: &str| {
            let mut row = whole["rows"][0].clone();
            row["id"] = json!(id);
            row["summary"] = json!(summary);
            row
        };
        let mut outbound = Outbound::default();
        let mut held: Vec<Value> = Vec::new();
        for (base, (rows, changed)) in (1..).zip([
            (vec![row("a", "runs"), row("b", "runs")], None),
            // One row changed and one is new.
            (
                vec![row("a", "done"), row("b", "runs"), row("c", "runs")],
                Some(2),
            ),
            (
                vec![row("a", "done"), row("b", "runs"), row("c", "runs")],
                Some(0),
            ),
            // A row went away and the order changed.
            (vec![row("c", "done"), row("a", "done")], Some(1)),
            // Rows without their own id go out whole, and so do the next ones.
            (vec![row("x", "runs"), row("x", "runs")], None),
            (vec![row("x", "runs"), row("y", "runs")], None),
            (vec![row("x", "done"), row("y", "runs")], Some(1)),
        ]) {
            let mut activity = whole.clone();
            activity["rows"] = json!(rows);
            let frame = sent(&mut outbound, update("A", base, &activity));
            let given = frame["block"]["activity"]["rows"].as_array().unwrap();
            if let Some(ids) = frame["row_ids"].as_array() {
                assert_eq!(Some(given.len()), changed);
                let find = |id: &Value| given.iter().chain(&held).find(|row| row["id"] == *id);
                held = ids.iter().map(|id| find(id).unwrap().clone()).collect();
            } else {
                assert_eq!(changed, None);
                held.clone_from(given);
            }
            assert_eq!(held, rows);
        }
    }
}
