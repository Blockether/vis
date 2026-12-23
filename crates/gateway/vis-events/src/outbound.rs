use crate::Kind;
use serde_json::{Value, json};
use std::collections::{HashMap, HashSet};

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
            _ => false,
        }
    }
    let mut left = APP_ELIDE_CHARS;
    values.into_iter().any(|v| used(v, &mut left))
}

impl Outbound {
    pub(crate) fn forget_session(&mut self, sid: &str) {
        self.steps
            .retain(|(session, _, _), _| session.as_deref() != Some(sid));
        self.seen_apps
            .retain(|(session, _)| session.as_deref() != Some(sid));
    }

    pub(crate) fn prime_session(&mut self, sid: &str, turn: &Value) {
        if turn["open_step"].is_object() {
            self.whole_step(Some(sid.into()), turn, "open_step");
        }
    }

    pub fn reset_forms(&mut self) {
        self.steps.clear();
    }

    /// A whole step replaces what the client held of it. `key` names the step in `turn`.
    fn whole_step(&mut self, sid: Option<String>, turn: &Value, key: &str) {
        let step = &turn[key];
        let rows = step["blocks"]
            .as_array()
            .into_iter()
            .flatten()
            .filter_map(|block| {
                Some((
                    block["id"].as_str()?.to_owned(),
                    stream_rows(&block["activity"])?,
                ))
            })
            .collect();
        let sent = Sent {
            revision: step["revision"].as_u64().unwrap_or(0),
            rows,
        };
        let key = (sid, owned(&turn["turn_id"]), owned(&step["id"]));
        self.hold(key, sent);
    }

    fn hold(&mut self, key: Held, sent: Sent) {
        if self.steps.len() >= STEP_LIMIT {
            self.steps.clear();
        }
        self.steps.insert(key, sent);
    }

    /// The state of the step that `event` changes, moved to its revision. The held rows
    /// stay only when the event continues from what was sent.
    fn advance(&mut self, sid: Option<String>, event: &Value) -> (Held, Sent) {
        let key = (sid, owned(&event["turn_id"]), owned(&event["step_id"]));
        let mut sent = self.steps.remove(&key).unwrap_or_default();
        if Some(sent.revision) != event["base_revision"].as_u64() {
            sent.rows.clear();
        }
        sent.revision = event["revision"].as_u64().unwrap_or(0);
        (key, sent)
    }

    pub fn transform(
        &mut self,
        mut event: Value,
        summary: bool,
        elide_patches: bool,
        is_app: impl Fn(Option<&str>, &str) -> bool,
    ) -> Value {
        let kind = event["type"].as_str().and_then(Kind::from_name);
        let sid = event["session_id"].as_str().map(str::to_owned);
        let view_id = event["view_id"].as_str().map(str::to_owned);
        match kind {
            Some(Kind::ViewOpen) if event["view"]["placement"] == "attachment" => {
                if let Some(id) = view_id {
                    self.seen_apps.insert((sid, id));
                }
                if summary
                    && chars_above(SUMMARY_OMITS.iter().filter_map(|k| event["view"].get(*k)))
                    && let Some(view) = event["view"].as_object_mut()
                {
                    for key in SUMMARY_OMITS {
                        view.shift_remove(key);
                    }
                    view.insert("is_summary".into(), json!(true));
                }
            }
            Some(Kind::ViewClose) if event["kind"] == "live" => {
                strip_live_close_picture(&mut event);
                if let Some(id) = view_id {
                    self.seen_apps.remove(&(sid, id));
                }
            }
            Some(Kind::ViewPatch) if elide_patches && chars_above([&event["patch"]["ops"]]) => {
                if let Some(id) = view_id
                    && (is_app(sid.as_deref(), &id) || self.seen_apps.contains(&(sid, id)))
                    && let Some(fields) = event.as_object_mut()
                    && let Some(patch) = fields.shift_remove("patch")
                {
                    fields.insert("is_elided".into(), json!(true));
                    fields.insert("last_seq".into(), patch["seq"].clone());
                    crate::event::hash_map_order(fields);
                }
            }
            Some(Kind::BlockUpdated) => self.block(sid, &mut event),
            Some(Kind::StepText) => {
                let (key, sent) = self.advance(sid, &event);
                self.hold(key, sent);
            }
            Some(Kind::StepUpdated) => {
                self.whole_step(sid, &event, "step");
            }
            Some(kind) if kind.is_terminal() => {
                let tid = event["turn_id"].as_str();
                self.steps
                    .retain(|(session, turn, _), _| *session != sid || turn.as_deref() != tid);
            }
            _ => (),
        }
        event
    }

    /// Send only the changed Activity rows when the client has the others.
    fn block(&mut self, sid: Option<String>, event: &mut Value) {
        let (key, mut sent) = self.advance(sid, event);
        let block = event.get("block").unwrap_or(&Value::Null);
        if let Some(id) = owned(&block["id"]) {
            let rows = stream_rows(&block["activity"]);
            let previous = sent.rows.remove(&id);
            if let (Some(_), Some(previous)) = (&rows, &previous) {
                keep_changed(event, previous);
            }
            if let Some(rows) = rows {
                sent.rows.insert(id, rows);
            }
        }
        self.hold(key, sent);
    }
}

/// Keep the Activity rows that differ from `previous`, and give the ids of all rows in order.
fn keep_changed(event: &mut Value, previous: &Rows) {
    let Some(rows) = event
        .get_mut("block")
        .and_then(|block| block.get_mut("activity"))
        .and_then(|activity| activity.get_mut("rows"))
        .and_then(Value::as_array_mut)
    else {
        return;
    };
    let ids = rows.iter().map(|row| row["id"].clone()).collect();
    rows.retain(|row| {
        row["id"]
            .as_str()
            .is_none_or(|id| previous.get(id) != Some(row))
    });
    if let Some(fields) = event.as_object_mut() {
        fields.insert("row_ids".into(), Value::Array(ids));
        crate::event::hash_map_order(fields);
    }
}

fn owned(value: &Value) -> Option<String> {
    value.as_str().map(str::to_owned)
}

fn stream_rows(activity: &Value) -> Option<Rows> {
    let rows = activity["rows"].as_array()?;
    let mut map = HashMap::with_capacity(rows.len());
    for row in rows {
        let id = row["id"].as_str().filter(|id| !id.is_empty())?;
        if map.insert(id.to_owned(), row.clone()).is_some() {
            return None;
        }
    }
    Some(map)
}

// SSE clients rebuild the live view from its preceding frames.
pub(crate) fn strip_live_close_picture(event: &mut Value) {
    if event["type"] == "view.close"
        && event["kind"] == "live"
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
