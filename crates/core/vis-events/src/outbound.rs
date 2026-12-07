use crate::Kind;
use serde_json::{Value, json};
use std::collections::{HashMap, HashSet};

const APP_ELIDE_CHARS: usize = 16_384;
const FORM_LIMIT: usize = 256;
const SUMMARY_OMITS: [&str; 4] = ["nodes", "log", "submissions", "agent_note"];

type Form = (Option<String>, Option<String>, Option<u64>, Option<u64>);
type Rows = HashMap<String, Value>;

#[derive(Debug, Default)]
pub(crate) struct Outbound {
    forms: HashMap<Form, Rows>,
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
        self.forms
            .retain(|(session, _, _, _), _| session.as_deref() != Some(sid));
        self.seen_apps
            .retain(|(session, _)| session.as_deref() != Some(sid));
    }

    pub(crate) fn prime_session(&mut self, sid: &str, step: &Value) {
        let frames = step["frames"].as_array().into_iter().flatten();
        for frame in frames.filter(|frame| frame["type"] == "block.activity") {
            let Some(rows) = stream_rows(&frame["activity"]) else {
                continue;
            };
            let key = (
                Some(sid.into()),
                frame["turn_id"].as_str().map(str::to_owned),
                frame["iteration"].as_u64(),
                frame["form_index"].as_u64(),
            );
            if self.forms.len() >= FORM_LIMIT {
                self.forms.clear();
            }
            self.forms.insert(key, rows);
        }
    }

    pub fn reset_forms(&mut self) {
        self.forms.clear();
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
            Some(Kind::BlockActivity) if event["activity"].is_object() => {
                self.activity(sid, &mut event)
            }
            Some(kind) if kind.is_terminal() => {
                let tid = event["turn_id"].as_str();
                self.forms
                    .retain(|(session, turn, _, _), _| *session != sid || turn.as_deref() != tid);
            }
            _ => (),
        }
        event
    }

    fn activity(&mut self, sid: Option<String>, event: &mut Value) {
        let form = (
            sid,
            event["turn_id"].as_str().map(str::to_owned),
            event["iteration"].as_u64(),
            event["form_index"].as_u64(),
        );
        let Some(rows) = stream_rows(&event["activity"]) else {
            self.forms.remove(&form);
            return;
        };
        if let Some(previous) = self.forms.get(&form) {
            let Some(ordered) = event["activity"]["rows"].as_array() else {
                self.forms.remove(&form);
                return;
            };
            let ids: Vec<_> = ordered.iter().map(|row| row["id"].clone()).collect();
            let changed: Vec<_> = ordered
                .iter()
                .filter(|row| {
                    row["id"]
                        .as_str()
                        .is_none_or(|id| previous.get(id) != Some(*row))
                })
                .cloned()
                .collect();
            event["activity"]["rows"] = json!(changed);
            event["row_ids"] = json!(ids);
            if let Some(fields) = event.as_object_mut() {
                crate::event::hash_map_order(fields);
            }
        }
        if self.forms.len() >= FORM_LIMIT {
            self.forms.clear();
        }
        self.forms.insert(form, rows);
    }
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

    #[test]
    fn forgetting_one_session_keeps_only_the_sibling_activity_baseline() {
        let mut outbound = Outbound::default();
        let activity = vis_testkit::load_fixture("activity");
        let frame = |sid, value: &Value| {
            json!({"type":"block.activity","session_id":sid,
            "turn_id":"turn","iteration":1,"form_index":0,"activity":value})
        };
        for sid in ["A", "B"] {
            outbound.transform(frame(sid, &activity), false, false, |_, _| false);
        }
        assert_eq!(outbound.forms.len(), 2);
        outbound.forget_session("A");
        assert_eq!(outbound.forms.len(), 1);
        assert_eq!(
            outbound.forms.keys().next().unwrap().0.as_deref(),
            Some("B")
        );
        let mut changed = activity;
        changed["rows"][1]["summary"] = json!("Working");
        let sibling = outbound.transform(frame("B", &changed), false, false, |_, _| false);
        assert_eq!(sibling["activity"]["rows"], json!([changed["rows"][1]]));
    }
}
