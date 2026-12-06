//! Expand compact Activity receipts within one connection.

use crate::model::TERMINAL_TURN_EVENTS;
use serde_json::Value;
use std::collections::HashMap;

type Rows = HashMap<String, Value>;
type Form = [Value; 4];
const FORM_LIMIT: usize = 256;

#[derive(Default)]
pub(super) struct Receipts(HashMap<Form, Rows>);

impl Receipts {
    pub fn forget(&mut self, sid: &str) {
        self.0.retain(|[session, ..], _| session != sid);
    }

    pub fn decode(&mut self, event: &mut Value) {
        let kind = event["type"].as_str().unwrap_or_default();
        if kind == "block.activity" && event["activity"].is_object() {
            let form =
                ["session_id", "turn_id", "iteration", "form_index"].map(|key| event[key].clone());
            if let Some(changed) = rows(&event["activity"])
                && let Some(ids) = event["row_ids"].as_array()
            {
                let known = self.0.get(&form);
                let expanded = ids
                    .iter()
                    .filter_map(Value::as_str)
                    .filter_map(|id| {
                        changed
                            .get(id)
                            .cloned()
                            .or_else(|| known.and_then(|rows| rows.get(id).cloned()))
                    })
                    .collect();
                event.as_object_mut().unwrap().remove("row_ids");
                event["activity"]["rows"] = Value::Array(expanded);
            }
            if let Some(known) = rows(&event["activity"]) {
                if self.0.len() >= FORM_LIMIT {
                    self.0.clear();
                }
                self.0.insert(form, known);
            } else {
                self.0.remove(&form);
            }
        } else if kind == "event.elided" {
            self.0.clear();
        } else if TERMINAL_TURN_EVENTS.contains(&kind) {
            self.0.retain(|[session, turn, ..], _| {
                session != &event["session_id"] || turn != &event["turn_id"]
            });
        }
    }
}

fn rows(activity: &Value) -> Option<Rows> {
    let mut result = HashMap::new();
    for row in activity["rows"].as_array()? {
        let id = row["id"].as_str().filter(|id| !id.is_empty())?;
        if result.insert(id.to_owned(), row.clone()).is_some() {
            return None;
        }
    }
    Some(result)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn expands_contract_stream_fixture() {
        let raw = include_str!(
            "../../../../../../packages/vis-contract/resources/vis-contract/fixtures/activity-stream.json"
        );
        let fixture: Value = serde_json::from_str(raw).unwrap();
        let mut receipts = Receipts::default();
        let decoded: Vec<_> = fixture["frames"]
            .as_array()
            .unwrap()
            .iter()
            .cloned()
            .map(|mut frame| {
                receipts.decode(&mut frame);
                frame
            })
            .collect();
        assert_eq!(decoded, *fixture["events"].as_array().unwrap());
        println!(
            "Activity SSE receipts matched: {}/{}",
            decoded.len(),
            fixture["events"].as_array().unwrap().len()
        );
    }
}
