//! Each recorded step goes through the generated types and comes back equal.

use serde::{Serialize, de::DeserializeOwned};
use serde_json::{Value, json};
use vis_contract::{
    activity::{Content, Evidence, Projection},
    content::Block,
    event::{BlockUpdated, StepText, StepUpdated},
    sessions::SessionGoal,
    steps::{Step, StepRecord, StepRevision},
};

fn fixture(name: &str) -> Value {
    let root = vis_testkit::current_workspace().unwrap();
    let path = root.join("contract/fixtures").join(name);
    serde_json::from_slice(&std::fs::read(path).unwrap()).unwrap()
}

/// Read `value` as text, so that a step is read as the store and the wire give it.
fn same<T: Serialize + DeserializeOwned>(value: &Value) {
    let text = value.to_string();
    let read: T = serde_json::from_str(&text).unwrap_or_else(|error| panic!("{error}: {text}"));
    assert_eq!(by_value(&json!(read)), by_value(value));
}

/// A float field writes `2` as `2.0`. That is the same number.
fn by_value(value: &Value) -> Value {
    match value {
        Value::Number(number) => json!(number.as_f64()),
        Value::Array(rows) => rows.iter().map(by_value).collect(),
        Value::Object(rows) => {
            let rows = rows.iter().map(|(key, row)| (key.clone(), by_value(row)));
            Value::Object(rows.collect())
        }
        _ => value.clone(),
    }
}

/// Every object in `value` that `is_shape` picks goes through `T`.
fn each<T: Serialize + DeserializeOwned>(value: &Value, is_shape: fn(&Value) -> bool) -> usize {
    let inner: usize = match value {
        Value::Array(rows) => rows.iter().map(|row| each::<T>(row, is_shape)).sum(),
        Value::Object(rows) => rows.values().map(|row| each::<T>(row, is_shape)).sum(),
        _ => 0,
    };
    if is_shape(value) {
        same::<T>(value);
        return inner + 1;
    }
    inner
}

fn is_step(value: &Value) -> bool {
    ["id", "position", "revision", "status", "blocks"]
        .iter()
        .all(|key| value.get(key).is_some())
}

fn is_revision(value: &Value) -> bool {
    let keys = ["id", "position", "revision", "status"];
    value.as_object().is_some_and(|row| row.len() == keys.len())
        && keys.iter().all(|key| value.get(key).is_some())
}

/// Some fixtures also have the input of a projection, which is another shape.
fn is_projection(value: &Value) -> bool {
    value.get("counts").is_some() && is_valid("projection", value)
}

#[test]
fn recorded_message_authors_round_trip() {
    use vis_contract::{event::TurnStarted, turns::TurnCouncilEntry};

    let file = fixture("message-authors.json");
    same::<TurnStarted>(&file["start"]);
    same::<Step>(&file["step"]);
    same::<TurnCouncilEntry>(&file["council_entry"]);
}

#[test]
fn each_recorded_step_keeps_its_fields() {
    for name in ["transcript-steps.json", "attach-stream.json"] {
        let file = fixture(name);
        assert!(each::<Step>(&file, is_step) > 10, "{name}");
        assert!(each::<StepRevision>(&file, is_revision) > 10, "{name}");
    }
}

#[test]
fn each_step_event_keeps_its_fields() {
    let file = fixture("transcript-steps.json");
    let mut found = [0; 3];
    for case in file["cases"].as_array().unwrap() {
        for event in case["log"].as_array().unwrap() {
            let mut payload = event.clone();
            let fields = payload.as_object_mut().unwrap();
            fields.retain(|key, _| {
                !["schema", "seq", "session_id", "ts", "type"].contains(&key.as_str())
            });
            match event["type"].as_str().unwrap() {
                "step.updated" => {
                    same::<StepUpdated>(&payload);
                    found[0] += 1;
                }
                "step.text" => {
                    same::<StepText>(&payload);
                    found[1] += 1;
                }
                "block.updated" => {
                    same::<BlockUpdated>(&payload);
                    found[2] += 1;
                }
                _ => {}
            }
        }
    }
    assert!(found.iter().all(|count| *count > 5), "{found:?}");
}

#[test]
fn each_recorded_activity_keeps_its_fields() {
    let mut count = 0;
    let root = vis_testkit::current_workspace().unwrap();
    for entry in std::fs::read_dir(root.join("contract/fixtures")).unwrap() {
        let name = entry.unwrap().file_name().into_string().unwrap();
        if name.starts_with("activity") {
            count += each::<Projection>(&fixture(&name), is_projection);
        }
    }
    assert!(count > 20, "{count}");
}

#[test]
fn a_union_reads_its_word_in_any_place() {
    let table = json!({"rows":[["a"]],"columns":["A"],"type":"table"});
    same::<Content>(&table);
    let compare = json!({"rows":[{"label":"Before","value":"1"}],"type":"compare"});
    let read = serde_json::from_value::<Content>(compare.clone());
    assert!(matches!(read, Ok(Content::Compare { .. })) || !is_valid("content", &json!([compare])));
    same::<Evidence>(&json!({"text":"2","kind":"result"}));
    same::<Block>(&json!({"id":"b","type":"tool","tool":"t","status":"completed","output":null}));
    same::<Block>(
        &json!({"id":"b","type":"error","code":"c","message":"m","status":503,
        "attempts":[{"status":429},{"status":"timeout"}]}),
    );
}

fn is_valid(name: &str, value: &Value) -> bool {
    vis_testkit::validate_schema("activity.json", name, value).is_ok()
}

/// A float between the fields of a union. `arbitrary_precision` breaks the reader of serde.
#[test]
fn a_union_keeps_a_float() {
    same::<Content>(&json!({"type":"progress","label":"Read","value":0.25,"total":1.5}));
    same::<Content>(&json!({"type":"steps","steps":[
        {"id":"a","label":"A","tone":"ok","value":0.5},
        {"id":"b","label":"B","tone":"idle","value":null}]}));
}

#[test]
fn a_union_names_what_is_wrong() {
    let wrong = |value: Value| {
        serde_json::from_value::<Content>(value)
            .unwrap_err()
            .to_string()
    };
    assert!(wrong(json!({"type":"code"})).contains("missing field `text`"));
    assert!(wrong(json!({"type":"poem","text":"x"})).contains("unknown variant `poem`"));
    assert!(wrong(json!({"type":"table","columns":[],"rows":["a"]})).contains("field `rows`"));
}

#[test]
fn a_goal_without_a_limit_says_null() {
    let goal = json!({"id":"g","objective":"Ship it.","status":"active","iteration_budget":null,
        "iterations_used":0,"tokens_used":0,"time_used_ms":0,"revision":1,"version":1,
        "created_at":1,"updated_at":1,
        "history":[{"status":"active","changed_at":1,"actor":"user","reason":"goal_set"}]});
    same::<SessionGoal>(&goal);
}

#[test]
fn a_stored_record_reads_the_same_from_text() {
    let block = json!({"id":"t:1:0","index":0,"status":"running"});
    let step = json!({"id":"t:1","position":1,"revision":3,"status":"running","blocks":[block]});
    let with = |key: &str, value: Value| {
        let mut record = step.clone();
        record[key] = value;
        record
    };
    for record in [
        step.clone(),
        with("waiting", json!([block])),
        // Older shapes: one field, one block and the waiting calls do not fit.
        with("thinking", json!(7)),
        with("blocks", json!([block, {"id":"t:1:1"}])),
        with("waiting", json!([block, {"id":"t:1:1"}])),
        with("waiting", json!(null)),
        json!({"id":"t:1"}),
        json!([]),
    ] {
        let text = serde_json::to_vec(&record).unwrap();
        let held = StepRecord::from_json(&text).unwrap();
        assert_eq!(held, StepRecord::read(record.clone()), "{record}");
        assert_eq!(Step::from_json(&text).unwrap(), Step::read(record));
    }
    assert!(StepRecord::from_json(b"{").is_err());
}
