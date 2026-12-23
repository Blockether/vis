//! The step builder against `contract/fixtures/transcript-steps.json`.

use serde_json::{Value, json};
use vis_engine::step_view::{Change, StepViews, form_block, revision_of};
use vis_engine::transcript::Form;
use vis_testkit::{assert_schema, load_fixture};

/// The fixture has no clock: drop the times that the builder gives a step.
fn untimed(mut step: Value) -> Value {
    let fields = step.as_object_mut().unwrap();
    fields.shift_remove("started_at");
    fields.shift_remove("duration_ms");
    step
}

fn untimed_steps(steps: &Value) -> Vec<Value> {
    steps
        .as_array()
        .unwrap()
        .iter()
        .cloned()
        .map(untimed)
        .collect()
}

fn payload(event: &Value) -> Value {
    let mut payload = event.clone();
    let fields = payload.as_object_mut().unwrap();
    for key in ["schema", "seq", "ts", "session_id", "type"] {
        fields.shift_remove(key);
    }
    if let Some(step) = fields.get_mut("step") {
        *step = untimed(step.take());
    }
    payload
}

const TEXT: [&str; 2] = ["thinking", "assistant_prose"];

/// Ask the builder for the change that `event` records.
fn drive(views: &mut StepViews, event: &Value) -> Option<Change> {
    if event["type"] == "step.text" {
        let field = TEXT.into_iter().find(|field| event["field"] == *field)?;
        return views.append(field, event["text"].as_str()?);
    }
    if event["type"] == "block.updated" {
        let index = usize::try_from(event["block"]["index"].as_u64()?).unwrap();
        return views.block(index, event["block"].clone(), true);
    }
    let step = &event["step"];
    let Some(held) = views.current() else {
        let input = step["user_input"].as_array().cloned().unwrap_or_default();
        return Some(views.open(step["position"].as_u64()?, 0, input));
    };
    for key in ["thinking", "assistant_prose", "user_input", "error"] {
        if step["status"] != "running" || key == "user_input" {
            views.set(key, step.get(key).cloned());
        }
    }
    match step["status"].as_str()? {
        "running" if TEXT.iter().any(|key| held[key] != Value::Null) => views.clear(),
        "running" => views.send(),
        status => {
            // The calls that never ran have no start in the closed step.
            let blocks = step["blocks"].as_array().unwrap().iter();
            views.wait(
                blocks
                    .filter(|b| b["status"] == "cancelled" && b.get("started_at").is_none())
                    .map(|b| {
                        let mut call = b.clone();
                        call.as_object_mut().unwrap().shift_remove("status");
                        (usize::try_from(b["index"].as_u64().unwrap()).unwrap(), call)
                    }),
            );
            let blocks = step["blocks"].as_array().unwrap().iter();
            let ends = blocks.filter_map(|b| {
                Some(b["started_at"].as_u64()? + b["duration_ms"].as_u64().unwrap_or(0))
            });
            views.close(status, ends.max().unwrap_or(0))
        }
    }
}

#[test]
fn the_builder_gives_every_event_and_state_of_the_fixture() {
    for case in load_fixture("transcript-steps")["cases"]
        .as_array()
        .unwrap()
    {
        let name = &case["name"];
        let log = case["log"].as_array().unwrap();
        let turn = log[0]["turn_id"].as_str().unwrap();
        let mut views = StepViews::new(turn.into(), &[]);
        // The steps as the journal has them.
        let mut stored: Vec<Value> = Vec::new();
        for (at, event) in log.iter().enumerate().skip(1) {
            let expected = &case["states"][at];
            if case["restart"] == at {
                // Start-up closes the stored steps. The resumed turn starts after them.
                stored = expected.as_array().unwrap().clone();
                views = StepViews::new(turn.into(), &stored);
            } else if event.get("steps").is_some() {
                assert_eq!(json!(views.revisions()), event["steps"], "{name} {at}");
            } else {
                let change =
                    drive(&mut views, event).unwrap_or_else(|| panic!("{name} {at}: no change"));
                assert_eq!(change.event.kind, event["type"], "{name} {at}");
                let def = format!("{}_payload", change.event.kind.replace('.', "_"));
                assert_schema("gateway", &def, &change.event.payload);
                assert_eq!(
                    payload(&change.event.payload),
                    payload(event),
                    "{name} {at}"
                );
                assert_eq!(change.store.is_none(), event["type"] == "step.text");
                if let Some(step) = change.store {
                    stored.retain(|held| held["id"] != step["id"]);
                    stored.push(step);
                }
            }
            let revisions: Vec<_> = expected
                .as_array()
                .unwrap()
                .iter()
                .map(revision_of)
                .collect();
            assert_eq!(views.revisions(), revisions, "{name} {at}");
            let open = untimed_steps(expected)
                .pop()
                .filter(|step| step["status"] == "running");
            assert_eq!(views.current().map(untimed), open, "{name} {at}");
        }
        assert_eq!(
            untimed_steps(&json!(stored)),
            untimed_steps(&case["stored"]),
            "{name}"
        );
        assert!(!views.is_open());
    }
}

/// A run built after a restart from any stored point goes on from the stored revisions.
#[test]
fn a_restart_at_every_stored_step_goes_on_after_it() {
    for case in load_fixture("transcript-steps")["cases"]
        .as_array()
        .unwrap()
    {
        for state in case["states"].as_array().unwrap() {
            let mut prior = state.as_array().unwrap().clone();
            for step in &mut prior {
                if step["status"] == "running" {
                    step["status"] = json!("interrupted");
                    step["revision"] = json!(step["revision"].as_u64().unwrap() + 1);
                }
            }
            let mut views = StepViews::new("turn".into(), &prior);
            let mut expected: Vec<_> = prior.iter().map(revision_of).collect();
            assert_eq!(views.revisions(), expected);
            let next = views.position() + 1;
            let opened = views.open(next, 1, Vec::new()).event.payload;
            assert_eq!(opened.get("previous"), expected.last());
            expected.push(json!({"id":format!("turn:{next}"),"position":next,"revision":1,"status":"running"}));
            assert_eq!(views.revisions(), expected);
        }
    }
}

/// Each change of a step carries its run, by the rule of `contract/fixtures/trace-runs.json`.
#[test]
fn live_changes_carry_the_run_of_their_step() {
    let mut views = StepViews::new("t1".into(), &[]);
    let head = |change: Option<Change>| {
        let payload = change.unwrap().event.payload;
        let run = payload.get("run").unwrap_or(&payload["step"]["run"]);
        (
            run["head"].as_u64().unwrap(),
            run["kind"].as_str().unwrap().to_owned(),
        )
    };
    let steps = |head| (head, "steps".to_owned());
    let error = |head| (head, "error".to_owned());

    views.open(1, 0, Vec::new());
    assert_eq!(head(views.append("thinking", "Look.")), steps(1));
    assert_eq!(head(views.block(0, json!({"code":"ls()"}), true)), steps(1));
    assert_eq!(head(views.close("done", 1)), steps(1));
    views.open(2, 1, Vec::new());
    assert_eq!(
        head(views.block(0, json!({"code":"cat()"}), true)),
        steps(1)
    );
    views.close("done", 2);
    let input = json!({"queued_turn_id":"q1","request":"Stop after this."});
    assert_eq!(head(Some(views.open(3, 2, vec![input]))), steps(3));
    views.close("done", 3);
    // The note that opens a run arrives after the step opened in the run before it.
    assert_eq!(head(Some(views.open(4, 3, Vec::new()))), steps(3));
    assert_eq!(head(views.append("thinking", "Hm.")), steps(3));
    assert_eq!(
        head(views.append("assistant_prose", "Now the report.")),
        steps(4)
    );
    views.close("done", 4);
    for position in [5, 6] {
        views.open(position, 4, Vec::new());
        views.set("error", Some(json!({"message":"Provider timeout."})));
        assert_eq!(head(views.close("failed", 5)), error(5));
    }
    views.open(7, 5, Vec::new());
    assert_eq!(head(views.close("done", 6)), steps(7));
}

#[test]
fn activity_reaches_only_the_block_that_runs() {
    let mut views = StepViews::new("t".into(), &[]);
    let activity = load_fixture("activity");
    views.open(1, 0, Vec::new());
    views.block(0, json!({"code":"ls()","started_at":0}), true);
    assert!(views.activity(2, 0, activity.clone()).is_none());
    assert!(views.activity(1, 1, activity.clone()).is_none());
    let change = views.activity(1, 0, activity.clone()).unwrap();
    assert_eq!(change.event.payload["block"]["activity"], activity);
    assert!(change.store.is_none());
    views.block(0, json!({"code":"ls()","status":"done"}), true);
    assert!(views.activity(1, 0, activity.clone()).is_none());
    views.close("done", 1);
    assert!(views.activity(1, 0, activity).is_none());
}

// User report: a block that failed before it printed was missing, but the model got its error.
#[test]
fn only_a_finished_block_with_nothing_to_show_is_silent() {
    let silent = |result: Value| {
        let mut full =
            json!({"stdout":null,"error":null,"fatal":false,"attachments":[],"model_text":null});
        for (key, value) in result.as_object().unwrap() {
            full[key] = value.clone();
        }
        let form: Form = serde_json::from_value(json!({
            "call":{"id":"call","name":"py3","input":{"code":"run()"}},
            "code":"run()","finished_at":1,"result":full
        }))
        .unwrap();
        form_block(&form, None, None)["silent"].clone()
    };
    assert_eq!(silent(json!({})), true);
    assert_eq!(silent(json!({"stdout":"text"})), false);
    assert_eq!(silent(json!({"error":"PermissionError"})), false);
    assert_eq!(silent(json!({"unfinished":"not_run"})), false);
    assert_eq!(silent(json!({"unfinished":"interrupted"})), false);
    assert_eq!(silent(json!({"activity":load_fixture("activity")})), false);
}
