//! The run rule against `contract/fixtures/trace-runs.json`.

use serde_json::Value;
use vis_core::trace_run::{Live, assign};

fn fixture() -> Value {
    let path = concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../../../contract/fixtures/trace-runs.json"
    );
    serde_json::from_slice(&std::fs::read(path).unwrap()).unwrap()
}

#[test]
fn saved_steps_get_the_fixture_runs() {
    let fixture = fixture();
    for case in fixture["cases"].as_array().unwrap() {
        let mut steps = case["steps"].as_array().unwrap().clone();
        assign(&mut steps);
        let runs: Vec<_> = steps.iter().map(|step| step["run"].clone()).collect();
        assert_eq!(&Value::Array(runs), &case["runs"], "{}", case["name"]);
    }
}

#[test]
fn live_events_get_the_fixture_runs() {
    let fixture = fixture();
    for case in fixture["live"].as_array().unwrap() {
        let mut live = Live::default();
        for event in case["events"].as_array().unwrap() {
            let run = live.observe(event["type"].as_str().unwrap(), &event["payload"]);
            assert_eq!(
                run.as_ref(),
                Some(&event["run"]),
                "{}: {event}",
                case["name"]
            );
        }
    }
}

#[test]
fn placing_steps_one_by_one_gives_the_same_runs() {
    // Placing the steps one by one gives the runs of `assign`.
    let fixture = fixture();
    for case in fixture["cases"].as_array().unwrap() {
        let steps = case["steps"].as_array().unwrap();
        let mut live = vis_core::trace_run::Runs::default();
        for (step, run) in steps.iter().zip(case["runs"].as_array().unwrap()) {
            let position = step["position"].as_u64().unwrap();
            assert_eq!(&live.place(position, step), run);
        }
    }
}

#[test]
fn an_event_of_an_older_step_or_another_turn_resets_or_is_ignored() {
    let mut live = Live::default();
    let event = |turn: &str, iteration: u64| serde_json::json!({"turn_id": turn, "iteration": iteration, "error": "x"});
    assert!(live.observe("iteration.error", &event("t1", 2)).is_some());
    assert!(live.observe("block.started", &event("t1", 1)).is_none());
    let other = live.observe("iteration.error", &event("t2", 1)).unwrap();
    assert_eq!(other["head"], 1);
    assert!(
        live.observe("turn.progress", &serde_json::json!({"turn_id": "t2"}))
            .is_none()
    );
}
