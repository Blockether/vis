//! The run rule against `contract/fixtures/trace-runs.json`.

use serde_json::Value;
use vis_gateway_core::trace_run::{Live, assign};

fn fixture() -> Value {
    vis_testkit::load_fixture("trace-runs")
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

#[test]
fn the_last_failed_step_of_a_failed_turn_shows_the_turn_error() {
    use serde_json::json;
    let error = json!({"message": "Provider request timed out (300000ms)."});
    let mut steps = vec![
        json!({"position": 1, "status": "done", "assistant_prose": "x"}),
        json!({"position": 2, "status": "error"}),
    ];
    vis_gateway_core::trace_run::stamp_turn_error(&mut steps, Some(&error));
    assign(&mut steps);
    assert_eq!(steps[1]["run"]["error"], error);
    assert!(steps[0].get("error").is_none());
    // A step that already has its own error keeps it.
    let own = json!({"message": "own"});
    let mut steps = vec![json!({"position": 1, "status": "error", "error": own})];
    vis_gateway_core::trace_run::stamp_turn_error(&mut steps, Some(&error));
    assert_eq!(steps[0]["error"], own);
}
