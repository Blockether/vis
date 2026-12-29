//! The run rule against `contract/fixtures/trace-runs.json`.

use serde_json::{Value, json};
use vis_contract::steps::Step;
use vis_gateway_core::trace_run::assign;

/// A step of the fixture names only the fields that the rule reads.
fn step(at: usize, fields: &Value) -> Step {
    let position = at + 1;
    let mut step = json!({"id": format!("t:{position}"), "position": position, "revision": 1,
        "status": "done", "blocks": []});
    for (key, value) in fields.as_object().unwrap() {
        step[key] = value.clone();
    }
    for (index, block) in step["blocks"]
        .as_array_mut()
        .unwrap()
        .iter_mut()
        .enumerate()
    {
        block["id"] = json!(format!("t:{position}:{index}"));
        block["index"] = json!(index);
        let status = block["status"].take();
        block["status"] = if status.is_null() {
            json!("done")
        } else {
            status
        };
    }
    serde_json::from_value(step).unwrap_or_else(|error| panic!("{error}: {fields}"))
}

fn steps(rows: &Value) -> Vec<Step> {
    let rows = rows.as_array().unwrap().iter().enumerate();
    rows.map(|(at, row)| step(at, row)).collect()
}

#[test]
fn saved_steps_get_the_fixture_runs() {
    let fixture = vis_testkit::load_fixture("trace-runs");
    for case in fixture["cases"].as_array().unwrap() {
        let mut steps = steps(&case["steps"]);
        assign(&mut steps);
        let runs: Vec<_> = steps.iter().map(|step| json!(step.run)).collect();
        assert_eq!(&Value::Array(runs), &case["runs"], "{}", case["name"]);
    }
}
