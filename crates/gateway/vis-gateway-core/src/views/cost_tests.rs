//! The cost of checking and patching a View grows with its size, not faster.

use serde_json::{Value, json};

use super::materialize::{CALLS, apply, matches};

fn tree(n: usize) -> Value {
    let rows: Vec<Value> = (0..n)
        .map(|i| {
            json!({"id": format!("r{i}"), "type": "flex", "direction": "row", "children": [
                {"id": format!("t{i}"), "type": "paragraph", "text": format!("Row {i}")},
                {"id": format!("b{i}"), "type": "badge", "badges": [{"id": "s", "label": "ok", "tone": "ok"}]},
                {"id": format!("p{i}"), "type": "progress", "value": 0.5}
            ]})
        })
        .collect();
    json!({"id":"v","seq":1,"title":"Bench","placement":"panel",
           "nodes":[{"id":"root","type":"flex","direction":"column","children":rows}]})
}

fn rule_calls(run: impl FnOnce()) -> u64 {
    CALLS.with(|c| c.set(0));
    run();
    CALLS.with(std::cell::Cell::get)
}

#[test]
fn a_tree_check_costs_a_few_rules_per_node() {
    let view = tree(400);
    let calls = rule_calls(|| assert!(matches("component", &view["nodes"][0])));
    assert!(calls < 1601 * 10, "{calls} rule checks for 1601 nodes");
}

#[test]
fn a_patch_checks_only_the_node_it_changes() {
    let small = rule_calls(|| {
        let mut ops = vec![json!({"op":"set","node_id":"p0","value":0.25})];
        assert!(apply(tree(4), &mut ops, 2, 0).is_ok());
    });
    let large = rule_calls(|| {
        let mut ops = vec![json!({"op":"set","node_id":"p0","value":0.25})];
        assert!(apply(tree(400), &mut ops, 2, 0).is_ok());
    });
    assert_eq!(small, large);
}
