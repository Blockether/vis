//! The cost of checking and patching a View grows with its size, not faster.

use serde_json::{Value, json};
use std::time::Instant;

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

#[test]
fn a_patch_that_breaks_its_node_is_refused() {
    let mut ops = vec![json!({"op":"set","node_id":"p0","value":7})];
    assert!(apply(tree(2), &mut ops, 2, 0).is_err());
}

#[test]
#[ignore = "timing only: cargo test --release -p vis-gateway-core cost -- --ignored --nocapture"]
fn patch_timing() {
    for n in [10usize, 100, 400] {
        let view = tree(n);
        let k = 50;
        let t = Instant::now();
        for s in 0..k {
            let mut ops = vec![json!({"op":"set","node_id":"p0","value":0.25})];
            assert!(apply(view.clone(), &mut ops, 2 + s, 0).is_ok());
        }
        let patch = t.elapsed() / u32::try_from(k).unwrap_or(1);
        let t = Instant::now();
        for _ in 0..k {
            assert!(matches("component", &view["nodes"][0]));
        }
        let check = t.elapsed() / u32::try_from(k).unwrap_or(1);
        println!("nodes={} patch={patch:?} full_check={check:?}", n * 4 + 1);
    }
}

#[test]
#[ignore = "bench"]
fn bench_view_file() {
    let v: Value =
        serde_json::from_str(&std::fs::read_to_string("/tmp/bench-view.json").unwrap()).unwrap();
    let t = Instant::now();
    for node in v["nodes"].as_array().unwrap() {
        assert!(matches("component", node), "{}", node["id"]);
    }
    let schema = t.elapsed();
    let t = Instant::now();
    super::logic::check(&v["state"], &v["nodes"]).unwrap();
    println!("BENCH gateway schema={schema:?} logic={:?}", t.elapsed());
}
