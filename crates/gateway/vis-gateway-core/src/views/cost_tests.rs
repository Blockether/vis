//! The cost of checking and patching a View grows with its size, not faster.

use serde_json::{Value, json};
use vis_contract::view::LiveView;
use vis_testkit::heap::used;

use crate::rules::{CALLS, Shape};

use super::{
    materialize::{apply, normalize_nodes},
    ops::Op,
};

fn tree(n: usize) -> LiveView {
    let rows: Vec<Value> = (0..n)
        .map(|i| {
            json!({"id": format!("r{i}"), "type": "flex", "direction": "row", "children": [
                {"id": format!("t{i}"), "type": "paragraph", "text": format!("Row {i}")},
                {"id": format!("b{i}"), "type": "badge", "badges": [{"id": "s", "label": "ok", "tone": "ok"}]},
                {"id": format!("p{i}"), "type": "progress", "value": 0.5}
            ]})
        })
        .collect();
    let root = json!({"id":"root","type":"flex","direction":"column","children":rows});
    LiveView::new("v".into(), "Bench".into(), Vec::new(), vec![root], 0, 1, 0)
}

fn rule_calls(run: impl FnOnce()) -> u64 {
    CALLS.with(|c| c.set(0));
    run();
    CALLS.get()
}

#[test]
fn a_tree_check_costs_a_few_rules_per_node() {
    let view = tree(400);
    let calls = rule_calls(|| assert!(Shape::Component.fits(&view.nodes[0])));
    assert!(calls < 1601 * 10, "{calls} rule checks for 1601 nodes");
}

#[test]
fn a_patch_checks_only_the_node_it_changes() {
    let calls = |size| {
        rule_calls(|| {
            let op = json!({"op":"set","node_id":"p0","value":0.25});
            let mut ops = vec![Op::read(op).expect("an operation")];
            assert!(apply(tree(size), &mut ops, 2, 0).is_ok());
        })
    };
    assert_eq!(calls(4), calls(400));
}

#[test]
fn a_published_view_borrows_the_rules_of_its_nodes() {
    // The first view reads the rules.
    normalize_nodes(tree(1).nodes, true).unwrap();
    let nodes = tree(20).nodes;
    let (nodes, used) = used(|| normalize_nodes(nodes, true));
    assert_eq!(nodes.unwrap().len(), 1);
    // A copy of the rules for each of the 81 nodes costs more than 1,000 requests a node.
    assert!(used.requests <= 2_000, "{used:?}");
}
