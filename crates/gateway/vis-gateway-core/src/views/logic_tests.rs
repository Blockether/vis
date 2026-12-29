use crate::views::{materialize, node::Node};
use serde_json::{Value, json};
use vis_contract::view::{EachCopy, LiveView, ViewRefusal};

fn check(state: &Value, nodes: &[Value]) -> Result<(), String> {
    super::check(Some(state), nodes)
}

fn nodes(n: Value) -> Vec<Value> {
    vec![n]
}

#[test]
fn when_reads_a_declared_path() {
    let state = json!({"tab": "a"});
    let n = nodes(
        json!({"id":"p","type":"paragraph","text":"x","when":{"$eq":[{"$state":"/tab"},"a"]}}),
    );
    assert_eq!(check(&state, &n), Ok(()));
    let err = check(&json!({}), &n).expect_err("undeclared");
    assert!(err.contains("expr_state"), "{err}");
}

#[test]
fn bind_names_a_field_of_the_node() {
    let state = json!({"n": 1});
    let ok = nodes(json!({"id":"p","type":"progress","value":0,"bind":{"value":{"$state":"/n"}}}));
    assert_eq!(check(&state, &ok), Ok(()));
    let bad =
        nodes(json!({"id":"p","type":"paragraph","text":"x","bind":{"value":{"$state":"/n"}}}));
    assert!(
        check(&state, &bad)
            .expect_err("value")
            .contains("bind cannot set value")
    );
    let id = nodes(json!({"id":"p","type":"paragraph","text":"x","bind":{"id":"q"}}));
    assert!(check(&state, &id).is_err());
}

#[test]
fn item_is_only_inside_each() {
    let state = json!({"rows": []});
    let outside =
        nodes(json!({"id":"p","type":"paragraph","text":"x","bind":{"text":{"$item":"/name"}}}));
    assert!(
        check(&state, &outside)
            .expect_err("scope")
            .contains("expr_scope")
    );
    let inside = nodes(
        json!({"id":"e","type":"each","items":{"$state":"/rows"},"key":"/id",
        "children":[{"id":"p","type":"paragraph","text":"x","bind":{"text":{"$item":"/name"}}}]}),
    );
    assert_eq!(check(&state, &inside), Ok(()));
    let nested = nodes(
        json!({"id":"e","type":"each","items":{"$state":"/rows"},"key":"/id",
        "children":[{"id":"f","type":"each","items":{"$item":"/kids"},"key":"/id","children":[{"id":"p","type":"divider"}]}]}),
    );
    assert!(
        check(&state, &nested)
            .expect_err("nested")
            .contains("another each")
    );
}

#[test]
fn button_actions_write_declared_paths() {
    let state = json!({"open": false});
    let ok = nodes(
        json!({"id":"b","type":"button","label":"x","action":"activate","is_disabled":false,"on":[{"$toggle":"/open"}]}),
    );
    assert_eq!(check(&state, &ok), Ok(()));
    let bad = nodes(
        json!({"id":"b","type":"button","label":"x","action":"activate","is_disabled":false,"on":[{"$set":["/other",1]}]}),
    );
    assert!(
        check(&state, &bad)
            .expect_err("undeclared")
            .contains("expr_state")
    );
}

#[test]
fn tabs_default_names_a_child() {
    let state = json!({"tab": "a"});
    let tabs = |default: &str| {
        nodes(
            json!({"id":"t","type":"tabs","state":"/tab","default":default,
        "children":[{"id":"a","type":"divider"},{"id":"b","type":"divider"}]}),
        )
    };
    assert_eq!(check(&state, &tabs("b")), Ok(()));
    assert!(
        check(&state, &tabs("z"))
            .expect_err("default")
            .contains("names no child")
    );
}

#[test]
fn state_is_a_bounded_map() {
    assert!(check(&json!([1]), &[]).is_err());
    let big = json!({"s": "x".repeat(70_000)});
    assert!(check(&big, &[]).expect_err("size").contains("bytes"));
    let mut deep = json!(1);
    for _ in 0..17 {
        deep = json!({ "a": deep });
    }
    assert!(check(&deep, &[]).expect_err("depth").contains("deeper"));
}

#[test]
fn the_logic_fixture_is_a_valid_view() {
    let text = include_str!("../../../../../contract/fixtures/live-logic.json");
    let fixture: Value = serde_json::from_str(text).expect("fixture");
    let view = &fixture["view"];
    let nodes = serde_json::from_value(view["nodes"].clone()).expect("nodes");
    let nodes = materialize::normalize_nodes(nodes, true).unwrap_or_else(|e| panic!("{e:?}"));
    assert_eq!(check(&view["state"], &nodes), Ok(()));
    let channels = vec!["session".into()];
    let mut live = LiveView::new("v".into(), "Logic".into(), channels, nodes, 0, 1, 1);
    live.state = view["state"].as_object().cloned();
    assert!(materialize::is_live_view(&mut live));
}

#[test]
fn a_copy_names_its_each_and_template() {
    let nodes = [
        json!({"id":"rows","type":"each","items":{"$lit":[]},"key":"/id","children":[
            {"id":"row","type":"section","children":[{"id":"go","type":"button","label":"Go"}]}]}),
        json!({"id":"go2","type":"button","label":"Out"}),
    ];
    let template = |each: &str, id: &str| {
        let copy = EachCopy {
            each_id: each.into(),
            key: "a".into(),
        };
        super::copy_template(&nodes, &copy, id).map(|node| node.json()["label"].clone())
    };
    assert_eq!(template("rows", "go"), Some(json!("Go")));
    assert_eq!(template("rows", "go2"), None);
    assert_eq!(template("row", "go"), None);
}

#[test]
fn an_input_cannot_sit_in_an_each() {
    let state = json!({"rows": []});
    let view = nodes(
        json!({"id":"e","type":"each","items":{"$state":"/rows"},"key":"/id",
        "children":[{"id":"c","type":"checkbox","label":"x"}]}),
    );
    assert!(
        check(&state, &view)
            .expect_err("input")
            .contains("cannot sit in an each")
    );
}

#[test]
fn a_reorderable_each_needs_literal_unique_keys() {
    let state = json!({"rows": [], "s": null});
    let each = |items: Value| {
        nodes(
            json!({"id":"e","type":"each","items":items,"key":"/id","is_reorderable":true,
            "sort":{"state":"/s","keys":{"name":{"path":"/name"}}},
            "children":[{"id":"p","type":"divider"}]}),
        )
    };
    let lit = json!({"$lit":[{"id":"a"},{"id":"b"}]});
    assert_eq!(check(&state, &each(lit.clone())), Ok(()));
    assert_eq!(
        super::order_ids(Node::new(&each(lit)[0])),
        Some(vec!["a".to_owned(), "b".to_owned()])
    );
    assert!(
        check(&state, &each(json!({"$state":"/rows"})))
            .expect_err("lit")
            .contains("literal")
    );
    let twice = json!({"$lit":[{"id":"a"},{"id":"a"}]});
    assert!(
        check(&state, &each(twice))
            .expect_err("dup")
            .contains("not unique")
    );
}

#[test]
fn a_sort_slot_is_declared() {
    let view = |slot: &str| {
        nodes(
            json!({"id":"e","type":"each","items":{"$lit":[]},"key":"/id",
            "sort":{"state":slot,"keys":{"name":{"path":"/name"}}},
            "children":[{"id":"p","type":"divider"}]}),
        )
    };
    let state = json!({"s": null});
    assert_eq!(check(&state, &view("/s")), Ok(()));
    assert!(
        check(&state, &view("/t"))
            .expect_err("slot")
            .contains("expr_state")
    );
}

#[test]
fn a_reorder_names_known_items() {
    let table = json!({"id":"t","type":"table","is_reorderable":true,
        "rows":[{"id":"a"},{"id":"b"}]});
    let reorder = |table: &Value, item: &str, before: Option<&str>| {
        super::reorder(Some(Node::new(table)), "t", item, before)
    };
    let moved = json!(reorder(&table, "b", Some("a")).expect("a move"));
    assert_eq!(
        moved,
        json!({"type":"reorder","seq":0,"at":0,"node_id":"t","item_id":"b","before_id":"a"})
    );
    let last = json!(reorder(&table, "b", None).expect("a move to the end"));
    assert_eq!(last["before_id"], Value::Null);
    let unknown = Err(ViewRefusal::UnknownItem);
    assert_eq!(reorder(&table, "z", None), unknown);
    assert_eq!(reorder(&table, "a", Some("a")), unknown);
    let fixed = json!({"id":"t","type":"table","rows":[{"id":"a"}]});
    let refused = Err(ViewRefusal::NotReorderable);
    assert_eq!(reorder(&fixed, "a", None), refused);
    let missing = super::reorder(None, "t", "a", None);
    assert_eq!(missing, Err(ViewRefusal::UnknownNode));
}

#[test]
fn a_local_button_sends_no_press() {
    let sends = |node: Value| Node::new(&node).sends_press();
    assert!(sends(json!({"type":"button"})));
    assert!(!sends(json!({"type":"button","is_local":true})));
    assert!(!sends(json!({"type":"paragraph"})));
}
