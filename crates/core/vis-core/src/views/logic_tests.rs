use super::check;
use crate::views::materialize;
use serde_json::{Value, json};

fn nodes(n: Value) -> Value {
    json!([n])
}

#[test]
fn a_view_without_logic_passes() {
    assert_eq!(
        check(
            &Value::Null,
            &nodes(json!({"id":"p","type":"paragraph","text":"x"}))
        ),
        Ok(())
    );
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
    assert!(check(&json!([1]), &json!([])).is_err());
    let big = json!({"s": "x".repeat(70_000)});
    assert!(check(&big, &json!([])).expect_err("size").contains("bytes"));
}

#[test]
fn the_logic_fixture_is_a_valid_view() {
    let text = include_str!("../../../../../contract/fixtures/live-logic.json");
    let fixture: Value = serde_json::from_str(text).expect("fixture");
    let view = &fixture["view"];
    let nodes =
        materialize::normalize_nodes(&view["nodes"], true).unwrap_or_else(|e| panic!("{e:?}"));
    assert_eq!(check(&view["state"], &nodes), Ok(()));
    assert!(materialize::matches("view", view));
}

#[test]
fn a_copy_id_finds_its_template() {
    let nodes = json!([{"id":"rows","type":"each","items":{"$lit":[]},"key":"/id","children":[
        {"id":"row","type":"section","children":[{"id":"go","type":"button","label":"Go"}]}]}]);
    let found = super::copy_template(&nodes, "rows/b/go").map(|n| n["label"].clone());
    assert_eq!(found, Some(json!("Go")));
    assert!(super::copy_template(&nodes, "rows//go").is_none());
    assert!(super::copy_template(&nodes, "other/b/go").is_none());
}
