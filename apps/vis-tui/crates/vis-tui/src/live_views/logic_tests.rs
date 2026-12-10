use super::*;

#[test]
fn replay_client_logic() {
    let fixture: Value = serde_json::from_str(include_str!(
        "../../../../../../contract/fixtures/live-logic.json"
    ))
    .expect("live logic fixture");
    let mut pane = Pane::opened(fixture["view"].clone());
    for (i, step) in items(&fixture["steps"]).iter().enumerate() {
        if let Some(id) = step["input"]["press"].as_str() {
            assert!(pane.press(id, 0), "step {i}: {id}");
        }
        if let [tabs, child] = items(&step["input"]["tab"]) {
            assert!(pane.switch_tab(text(tabs), text(child), 0));
        }
        let visible: Vec<_> = model::walk(&pane.view["nodes"]).map(|n| &n["id"]).collect();
        assert_eq!(
            visible,
            items(&step["visible"]).iter().collect::<Vec<_>>(),
            "step {i}"
        );
        let logic = pane.logic.as_ref().expect("logic");
        for (key, value) in step["state"].as_object().into_iter().flatten() {
            assert_eq!(&logic.state[key], value, "step {i}: {key}");
        }
        for (id, fields) in step["fields"].as_object().expect("fields") {
            let node = model::node_at(&pane.view, id);
            for (key, value) in fields.as_object().expect("node fields") {
                let got = node
                    .and_then(|n| n.get(key))
                    .or_else(|| logic.bound(id, key));
                assert_eq!(got, Some(value), "step {i}: {id}.{key}");
            }
        }
    }
}

#[test]
fn a_patch_can_change_a_hidden_node_without_resetting_state() {
    use serde_json::json;
    let mut pane = Pane::opened(
        json!({"id":"view", "seq":0, "state":{"open":true}, "nodes":[
            {"id":"button", "type":"button", "label":"Toggle", "on":[{"$toggle":"/open"}]},
            {"id":"message", "type":"paragraph", "text":"Old", "when":{"$state":"/open"}}
        ]}),
    );
    assert!(pane.press("button", 0));
    assert!(model::node_at(&pane.view, "message").is_none());
    pane.patch(&json!({"view_id":"view", "seq":1, "ops":[{"op":"set", "node_id":"message", "text":"New"}]})).expect("patch hidden node");
    assert!(model::node_at(&pane.view, "message").is_none());
    assert!(pane.press("button", 0));
    assert_eq!(
        model::node_at(&pane.view, "message").expect("visible")["text"],
        "New"
    );
    assert_eq!(pane.view["seq"], 1);
}

#[test]
fn a_copy_uses_its_item_and_index_and_keeps_enum_fallback() {
    use serde_json::json;
    let mut pane = Pane::opened(json!({"state":{"chosen":"", "index":null}, "nodes":[
        {"id":"rows", "type":"each", "key":"/id", "items":{"$lit":[{"id":"a"}, {"id":"b"}]}, "children":[
            {"id":"pick/item", "type":"button", "label":"Pick", "variant":"primary", "bind":{"variant":"not-a-variant"},
            "on":[{"$set":["/chosen", {"$item":"/id"}]}, {"$set":["/index", {"$index":true}]}]}
        ]}
    ]}));
    assert!(pane.press("rows/b/pick/item", 0));
    let picked = model::node_at(&pane.view, "rows/b/pick/item").expect("keyed id");
    assert_eq!(picked["variant"], "primary");
    let logic = pane.logic.expect("logic");
    assert_eq!(logic.state, json!({"chosen":"b", "index":1}));
    assert_eq!(logic.source["state"], json!({"chosen":"", "index":null}));
}

#[test]
fn null_progress_binding_keeps_the_authored_value() {
    let pane = Pane::opened(serde_json::json!({"nodes":[
        {"id":"progress", "type":"progress", "value":42, "bind":{"value":null}}
    ]}));
    let progress = model::node_at(&pane.view, "progress").expect("progress");
    assert_eq!(progress.get("value"), Some(&Value::from(42)));
}

#[test]
fn tab_choices_do_not_use_the_copy_budget() {
    use serde_json::json;
    let mut children: Vec<_> = (0..8)
        .map(|i| json!({"id":format!("paragraph-{i}"), "type":"paragraph", "text":"Body"}))
        .collect();
    children.push(json!({"id":"tabs", "type":"tabs", "children":[
        {"id":"tab-a", "type":"section", "label":"A"},
        {"id":"tab-b", "type":"section", "label":"B"},
        {"id":"tab-c", "type":"section", "label":"C"},
    ]}));
    let rows: Vec<_> = (0..500).map(|i| json!({"id":i})).collect();
    let pane = Pane::opened(json!({"nodes":[
        {"id":"rows", "type":"each", "key":"/id", "items":{"$lit":rows}, "children":children}
    ]}));
    assert!(model::node_at(&pane.view, "rows/499/tab-a").is_some());
    assert_eq!(
        pane.tabs("rows/499/tabs").expect("last tabs").choices.len(),
        3
    );
}

#[test]
fn each_sort_keeps_ties_and_missing_keys_in_owner_order() {
    use serde_json::json;
    let pane = Pane::opened(
        json!({"state":{"slot":{"by":"score", "dir":"desc"}}, "nodes":[
            {"id":"rows", "type":"each", "key":"/id", "sort":{"state":"/slot", "keys":{"score":{"path":"/score", "kind":"number"}}},
                "items":{"$lit":[{"id":"missing"}, {"id":"low", "score":2}, {"id":"other-kind", "score":"99"},
                    {"id":"high", "score":10}, {"id":"tie", "score":10.0}]},
                "children":[{"id":"idx", "type":"paragraph", "bind":{"text":{"$text":[{"$index":true}]}}}]}
        ]}),
    );
    let indices: Vec<_> = pane
        .view
        .get("nodes")
        .into_iter()
        .flat_map(model::walk)
        .filter_map(|n| n.get("text").and_then(Value::as_str))
        .collect();
    assert_eq!(indices, ["3", "4", "1", "0", "2"]);
}

#[test]
fn table_order_and_local_sort_are_stable_with_blank_cells_last() {
    use serde_json::json;
    let mut pane = Pane::opened(
        json!({"nodes":[{"id":"t", "type":"table", "is_sortable":true,
            "columns":[{"id":"score", "label":"Score"}, {"id":"text", "label":"Text"}],
            "order":"newest-first", "rows":[{"id":"a", "cells":["2", "～"]}, {"id":"b", "cells":["10", "😀"]},
                {"id":"c", "cells":["2", "😀"]}, {"id":"blank", "cells":["", ""]}]}
        ]}),
    );
    fn current(pane: &Pane) -> Vec<&str> {
        let node = model::node_at(&pane.view, "t").expect("table");
        model::ordered_rows(node, pane.table_sort(node))
            .iter()
            .filter_map(|n| n.get("id")?.as_str())
            .collect()
    }
    assert_eq!(current(&pane), ["blank", "c", "b", "a"]);
    assert!(pane.cycle_table_sort("t"));
    assert_eq!(current(&pane), ["a", "c", "b", "blank"]);
    assert!(pane.cycle_table_sort("t"));
    assert_eq!(current(&pane), ["b", "a", "c", "blank"]);
    assert!(pane.cycle_table_sort("t"));
    assert_eq!(current(&pane), ["b", "c", "a", "blank"]);
    let mut authored = model::node_at(&pane.view, "t").expect("table").clone();
    authored["order"] = json!({"by":"score", "dir":"desc"});
    assert_eq!(
        model::ordered_rows(&authored, None)
            .iter()
            .filter_map(|n| n.get("id")?.as_str())
            .collect::<Vec<_>>(),
        ["b", "a", "c", "blank"]
    );
}

#[test]
fn table_sort_matches_javascript_number_for_large_radix_cells() {
    use serde_json::json;
    let mut node = json!({"type":"table", "columns":[{"id":"number"}],
    "order":{"by":"number"}, "rows":[
        {"id":"round-up", "cells":["0x200000000000011"]},
        {"id":"base", "cells":["0x200000000000000"]},
        {"id":"tie", "cells":["144115188075855900"]},
        {"id":"small", "cells":["\u{feff}0b11\u{a0}"]},
        {"id":"blank", "cells":["\u{feff}"]}
    ]});
    let ids = |node: &Value, local: Option<&model::TableSort>| {
        model::ordered_rows(node, local)
            .iter()
            .map(|row| row["id"].clone())
            .collect::<Vec<_>>()
    };
    assert_eq!(
        ids(&node, None),
        ["small", "base", "round-up", "tie", "blank"]
    );
    let local = model::TableSort {
        by: "number".into(),
        descending: true,
    };
    assert_eq!(
        ids(&node, Some(&local)),
        ["round-up", "tie", "base", "small", "blank"]
    );
    node["order"] = json!("insertion");
    assert_eq!(
        ids(&node, None),
        ["round-up", "base", "tie", "small", "blank"]
    );
}
