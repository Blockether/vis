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
