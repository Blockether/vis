//! The nodes of a view keep what their owner sent.

use serde_json::{Value, json};
use vis_contract::view::{Component, ComponentWord};

fn read(node: &Value) -> Result<Component, String> {
    let from_text = serde_json::from_str::<Component>(&node.to_string());
    let from_tree = serde_json::from_value::<Component>(node.clone());
    match (from_text, from_tree) {
        (Ok(text), Ok(tree)) => {
            assert_eq!(text, tree);
            Ok(text)
        }
        (Err(text), Err(_)) => Err(text.to_string()),
        (text, tree) => panic!("{text:?} and {tree:?}"),
    }
}

/// Vis writes the word first. An owner can write it anywhere.
#[test]
fn the_word_of_a_node_can_stand_anywhere() {
    let children = json!([{"id": "p", "text": "One", "type": "paragraph"}]);
    let first = json!({"type": "flex", "id": "f", "direction": "row", "children": children});
    let last = json!({"id": "f", "direction": "row", "children": children, "type": "flex"});
    let node = read(&first).unwrap();
    assert_eq!(read(&last).unwrap(), node);
    assert_eq!(node.word(), ComponentWord::Flex);
    assert_eq!(node.children()[0].word(), ComponentWord::Paragraph);
    assert_eq!(serde_json::to_value(&node).unwrap(), first);
}

#[test]
fn a_node_keeps_the_kind_of_each_number() {
    let values = [json!(1), json!(1.0), json!(0.1), json!(-3)];
    let series = json!([{"id": "s", "label": "S", "values": values}]);
    let chart = json!({"type": "chart", "id": "c", "kind": "bar", "series": series});
    let text = serde_json::to_string(&read(&chart).unwrap()).unwrap();
    assert!(text.contains("\"values\":[1,1.0,0.1,-3]"), "{text}");
}

#[test]
fn a_node_needs_a_known_word() {
    for (node, why) in [
        (json!({"id": "a"}), "missing field `type`"),
        (json!({"id": "a", "type": "oracle"}), "oracle"),
        (
            json!({"type": "paragraph", "id": "a"}),
            "missing field `text`",
        ),
        (json!(["paragraph"]), "an object with the field `type`"),
    ] {
        let error = read(&node).unwrap_err();
        assert!(error.contains(why), "{error}");
    }
}
