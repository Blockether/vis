use serde_json::{Value, json};
use vis_contract::content::Block;

/// A block of a stored reply may hold keys that its type does not know. One of them can have the
/// name of a field of another block, with a value of another type.
#[test]
fn a_block_stays_when_it_holds_a_key_of_another_block() {
    let read = |mut block: Value| {
        let expected = block.clone();
        let fields = block.as_object_mut().unwrap();
        for (key, value) in [
            ("code", json!(404)),
            ("attempts", json!("three")),
            ("retryable", json!({"after": 5})),
            ("media_type", json!(null)),
            ("visibility", json!("everywhere")),
        ] {
            fields.entry(key).or_insert(value);
        }
        let blocks = Block::read_all(json!([block])).unwrap();
        assert_eq!(serde_json::to_value(blocks).unwrap(), json!([expected]));
    };
    read(json!({"id": "a", "type": "prose", "markdown": "x"}));
    read(json!({"id": "a", "type": "speech", "text": "x"}));
    read(json!({"id": "a", "type": "code", "text": "x", "language": "rust"}));
}
