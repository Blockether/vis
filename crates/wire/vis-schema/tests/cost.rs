use serde_json::{Value, json};
use vis_schema::{Registry, validate};
use vis_testkit::heap::{Counting, used};

#[global_allocator]
static HEAP: Counting = Counting;

/// The gateway checks each call of a guest twice. An index of the meta-schemas for each check
/// takes 100 times longer than the check.
#[test]
fn a_check_does_not_read_the_meta_schemas_again() {
    let schema = json!({"type": "object", "required": ["name"], "properties": {
        "name": {"type": "string", "minLength": 1},
        "rows": {"type": "array", "items": {"type": "integer"}}
    }});
    let value = json!({"name": "x", "rows": [1, 2, 3]});
    // The first check reads them.
    validate(&schema, &value).unwrap();
    let (result, used) = used(|| validate(&schema, &value));
    result.unwrap();
    assert!(used.requests <= 20, "{used:?}");
}

/// The declaration of an extension follows hundreds of references into documents of 1 MB.
#[test]
fn a_check_against_shared_documents_does_not_read_them_again() {
    let document = json!({
        "$id": "https://vis.invalid/a.json",
        "$defs": {
            "name": {"type": "string", "pattern": "^[a-z]+$"},
            "row": {"oneOf": [
                {"type": "object", "required": ["id"], "properties": {"id": {"$ref": "#/$defs/name"}}},
                {"type": "array", "items": {"$ref": "b.json#/$defs/kind"}}
            ]}
        }
    });
    let other = json!({
        "$id": "https://vis.invalid/b.json",
        "$defs": {"kind": {"enum": ["a", "b", "c"]}}
    });
    let documents = [
        ("https://vis.invalid/a.json", &document),
        ("https://vis.invalid/b.json", &other),
    ];
    let registry = Registry::new(&documents).unwrap();
    let check = |value: &Value| {
        registry
            .validate("https://vis.invalid/a.json#/$defs/row", value, true)
            .unwrap()
    };
    check(&json!({"id": "x"})).unwrap();
    for value in [json!({"id": "x"}), json!(["a", "b", "c", "a", "b", "c"])] {
        let (result, used) = used(|| check(&value));
        result.unwrap();
        assert!(used.requests <= 10, "{used:?}");
    }
    assert_eq!(check(&json!({"id": "X"})).unwrap_err().len(), 3);
    assert!(
        registry
            .validate("https://vis.invalid/none", &json!(1), true)
            .is_none()
    );
}
