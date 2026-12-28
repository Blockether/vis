use serde_json::json;
use vis_schema::validate;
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
