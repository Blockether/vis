use serde_json::{Value, json};
use vis_store::*;
use vis_store_sqlite::SqliteStore;

#[test]
fn a_put_replaces_the_row_of_the_same_key_and_scope() {
    let db = SqliteStore::memory().unwrap();
    let kind = AggregateKind::State("test");
    let put = |value: &Value| {
        let mut row = NewAggregate::state("test", "caf\u{e9}/a".into(), value).unwrap();
        row.index = Some(AggregateIndex {
            idempotency_key: Some("core/run".into()),
            ..Default::default()
        });
        db.extension_aggregate_put(&row).unwrap();
    };
    put(&json!({"nested": {"b": [1, 2.5, null]}, "a": true}));
    let f = AggregateFilter {
        key: Some("caf\u{e9}/a"),
        index: Some(IndexedBy::IdempotencyKey("core/run")),
        ..AggregateFilter::of(kind)
    };
    let created = db.extension_aggregate_get(&f).unwrap().unwrap();
    assert_eq!(created.key.as_deref(), f.key);
    assert_eq!(
        created.content.as_deref(),
        Some(r#"{"a":true,"nested":{"b":[1,2.5,null]}}"#)
    );
    put(&json!("replaced"));
    let updated = db.extension_aggregate_list(&f).unwrap();
    assert_eq!(updated.len(), 1);
    assert_eq!(updated[0].created_at, created.created_at);
    assert_eq!(updated[0].index, created.index);
    assert_eq!(updated[0].content.as_deref(), Some(r#""replaced""#));
    assert_eq!(db.extension_aggregate_delete(&f).unwrap(), 1);
    assert!(db.extension_aggregate_get(&f).unwrap().is_none());
}
