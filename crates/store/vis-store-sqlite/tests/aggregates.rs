use serde_json::json;
use vis_store::codec::encode_aggregate_key;
use vis_store::*;
use vis_store_sqlite::SqliteStore;

#[test]
fn aggregate_identifiers_sort_and_content_stays_json() {
    let key = json!({"z": [3, 2], "a": "café/a"});
    assert_eq!(
        encode_aggregate_key(&key).unwrap(),
        r#"{"a":"café/a","z":[3,2]}"#
    );
    let content = json!({"a": true, "nested": {"b": [1, 2.5, null]}});
    let db = SqliteStore::memory().unwrap();
    let input = NewAggregate {
        extension_id: "test".into(),
        aggregate_key: key,
        kind: json!("graph/edge"),
        content: Some(content.clone()),
        index_data: Some(json!({"source":"core/run"})),
        scope: AggregateScope::default(),
    };
    let created = db.extension_aggregate_create(&input).unwrap();
    assert_eq!(created.kind, "graph/edge");
    assert_eq!(created.content, Some(content));
    assert!(db.extension_aggregate_create(&input).is_err());
    let updated = db
        .extension_aggregate_swap(
            &NewAggregate {
                index_data: None,
                ..input
            },
            |_| Ok(Some(json!("replaced"))),
        )
        .unwrap();
    assert_eq!(updated.id, created.id);
    assert_eq!(updated.index_data, created.index_data);
    assert_eq!(updated.content, Some(json!("replaced")));
    let f = AggregateFilter {
        index_data: [("source".into(), "core/run".into())].into(),
        ..Default::default()
    };
    assert_eq!(db.extension_aggregate_list(&f).unwrap(), vec![updated]);
    assert_eq!(db.extension_aggregate_delete(&f).unwrap(), 1);
    assert!(db.extension_aggregate_get(&f).unwrap().is_none());
}
