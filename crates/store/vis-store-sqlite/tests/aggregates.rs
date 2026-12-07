use serde_json::json;
use vis_codec::storage::StoredValue as S;
use vis_store::codec::encode_aggregate_key;
use vis_store::*;
use vis_store_sqlite::SqliteStore;

#[test]
fn aggregate_identifiers_sort_and_rich_content_stays_typed() {
    let key = S::Map(vec![
        (
            S::String("z".into()),
            S::Set(vec![S::Integer(3), S::Integer(2)]),
        ),
        (S::Keyword(None, "a".into()), S::String("café/a".into())),
    ]);
    assert_eq!(
        encode_aggregate_key(&key).unwrap(),
        r#"{"a":"café/a","z":[2,3]}"#
    );
    let collision = S::Map(vec![
        (S::String("a".into()), S::Bool(true)),
        (S::Keyword(None, "a".into()), S::Bool(false)),
    ]);
    assert!(matches!(
        encode_aggregate_key(&collision),
        Err(Error::Codec(error)) if matches!(
            error.downcast_ref::<vis_codec::wire::Error>(),
            Some(vis_codec::wire::Error::AggregateKeyConflict(_))
        )
    ));
    assert!(encode_aggregate_key(&S::Ratio("2".into(), "3".into())).is_err());
    assert!(encode_aggregate_key(&S::F64(f64::NAN.to_bits())).is_err());
    let db = SqliteStore::memory().unwrap();
    let input = NewAggregate {
        extension_id: "test".into(),
        aggregate_key: key,
        kind: S::Keyword(Some("graph".into()), "edge".into()),
        content: Some(collision.clone()),
        index_data: Some(json!({"source":"core/run"})),
        scope: AggregateScope::default(),
    };
    let created = db.extension_aggregate_create(&input).unwrap();
    assert_eq!(created.kind, "graph/edge");
    assert_eq!(created.content, Some(collision));
    assert!(db.extension_aggregate_create(&input).is_err());
    let updated = db
        .extension_aggregate_swap(
            &NewAggregate {
                index_data: None,
                ..input
            },
            |_| Ok(Some(S::Bytes(vec![0, 255]))),
        )
        .unwrap();
    assert_eq!(updated.id, created.id);
    assert_eq!(updated.index_data, created.index_data);
    assert_eq!(updated.content, Some(S::Bytes(vec![0, 255])));
    let f = AggregateFilter {
        index_data: [("source".into(), "core/run".into())].into(),
        ..Default::default()
    };
    assert_eq!(db.extension_aggregate_list(&f).unwrap(), vec![updated]);
    assert_eq!(db.extension_aggregate_delete(&f).unwrap(), 1);
    assert!(db.extension_aggregate_get(&f).unwrap().is_none());
}
