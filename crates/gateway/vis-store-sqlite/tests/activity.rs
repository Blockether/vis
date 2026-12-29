use serde_json::{Value, json};
use vis_store::*;
use vis_store_sqlite::SqliteStore;

fn session(db: &SqliteStore) -> String {
    db.session_create(&NewSession {
        root: "/work".into(),
        ..Default::default()
    })
    .unwrap()
}

#[test]
fn page_is_owner_scoped_and_hides_receipts() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db);
    let other = session(&db);
    let owner = ActivityOwner {
        pid: Some(21),
        started_at: Some(22),
    };
    for (id, seq) in [("a", 1), ("b", 2), ("c", 3)] {
        let event = ActivityEdge {
            id,
            sequence: seq,
            phase: ActivityPhase::Start,
            owner,
        };
        let reducer = |_: Option<&Value>| Ok(json!({"show-start": id != "a"}));
        assert_eq!(
            db.activity_apply(&sid, "history", &event, &mut { reducer })
                .unwrap()
                .counts
                .running,
            seq.cast_unsigned()
        );
        assert!(
            db.activity_apply(&sid, "history", &event, &mut { reducer })
                .is_err()
        );
        assert!(
            db.activity_apply(&other, "history", &event, &mut { reducer })
                .is_err()
        );
    }
    let page = db
        .activity_records(&sid, "history", 0, 1, &mut |_| true)
        .unwrap()
        .unwrap();
    assert_eq!(page.records[0].id, "b");
    assert_eq!(page.next_after, Some(2));
    assert!(
        db.activity_records(&other, "history", 0, 1, &mut |_| true)
            .unwrap()
            .is_none()
    );
}
