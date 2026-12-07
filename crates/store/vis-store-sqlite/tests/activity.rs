use std::collections::BTreeSet;
use vis_codec::storage::StoredValue as S;
use vis_store_sqlite::*;

fn session(db: &SqliteStore) -> String {
    let ws = db
        .workspace_insert(&NewWorkspace {
            repo_id: "repo".into(),
            root: "/work".into(),
            ..Default::default()
        })
        .unwrap();
    db.session_create(&NewSession {
        workspace_id: ws.id,
        ..Default::default()
    })
    .unwrap()
}

#[test]
fn page_is_owner_scoped_and_settlement_preserves_hidden_receipts() {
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
        let reducer = |_: Option<&S>| {
            Ok(S::Map(vec![(
                S::Keyword(None, "show-start".into()),
                S::Bool(id != "a"),
            )]))
        };
        assert_eq!(
            db.activity_apply(&sid, "history", &event, reducer)
                .unwrap()
                .counts
                .running,
            seq
        );
        assert!(db.activity_apply(&sid, "history", &event, reducer).is_err());
        assert!(
            db.activity_apply(&other, "history", &event, reducer)
                .is_err()
        );
    }
    let page = db
        .activity_records(&sid, "history", 0, 1, |_| true)
        .unwrap()
        .unwrap();
    assert_eq!(page.records[0].id, "b");
    assert_eq!(page.next_after, Some(2));
    assert_eq!(
        db.activity_running_owners().unwrap(),
        [("history".into(), owner)]
    );
    assert!(
        db.activity_records(&other, "history", 0, 1, |_| true)
            .unwrap()
            .is_none()
    );
    let only = ActivitySelection {
        only: Some(BTreeSet::from(["a".into()])),
        ..Default::default()
    };
    let counts = db
        .activity_settle("history", ActivityState::Failed, "owner stopped", &only)
        .unwrap()
        .unwrap();
    assert_eq!(counts.counts.running, 2);
    assert_eq!(counts.counts.failed, 1);
    assert_eq!(counts.revision, 4);
    let page = db
        .activity_records(&sid, "history", 0, 4, |_| true)
        .unwrap()
        .unwrap();
    assert_eq!(page.records[0].id, "a");
    assert_eq!(page.records[0].state, ActivityState::Failed);
    assert_eq!(
        db.activity_settle("history", ActivityState::Failed, "repeat", &only)
            .unwrap(),
        Some(counts)
    );
    let end = db
        .activity_settle(
            "history",
            ActivityState::Cancelled,
            "owner stopped",
            &ActivitySelection::default(),
        )
        .unwrap()
        .unwrap();
    assert_eq!(end.state, ActivityState::Failed);
    assert_eq!(end.counts.cancelled, 2);
    assert!(db.activity_running_owners().unwrap().is_empty());
}
