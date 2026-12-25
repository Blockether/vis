use serde_json::json;
use vis_contract::gateway::StepError;
use vis_store::{
    FinishTurn, IterationStore, NewIteration, NewSession, NewTurn, SessionStore, TurnStateId,
    TurnStatus, TurnStore,
};
use vis_store_sqlite::SqliteStore;

fn session(db: &SqliteStore) -> String {
    db.session_create(&NewSession {
        root: "/work".into(),
        ..Default::default()
    })
    .unwrap()
}

fn turn(db: &SqliteStore, sid: &str) -> (String, TurnStateId) {
    let id = db
        .turn_create(&NewTurn {
            session_id: sid.into(),
            ..Default::default()
        })
        .unwrap();
    let state = db.turn_states(&id).unwrap()[0].state_id.clone();
    (id, state)
}

fn append(db: &SqliteStore, id: &str, failed: bool) {
    db.iteration_append(&NewIteration {
        turn_id: id.into(),
        error: failed.then(|| StepError::new("failed")),
        ..Default::default()
    })
    .unwrap();
}

#[test]
fn only_the_live_run_can_expose_a_pending_show() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db);
    let (id, state) = turn(&db, &sid);
    assert!(db.save_reinspection(&id, &state, "pending", 1).unwrap());
    assert!(db.save_reinspection(&id, &state, "future", 3).unwrap());
    assert_eq!(db.session_reinspections(&sid).unwrap().len(), 1);
    let done = FinishTurn {
        status: Some(TurnStatus::Done),
        ..Default::default()
    };
    assert!(db.turn_finish_run(&id, &state, &done).unwrap());
    assert!(db.session_reinspections(&sid).unwrap().is_empty());
}

#[test]
fn retry_cannot_claim_the_same_iteration_or_inherit_pending_images() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db);
    let (id, old) = turn(&db, &sid);
    assert!(db.save_reinspection(&id, &old, "old", 1).unwrap());
    append(&db, &id, false);
    let retry = db.turn_retry(&id, None, None, None).unwrap().unwrap();
    assert!(db.session_reinspections(&sid).unwrap().is_empty());
    assert!(db.save_reinspection(&id, &retry, "new", 1).unwrap());
    append(&db, &id, false);
    let shown = db.session_reinspections(&sid).unwrap();
    assert_eq!(shown.len(), 1);
    assert_eq!(shown["new"], json!({"turn_id":id,"iteration":1}));
}

#[test]
fn pending_and_failed_shows_keep_the_last_success_across_and_within_turns() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db);
    let (first, state) = turn(&db, &sid);
    assert!(db.save_reinspection(&first, &state, "photo", 1).unwrap());
    append(&db, &first, false);
    let shown = || db.session_reinspections(&sid).unwrap()["photo"].clone();
    let (next, state) = turn(&db, &sid);
    assert!(db.save_reinspection(&next, &state, "photo", 1).unwrap());
    assert_eq!(shown(), json!({"turn_id":first,"iteration":1}));
    append(&db, &next, true);
    assert_eq!(shown(), json!({"turn_id":first,"iteration":1}));
    assert!(db.save_reinspection(&next, &state, "photo", 2).unwrap());
    append(&db, &next, false);
    for position in 3..=4 {
        assert!(
            db.save_reinspection(&next, &state, "photo", position)
                .unwrap()
        );
        assert_eq!(shown(), json!({"turn_id":next,"iteration":2}));
        append(&db, &next, true);
        assert_eq!(shown(), json!({"turn_id":next,"iteration":2}));
    }
}

#[test]
fn each_turn_stores_only_its_own_images() {
    let path = std::env::temp_dir().join(format!("vis-image-deltas-{}", std::process::id()));
    std::fs::create_dir(&path).unwrap();
    let db = SqliteStore::open(&path).unwrap();
    let sid = session(&db);
    for index in 0..32 {
        let (id, state) = turn(&db, &sid);
        assert!(
            db.save_reinspection(&id, &state, &format!("photo-{index}"), 1)
                .unwrap()
        );
        append(&db, &id, false);
    }
    let conn = rusqlite::Connection::open(db.path().unwrap()).unwrap();
    let entries: usize = conn
        .query_row(
            "SELECT count(*) FROM session_turn_state s, json_each(s.image_reinspections)",
            [],
            |row| row.get(0),
        )
        .unwrap();
    let shown = db.session_reinspections(&sid).unwrap();
    drop(conn);
    drop(db);
    std::fs::remove_dir_all(path).unwrap();
    assert_eq!(shown.len(), 32);
    assert_eq!(entries, 32);
}
