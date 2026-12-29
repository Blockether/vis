use rusqlite::Connection;
use vis_contract::folds::Intent;
use vis_store::{FoldFacts, TurnStore};
use vis_store_sqlite::SqliteStore;

fn legacy_history(db: &Connection) {
    db.execute_batch(
        r#"DROP TABLE session_fold_event;
           ALTER TABLE session_turn_state ADD COLUMN fold_intents TEXT;
           CREATE INDEX idx_turn_fact_fold_intents
             ON session_turn_state(fact_branch, fact_position, version)
             WHERE fact_branch IS NOT NULL AND fold_intents IS NOT NULL;
           DROP TRIGGER trg_turn_fact_ai;
           DROP TRIGGER trg_turn_fact_au;
           CREATE TRIGGER trg_turn_fact_ai AFTER INSERT ON session_turn_state
           WHEN NEW.fold_intents IS NOT NULL OR NEW.fold_revision IS NOT NULL
             OR NEW.pressure_measurement IS NOT NULL OR NEW.pressure_stale IS NOT NULL
             OR NEW.image_reinspections IS NOT NULL
           BEGIN
             UPDATE session_turn_state SET (fact_branch, fact_position) = (
               SELECT session_state_id, position FROM session_turn_soul
               WHERE id = NEW.session_turn_soul_id
             ) WHERE rowid = NEW.rowid;
           END;
           CREATE TRIGGER trg_turn_fact_au AFTER UPDATE OF session_turn_soul_id,
             fold_intents, fold_revision, pressure_measurement, pressure_stale,
             image_reinspections ON session_turn_state
           WHEN NEW.fact_branch IS NULL OR NEW.session_turn_soul_id <> OLD.session_turn_soul_id
           BEGIN
             UPDATE session_turn_state SET (fact_branch, fact_position) = (
               SELECT session_state_id, position FROM session_turn_soul
               WHERE id = NEW.session_turn_soul_id
             ) WHERE rowid = NEW.rowid;
           END;
           UPDATE vis_schema SET generation=42 WHERE id=1;
           INSERT INTO session_soul(id,created_at) VALUES('session',0);
           INSERT INTO session_root(id,root,created_at) VALUES('p','/',0),('l','/',1),('r','/',2);
           INSERT INTO session_state(id,session_soul_id,root_id,version,parent_state_id,created_at)
           VALUES('base','session','p',0,NULL,0),('left','session','l',1,'base',1),
                 ('right','session','r',2,'base',2);
           INSERT INTO session_turn_soul(id,session_state_id,position,created_at)
           VALUES('a','base',1,0),('b','left',1,1),('c','right',1,2),('d','right',2,5);
           INSERT INTO session_turn_state(id,session_turn_soul_id,version,status,created_at,
                                          fold_revision,fold_intents)
           VALUES('start','a',0,'done',0,3,'[{"issued_turn":1,"gist":"A","scopes":[]},{"issued_turn":1,"gist":"B","scopes":[]},{"issued_turn":1,"gist":"C","scopes":[]}]'),
                 ('clear','b',0,'done',1,4,'[]'),
                 ('replace','c',0,'done',2,4,'[{"issued_turn":1,"gist":"B","scopes":[]},{"issued_turn":1,"gist":"D","scopes":[]}]'),
                 ('duplicate','c',1,'done',3,5,'[{"issued_turn":1,"gist":"B","scopes":[]},{"issued_turn":1,"gist":"D","scopes":[]}]'),
                 ('shrink','c',2,'done',4,NULL,'[{"issued_turn":1,"gist":"D","scopes":[]}]'),
                 ('empty','d',0,'done',5,NULL,NULL);"#,
    )
    .unwrap();
}

#[test]
fn migration_preserves_each_branch_and_inherits_missing_revisions() {
    let dir = std::env::temp_dir().join(format!("vis-fold-migrate-{}", std::process::id()));
    std::fs::create_dir(&dir).unwrap();
    let store = SqliteStore::open(&dir).unwrap();
    let path = store.path().unwrap().to_owned();
    drop(store);
    legacy_history(&Connection::open(&path).unwrap());

    let store = SqliteStore::open(&dir).unwrap();
    let db = Connection::open(path).unwrap();
    let check = |revision, gists: &[&str]| {
        let intent = |gist: &&str| Intent {
            issued_turn: 1,
            gist: Some((*gist).into()),
            ..Intent::default()
        };
        let intents = gists.iter().map(intent).map(Some).collect();
        assert_eq!(
            store.session_folds("session").unwrap(),
            FoldFacts { revision, intents }
        );
    };
    check(5, &["D"]);
    let duplicates: i64 = db
        .query_row(
            "SELECT count(*) FROM session_fold_event WHERE state_id='duplicate'",
            [],
            |row| row.get(0),
        )
        .unwrap();
    assert_eq!(duplicates, 0);

    // Select each older head without changing its ancestry.
    db.execute("UPDATE session_state SET version=3 WHERE id='left'", [])
        .unwrap();
    check(4, &[]);
    db.execute("UPDATE session_state SET version=4 WHERE id='base'", [])
        .unwrap();
    check(3, &["A", "B", "C"]);
    drop(db);
    drop(store);
    std::fs::remove_dir_all(dir).unwrap();
}
