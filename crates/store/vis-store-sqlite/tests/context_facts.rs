use serde_json::{Map, Value, json};
use std::path::PathBuf;
use std::time::Instant;
use vis_store::{
    FinishTurn, FoldFacts, ForkSession, IterationStore, NewIteration, NewSession, NewTurn,
    PressureFacts, SessionStore, TurnStatus, TurnStore,
};
use vis_store_sqlite::SqliteStore;

struct Temp(PathBuf);

impl Temp {
    fn new(name: &str) -> Self {
        let path = std::env::temp_dir().join(format!("vis-facts-{name}-{}", std::process::id()));
        std::fs::create_dir(&path).unwrap();
        Self(path)
    }

    fn open(&self) -> SqliteStore {
        SqliteStore::open(&self.0).unwrap()
    }
}

impl Drop for Temp {
    fn drop(&mut self) {
        std::fs::remove_dir_all(&self.0).unwrap();
    }
}

fn session(db: &SqliteStore) -> String {
    db.session_create(&NewSession {
        root: "/work".into(),
        ..Default::default()
    })
    .unwrap()
}

fn turn(db: &SqliteStore, sid: &str) -> (String, String) {
    let id = db
        .turn_create(&NewTurn {
            session_id: sid.into(),
            ..Default::default()
        })
        .unwrap();
    let state = db.turn_states(&id).unwrap()[0].state_id.clone();
    (id, state)
}

fn finish(db: &SqliteStore, id: &str, state: &str) {
    let done = FinishTurn {
        status: Some(TurnStatus::Done),
        ..Default::default()
    };
    assert!(db.turn_finish_run(id, state, &done).unwrap());
}

#[derive(Clone, Debug, PartialEq)]
struct Facts {
    folds: FoldFacts,
    pressure: PressureFacts,
    shown: Map<String, Value>,
}

impl Facts {
    fn empty() -> Self {
        Self {
            folds: FoldFacts {
                revision: 0,
                intents: json!([]),
            },
            pressure: PressureFacts {
                measurement: None,
                stale: false,
            },
            shown: Map::new(),
        }
    }

    fn read(db: &SqliteStore, sid: &str) -> Self {
        Self {
            folds: db.session_folds(sid).unwrap(),
            pressure: db.session_pressure(sid).unwrap(),
            shown: db.session_reinspections(sid).unwrap(),
        }
    }

    fn append(&mut self, db: &SqliteStore, sid: &str, steps: &[Step]) {
        let (id, state) = turn(db, sid);
        let mut completed = 0;
        let success = NewIteration {
            turn_id: id.clone(),
            ..Default::default()
        };
        for step in steps {
            match *step {
                Measure(tokens) => {
                    let value = json!({"tokens":tokens});
                    assert!(db.save_pressure(&id, &state, &value).unwrap());
                    self.pressure.measurement = Some(value);
                    self.pressure.stale = false;
                }
                Fold(summary) => {
                    let intents = json!([{"summary":summary}]);
                    let prior = self.folds.revision;
                    assert!(db.save_folds(&id, &state, prior, &intents).unwrap());
                    self.folds.revision += 1;
                    self.folds.intents = intents;
                    self.pressure.stale = true;
                }
                Show(key, iteration) => {
                    assert!(iteration > completed);
                    for _ in completed + 1..iteration {
                        db.iteration_append(&success).unwrap();
                    }
                    assert!(db.save_reinspection(&id, &state, key, iteration).unwrap());
                    db.iteration_append(&success).unwrap();
                    completed = iteration;
                    self.shown
                        .insert(key.into(), json!({"turn_id":id,"iteration":iteration}));
                }
            }
            assert_eq!(&Self::read(db, sid), self, "{step:?}");
        }
        finish(db, &id, &state);
        assert_eq!(&Self::read(db, sid), self);
    }
}

#[derive(Debug)]
enum Step {
    Measure(u64),
    Fold(&'static str),
    Show(&'static str, u64),
}
use Step::*;

#[test]
fn sparse_turns_keep_each_fact_across_reopens() {
    let dir = Temp::new("sparse");
    let sid = session(&dir.open());
    let mut expected = Facts::empty();
    for steps in [
        &[Measure(81), Show("a", 1)][..],
        &[],
        &[Fold("first")],
        &[Show("b", 2)],
        &[],
        &[Measure(29)],
        &[Show("a", 3), Show("a", 4)],
        &[Fold("second"), Fold("third")],
        &[],
    ] {
        let db = dir.open();
        assert_eq!(Facts::read(&db, &sid), expected);
        expected.append(&db, &sid, steps);
    }
    assert_eq!(Facts::read(&dir.open(), &sid), expected);
}

#[test]
fn finished_and_superseded_runs_and_lost_fold_cas_change_nothing() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db);
    let mut expected = Facts::empty();
    expected.append(&db, &sid, &[Measure(50)]);
    let (id, old) = turn(&db, &sid);
    let reject = |state: &str| {
        let intents = json!([{"summary":"old"}]);
        assert!(!db.save_folds(&id, state, 0, &intents).unwrap());
        assert!(!db.save_pressure(&id, state, &json!({"tokens":99})).unwrap());
        assert!(!db.save_reinspection(&id, state, "late", 9).unwrap());
        assert_eq!(Facts::read(&db, &sid), expected);
    };
    finish(&db, &id, &old);
    reject(&old);
    let superseded = db.turn_retry(&id, None, None, None).unwrap().unwrap();
    let retry = db.turn_retry(&id, None, None, None).unwrap().unwrap();
    reject(&superseded);
    let intents = json!([{"summary":"retry"}]);
    assert!(db.save_folds(&id, &retry, 0, &intents).unwrap());
    assert!(
        db.save_pressure(&id, &retry, &json!({"tokens":12}))
            .unwrap()
    );
    assert!(db.save_reinspection(&id, &retry, "a", 1).unwrap());
    db.iteration_append(&NewIteration {
        turn_id: id.clone(),
        ..Default::default()
    })
    .unwrap();
    expected.folds = FoldFacts {
        revision: 1,
        intents,
    };
    expected.pressure.measurement = Some(json!({"tokens":12}));
    expected
        .shown
        .insert("a".into(), json!({"turn_id":id,"iteration":1}));
    assert_eq!(Facts::read(&db, &sid), expected);
    assert!(!db.save_folds(&id, &retry, 0, &json!([])).unwrap());
    assert_eq!(Facts::read(&db, &sid), expected);
    assert!(db.save_folds(&id, &retry, 1, &json!([])).unwrap());
    expected.folds.revision = 2;
    expected.folds.intents = json!([]);
    expected.pressure.stale = true;
    finish(&db, &id, &retry);
    assert_eq!(Facts::read(&db, &sid), expected);
}

#[test]
fn sibling_facts_do_not_shadow_the_common_parent() {
    let dir = Temp::new("siblings");
    let db = dir.open();
    let sid = session(&db);
    let trunk = db.session_states(&sid).unwrap()[0].state_id.clone();
    let fork = || {
        db.session_fork(
            &sid,
            &ForkSession {
                root: "/work".into(),
                ..Default::default()
            },
        )
        .unwrap()
        .unwrap()
    };
    let mut expected = Facts::empty();
    expected.append(&db, &sid, &[Measure(70), Fold("shared"), Show("a", 1)]);
    fork();
    let mut left = expected.clone();
    left.append(
        &db,
        &sid,
        &[Fold("left"), Measure(20), Show("a", 2), Show("b", 3)],
    );
    let right = fork();
    // The port can only fork the tip. Make the two children siblings.
    let conn = rusqlite::Connection::open(db.path().unwrap()).unwrap();
    assert_eq!(
        conn.execute(
            "UPDATE session_state SET parent_state_id=?1 WHERE id=?2",
            [&trunk, &right],
        )
        .unwrap(),
        1
    );
    drop(conn);
    drop(db);
    let db = dir.open();
    assert_eq!(Facts::read(&db, &sid), expected);
    expected.append(&db, &sid, &[Show("c", 1)]);
    expected.append(&db, &sid, &[Fold("right"), Measure(33)]);
    drop(db);
    assert_eq!(Facts::read(&dir.open(), &sid), expected);
}

#[test]
#[ignore = "measures first reads after reopening progressively longer histories"]
fn cold_reads_by_history_length() {
    for case in ["empty", "sparse"] {
        let dir = Temp::new(case);
        let sid = session(&dir.open());
        let mut expected = Facts::empty();
        let mut count = 0;
        if case == "sparse" {
            expected.append(
                &dir.open(),
                &sid,
                &[Measure(80), Fold("first"), Show("a", 1)],
            );
            count = 1;
        }
        for turns in [100, 1_000, 10_000] {
            let db = dir.open();
            for _ in count..turns {
                db.turn_create(&NewTurn {
                    session_id: sid.clone(),
                    status: Some(TurnStatus::Done),
                    ..Default::default()
                })
                .unwrap();
            }
            count = turns;
            drop(db);
            let mut samples = [0; 9];
            for sample in &mut samples {
                let db = dir.open();
                let start = Instant::now();
                let actual = Facts::read(&db, &sid);
                *sample = start.elapsed().as_nanos();
                assert_eq!(actual, expected);
            }
            samples.sort_unstable();
            println!(
                "BENCH facts {case} turns={turns} cold_median_ns={}",
                samples[4]
            );
        }
    }
}
