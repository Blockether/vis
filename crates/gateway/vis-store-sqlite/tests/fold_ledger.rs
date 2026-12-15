use serde_json::{Value, json};
use std::path::PathBuf;
use std::time::Instant;
use vis_store::{FinishTurn, NewSession, NewTurn, SessionStore, TurnStatus, TurnStore};
use vis_store_sqlite::SqliteStore;

struct Temp(PathBuf);

impl Temp {
    fn new(name: &str) -> Self {
        let path = std::env::temp_dir().join(format!("vis-ledger-{name}-{}", std::process::id()));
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

#[derive(Clone, Default)]
struct Oracle {
    revision: u64,
    live: Vec<(u64, Value)>,
}

impl Oracle {
    fn check(&self, db: &SqliteStore, sid: &str) {
        let facts = db.session_folds(sid).unwrap();
        assert_eq!(facts.revision, self.revision);
        let intents = self.live.iter().map(|(_, intent)| intent.clone()).collect();
        assert_eq!(facts.intents, Value::Array(intents));
        assert_eq!(db.fold_head(sid).unwrap().0, self.revision);
    }

    fn batch(&mut self, db: &SqliteStore, sid: &str, seed: &mut u64) -> String {
        let (id, mut state) = turn(db, sid);
        for step in 0..32 {
            let head = db.fold_head(sid).unwrap();
            if step == 12 || step == 24 {
                let retry = db.turn_retry(&id, None, None, None).unwrap().unwrap();
                assert!(
                    db.append_fold(&id, &state, head, &[], &json!({}))
                        .unwrap()
                        .is_none()
                );
                assert_eq!(db.fold_head(sid).unwrap(), head);
                state = retry;
            }
            *seed = seed.wrapping_mul(6_364_136_223_846_793_005).wrapping_add(1);
            let mask = (1_u64 << (*seed >> 58)) | (1_u64 << ((*seed >> 32) & 63));
            let intent = json!({"summary":format!("{sid}-{}", self.revision)});
            let removed: Vec<_> = self
                .live
                .iter()
                .enumerate()
                .filter_map(|(i, (bits, _))| (bits & mask != 0).then_some(i))
                .collect();
            let next = db
                .append_fold(&id, &state, head, &removed, &intent)
                .unwrap()
                .unwrap();
            self.live.retain(|(bits, _)| bits & mask == 0);
            self.live.push((mask, intent.clone()));
            self.revision += 1;
            assert_eq!(next, db.fold_head(sid).unwrap());
            assert!(next.1 > head.1);
            assert!(db.session_pressure(sid).unwrap().stale);
            let measurement = json!({"tokens":self.revision});
            assert!(db.save_pressure(&id, &state, &measurement).unwrap());
            assert!(
                db.append_fold(&id, &state, head, &[], &intent)
                    .unwrap()
                    .is_none()
            );
            assert!(!db.session_pressure(sid).unwrap().stale);
            assert_eq!(db.fold_head(sid).unwrap(), next);
            self.check(db, sid);
        }
        finish(db, &id, &state);
        id
    }
}

#[test]
fn overlapping_folds_survive_retries_prefix_forks_and_reopen() {
    let dir = Temp::new("overlap");
    let db = dir.open();
    let sid = session(&db);
    let mut seed = 42;
    let mut parent = Oracle::default();
    assert_eq!(db.fold_head(&sid).unwrap(), (0, 0));
    let through = parent.batch(&db, &sid, &mut seed);
    let mut child = parent.clone();
    parent.batch(&db, &sid, &mut seed);
    let head = db.fold_head(&sid).unwrap();
    let fork = db
        .session_fork_with_state(&sid, &through, "/fork", &mut |_, _| Ok(()))
        .unwrap()
        .unwrap();
    child.check(&db, &fork);
    drop(db);
    let db = dir.open();
    child.check(&db, &fork);
    child.batch(&db, &fork, &mut seed);
    assert_eq!(db.fold_head(&sid).unwrap(), head);
    parent.check(&db, &sid);
    drop(db);
    child.check(&dir.open(), &fork);
}

#[test]
#[ignore = "measures cold replay after replacing every rank once"]
fn cold_fold_replay_after_single_replacements() {
    for n in [1_000_usize, 10_000] {
        let dir = Temp::new("replacements");
        let db = dir.open();
        let sid = session(&db);
        let (id, state) = turn(&db, &sid);
        let mut expected = Vec::with_capacity(n);
        let mut head = (0, 0);
        for i in 0..2 * n {
            let prior = u64::try_from(i).unwrap();
            let intent = json!({"summary": format!("fold {i:05}")});
            // The stride is coprime to both sizes, so each live rank occurs once.
            let rank = (i >= n).then_some(i * 7_919 % n);
            assert_eq!(head.0, prior);
            head = db
                .append_fold(&id, &state, head, rank.as_slice(), &intent)
                .unwrap()
                .unwrap();
            if let Some(index) = rank {
                expected.remove(index);
            }
            expected.push(intent);
        }
        drop(db);

        let db = dir.open();
        let start = Instant::now();
        let cold = db.session_folds(&sid).unwrap();
        let elapsed = start.elapsed();
        assert_eq!(cold.revision, u64::try_from(2 * n).unwrap());
        assert_eq!(cold.intents, Value::Array(expected));
        println!("BENCH appends={n} replacements={n} cold={elapsed:?}");
    }
}

#[test]
#[ignore = "measures fold payload bytes and replay times across 10,000 turns"]
fn fold_storage_and_replay_by_history_length() {
    let dir = Temp::new("scale");
    let sid = session(&dir.open());
    let mut count = 0;
    let mut head = (0, 0);
    let mut expected = Vec::new();
    for n in [100_u64, 1_000, 10_000] {
        let db = dir.open();
        let mut append = std::time::Duration::ZERO;
        for prior in count..n {
            let (id, state) = turn(&db, &sid);
            let intent = json!({"summary":format!("fold {prior:04}")});
            let start = Instant::now();
            head = db
                .append_fold(&id, &state, head, &[], &intent)
                .unwrap()
                .unwrap();
            append += start.elapsed();
            expected.push(intent);
            finish(&db, &id, &state);
        }
        let writes = n - count;
        count = n;
        drop(db);

        let db = dir.open();
        let start = Instant::now();
        let cold = db.session_folds(&sid).unwrap();
        let cold_time = start.elapsed();
        let start = Instant::now();
        let warm = db.session_folds(&sid).unwrap();
        let warm_time = start.elapsed();
        assert_eq!(cold, warm);
        assert_eq!(cold.revision, n);
        assert_eq!(cold.intents.as_array().unwrap(), &expected);

        let conn = rusqlite::Connection::open(db.path().unwrap()).unwrap();
        let (rows, bytes): (u64, u64) = conn
            .query_row(
                "SELECT count(*), sum(length(CAST(removed AS BLOB)) + length(CAST(added AS BLOB)))
                 FROM session_fold_event",
                [],
                |row| Ok((row.get(0)?, row.get(1)?)),
            )
            .unwrap();
        // Each nonempty snapshot has k fixed-width objects, k-1 commas and two brackets.
        let width = u64::try_from(expected[0].to_string().len()).unwrap();
        let snapshots = n + (width + 1) * n * (n + 1) / 2;
        assert_eq!(rows, n);
        assert_eq!(bytes, (width + 4) * n);
        println!(
            "BENCH folds={n} event_bytes={bytes} snapshot_bytes={snapshots} \
             writes={writes} append={append:?} cold={cold_time:?} warm={warm_time:?}"
        );
    }
}
