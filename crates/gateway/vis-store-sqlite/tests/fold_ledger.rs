use std::path::PathBuf;
use vis_contract::{context::Utilization, folds::Intent};
use vis_store::{
    FinishTurn, NewSession, NewTurn, SessionStore, TurnStateId, TurnStatus, TurnStore,
};
use vis_store_sqlite::SqliteStore;

fn measured(tokens: u64) -> Utilization {
    Utilization {
        latest_measured_input_tokens: Some(tokens),
        ..Utilization::default()
    }
}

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

fn finish(db: &SqliteStore, id: &str, state: &TurnStateId) {
    let done = FinishTurn {
        status: Some(TurnStatus::Done),
        ..Default::default()
    };
    assert!(db.turn_finish_run(id, state, &done).unwrap());
}

#[derive(Clone, Default)]
struct Oracle {
    revision: u64,
    live: Vec<(u64, Intent)>,
}

impl Oracle {
    fn check(&self, db: &SqliteStore, sid: &str) {
        let facts = db.session_folds(sid).unwrap();
        assert_eq!(facts.revision, self.revision);
        let intents = self.live.iter().map(|(_, intent)| Some(intent.clone()));
        assert_eq!(facts.intents, intents.collect::<Vec<_>>());
        assert_eq!(db.fold_head(sid).unwrap().0, self.revision);
    }

    fn batch(&mut self, db: &SqliteStore, sid: &str, seed: &mut u64) -> String {
        let (id, mut state) = turn(db, sid);
        for step in 0..32 {
            let head = db.fold_head(sid).unwrap();
            if step == 12 || step == 24 {
                let retry = db.turn_retry(&id, None, None, None).unwrap().unwrap();
                assert!(
                    db.append_fold(&id, &state, head, &[], &Intent::default())
                        .unwrap()
                        .is_none()
                );
                assert_eq!(db.fold_head(sid).unwrap(), head);
                state = retry;
            }
            *seed = seed.wrapping_mul(6_364_136_223_846_793_005).wrapping_add(1);
            let mask = (1_u64 << (*seed >> 58)) | (1_u64 << ((*seed >> 32) & 63));
            let intent = Intent {
                gist: Some(format!("{sid}-{}", self.revision)),
                ..Intent::default()
            };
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
            let measurement = measured(self.revision);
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
