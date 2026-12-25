//! A read that a turn start or an open makes must cost the same in a small and in a large
//! account. SQLite counts its virtual machine steps, so this test needs no clock.
//! A few steps depend on the place of a random id in an index.
use crate::{SqliteStore, agents, attachments, steps, turns, usage};
use rusqlite::{StatementStatus::VmStep, ToSql};
use vis_contract::gateway::StepRecord;
use vis_store::*;

/// A turn with an image, two saved steps and an open one.
fn add_turn(store: &SqliteStore, session: &str) -> String {
    let turn = store
        .turn_create(&NewTurn {
            session_id: session.into(),
            attachments: vec![NewAttachment {
                media_type: "image/png".into(),
                base64: Some("eA==".into()),
                ..Default::default()
            }],
            ..Default::default()
        })
        .unwrap();
    for position in 1..=3 {
        let step = serde_json::json!({"id":format!("{turn}:{position}"),"position":position,
            "revision":1,"status":"running","blocks":[]});
        let step = PackedStep::new(&StepRecord::read(step).unwrap()).unwrap();
        assert!(store.step_put(&turn, None, &step).unwrap());
        if position < 3 {
            store
                .iteration_append(&NewIteration {
                    turn_id: turn.clone(),
                    step_position: Some(position),
                    ..Default::default()
                })
                .unwrap();
        }
    }
    turn
}

fn add_session(store: &SqliteStore) -> String {
    store
        .session_create(&NewSession {
            root: "/work".into(),
            ..Default::default()
        })
        .unwrap()
}

/// A session with one turn and one agent.
fn add_team(store: &SqliteStore) -> (String, String) {
    let leader = add_session(store);
    let turn = add_turn(store, &leader);
    let child = add_session(store);
    store
        .write(|db| {
            db.execute(
                "INSERT INTO session_agent(session_id,parent_id,leader_id,team_id,task,depth,inherited_turns,
                 spawn_key,spawn_fingerprint,checkpoint,created_at,ordinal)
                 VALUES(?1,?2,?2,?3,'work',1,0,'key','print','{}',1,1)",
                [&child, &leader, &turn],
            )?;
            Ok(())
        })
        .unwrap();
    (leader, turn)
}

/// The steps that SQLite makes to read `query`, and the rows that it returns.
fn cost(store: &SqliteStore, query: &str, args: &[&dyn ToSql]) -> (i32, usize) {
    store
        .read(|db| {
            let mut statement = db.prepare(query)?;
            let mut count = 0;
            let mut rows = statement.query(args)?;
            while rows.next()?.is_some() {
                count += 1;
            }
            drop(rows);
            Ok((statement.get_status(VmStep), count))
        })
        .unwrap()
}

#[test]
fn the_other_sessions_do_not_make_a_read_longer() {
    let store = SqliteStore::memory().unwrap();
    let (leader, turn) = add_team(&store);
    let ids = serde_json::to_string(&[&turn]).unwrap();
    let none = Option::<String>::None;
    let branch = store.session_latest_state_id(&leader).unwrap();
    let measure = || {
        [
            ("unfinished steps", cost(&store, steps::UNFINISHED, &[&ids])),
            (
                "user attachments",
                cost(
                    &store,
                    &attachments::user_attachments_sql(false),
                    &[&none, &ids, &none, &none],
                ),
            ),
            (
                "agents of a leader",
                cost(&store, &agents::list_sql(true), &[&leader]),
            ),
            (
                "calls around a call",
                cost(
                    &store,
                    &usage::calls_around_sql(),
                    &[&leader, &branch, &1, &1],
                ),
            ),
            (
                "turn history",
                cost(&store, &turns::history_sql(), &[&leader]),
            ),
        ]
    };
    let small = measure();
    assert_eq!(small.map(|(_, (_, rows))| rows), [1; 5]);
    for _ in 0..20 {
        add_team(&store);
    }
    for ((name, (before, _)), (_, (after, rows))) in small.into_iter().zip(measure()) {
        assert_eq!(rows, 1, "{name}");
        assert!(after < before + 20, "{name}: {before} steps, then {after}");
    }
}
