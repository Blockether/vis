//! A read that a turn start, a session list or an open makes must cost the same in a small and in
//! a large account. SQLite counts its virtual machine steps, so these tests need no clock.
//! A few steps depend on the place of a random id in an index.
use crate::{SqliteStore, agents, aggregates, attachments, steps, turns, usage};
use rusqlite::{StatementStatus::VmStep, ToSql};
use vis_contract::steps::StepRecord;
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

/// A session with one turn, its receipt and one agent.
fn add_team(store: &SqliteStore) -> (String, String) {
    let leader = add_session(store);
    let turn = add_turn(store, &leader);
    let child = add_session(store);
    store
        .write(|db| {
            db.execute(
                "INSERT INTO session_agent(session_id,parent_id,leader_id,team_id,task,title,depth,inherited_turns,
                 spawn_key,spawn_fingerprint,checkpoint,created_at,ordinal)
                 VALUES(?1,?2,?2,?3,'work','Work',1,0,'key','print','{}',1,1)",
                [&child, &leader, &turn],
            )?;
            Ok(())
        })
        .unwrap();
    store
        .extension_aggregate_put(&NewAggregate {
            extension_id: "state".into(),
            aggregate_key: turn.clone().into(),
            kind: "launched".into(),
            index_data: Some(serde_json::json!({"submit_key":"key"})),
            content: None,
            scope: AggregateScope {
                session_soul_id: Some(leader.clone()),
                ..Default::default()
            },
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
    let sessions = serde_json::to_string(&[&leader]).unwrap();
    let none = Option::<String>::None;
    let branch = store.session_latest_state_id(&leader).unwrap();
    let receipt = AggregateFilter {
        extension_id: Some("state".into()),
        kind: Some("launched".into()),
        ..Default::default()
    };
    let submitted = AggregateFilter {
        scope: AggregateScope {
            session_soul_id: Some(leader.clone()),
            ..Default::default()
        },
        index_data: [("submit_key".into(), "key".into())].into(),
        ..receipt.clone()
    };
    let named = AggregateFilter {
        aggregate_key: Some(turn.clone().into()),
        ..receipt
    };
    let aggregate = |filter: &AggregateFilter| {
        let (query, values) = aggregates::read_sql(filter, 1).unwrap();
        let values: Vec<_> = values.iter().map(|value| value as &dyn ToSql).collect();
        cost(&store, &query, &values)
    };
    let measure = || {
        [
            (
                "unfinished steps",
                cost(&store, steps::UNFINISHED.sql, &[&ids]),
            ),
            (
                "user attachments",
                cost(
                    &store,
                    attachments::FILES_OF_TURNS.sql,
                    &[&none, &ids, &none, &none],
                ),
            ),
            (
                "agents of a leader",
                cost(&store, agents::AGENTS_OF_LEADER.sql, &[&leader]),
            ),
            (
                "turn summary",
                cost(&store, turns::SUMMARIES.sql, &[&sessions]),
            ),
            (
                "calls around a call",
                cost(
                    &store,
                    usage::CALLS_AROUND.sql,
                    &[
                        &leader,
                        &branch.as_ref().map(vis_store::SessionStateId::as_str),
                        &1,
                        &1,
                    ],
                ),
            ),
            (
                "turn history",
                cost(&store, turns::HISTORY_OF_SESSION.sql, &[&leader]),
            ),
            ("receipt of a session", aggregate(&submitted)),
            ("aggregate of a key", aggregate(&named)),
        ]
    };
    let small = measure();
    assert_eq!(small.map(|(_, (_, rows))| rows), [1; 8]);
    for _ in 0..20 {
        add_team(&store);
    }
    for ((name, (before, _)), (_, (after, rows))) in small.into_iter().zip(measure()) {
        assert_eq!(rows, 1, "{name}");
        assert!(after < before + 20, "{name}: {before} steps, then {after}");
    }
}

#[test]
fn a_turn_summary_does_not_read_each_turn() {
    let store = SqliteStore::memory().unwrap();
    let session = add_session(&store);
    let sessions = serde_json::to_string(&[&session]).unwrap();
    let measure = || cost(&store, turns::SUMMARIES.sql, &[&sessions]);
    add_turn(&store, &session);
    let short = measure();
    for _ in 0..20 {
        add_turn(&store, &session);
    }
    assert!(measure().0 < short.0 + 20);
    assert_eq!(
        store
            .sessions_turn_summary(std::slice::from_ref(&session))
            .unwrap()[&session]
            .turn_count,
        21
    );
}
