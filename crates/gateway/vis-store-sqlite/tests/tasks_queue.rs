use serde_json::Value;
use serde_json::json;
use vis_contract::turns::{QueueHold, QueuePauseReason};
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
fn queue_replace_keeps_parked_rows_and_does_not_restore_claimed_turn() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db);
    let claimed = db
        .turn_create(&NewTurn {
            session_id: sid.clone(),
            ..Default::default()
        })
        .unwrap();
    let turn = |id: &str| PendingTurnInput {
        turn_id: id.into(),
        payload: json!("step"),
    };
    let owner = PendingOwner {
        owner_pid: Some(21),
        owner_started_at: Some(22),
    };
    db.store_parked_turn(&sid, &turn("parked"), owner).unwrap();
    db.replace_session_queue(
        &sid,
        &QueueUpdate {
            turns: vec![turn(&claimed), turn("later")],
            owner,
            hold: Some(QueueHold::default()),
            claimed_turn_id: Some(claimed),
            ..Default::default()
        },
    )
    .unwrap();
    let pending = db.list_pending_turns().unwrap();
    assert_eq!(pending.holds[&sid], QueueHold::default());
    assert_eq!(pending.turns.len(), 2);
    assert_eq!(pending.turns[1].turn_id, "later");
    assert_eq!(pending.turns[1].position, 0);
    assert_eq!(pending.turns[1].payload, turn("later").payload);
    assert!(
        db.list_session_parked_turns(&sid, |_| false)
            .unwrap()
            .is_empty()
    );
    assert_eq!(
        db.list_session_parked_turns(&sid, |pid| pid == owner)
            .unwrap()[0]
            .turn_id,
        "parked"
    );
    db.replace_session_queue(&sid, &QueueUpdate::default())
        .unwrap();
    assert!(db.list_pending_turns().unwrap().holds.is_empty());
    assert!(db.delete_pending_turn("parked").unwrap());
    assert!(db.list_pending_turns().unwrap().turns.is_empty());
}

#[test]
fn task_number_rolls_back_with_intent_and_intent_lives_until_end_publication() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db);
    let row = |number| Ok(json!({"id":"first","number":number}));
    assert_eq!(
        db.task_reserve(&sid, 21, Some(22), 8, row).unwrap(),
        Some(8)
    );
    assert!(db.task_reserve(&sid, 21, None, 0, row).is_err());
    db.task_published(&sid, "first", false).unwrap();
    db.task_stage_end(&sid, &json!({"id":"first","answer":"done"}))
        .unwrap();
    let intents = db.task_intents().unwrap();
    assert_eq!(intents.len(), 1);
    assert!(intents[0].started && intents[0].ended);
    assert_eq!(intents[0].owner_started_at, Some(22));
    assert_eq!(intents[0].payload["answer"], "done");
    db.task_published(&sid, "first", true).unwrap();
    assert!(db.task_intents().unwrap().is_empty());
    assert_eq!(db.task_reserve(&sid, 21, None, 0, row).unwrap(), Some(9));
}

#[test]
fn a_run_claim_rolls_back_with_the_queue_and_fences_old_writers() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db);
    let input = NewTurn {
        id: Some("first".into()),
        session_id: sid.clone(),
        ..Default::default()
    };
    let before = QueueUpdate {
        turns: vec![PendingTurnInput {
            turn_id: "first".into(),
            payload: Value::Bool(true),
        }],
        ..Default::default()
    };
    db.replace_session_queue(&sid, &before).unwrap();
    let bad = QueueUpdate {
        sent_receipts: vec![NewAggregate {
            extension_id: String::new(),
            aggregate_key: Value::Null,
            kind: Value::Null,
            index_data: None,
            content: None,
            scope: AggregateScope::default(),
        }],
        ..Default::default()
    };
    assert!(db.claim_session_turn(&input, &bad, None).is_err());
    assert!(db.session_turn(&sid, "first").unwrap().is_none());
    assert_eq!(db.list_pending_turns().unwrap().turns[0].turn_id, "first");
    let run = db
        .claim_session_turn(&input, &QueueUpdate::default(), None)
        .unwrap();
    assert_eq!(run.position, 1);
    assert!(db.list_pending_turns().unwrap().turns.is_empty());
    assert!(db.turn_run_is_active("first", &run.state_id).unwrap());
    let other = NewTurn {
        id: Some("second".into()),
        ..input
    };
    assert!(matches!(
        db.claim_session_turn(&other, &QueueUpdate::default(), None),
        Err(Error::Conflict(Conflict::TurnRunning))
    ));
    let next = db.turn_retry("first", None, None, None).unwrap().unwrap();
    let step = NewIteration {
        turn_id: "first".into(),
        ..Default::default()
    };
    let end = FinishTurn {
        status: Some(TurnStatus::Interrupted),
        ..Default::default()
    };
    assert_eq!(db.iteration_append_run(&step, &run.state_id).unwrap(), None);
    assert!(!db.turn_finish_run("first", &run.state_id, &end).unwrap());
    assert!(db.iteration_append_run(&step, &next).unwrap().is_some());
    assert!(db.turn_finish_run("first", &next, &end).unwrap());
    assert_eq!(db.iteration_append_run(&step, &next).unwrap(), None);
}

#[test]
fn a_run_claim_and_checkpoint_fail_together_and_owner_transfer_is_fenced() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db);
    let turn = NewTurn {
        id: Some("running".into()),
        session_id: sid.clone(),
        ..Default::default()
    };
    let checkpoint = |id: &str| PendingTurnInput {
        turn_id: id.into(),
        payload: Value::Bool(false),
    };
    let owner = |pid| PendingOwner {
        owner_pid: Some(pid),
        owner_started_at: Some(pid * 7),
    };
    let queue = QueueUpdate {
        owner: owner(1),
        ..Default::default()
    };
    assert!(
        db.claim_recoverable_turn(&turn, &queue, None, Some(&checkpoint("wrong")))
            .is_err()
    );
    assert!(db.session_turn(&sid, "running").unwrap().is_none());
    let run = db
        .claim_recoverable_turn(&turn, &queue, None, Some(&checkpoint("running")))
        .unwrap();
    let old = db.parked_run("running").unwrap().unwrap();
    assert!(
        !db.interrupt_abandoned_run(&sid, "running", &run.state_id)
            .unwrap()
    );
    assert!(
        db.swap_parked_run(&old, &run.state_id, owner(2), &Value::Bool(true))
            .unwrap()
    );
    assert!(
        !db.swap_parked_run(&old, &run.state_id, owner(3), &Value::Bool(false))
            .unwrap()
    );
    let latest = db.parked_run("running").unwrap().unwrap();
    assert_eq!(latest.owner, owner(2));
    assert_eq!(latest.payload, Value::Bool(true));
    assert!(
        !db.swap_parked_run(
            &latest,
            &TurnStateId::new("stale-attempt"),
            owner(3),
            &Value::Bool(false)
        )
        .unwrap()
    );
}

#[test]
fn recovery_rechecks_the_branch_and_last_turn_before_taking_a_checkpoint() {
    for fork in [false, true] {
        let db = SqliteStore::memory().unwrap();
        let sid = session(&db);
        let turn = NewTurn {
            id: Some("old".into()),
            session_id: sid.clone(),
            ..Default::default()
        };
        let checkpoint = PendingTurnInput {
            turn_id: "old".into(),
            payload: json!("saved"),
        };
        let run = db
            .claim_recoverable_turn(&turn, &QueueUpdate::default(), None, Some(&checkpoint))
            .unwrap();
        let row = db.parked_run("old").unwrap().unwrap();
        if fork {
            db.session_fork(
                &sid,
                &ForkSession {
                    root: "/fork".into(),
                    ..Default::default()
                },
            )
            .unwrap()
            .unwrap();
        } else {
            db.turn_create(&NewTurn {
                session_id: sid.clone(),
                ..Default::default()
            })
            .unwrap();
        }
        let owner = PendingOwner {
            owner_pid: Some(42),
            owner_started_at: Some(7),
        };
        let queued = PendingTurnInput {
            turn_id: "next".into(),
            payload: json!("queued"),
        };
        db.replace_session_queue(
            &sid,
            &QueueUpdate {
                turns: vec![queued],
                owner,
                ..Default::default()
            },
        )
        .unwrap();
        assert!(
            !db.swap_parked_run(
                &row,
                &TurnStateId::new("wrong-attempt"),
                owner,
                &json!("resumed")
            )
            .unwrap()
        );
        assert!(
            !db.swap_parked_run(&row, &run.state_id, row.owner, &json!("saved again"))
                .unwrap()
        );
        assert_eq!(db.parked_run("old").unwrap().as_ref(), Some(&row));
        assert_eq!(
            db.turn_states("old").unwrap()[0].status,
            TurnStatus::Running
        );
        assert!(
            !db.swap_parked_run(&row, &run.state_id, owner, &json!("resumed"))
                .unwrap()
        );
        let pending = db.list_pending_turns().unwrap();
        assert!(pending.holds.is_empty());
        assert_eq!(pending.turns.len(), 1);
        assert_eq!(pending.turns[0].turn_id, "next");
        assert_eq!(pending.turns[0].owner, owner);
        assert_eq!(
            db.turn_states("old").unwrap()[0].status,
            TurnStatus::Interrupted
        );
    }
}

#[test]
fn interrupting_the_current_run_still_holds_queued_work() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db);
    let turn = NewTurn {
        id: Some("current".into()),
        session_id: sid.clone(),
        ..Default::default()
    };
    let queue = QueueUpdate {
        turns: vec![PendingTurnInput {
            turn_id: "next".into(),
            payload: json!("queued"),
        }],
        ..Default::default()
    };
    let run = db.claim_session_turn(&turn, &queue, None).unwrap();
    assert!(
        db.interrupt_abandoned_run(&sid, "current", &run.state_id)
            .unwrap()
    );
    let pending = db.list_pending_turns().unwrap();
    let hold = pending.holds[&sid];
    assert_eq!(hold.reason, QueuePauseReason::TurnInterrupted);
    assert_eq!(hold.generation, 1);
}

#[test]
fn a_finished_run_clears_its_checkpoint_and_replay_rows() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db);
    let turn = NewTurn {
        id: Some("done".into()),
        session_id: sid.clone(),
        ..Default::default()
    };
    let queue = QueueUpdate {
        owner: PendingOwner {
            owner_pid: Some(1),
            owner_started_at: Some(2),
        },
        ..Default::default()
    };
    let checkpoint = PendingTurnInput {
        turn_id: "done".into(),
        payload: Value::Bool(false),
    };
    let run = db
        .claim_recoverable_turn(&turn, &queue, None, Some(&checkpoint))
        .unwrap();
    let replay = AggregateFilter {
        extension_id: Some("replay".into()),
        scope: AggregateScope {
            session_soul_id: Some(sid.clone()),
            session_turn_state_id: Some(run.state_id.clone()),
            ..Default::default()
        },
        ..Default::default()
    };
    db.extension_aggregate_create(&NewAggregate {
        extension_id: "replay".into(),
        aggregate_key: json!("step"),
        kind: json!("step"),
        index_data: None,
        content: None,
        scope: replay.scope.clone(),
    })
    .unwrap();
    let end = FinishTurn {
        status: Some(TurnStatus::Done),
        ..Default::default()
    };
    let (written, forgot) = db
        .turn_finish_run_and_forget("done", &run.state_id, &end, &replay)
        .unwrap();
    assert!(written && forgot.is_none());
    assert!(db.parked_run("done").unwrap().is_none());
    assert!(db.extension_aggregate_list(&replay).unwrap().is_empty());
    let (again, _) = db
        .turn_finish_run_and_forget("done", &run.state_id, &end, &replay)
        .unwrap();
    assert!(!again, "a finished run is finished again");
}

#[test]
fn one_batch_interrupts_each_abandoned_running_turn() {
    let db = SqliteStore::memory().unwrap();
    let mut runs = Vec::new();
    for id in ["first", "second"] {
        let sid = session(&db);
        let turn = NewTurn {
            id: Some(id.into()),
            session_id: sid.clone(),
            ..Default::default()
        };
        let run = db
            .claim_session_turn(&turn, &QueueUpdate::default(), None)
            .unwrap();
        runs.push(AbandonedRun {
            session_id: sid,
            turn_id: id.to_owned(),
            state_id: run.state_id,
        });
    }
    // A stale receipt for a state that is not the latest changes nothing.
    let abandoned = runs.clone();
    runs.push(AbandonedRun {
        state_id: TurnStateId::new("old-state"),
        ..runs[0].clone()
    });
    assert_eq!(db.interrupt_abandoned_runs(&runs).unwrap(), abandoned);
    for run in &abandoned {
        let turn = db
            .session_turn(&run.session_id, &run.turn_id)
            .unwrap()
            .unwrap();
        assert_eq!(turn.meta.status, TurnStatus::Interrupted);
    }
    assert_eq!(
        db.interrupt_abandoned_runs(&runs).unwrap(),
        [],
        "a second pass changes nothing"
    );
    assert_eq!(db.interrupt_abandoned_runs(&[]).unwrap(), []);
}
