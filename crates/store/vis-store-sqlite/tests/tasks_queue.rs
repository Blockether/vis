use serde_json::json;
use vis_codec::storage::StoredValue;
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
        payload: StoredValue::Keyword(None, "step".into()),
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
            hold: Some(StoredValue::Bool(true)),
            claimed_turn_id: Some(claimed),
            ..Default::default()
        },
    )
    .unwrap();
    let pending = db.list_pending_turns().unwrap();
    assert_eq!(pending.holds[&sid], StoredValue::Bool(true));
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
            payload: StoredValue::Bool(true),
        }],
        ..Default::default()
    };
    db.replace_session_queue(&sid, &before).unwrap();
    let bad = QueueUpdate {
        sent_receipts: vec![NewAggregate {
            extension_id: String::new(),
            aggregate_key: StoredValue::Null,
            kind: StoredValue::Null,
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
        Err(Error::Invalid("turn-already-running"))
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
        payload: StoredValue::Bool(false),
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
        db.swap_parked_run(&old, &run.state_id, owner(2), &StoredValue::Bool(true))
            .unwrap()
    );
    assert!(
        !db.swap_parked_run(&old, &run.state_id, owner(3), &StoredValue::Bool(false))
            .unwrap()
    );
    let latest = db.parked_run("running").unwrap().unwrap();
    assert_eq!(latest.owner, owner(2));
    assert_eq!(latest.payload, StoredValue::Bool(true));
    assert!(
        !db.swap_parked_run(
            &latest,
            "stale-attempt",
            owner(3),
            &StoredValue::Bool(false)
        )
        .unwrap()
    );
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
        payload: StoredValue::Bool(false),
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
        aggregate_key: StoredValue::String("step".into()),
        kind: StoredValue::String("step".into()),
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
        runs.push((sid.clone(), id.to_owned(), run.state_id));
    }
    // A stale receipt for a state that is not the latest changes nothing.
    let sid = runs[0].0.clone();
    runs.push((sid, "first".into(), "old-state".into()));
    assert_eq!(db.interrupt_abandoned_runs(&runs).unwrap(), 2);
    for (sid, id, _) in &runs[..2] {
        let turn = db.session_turn(sid, id).unwrap().unwrap();
        assert_eq!(turn.meta.status, TurnStatus::Interrupted);
    }
    assert_eq!(
        db.interrupt_abandoned_runs(&runs).unwrap(),
        0,
        "a second pass changes nothing"
    );
    assert_eq!(db.interrupt_abandoned_runs(&[]).unwrap(), 0);
}
