use serde_json::json;
use vis_codec::wire::canonical_json_len;
use vis_contract::{
    calls::StoredCall,
    content::Block,
    context::Utilization,
    council::{CouncilOrigin, CouncilPublication, CouncilScope},
    folds::Intent,
    steps::{StepLimit, StepRead, StepRecord, StepRevision, StepStatus},
    turns::RequestKind,
    usage::StoredHealth,
};
use vis_store::*;
use vis_store_sqlite::SqliteStore;

fn measured(tokens: u64) -> Utilization {
    Utilization {
        latest_measured_input_tokens: Some(tokens),
        ..Utilization::default()
    }
}

fn intent(gist: &str) -> Intent {
    Intent {
        gist: Some(gist.into()),
        ..Intent::default()
    }
}

fn session(store: &SqliteStore) -> String {
    store
        .session_create(&NewSession {
            root: "/work".into(),
            channel: Some("api".into()),
            ..Default::default()
        })
        .unwrap()
}
fn turn(store: &SqliteStore, id: &str, text: &str) -> String {
    store
        .turn_create(&NewTurn {
            session_id: id.into(),
            user_request: Some(text.into()),
            ..Default::default()
        })
        .unwrap()
}
fn prose(id: &str, text: &str) -> Vec<Block> {
    vec![Block::Prose {
        id: id.into(),
        markdown: text.into(),
    }]
}

#[test]
fn exact_turn_read_and_cas() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db);
    let other = session(&db);
    let id = turn(&db, &sid, "request");
    let answer = prose("answer", "full answer");
    assert!(
        db.turn_finish(
            &id,
            &FinishTurn {
                status: Some(TurnStatus::Done),
                content: Some(answer.clone()),
                ..Default::default()
            }
        )
        .unwrap()
    );
    assert!(
        !db.turn_finish(
            &id,
            &FinishTurn {
                status: Some(TurnStatus::Error),
                ..Default::default()
            }
        )
        .unwrap()
    );
    let got = db.session_turn(&sid, &id).unwrap().unwrap();
    assert_eq!(got, db.session_turns(&sid).unwrap()[0]);
    assert_eq!(got.content, answer);
    assert_eq!(got.user_request.as_deref(), Some("request"));
    assert!(db.session_turn(&other, &id).unwrap().is_none());
    assert!(db.session_turn(&sid, "missing").unwrap().is_none());
    assert_eq!(
        db.session_read_turns(&sid, &[id.clone(), "missing".into()])
            .unwrap()[&id],
        got
    );
}

#[test]
fn sparse_facts_follow_turn_order_across_retries_and_forks() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db);
    assert!(db.session_folds(&sid).unwrap().intents.is_empty());
    assert_eq!(db.session_pressure(&sid).unwrap(), PressureFacts::default());
    assert!(db.session_reinspections(&sid).unwrap().is_empty());

    let first = turn(&db, &sid, "Measure");
    let state = db.turn_states(&first).unwrap()[0].state_id.clone();
    let measurement = measured(100);
    assert!(db.save_pressure(&first, &state, &measurement).unwrap());
    assert!(db.save_reinspection(&first, &state, "a", 1).unwrap());
    let step = NewIteration {
        turn_id: first.clone(),
        ..Default::default()
    };
    db.iteration_append(&step).unwrap();
    assert_eq!(
        db.session_reinspections(&sid).unwrap()["a"],
        Reinspection::new(first.as_str(), 1)
    );
    let retry = db.turn_retry(&first, None, None, None).unwrap().unwrap();
    db.iteration_append(&step).unwrap();
    assert!(db.session_reinspections(&sid).unwrap().is_empty());
    assert!(
        !db.save_pressure(&first, &state, &Utilization::default())
            .unwrap()
    );
    assert!(!db.save_reinspection(&first, &state, "b", 2).unwrap());
    let fold = |state| {
        db.append_fold(&first, state, (0, 0), &[], &intent("first"))
            .unwrap()
    };
    assert_eq!(fold(&state), None);
    let head = fold(&retry).unwrap();
    assert!(db.turn_finish(&first, &FinishTurn::default()).unwrap());
    let late = db.append_fold(&first, &retry, head, &[], &intent("late"));
    assert_eq!(late.unwrap(), None);
    assert_eq!(
        db.session_pressure(&sid).unwrap(),
        PressureFacts {
            measurement: Some(measurement.clone()),
            stale: true
        }
    );

    db.session_fork(
        &sid,
        &ForkSession {
            root: "/fork".into(),
            ..Default::default()
        },
    )
    .unwrap();
    let next = turn(&db, &sid, "Reinspect");
    let run = db.turn_states(&next).unwrap()[0].state_id.clone();
    let step = NewIteration {
        turn_id: next.clone(),
        ..Default::default()
    };
    db.iteration_append(&step).unwrap();
    assert!(db.save_reinspection(&next, &run, "b", 2).unwrap());
    db.iteration_append(&step).unwrap();
    let stale = db.append_fold(&next, &run, (0, 0), &[], &intent("stale"));
    assert_eq!(stale.unwrap(), None);
    let head = db.fold_head(&sid).unwrap();
    assert_eq!(
        db.session_folds(&sid).unwrap(),
        FoldFacts {
            revision: 1,
            intents: vec![intent("first")]
        }
    );
    assert!(db.save_pressure(&next, &run, &measurement).unwrap());
    assert!(!db.session_pressure(&sid).unwrap().stale);
    let saved = db.append_fold(&next, &run, head, &[0], &intent("next"));
    assert!(saved.unwrap().is_some());
    let pressure = db.session_pressure(&sid).unwrap();
    assert_eq!(pressure.measurement, Some(measurement));
    assert!(pressure.stale);
    let shown = db.session_reinspections(&sid).unwrap();
    assert_eq!(shown.len(), 1);
    assert!(!shown.contains_key("a"));
    assert_eq!(shown["b"], Reinspection::new(next.as_str(), 2));
    let later = turn(&db, &sid, "Unrelated");
    assert!(!db.save_reinspection(&next, &run, "c", 1).unwrap());
    assert!(db.turn_finish(&later, &FinishTurn::default()).unwrap());
    assert_eq!(db.session_folds(&sid).unwrap().revision, 2);
    assert_eq!(db.session_reinspections(&sid).unwrap(), shown);
    assert_eq!(db.session_pressure(&sid).unwrap(), pressure);
}

#[test]
fn fold_cas_uses_the_current_branch_and_rejects_running_siblings() {
    let dir = std::env::temp_dir().join(format!("vis-fold-branch-{}", std::process::id()));
    let db = SqliteStore::open(&dir).unwrap();
    let sid = session(&db);
    let base = turn(&db, &sid, "Base");
    let state = db.turn_states(&base).unwrap()[0].state_id.clone();
    let saved = db.append_fold(&base, &state, (0, 0), &[], &intent("base"));
    let head = saved.unwrap().unwrap();
    assert!(db.turn_finish(&base, &FinishTurn::default()).unwrap());
    let fork = || {
        db.session_fork(
            &sid,
            &ForkSession {
                root: "/branch".into(),
                ..Default::default()
            },
        )
        .unwrap()
        .unwrap()
    };
    fork();
    let left = turn(&db, &sid, "Left");
    let run = db.turn_states(&left).unwrap()[0].state_id.clone();
    let saved = db.append_fold(&left, &run, head, &[0], &intent("left"));
    let left_head = saved.unwrap().unwrap();
    let right_branch = fork();
    let root = db.session_states(&sid).unwrap()[0].state_id.clone();
    let external = rusqlite::Connection::open(db.path().unwrap()).unwrap();
    external
        .execute(
            "UPDATE session_state SET parent_state_id=?2 WHERE id=?1",
            [right_branch.as_str(), root.as_str()],
        )
        .unwrap();
    let late = db.append_fold(&left, &run, left_head, &[], &intent("late"));
    assert_eq!(late.unwrap(), None);
    let right = turn(&db, &sid, "Right");
    let run = db.turn_states(&right).unwrap()[0].state_id.clone();
    let intents = || db.session_folds(&sid).unwrap().intents;
    assert_eq!(intents(), [intent("base")]);
    let saved = db.append_fold(&right, &run, head, &[0], &intent("right"));
    assert!(saved.unwrap().is_some());
    assert_eq!(intents(), [intent("right")]);
    drop(external);
    drop(db);
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn turn_and_fact_commits_only_change_the_owning_revision() {
    let db = SqliteStore::memory().unwrap();
    let a = session(&db);
    let b = session(&db);
    let revision = |sid: &str| db.context_revision(sid).unwrap().unwrap();
    let warm = revision(&a);
    let mut previous = revision(&b);
    let mut check = || {
        assert_eq!(revision(&a), warm);
        let current = revision(&b);
        assert_ne!(current, previous);
        previous = current;
    };
    let id = turn(&db, &b, "Measure");
    check();
    let state = db.turn_states(&id).unwrap()[0].state_id.clone();
    assert!(db.save_pressure(&id, &state, &measured(1)).unwrap());
    check();
    let fold = || {
        db.append_fold(&id, &state, (0, 0), &[], &intent("fold"))
            .unwrap()
    };
    assert!(fold().is_some());
    check();
    assert!(db.save_reinspection(&id, &state, "image", 1).unwrap());
    check();
    assert_eq!(fold(), None);
    assert_eq!(revision(&b), previous);
    assert_eq!(revision(&a), warm);
}

/// Each step of a running turn dropped the cached context of every other session.
#[test]
fn a_step_and_the_end_of_a_turn_only_change_the_owning_revision() {
    let db = SqliteStore::memory().unwrap();
    let a = session(&db);
    let b = session(&db);
    let first = turn(&db, &b, "First");
    let step = |turn: &str| packed(&running_step(turn, 1, 1));
    let call = |turn: &str| NewIteration {
        turn_id: turn.into(),
        code: "1".into(),
        ..Default::default()
    };
    let revision = |sid: &str| db.context_revision(sid).unwrap().unwrap();
    let warm = revision(&a);
    let mut previous = revision(&b);
    let mut check = || {
        assert_eq!(revision(&a), warm);
        let current = revision(&b);
        assert_ne!(current, previous);
        previous = current;
    };
    assert!(db.step_put(&first, None, &step(&first)).unwrap());
    check();
    db.iteration_append(&call(&first)).unwrap();
    check();
    assert!(db.turn_finish(&first, &FinishTurn::default()).unwrap());
    check();
}

#[test]
fn the_end_of_a_turn_leaves_the_open_steps_of_other_turns() {
    let db = SqliteStore::memory().unwrap();
    let (a, b) = (session(&db), session(&db));
    let (ends, runs) = (turn(&db, &a, "ends"), turn(&db, &b, "runs"));
    for id in [&ends, &runs] {
        assert!(
            db.step_put(id, None, &packed(&running_step(id, 1, 1)))
                .unwrap()
        );
    }
    assert!(db.turn_finish(&ends, &FinishTurn::default()).unwrap());
    let status = |id: &str| {
        db.turns_steps(&[id.to_owned()], &StepRead::All).unwrap()[id][0]
            .revision
            .status
    };
    assert_eq!(status(&ends), StepStatus::Done);
    assert_eq!(status(&runs), StepStatus::Running);
}

#[test]
fn turn_creation_accounts_for_queue_ownership_and_rollback() {
    let db = SqliteStore::memory().unwrap();
    let a = session(&db);
    let b = session(&db);
    let queue = QueueUpdate {
        turns: vec![PendingTurnInput {
            turn_id: "queued".into(),
            payload: "{}".into(),
        }],
        ..Default::default()
    };
    db.replace_session_queue(&a, &queue).unwrap();
    let revision = |sid: &str| db.context_revision(sid).unwrap().unwrap();
    let warm = revision(&a);
    let before = revision(&b);
    let mut input = NewTurn {
        id: Some("queued".into()),
        session_id: b.clone(),
        attachments: vec![NewAttachment {
            storage_uri: Some("file:///image".into()),
            size: Some(-1),
            ..Default::default()
        }],
        ..Default::default()
    };
    // The attachment fails after both the turn insert and the queue delete.
    assert!(db.turn_create(&input).is_err());
    assert_eq!(revision(&a), warm);
    assert_eq!(revision(&b), before);
    assert_eq!(db.list_pending_turns().unwrap().turns.len(), 1);
    // A rollback must not absorb an earlier unclassified queue write.
    db.replace_session_queue(&a, &queue).unwrap();
    assert!(db.turn_create(&input).is_err());
    assert_ne!(revision(&a), warm);
    let warm = revision(&a);
    let before = revision(&b);
    input.attachments.clear();
    db.turn_create(&input).unwrap();
    assert_ne!(revision(&a), warm);
    assert_ne!(revision(&b), before);

    input.id = Some("local".into());
    let warm = revision(&a);
    let before = revision(&b);
    db.turn_create(&input).unwrap();
    assert_eq!(revision(&a), warm);
    assert_ne!(revision(&b), before);
}

#[test]
fn context_revision_isolates_metadata_and_invalidates_unknown_writes() {
    let db = SqliteStore::memory().unwrap();
    let a = session(&db);
    let b = session(&db);
    let revision = |sid: &str| db.context_revision(sid).unwrap().unwrap();
    let warm = revision(&a);
    let initial = revision(&b);
    db.session_change_root(&b, "/other").unwrap();
    let moved = revision(&b);
    assert_ne!(moved, initial);
    db.session_change_root(&b, "/other").unwrap();
    assert_eq!(revision(&b), moved);
    db.session_change_root(&b, "/work").unwrap();
    let restored = revision(&b);
    assert_ne!(restored, initial);
    assert_ne!(restored, moved);
    assert!(db.session_update_title(&b, Some("Edited")).unwrap());
    assert_ne!(revision(&b), restored);
    db.session_set_model_pref(&b, Some("provider"), Some("model"), None)
        .unwrap();
    db.session_set_favorite(&b, true).unwrap();
    db.session_set_archived(&b, true).unwrap();
    assert_eq!(revision(&a), warm);

    db.session_fork(
        &b,
        &ForkSession {
            root: "/new".into(),
            ..Default::default()
        },
    )
    .unwrap();
    // A scoped commit must not mask the preceding fork.
    db.session_change_root(&b, "/after-fork").unwrap();
    assert_ne!(revision(&a), warm);
}

#[test]
fn revision_keeps_the_most_recent_thousand_sessions() {
    let db = SqliteStore::memory().unwrap();
    let revision = |id: &str| db.context_revision(id).unwrap().unwrap();
    let hot = revision("hot");
    let cold = revision("cold");
    for i in 2..1_000 {
        revision(&format!("session-{i}"));
    }
    assert_eq!(revision("hot"), hot);
    revision("new");
    assert_eq!(revision("hot"), hot);
    assert_ne!(revision("cold"), cold);
}

#[test]
fn context_revision_never_reuses_an_evicted_token() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db);
    let before = db.context_revision(&sid).unwrap().unwrap();
    for index in 0..1024 {
        db.context_revision(&format!("other-{index}")).unwrap();
    }
    let fresh = db.context_revision(&sid).unwrap().unwrap();
    assert_ne!(fresh, before);
    assert_eq!(db.context_revision(&sid).unwrap().unwrap(), fresh);
}

#[test]
fn context_revision_tracks_local_and_external_commits_and_skips_no_ops() {
    let dir = std::env::temp_dir().join(format!("vis-facts-{}", std::process::id()));
    let db = SqliteStore::open(&dir).unwrap();
    let sid = session(&db);
    let id = turn(&db, &sid, "Measure");
    let state = db.turn_states(&id).unwrap()[0].state_id.clone();
    let other = session(&db);
    let revision = || db.context_revision(&sid).unwrap().unwrap();
    let before = revision();
    let save = || {
        assert!(db.save_pressure(&id, &state, &measured(100)).unwrap());
        assert!(db.save_reinspection(&id, &state, "image", 3).unwrap());
    };
    save();
    let local = revision();
    assert!(local.0 > before.0);
    save();
    assert_eq!(revision(), local);
    let external = rusqlite::Connection::open(db.path().unwrap()).unwrap();
    let unrelated = db.context_revision(&other).unwrap().unwrap();
    external
        .execute(
            "UPDATE session_turn_state SET pressure_stale=1 WHERE id=?1",
            [state.as_str()],
        )
        .unwrap();
    db.session_change_root(&sid, "/changed").unwrap();
    assert_ne!(revision().1, local.1);
    assert_ne!(db.context_revision(&other).unwrap().unwrap().1, unrelated.1);
    assert!(db.session_pressure(&sid).unwrap().stale);
    drop(external);
    drop(db);
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn window_keeps_fork_order_and_offsets() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db);
    let first = TurnId {
        id: turn(&db, &sid, "Before fork"),
    };
    db.session_fork(
        &sid,
        &ForkSession {
            root: "/work".into(),
            ..Default::default()
        },
    )
    .unwrap();
    let last = TurnId {
        id: turn(&db, &sid, "After fork"),
    };
    assert_eq!(
        db.session_turn_window(&sid, 1, None).unwrap(),
        TurnWindow {
            total: 2,
            offset: 1,
            turns: vec![last.clone()]
        }
    );
    assert_eq!(
        db.session_turn_window(&sid, 24, None).unwrap(),
        TurnWindow {
            total: 2,
            offset: 0,
            turns: vec![first.clone(), last]
        }
    );
    assert_eq!(
        db.session_turn_window(&sid, 1, Some(0)).unwrap(),
        TurnWindow {
            total: 2,
            offset: 0,
            turns: vec![first]
        }
    );
    assert_eq!(
        db.session_turn_window(&sid, 1, Some(5)).unwrap(),
        TurnWindow {
            total: 2,
            offset: 2,
            turns: vec![]
        }
    );
    assert_eq!(
        db.session_turn_window("missing", 1, None).unwrap(),
        TurnWindow {
            total: 0,
            offset: 0,
            turns: vec![]
        }
    );
    assert_eq!(
        db.session_turns_meta(&sid).unwrap(),
        db.session_turns(&sid)
            .unwrap()
            .into_iter()
            .map(|t| t.meta)
            .collect::<Vec<_>>()
    );
}

#[test]
fn host_council_source_names_the_committed_iteration() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db);
    let id = turn(&db, &sid, "Council fixture");
    let attempt = db
        .council_source(CouncilOrigin {
            session_turn_soul_id: Some(id.clone()),
            ..CouncilOrigin::new(sid.as_str().into(), None)
        })
        .unwrap()
        .session_turn_state_id
        .unwrap();
    let insert = |key: &str, state: &str| {
        let scope = CouncilScope {
            turn: 1,
            iter: 1,
            next_form: 1,
        };
        let source = CouncilOrigin {
            session_turn_soul_id: Some(id.clone()),
            session_turn_state_id: Some(state.into()),
            operation_id: Some(key.into()),
            ..CouncilOrigin::new(sid.as_str().into(), Some(scope))
        };
        db.council_insert(
            &NewCouncilEntry {
                activation_id: id.clone(),
                content: "Council fixture".into(),
                title: Some("Council fixture".into()),
                fingerprint: key.into(),
                source_ref: Some(source),
                ..NewCouncilEntry::new("fixture".into(), sid.clone(), key.into())
            },
            &[],
            false,
        )
        .unwrap()
        .entry
    };
    let entry = insert("host-operation", &attempt);
    let old = insert("previous-attempt", "other-attempt");
    let publication = |entry: &vis_contract::council::CouncilEntry| {
        let space = entry.space_id.clone().unwrap();
        CouncilPublication::new(entry.thread_id, space, entry.entry_id)
    };
    let iteration = db
        .iteration_append(&NewIteration {
            turn_id: id.clone(),
            council_publications: vec![publication(&entry), publication(&old)],
            ..Default::default()
        })
        .unwrap();
    let source = db
        .council_get(entry.entry_id)
        .unwrap()
        .unwrap()
        .source_ref
        .unwrap();
    assert_eq!(source.operation_id.as_deref(), Some("host-operation"));
    assert_eq!(source.session_turn_iteration_id, Some(iteration));
    let source = db
        .council_get(old.entry_id)
        .unwrap()
        .unwrap()
        .source_ref
        .unwrap();
    assert!(source.session_turn_iteration_id.is_none());
}

#[test]
fn display_forms_health_and_prose() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db);
    let id = turn(&db, &sid, "");
    let code = "print('source')";
    let health = StoredHealth {
        budget_tokens: Some(30),
        ..StoredHealth::default()
    };
    let first = db
        .iteration_append(&NewIteration {
            turn_id: id.clone(),
            code: code.into(),
            forms: vec![StoredCall {
                src: Some(code.into()),
                stdout: Some("source".into()),
                ..StoredCall::default()
            }],
            assistant_prose: Some("fallback prose".into()),
            tokens: Some(Tokens {
                input: Some(1),
                ..Default::default()
            }),
            request_health: Some(health.clone()),
            ..Default::default()
        })
        .unwrap();
    db.iteration_append(&NewIteration {
        turn_id: id.clone(),
        assistant_prose: Some("   ".into()),
        ..Default::default()
    })
    .unwrap();
    let full = db
        .turn_iterations(&id, IterationReadOptions::default())
        .unwrap();
    assert_eq!(full.len(), 2);
    assert_eq!(full[0].forms[0].src.as_deref(), Some(code));
    assert_eq!(full[0].assistant_prose.as_deref(), Some("fallback prose"));
    assert_eq!(full[1].assistant_prose, None);
    assert_eq!(full[0].request_health, Some(health));
    let usage = db
        .turns_iteration_usage(&[id.clone(), "missing".into()])
        .unwrap();
    assert!(usage["missing"].is_empty());
    assert_eq!(usage[&id][0].input_tokens, 1);
    let usage_wire = serde_json::to_value(&usage[&id][0]).unwrap();
    for field in ["forms", "code", "request_health", "assistant_prose"] {
        assert!(usage_wire.get(field).is_none());
    }
    let options = IterationReadOptions {
        request_health: false,
    };
    let shown = db.turn_iterations(&id, options).unwrap();
    assert!(shown.iter().all(|i| i.request_health.is_none()));
    assert_eq!(
        db.iterations_exact(&[first.clone(), "missing".into()], options)
            .unwrap()[&first],
        shown[0]
    );
    assert_eq!(db.session_transcript(&sid).unwrap()[0].iterations, shown);
}

#[test]
fn a_running_turn_sums_its_iterations_and_finish_does_not_double_them() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db);
    let id = turn(&db, &sid, "live");
    for (input, output, cost) in [(10, 3, 0.25), (20, 5, 0.5)] {
        db.iteration_append(&NewIteration {
            turn_id: id.clone(),
            tokens: Some(Tokens {
                input: Some(input),
                output: Some(output),
                cached: Some(4),
                ..Default::default()
            }),
            cost_usd: Some(cost),
            ..Default::default()
        })
        .unwrap();
    }
    let live = db.session_turn(&sid, &id).unwrap().unwrap();
    assert_eq!(live.meta.status, TurnStatus::Running);
    assert_eq!(
        (
            live.iteration_count,
            live.input_tokens,
            live.input_cache_read_tokens
        ),
        (2, 30, 8)
    );
    assert_eq!((live.output_tokens, live.total_cost), (8, 0.75));
    db.turn_finish(
        &id,
        &FinishTurn {
            status: Some(TurnStatus::Done),
            iteration_count: Some(2),
            ..Default::default()
        },
    )
    .unwrap();
    let done = db.session_turn(&sid, &id).unwrap().unwrap();
    assert_eq!((done.iteration_count, done.input_tokens), (2, 30));
    assert_eq!((done.output_tokens, done.total_cost), (8, 0.75));
}

#[test]
fn retry_starts_a_new_attempt_but_keeps_exact_read() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db);
    let id = turn(&db, &sid, "history");
    let add = |code: &str| {
        db.iteration_append(&NewIteration {
            turn_id: id.clone(),
            code: code.into(),
            ..Default::default()
        })
        .unwrap()
    };
    add("prefix step 1");
    let second = add("prefix step 2");
    db.turn_retry(&id, None, None, None).unwrap();
    let new = add("  /help");
    let meta = db.iterations_meta(&[id.clone(), "missing".into()]).unwrap();
    assert!(meta["missing"].is_empty());
    assert_eq!(meta[&id][0].id, new);
    assert_eq!(meta[&id][0].position, 1);
    assert!(meta[&id][0].is_local_command_candidate);
    assert_eq!(
        db.iterations_exact(
            std::slice::from_ref(&second),
            IterationReadOptions::default()
        )
        .unwrap()[&second]
            .code,
        "prefix step 2"
    );
}

fn running_step(turn: &str, position: i64, revision: i64) -> serde_json::Value {
    let id = format!("{turn}:{position}");
    serde_json::json!({"id":id,"position":position,"revision":revision,"status":"running",
        "blocks":[
            {"id":format!("{id}:0"),"index":0,"status":"done","stdout":"a"},
            {"id":format!("{id}:1"),"index":1,"status":"running","started_at":5}],
        "waiting":[{"id":format!("{id}:2"),"index":2,"status":"running","code":"ls()","tool_call_id":"b"}]})
}

fn never_ran(step: &serde_json::Value, status: &str) {
    let id = format!("{}:2", step["id"].as_str().unwrap());
    assert_eq!(
        step["blocks"][2],
        serde_json::json!({"id":id,"index":2,"code":"ls()","tool_call_id":"b","status":status})
    );
    assert_eq!(step.get("waiting"), None);
}

fn packed(step: &serde_json::Value) -> PackedStep {
    PackedStep::new(&StepRecord::from_json(step.to_string().as_bytes()).unwrap()).unwrap()
}

fn stored_steps(db: &SqliteStore, turn: &str) -> Vec<serde_json::Value> {
    db.turns_steps(&[turn.to_owned()], &StepRead::All).unwrap()[turn]
        .iter()
        .map(|row| json!(row.step))
        .collect()
}

#[test]
fn a_limited_read_keeps_the_revisions_of_earlier_steps() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db);
    let turn = turn(&db, &sid, "steps");
    for position in 1..=4 {
        let step = serde_json::json!({"id":format!("{turn}:{position}"),"position":position,
            "revision":position + 1,"status":"done","blocks":[],"thinking":"Long text."});
        assert!(db.step_put(&turn, None, &packed(&step)).unwrap());
    }
    let ids = [turn.clone()];
    let whole = db
        .turns_steps(&ids, &StepRead::All)
        .unwrap()
        .remove(&turn)
        .unwrap();
    let within = |steps, bytes| {
        let limit = StepLimit { steps, bytes };
        db.turns_steps(&ids, &StepRead::Newest(limit))
            .unwrap()
            .remove(&turn)
            .unwrap()
    };
    let read = |steps| within(steps, usize::MAX);
    let limited = read(2);
    assert_eq!(limited[2..], whole[2..]);
    for (short, full) in limited[..2].iter().zip(&whole) {
        assert_eq!(short.revision, full.revision);
        assert_eq!(
            full.step.as_ref().map(StepRevision::from),
            Some(full.revision.clone())
        );
        assert_eq!(short.step, None);
    }
    assert_eq!(read(4), whole);
    assert_eq!(read(9), whole);
    // The bytes count from the newest step, and the step that passes them ends the read.
    let shown = whole[2..].iter().filter_map(|row| row.step.as_ref());
    let last: usize = shown.map(canonical_json_len).sum();
    assert_eq!(within(9, last), limited);
    assert_eq!(within(9, last + 1), limited);
    let read = |bytes| {
        within(9, bytes)
            .iter()
            .filter(|row| row.step.is_some())
            .count()
    };
    assert_eq!([read(last - 1), read(0), read(usize::MAX)], [1, 0, 4]);
    let at = |positions: &[u64]| {
        let mut read = db
            .turns_steps(&ids, &StepRead::At(positions.to_vec()))
            .unwrap();
        let rows = read.remove(&turn).unwrap();
        assert!(
            rows.iter()
                .map(|row| &row.revision)
                .eq(whole.iter().map(|row| &row.revision))
        );
        let steps = rows.into_iter().filter_map(|row| row.step);
        steps.map(|step| step.position).collect::<Vec<_>>()
    };
    assert_eq!(at(&[4, 2, 9]), [2, 4]);
    assert!(at(&[]).is_empty());
}

/// The size on the disk says little about a packed step: its head tells the size of its JSON.
#[test]
fn a_packed_step_counts_with_all_of_its_bytes() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db);
    let turn = turn(&db, &sid, "steps");
    for (position, thinking) in [
        (1, "a".to_owned()),
        (2, "same ".repeat(40_000)),
        (3, "b".to_owned()),
    ] {
        let step = serde_json::json!({"id":format!("{turn}:{position}"),"position":position,
            "revision":1,"status":"done","blocks":[],"thinking":thinking});
        assert!(db.step_put(&turn, None, &packed(&step)).unwrap());
    }
    let read = |bytes| {
        let limit = StepLimit { steps: 16, bytes };
        let rows = db
            .turns_steps(std::slice::from_ref(&turn), &StepRead::Newest(limit))
            .unwrap();
        let rows = rows[&turn].iter();
        rows.map(|row| row.step.is_some()).collect::<Vec<_>>()
    };
    assert_eq!(read(64 * 1024), [false, false, true]);
    assert_eq!(read(128 * 1024), [false, false, true]);
    assert_eq!(read(256 * 1024), [true, true, true]);
}

/// The limit counts what a client gets. The store can hold more than that, and a Polish letter is
/// longer in the answer than in the store.
#[test]
fn the_limit_counts_the_step_that_is_shown() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db);
    let turn = turn(&db, &sid, "steps");
    let step = |position, text: &str, more: &str| {
        let id = format!("{turn}:{position}");
        let mut step = serde_json::json!({"id": id, "position": position, "revision": 1,
            "status": "done", "blocks": [{"id": format!("{id}:0"), "index": 0, "status": "done",
            "stdout": text}]});
        let mut stored = packed(&step);
        step["blocks"][0]["render_segments"] = json!([{ "text": more }]);
        stored.view = PackedJson::from_text(step.to_string());
        assert!(db.step_put(&turn, None, &stored).unwrap());
    };
    step(1, &"\u{17c}".repeat(1000), "");
    step(2, &"a".repeat(1000), &"b".repeat(900));
    let read = |bytes| {
        let read = StepRead::Newest(StepLimit { steps: 16, bytes });
        let mut rows = db.turns_steps(std::slice::from_ref(&turn), &read).unwrap();
        let steps = rows.remove(&turn).unwrap().into_iter();
        steps.filter_map(|row| row.step).collect::<Vec<_>>()
    };
    let shown: Vec<_> = read(usize::MAX).iter().map(canonical_json_len).collect();
    assert!(shown[0] > 6000 && shown[1] < 1500, "{shown:?}");
    assert_eq!(read(shown[1] - 1).len(), 0);
    assert_eq!(read(shown[1]).len(), 1);
    assert_eq!(read(shown[1] + shown[0] - 1).len(), 1);
    assert_eq!(read(shown[1] + shown[0]).len(), 2);
}

#[test]
fn a_step_is_replaced_only_by_a_higher_revision() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db);
    let id = turn(&db, &sid, "steps");
    let new = running_step(&id, 1, 3);
    assert!(db.step_put(&id, None, &packed(&new)).unwrap());
    for revision in [2, 3] {
        let mut old = running_step(&id, 1, revision);
        old["assistant_prose"] = "late".into();
        db.step_put(&id, None, &packed(&old)).unwrap();
    }
    // A read gives the calls that wait only when the step is closed.
    let mut read = new;
    read.as_object_mut().unwrap().shift_remove("waiting");
    assert_eq!(stored_steps(&db, &id), [read]);
}

// User report: "Turn ... stopped: Store("Failed")". A large step is stored packed.
#[test]
fn a_large_step_is_read_back_and_closed() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db);
    let id = turn(&db, &sid, "large");
    let mut step = running_step(&id, 1, 1);
    step["assistant_prose"] = "A long reply. ".repeat(4096).into();
    assert!(db.step_put(&id, None, &packed(&step)).unwrap());
    assert_eq!(stored_steps(&db, &id).len(), 1);
    let ids = [id.clone()];
    assert_eq!(db.unfinished_steps(&ids).unwrap()[&id].len(), 1);
    assert_eq!(db.interrupt_open_steps(&[]).unwrap(), 1);
    let stored = stored_steps(&db, &id);
    assert_eq!(stored[0]["status"], "interrupted");
    assert_eq!(stored[0]["assistant_prose"], step["assistant_prose"]);
}

#[test]
fn unfinished_steps_are_the_steps_of_the_last_attempt_without_a_saved_call() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db);
    let put = |turn: &str, position| {
        let step = packed(&running_step(turn, position, 1));
        assert!(db.step_put(turn, None, &step).unwrap());
    };
    let save = |turn: &str, step_position| {
        db.iteration_append(&NewIteration {
            turn_id: turn.into(),
            step_position,
            ..Default::default()
        })
        .unwrap();
    };
    // Steps 1 and 3 have a saved call. The save of step 3 fills the gap at step 2.
    let mixed = turn(&db, &sid, "mixed");
    (1..=4).for_each(|position| put(&mixed, position));
    save(&mixed, Some(1));
    save(&mixed, Some(3));
    let saved = turn(&db, &sid, "saved");
    put(&saved, 1);
    save(&saved, Some(1));
    // A call that does not name its step is found by its position.
    let unnamed = turn(&db, &sid, "unnamed");
    (1..=2).for_each(|position| put(&unnamed, position));
    save(&unnamed, None);
    // Only the last attempt counts: the first one left step 2, the second one steps 2 and 3.
    let retried = turn(&db, &sid, "retried");
    (1..=2).for_each(|position| put(&retried, position));
    save(&retried, Some(1));
    db.turn_retry(&retried, None, None, None).unwrap();
    (1..=3).for_each(|position| put(&retried, position));
    save(&retried, Some(1));
    let restarted = turn(&db, &sid, "restarted");
    put(&restarted, 1);
    db.turn_retry(&restarted, None, None, None).unwrap();
    let other = turn(&db, &session(&db), "other session");
    put(&other, 1);

    let open = |ids: &[&String]| {
        let ids: Vec<String> = ids.iter().map(|id| (*id).clone()).collect();
        db.unfinished_steps(&ids)
            .unwrap()
            .into_iter()
            .map(|(turn, steps)| {
                assert!(steps.iter().all(|step| step.is_unfinished));
                let calls = steps.iter().map(|step| step.forms.len());
                assert!(calls.eq(steps.iter().map(|_| 3)));
                (turn, steps.iter().map(|step| step.position).collect())
            })
            .collect::<std::collections::BTreeMap<String, Vec<i64>>>()
    };
    assert_eq!(
        open(&[&retried, &mixed, &saved, &restarted, &unnamed]),
        [
            (mixed.clone(), vec![2, 4]),
            (retried.clone(), vec![2, 3]),
            (unnamed.clone(), vec![2]),
        ]
        .into()
    );
    assert_eq!(open(&[&other]), [(other.clone(), vec![1])].into());
    assert!(open(&[&saved, &restarted]).is_empty());
}

#[test]
fn a_stopped_gateway_leaves_no_open_step_and_a_cancel_closes_it() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db);
    let lost = turn(&db, &sid, "lost");
    db.step_put(&lost, None, &packed(&running_step(&lost, 1, 2)))
        .unwrap();
    assert_eq!(db.interrupt_open_steps(&[]).unwrap(), 1);
    let step = &stored_steps(&db, &lost)[0];
    assert_eq!(
        (&step["status"], &step["revision"]),
        (&"interrupted".into(), &3.into())
    );
    assert_eq!(step["blocks"][0]["status"], "done");
    assert_eq!(step["blocks"][1]["status"], "interrupted");
    never_ran(step, "interrupted");
    assert_eq!(db.interrupt_open_steps(&[]).unwrap(), 0);

    let cancelled = turn(&db, &sid, "cancelled");
    db.step_put(&cancelled, None, &packed(&running_step(&cancelled, 1, 1)))
        .unwrap();
    db.turn_finish(
        &cancelled,
        &FinishTurn {
            status: Some(TurnStatus::Interrupted),
            prior_outcome: Some(PriorOutcome::Cancelled),
            ..Default::default()
        },
    )
    .unwrap();
    let step = &stored_steps(&db, &cancelled)[0];
    assert_eq!(step["status"], "cancelled");
    assert_eq!(step["blocks"][1]["status"], "cancelled");
    never_ran(step, "cancelled");
}

#[test]
fn a_partial_call_goes_away_when_the_gateway_stops() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db);
    let id = turn(&db, &sid, "partial");
    let step = serde_json::json!({"id":format!("{id}:1"),"position":1,"revision":2,
        "status":"running","blocks":[{"id":format!("{id}:1:0"),"index":0,"status":"running"}]});
    db.step_put(&id, None, &packed(&step)).unwrap();
    db.interrupt_open_steps(&[]).unwrap();
    assert_eq!(stored_steps(&db, &id)[0]["blocks"], json!([]));
}

#[test]
fn history_projects_fixture_content_and_counts_only_the_latest_attempt() {
    let fixture: serde_json::Value = serde_json::from_str(include_str!(
        "../../../../contract/fixtures/session-read.json"
    ))
    .unwrap();
    let request = fixture["turn"]["user_request"].as_str().unwrap();
    let answer = prose("answer", fixture["turn"]["answer"].as_str().unwrap());
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db);
    let id = turn(&db, &sid, request);
    db.iteration_append(&NewIteration {
        turn_id: id.clone(),
        code: "old attempt".into(),
        ..Default::default()
    })
    .unwrap();
    db.turn_retry(&id, None, None, None).unwrap();
    assert_eq!(db.turn_history(&sid).unwrap()[0].iteration_count, 0);
    db.iteration_append(&NewIteration {
        turn_id: id.clone(),
        code: "new attempt".into(),
        ..Default::default()
    })
    .unwrap();
    db.turn_finish(
        &id,
        &FinishTurn {
            content: Some(answer.clone()),
            ..Default::default()
        },
    )
    .unwrap();
    let second = turn(&db, &sid, "continue");
    let history = db.turn_history(&sid).unwrap();
    assert_eq!(history[0].turn_pos, 0);
    assert_eq!(history[0].session_turn_id, id);
    assert_eq!(history[0].user_request.as_deref(), Some(request));
    assert_eq!(history[0].iteration_count, 1);
    assert_eq!(history[0].content, Some(answer));
    assert_eq!(history[1].turn_pos, 1);
    assert_eq!(history[1].session_turn_id, second);
    assert_eq!(history[1].content, None);
}

// A Council message names its sender by the title of the sender's session.
#[test]
fn council_turn_names_the_author_session_title() {
    let db = SqliteStore::memory().unwrap();
    let author = session(&db);
    let sid = session(&db);
    db.session_update_title(&author, Some("Worker crash analysis"))
        .unwrap();
    let entry = db
        .council_insert(
            &NewCouncilEntry {
                activation_id: "active".into(),
                content: "Take the fix.".into(),
                title: Some("Fix".into()),
                fingerprint: "title".into(),
                ..NewCouncilEntry::new("fixture".into(), author.clone(), "title".into())
            },
            &[],
            false,
        )
        .unwrap()
        .entry;
    let id = db
        .turn_create(&NewTurn {
            session_id: sid.clone(),
            user_request: Some("Take the fix.".into()),
            council_entry_id: Some(entry.entry_id.cast_signed()),
            request_kind: RequestKind::Council,
            ..Default::default()
        })
        .unwrap();
    let council = db
        .session_turn(&sid, &id)
        .unwrap()
        .unwrap()
        .council
        .unwrap();
    assert_eq!(council.author_session_id.as_str(), author);
    assert_eq!(
        council.author_title.as_deref(),
        Some("Worker crash analysis")
    );
    let tree = db.snapshot_tree(&sid, 1024 * 1024).unwrap().unwrap();
    let (restored, _) = db
        .restore_snapshot(
            tree,
            &RestoreSnapshot {
                root: "/restored".into(),
                space_id: None,
                key: None,
                sha256: "fixture".into(),
                is_atif: false,
            },
        )
        .unwrap();
    let history = db.session_turns(&restored).unwrap();
    assert_eq!(
        history[0].user_request.as_deref(),
        Some("[Council] Take the fix.")
    );
    assert!(history[0].council.is_none());
}

#[test]
fn session_route_ignores_space_turns() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db);
    let owner = turn(&db, &sid, "owner request");
    let owner_cost = TurnCost {
        provider: Some("owner-provider".into()),
        model: Some("owner-model".into()),
        ..Default::default()
    };
    assert!(
        db.turn_finish(
            &owner,
            &FinishTurn {
                status: Some(TurnStatus::Done),
                cost: Some(owner_cost),
                ..Default::default()
            },
        )
        .unwrap()
    );
    let expected = Some(TurnRoute {
        provider: "owner-provider".into(),
        account: None,
        model: "owner-model".into(),
    });
    assert_eq!(db.session_route(&sid).unwrap(), expected);

    let space_cost = TurnCost {
        provider: Some("space-provider".into()),
        model: Some("space-model".into()),
        ..Default::default()
    };
    for (status, cost) in [
        (TurnStatus::Error, None),
        (TurnStatus::Done, Some(space_cost)),
    ] {
        let shared = db
            .turn_create(&NewTurn {
                session_id: sid.clone(),
                user_request: Some("space request".into()),
                from_space: true,
                ..Default::default()
            })
            .unwrap();
        assert!(
            db.turn_finish(
                &shared,
                &FinishTurn {
                    status: Some(status),
                    cost,
                    ..Default::default()
                },
            )
            .unwrap()
        );
        assert_eq!(db.session_route(&sid).unwrap(), expected);
    }
}

/// A turn route sticks only after the last model choice. A fork keeps the choice and the route.
#[test]
fn session_route_follows_the_last_model_choice_and_survives_a_fork() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db);
    let tick = || std::thread::sleep(std::time::Duration::from_millis(3));
    let ran = |id: &str, model: &str| {
        let cost = TurnCost {
            provider: Some("test".into()),
            model: Some(model.into()),
            ..Default::default()
        };
        let finish = FinishTurn {
            status: Some(TurnStatus::Done),
            cost: Some(cost),
            ..Default::default()
        };
        assert!(db.turn_finish(id, &finish).unwrap());
    };
    let route = |model: &str| {
        Some(TurnRoute {
            provider: "test".into(),
            account: None,
            model: model.into(),
        })
    };
    let first = turn(&db, &sid, "one");
    ran(&first, "first");
    assert_eq!(db.session_route(&sid).unwrap(), route("first"));
    tick();
    db.session_set_model_pref(&sid, None, None, None).unwrap();
    assert_eq!(db.session_route(&sid).unwrap(), None);
    tick();
    let second = turn(&db, &sid, "two");
    ran(&second, "second");
    assert_eq!(db.session_route(&sid).unwrap(), route("second"));
    let fork = |through: &str| {
        db.session_fork_with_state(&sid, through, "/fork", &mut |_, _| Ok(()))
            .unwrap()
            .unwrap()
    };
    assert_eq!(db.session_route(&fork(&second)).unwrap(), route("second"));
    tick();
    db.session_set_model_pref(&sid, Some("test"), Some("first"), None)
        .unwrap();
    assert_eq!(db.session_route(&sid).unwrap(), None);
    assert_eq!(db.session_route(&fork(&second)).unwrap(), None);
    let account = "9b8a7c6d-5e4f-4a3b-8c2d-1e0f9a8b7c6d";
    let pinned = |id: &str| db.session_get(id).unwrap().unwrap().model_pref;
    db.session_set_model_pref(&sid, Some("test"), Some("first"), Some(account))
        .unwrap();
    assert_eq!(
        pinned(&sid),
        Some(ModelPref {
            provider: "test".into(),
            model: "first".into(),
            account: Some(account.into()),
        })
    );
    assert_eq!(pinned(&fork(&second)), pinned(&sid));
    db.session_set_model_pref(&sid, None, Some("first"), Some(account))
        .unwrap();
    assert_eq!(pinned(&sid).and_then(|pin| pin.account), None);
    db.session_set_model_pref(&sid, Some("test"), None, Some(account))
        .unwrap();
    assert_eq!(pinned(&sid), None);
}
