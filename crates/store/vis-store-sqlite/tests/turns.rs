use serde_json::json;
use vis_store::*;
use vis_store_sqlite::SqliteStore;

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

#[test]
fn exact_turn_read_and_cas() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db);
    let other = session(&db);
    let id = turn(&db, &sid, "request");
    let answer = json!([{"type":"prose","markdown":"full answer"}]);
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
fn confirmed_turn_context_cannot_overwrite_a_newer_run_or_drop_folds() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db);
    let first = turn(&db, &sid, "Fold the history");
    let fold = json!({"session_summaries_revision":1,"session_summaries":[]});
    db.turn_finish(
        &first,
        &FinishTurn {
            status: Some(TurnStatus::Done),
            ctx: Some(fold.clone()),
            ..Default::default()
        },
    )
    .unwrap();
    let id = turn(&db, &sid, "Open the runtime");
    let state = db.turn_states(&id).unwrap()[0].state_id.clone();
    let facts = || {
        json!({"session_access":{"is_jailed":true,"changes_require":"reload"},
        "session_env":{"host":{"os":"macos"}},"session_council":{"default_group_id":"fixture"}})
        .as_object()
        .unwrap()
        .clone()
    };
    assert!(db.turn_merge_ctx(&id, &state, facts()).unwrap());
    let saved = db.session_latest_ctx(&sid).unwrap().unwrap();
    assert_eq!(
        saved["session_summaries_revision"],
        fold["session_summaries_revision"]
    );
    assert_eq!(saved["session_summaries"], fold["session_summaries"]);
    assert_eq!(saved["session_access"]["is_jailed"], true);

    db.turn_finish_run(
        &id,
        &state,
        &FinishTurn {
            status: Some(TurnStatus::Done),
            ..Default::default()
        },
    )
    .unwrap();
    assert!(!db.turn_merge_ctx(&id, &state, facts()).unwrap());
    let retry = db.turn_retry(&id, None, None, None).unwrap().unwrap();
    assert!(!db.turn_merge_ctx(&id, &state, facts()).unwrap());
    assert!(db.turn_merge_ctx(&id, &retry, facts()).unwrap());
    assert_eq!(db.session_latest_ctx(&sid).unwrap(), Some(saved));
    let without_group = serde_json::Map::from_iter([("session_council".into(), json!(null))]);
    assert!(db.turn_merge_ctx(&id, &retry, without_group).unwrap());
    let saved = db.session_latest_ctx(&sid).unwrap().unwrap();
    assert!(saved.get("session_council").is_none());
    assert_eq!(saved["session_summaries"], fold["session_summaries"]);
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
    for limit in [0, 1, 2, 24] {
        let expected = db.session_turn_window(&sid, limit, None).unwrap();
        assert_eq!(
            db.session_recent_turn_ids(&sid, limit).unwrap(),
            expected
                .turns
                .into_iter()
                .map(|turn| turn.id)
                .collect::<Vec<_>>()
        );
    }
    assert!(db.session_recent_turn_ids("missing", 8).unwrap().is_empty());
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
        .council_source(
            &sid,
            &CouncilSourceInput {
                session_turn_soul_id: Some(id.clone()),
                ..Default::default()
            },
        )
        .unwrap()
        .session_turn_state_id
        .unwrap();
    let insert = |key: &str, state: &str| {
        let source = json!({"session_id":sid,"session_turn_soul_id":id,
            "session_turn_state_id":state,"operation_id":key,
            "scope":{"turn":1,"iter":1,"next_form":1}});
        db.council_insert(
            &NewCouncilEntry {
                group_id: Some("fixture".into()),
                author_session_id: sid.clone(),
                activation_id: id.clone(),
                source: "host".into(),
                content: "Council fixture".into(),
                title: Some("Council fixture".into()),
                idempotency_key: key.into(),
                fingerprint: key.into(),
                source_ref: Some(source),
                ..Default::default()
            },
            &[],
            None,
        )
        .unwrap()
        .entry
    };
    let entry = insert("host-operation", &attempt);
    let old = insert("previous-attempt", "other-attempt");
    let references = json!([{"entry_id":entry.entry_id,"thread_id":entry.thread_id,
        "group_id":entry.group_id,"source_ref":entry.source_ref}, {"entry_id":old.entry_id}]);
    let iteration = db
        .iteration_append(&NewIteration {
            turn_id: id.clone(),
            council_publications: Some(references.clone()),
            ..Default::default()
        })
        .unwrap();
    let source = db
        .council_get(entry.entry_id)
        .unwrap()
        .unwrap()
        .source_ref
        .unwrap();
    assert_eq!(source["operation_id"], "host-operation");
    assert_eq!(source["session_turn_iteration_id"], iteration);
    let source = db
        .council_get(old.entry_id)
        .unwrap()
        .unwrap()
        .source_ref
        .unwrap();
    assert!(source.get("session_turn_iteration_id").is_none());
    let rows = db
        .turn_iterations(&id, IterationReadOptions::default())
        .unwrap();
    assert_eq!(rows[0].council_publications, Some(references));
}

#[test]
fn display_forms_health_and_raw_prose() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db);
    let id = turn(&db, &sid, "");
    let code = "print('source')";
    let health = json!({"budget-tokens":30});
    let first = db
        .iteration_append(&NewIteration {
            turn_id: id.clone(),
            code: code.into(),
            forms: vec![json!({"src":code,"stdout":"source"})],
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
    db.iteration_append(&NewIteration {
        turn_id: id.clone(),
        assistant_prose: Some("raw prose".into()),
        presentation_content: Some(json!("display prose")),
        ..Default::default()
    })
    .unwrap();
    let full = db
        .turn_iterations(&id, IterationReadOptions::default())
        .unwrap();
    assert_eq!(full.len(), 3);
    assert_eq!(full[0].forms.as_ref().unwrap()[0]["src"], code);
    assert_eq!(full[0].assistant_prose.as_deref(), Some("fallback prose"));
    assert_eq!(full[1].assistant_prose, None);
    assert_eq!(full[2].assistant_prose.as_deref(), Some("raw prose"));
    assert_eq!(full[0].request_health, Some(health));
    let usage = db
        .turns_iteration_usage(&[id.clone(), "missing".into()])
        .unwrap();
    assert!(usage["missing"].is_empty());
    assert_eq!(usage[&id][0].input_tokens, 1);
    assert_eq!(usage[&id][0].forms.as_ref().unwrap()[0]["stdout"], "source");
    assert!(
        usage[&id][0].forms.as_ref().unwrap()[0]
            .get("src")
            .is_none()
    );
    let usage_wire = serde_json::to_value(&usage[&id][0]).unwrap();
    for field in ["code", "request_health", "assistant_prose"] {
        assert!(usage_wire.get(field).is_none());
    }
    let options = IterationReadOptions {
        request_health: false,
    };
    let shown = db
        .turns_iterations(std::slice::from_ref(&id), options)
        .unwrap();
    assert!(shown[&id].iter().all(|i| i.request_health.is_none()));
    assert_eq!(
        db.iterations_exact(&[first.clone(), "missing".into()], options)
            .unwrap()[&first],
        shown[&id][0]
    );
    assert_eq!(
        db.session_transcript(&sid).unwrap()[0].iterations,
        shown[&id]
    );
}

#[test]
fn trace_prefix_and_retry_exclude_old_payloads_but_keep_exact_read() {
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
    let first = add("prefix step 1");
    let second = add("prefix step 2");
    let full = db.turn_trace(&id, None, Some("stale")).unwrap();
    let revision = full.trace_revision.unwrap();
    let prefix = db.turn_trace(&id, Some(1), Some(&revision)).unwrap();
    assert_eq!(prefix.prefix_revision, Some(revision.clone()));
    assert_eq!(prefix.iterations[0].id, first);
    assert_eq!(prefix.iterations.len(), 1);
    db.turn_retry(&id, None, None, None).unwrap();
    let new = add("  /help");
    let repair = db.turn_trace(&id, Some(1), Some(&revision)).unwrap();
    assert_ne!(repair.trace_revision, Some(revision));
    assert_eq!(repair.iterations[0].id, new);
    assert_eq!(repair.iterations[0].position, 1);
    let meta = db.iterations_meta(&[id.clone(), "missing".into()]).unwrap();
    assert!(meta["missing"].is_empty());
    assert_eq!(meta[&id][0].id, new);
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

#[test]
fn history_projects_fixture_content_and_counts_only_the_latest_attempt() {
    let fixture: serde_json::Value = serde_json::from_str(include_str!(
        "../../../../contract/fixtures/session-read.json"
    ))
    .unwrap();
    let request = fixture["turn"]["user_request"].as_str().unwrap();
    let answer = json!([{"type":"prose","markdown":fixture["turn"]["answer"]}]);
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
                group_id: Some("fixture".into()),
                author_session_id: author.clone(),
                activation_id: "active".into(),
                source: "host".into(),
                content: "Take the fix.".into(),
                title: Some("Fix".into()),
                idempotency_key: "title".into(),
                fingerprint: "title".into(),
                ..Default::default()
            },
            &[],
            None,
        )
        .unwrap()
        .entry;
    let id = db
        .turn_create(&NewTurn {
            session_id: sid.clone(),
            user_request: Some("Take the fix.".into()),
            council_entry_id: Some(entry.entry_id),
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
    assert_eq!(council.author_session_id, author);
    assert_eq!(
        council.author_title.as_deref(),
        Some("Worker crash analysis")
    );
}
