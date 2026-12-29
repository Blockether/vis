use serde_json::json;
use vis_contract::{
    calls::StoredCall,
    content::Block,
    context::Utilization,
    folds::Intent,
    nullable::Nullable,
    steps::StepError,
    usage::{HealthRoot, SideCall, SideCallTokens, StoredHealth},
};
use vis_store::*;
use vis_store_sqlite::SqliteStore;

fn measured(tokens: u64) -> Utilization {
    Utilization {
        latest_measured_input_tokens: Some(tokens),
        ..Utilization::default()
    }
}

fn session(db: &SqliteStore, title: &str) -> String {
    db.session_create(&NewSession {
        root: "/work".into(),
        channel: Some("api".into()),
        title: Some(title.into()),
        ..Default::default()
    })
    .unwrap()
}
fn turn(db: &SqliteStore, sid: &str, request: &str) -> String {
    db.turn_create(&NewTurn {
        session_id: sid.into(),
        user_request: Some(request.into()),
        ..Default::default()
    })
    .unwrap()
}
/// A request health with one linked root.
fn roots() -> StoredHealth {
    StoredHealth {
        roots: Some(vec![HealthRoot::new("/linked".into())]),
        ..StoredHealth::default()
    }
}
fn warm(cost_usd: f64) -> SideCall {
    SideCall {
        created_at: 1,
        provider: "p".into(),
        model: "m".into(),
        tokens: SideCallTokens::new(1, 1),
        cost_usd: Some(cost_usd),
    }
}

#[test]
fn fts_keeps_request_reply_and_title_bands() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db, "Punctuation ???");
    let tid = turn(&db, &sid, "the user remembers dialogs");
    let iter = db
        .iteration_append(&NewIteration {
            turn_id: tid.clone(),
            assistant_prose: Some("assistant observed dialogs".into()),
            thinking: Some("reasoning about local types".into()),
            ..Default::default()
        })
        .unwrap();
    assert_eq!(
        db.session_search_ids(None, "???").unwrap(),
        std::slice::from_ref(&sid)
    );
    assert!(
        db.session_search(Some("tui"), "dia", None)
            .unwrap()
            .is_empty()
    );
    assert!(
        db.session_search(Some("api"), "dia", Some(&[]))
            .unwrap()
            .is_empty()
    );
    let matches = db
        .session_search(Some("api"), "dia", Some(std::slice::from_ref(&sid)))
        .unwrap();
    assert_eq!(matches[0].found.rank, 1);
    assert!(matches[0].found.is_in_request && matches[0].found.is_in_reply);
    assert_eq!(
        matches[0]
            .found
            .hits
            .iter()
            .map(|h| h.side)
            .collect::<Vec<_>>(),
        [SearchSide::Request, SearchSide::Reply]
    );
    assert_eq!(matches[0].found.hits[0].turn_id.as_str(), tid);
    assert_eq!(matches[0].found.hits[0].turn_position, 0);
    assert_eq!(
        matches[0].found.hits[1].part.as_deref(),
        Some(iter.as_str())
    );
    // Session search reads requests and prose, as find in a session does: thinking stays out.
    assert!(
        db.session_search(None, "reasoning", None)
            .unwrap()
            .is_empty()
    );
    assert_eq!(
        db.search(
            &SearchQuery::Text("dialogs".into()),
            &SearchOptions {
                field: Some("answer_text".into()),
                ..Default::default()
            }
        )
        .unwrap()[0]
            .owner_id,
        iter
    );
    assert!(
        db.search(&SearchQuery::Text("???".into()), &SearchOptions::default())
            .unwrap()
            .is_empty()
    );
    db.session_delete_tree(&sid).unwrap();
    assert!(db.session_search_ids(None, "dia").unwrap().is_empty());
}

#[test]
fn usage_counts_current_turn_attempts_and_marks_health_stale() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db, "usage");
    assert!(db.session_usage(&sid, false).unwrap().is_none());
    assert_eq!(
        db.session_usage(&sid, true).unwrap().unwrap(),
        UsageTotals::default()
    );
    let first = turn(&db, &sid, "first");
    let add = |id: &str, total| {
        db.iteration_append(&NewIteration {
            turn_id: id.into(),
            tokens: Some(Tokens {
                input: Some(total),
                cached: Some(1),
                ..Default::default()
            }),
            request_health: Some(roots()),
            forms: vec![
                StoredCall {
                    tool_name: Some("other".into()),
                    ..StoredCall::default()
                },
                StoredCall {
                    tool_name: Some("runtime".into()),
                    is_timeout: true,
                    ..StoredCall::default()
                },
                StoredCall {
                    tool_name: Some(" ".into()),
                    ..StoredCall::default()
                },
            ],
            ..Default::default()
        })
        .unwrap()
    };
    add(&first, 12);
    db.turn_retry(&first, None, None, None).unwrap();
    add(&first, 7);
    db.turn_finish(
        &first,
        &FinishTurn {
            status: Some(TurnStatus::Interrupted),
            ..Default::default()
        },
    )
    .unwrap();
    let stats = db.session_turn_stats(&sid).unwrap().unwrap();
    assert_eq!(stats.answer_count, 1);
    assert!(stats.is_latest_turn_interrupted);
    let second = turn(&db, &sid, "second");
    assert!(
        !db.session_turn_stats(&sid)
            .unwrap()
            .unwrap()
            .is_latest_turn_interrupted
    );
    let usage = db.session_usage(&sid, false).unwrap().unwrap();
    assert_eq!(usage.turn_count, 2);
    assert_eq!(usage.iteration_count, 1);
    assert_eq!(usage.input_tokens, 7);
    assert_eq!(usage.input_regular_tokens, 6);
    assert_eq!(usage.tool_call_count, 2);
    assert_eq!(usage.tool_failure_count, 1);
    let health = usage.health.unwrap();
    assert!(health.stale);
    assert_eq!(health.roots, roots().roots);
    assert_eq!(
        db.previous_session_request_usage(&sid, Some(&second))
            .unwrap()
            .unwrap()
            .last_request_turn_id,
        first
    );
    assert_eq!(
        db.turn_latest_request_usage(&first)
            .unwrap()
            .unwrap()
            .input_tokens,
        7
    );
}

/// The messages of a turn, as a reader gets them: the request, its folded form and the text of
/// each message sent into a step.
fn messages(db: &SqliteStore, sid: &str) -> Vec<(Option<String>, Option<String>, Vec<String>)> {
    db.session_transcript(sid)
        .unwrap()
        .into_iter()
        .map(|row| {
            let sent = row
                .iterations
                .into_iter()
                .flat_map(|step| step.user_input.unwrap_or_default());
            (
                row.turn.user_request,
                row.turn.display_request,
                sent.map(|m| m.request).collect(),
            )
        })
        .collect()
}

#[test]
fn messages_survive_a_fork_and_a_snapshot() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db, "source");
    let old = db
        .turn_create(&NewTurn {
            session_id: sid.clone(),
            user_request: Some("firstplum pasted text".into()),
            display_request: Some("firstplum [Pasted #1]".into()),
            ..Default::default()
        })
        .unwrap();
    let sent = ["sentpear", "sentfig"]
        .map(|text| vis_contract::steps::StepUserInput::new(text.to_owned().into(), text.into()));
    db.iteration_append(&NewIteration {
        turn_id: old.clone(),
        user_input: Some(sent.into()),
        ..Default::default()
    })
    .unwrap();
    let source = messages(&db, &sid);
    assert_eq!(source[0].0.as_deref(), Some("firstplum pasted text"));
    assert_eq!(source[0].1.as_deref(), Some("firstplum [Pasted #1]"));
    assert_eq!(source[0].2, ["sentpear", "sentfig"]);

    let fork = db
        .session_fork_with_state(&sid, &old, "/fork", &mut |_, _| Ok(()))
        .unwrap()
        .unwrap();
    assert_eq!(messages(&db, &fork), source);
    let tree = db.snapshot_tree(&sid, 1024).unwrap().unwrap();
    let (restored, _) = db
        .restore_snapshot(
            tree,
            &RestoreSnapshot {
                root: "/restored".into(),
                space_id: None,
                key: None,
                sha256: "test".into(),
                is_atif: false,
            },
        )
        .unwrap();
    assert_eq!(messages(&db, &restored), source);
    // Search finds a message that came into a running turn, in each copy.
    let mut found = db.session_search_ids(None, "sentpear").unwrap();
    found.sort();
    let mut all = [sid, fork, restored];
    all.sort();
    assert_eq!(found, all);
}

#[test]
fn fork_at_turn_copies_a_prefix_with_fresh_ids_and_settings() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db, "source");
    let old = turn(&db, &sid, "fork point");
    let step = db
        .iteration_append(&NewIteration {
            turn_id: old.clone(),
            code: "print(1)".into(),
            forms: vec![StoredCall {
                src: Some("print(1)".into()),
                stdout: Some("copied".into()),
                ..StoredCall::default()
            }],
            ..Default::default()
        })
        .unwrap();
    let add_artifact = |iteration: &str, filename: &str| {
        db.append_iteration_attachment(
            iteration,
            &NewAttachment {
                media_type: "text/plain".into(),
                filename: Some(filename.into()),
                base64: Some("eA==".into()),
                ..Default::default()
            },
        )
        .unwrap()
        .unwrap();
    };
    add_artifact(&step, "first.txt");
    for i in 2..=8 {
        let step = db
            .iteration_append(&NewIteration {
                turn_id: old.clone(),
                ..Default::default()
            })
            .unwrap();
        add_artifact(&step, &format!("step-{i}.txt"));
    }
    let gallery = |id| {
        let mut rows = db
            .session_attachments_meta(id)
            .unwrap()
            .into_iter()
            .map(|row| {
                (
                    row.iteration_id.unwrap(),
                    row.attachment.info.filename.unwrap(),
                )
            })
            .collect::<Vec<_>>();
        rows.sort();
        rows
    };
    let source_gallery = gallery(&sid);
    turn(&db, &sid, "after fork");
    db.set_session_setting(&sid, "sounds", Some(&json!(false)))
        .unwrap();
    let fork = db
        .session_fork_with_state(&sid, &old, "/fork", &mut |_, _| Ok(()))
        .unwrap()
        .unwrap();
    assert_eq!(db.session_roots().unwrap()[&fork], "/fork");
    let transcript = db.session_transcript(&fork).unwrap();
    assert_eq!(transcript.len(), 1);
    assert_ne!(transcript[0].turn.meta.id, old);
    assert_eq!(transcript[0].turn.meta.status, TurnStatus::Interrupted);
    let forked = &transcript[0].turn.content[0];
    assert!(matches!(forked, Block::Notice { code, .. } if code == "turn_forked"));
    assert_ne!(transcript[0].iterations[0].id, step);
    assert_eq!(
        transcript[0].iterations[0].forms[0].stdout.as_deref(),
        Some("copied")
    );
    assert_eq!(
        db.session_turns(&sid).unwrap()[0].meta.status,
        TurnStatus::Running
    );
    assert_eq!(db.session_settings(&fork).unwrap()["sounds"], false);
    assert!(db.session_usage(&fork, false).unwrap().is_none());
    let copied_gallery = gallery(&fork);
    assert_eq!(copied_gallery.len(), source_gallery.len());
    for ((old_id, old_name), (new_id, new_name)) in source_gallery.iter().zip(&copied_gallery) {
        assert_eq!(old_name, new_name);
        assert_ne!(old_id, new_id);
    }
}

fn intent(gist: &str) -> Intent {
    Intent {
        gist: Some(gist.into()),
        ..Intent::default()
    }
}

#[test]
fn fork_collapses_sparse_retries_at_each_prefix() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db, "source");
    let first = turn(&db, &sid, "measure");
    let state = db.turn_states(&first).unwrap()[0].state_id.clone();
    let measurement = measured(42);
    assert!(db.save_pressure(&first, &state, &measurement).unwrap());
    let [early, kept, replacement] = ["early", "kept", "replacement"].map(intent);
    let head = db
        .append_fold(&first, &state, (0, 0), &[], &early)
        .unwrap()
        .unwrap();
    let head = db
        .append_fold(&first, &state, head, &[], &kept)
        .unwrap()
        .unwrap();
    let retry = db.turn_retry(&first, None, None, None).unwrap().unwrap();
    assert!(
        db.append_fold(&first, &retry, head, &[0], &replacement)
            .unwrap()
            .is_some()
    );
    db.turn_retry(&first, None, None, None).unwrap().unwrap();
    db.session_fork(
        &sid,
        &ForkSession {
            root: "/branch".into(),
            ..Default::default()
        },
    )
    .unwrap()
    .unwrap();
    let second = turn(&db, &sid, "measure again");
    let state = db.turn_states(&second).unwrap()[0].state_id.clone();
    assert!(db.save_pressure(&second, &state, &measured(9)).unwrap());
    let later = turn(&db, &sid, "later fold");
    let state = db.turn_states(&later).unwrap()[0].state_id.clone();
    let head = db.fold_head(&sid).unwrap();
    assert_eq!(head.0, 3);
    let saved = db.append_fold(&later, &state, head, &[], &early);
    assert!(saved.unwrap().is_some());

    let fork = |source: &str, through: &str| {
        db.session_fork_with_state(source, through, "/fork", &mut |_, _| Ok(()))
            .unwrap()
            .unwrap()
    };
    let child = fork(&sid, &second);
    assert!(db.fold_head(&child).unwrap().1 > db.fold_head(&sid).unwrap().1);
    db.session_delete_tree(&sid).unwrap();
    let folds = FoldFacts {
        revision: 3,
        intents: vec![kept, replacement],
    };
    assert_eq!(db.session_folds(&child).unwrap(), folds);
    assert_eq!(
        db.session_pressure(&child).unwrap(),
        PressureFacts {
            measurement: Some(measured(9)),
            stale: false,
        }
    );
    let prefix = fork(&child, &db.session_turns(&child).unwrap()[0].meta.id);
    assert_eq!(db.session_folds(&prefix).unwrap(), folds);
    assert_eq!(
        db.session_pressure(&prefix).unwrap(),
        PressureFacts {
            measurement: Some(measurement),
            stale: true,
        }
    );
}

#[test]
fn fork_does_not_assign_a_discarded_show_to_the_same_retry_position() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db, "source");
    let image = NewAttachment {
        media_type: "image/png".into(),
        base64: Some("eA==".into()),
        ..Default::default()
    };
    let first = db
        .turn_create(&NewTurn {
            session_id: sid.clone(),
            attachments: vec![image.clone()],
            ..Default::default()
        })
        .unwrap();
    let photo = db.turn_attachments(&first).unwrap()[0].info.id.clone();
    let first_state = db.turn_states(&first).unwrap()[0].state_id.clone();
    assert!(
        db.save_reinspection(&first, &first_state, &photo, 1)
            .unwrap()
    );
    db.iteration_append(&NewIteration {
        turn_id: first.clone(),
        ..Default::default()
    })
    .unwrap();
    let done = FinishTurn {
        status: Some(TurnStatus::Done),
        ..Default::default()
    };
    assert!(db.turn_finish_run(&first, &first_state, &done).unwrap());
    let point = turn(&db, &sid, "inspect");
    let state = db.turn_states(&point).unwrap()[0].state_id.clone();
    let step = NewIteration {
        turn_id: point.clone(),
        ..Default::default()
    };
    let original = db.iteration_append(&step).unwrap();
    let discarded = db
        .append_iteration_attachment(&original, &image)
        .unwrap()
        .unwrap();
    assert!(db.save_reinspection(&point, &state, &photo, 2).unwrap());
    assert!(db.save_reinspection(&point, &state, "outside", 2).unwrap());
    db.iteration_append(&step).unwrap();
    assert!(
        db.save_reinspection(&point, &state, &discarded.id, 3)
            .unwrap()
    );
    db.iteration_append(&step).unwrap();
    let shown = db.session_reinspections(&sid).unwrap();
    assert_eq!(shown[&photo], Reinspection::new(point.as_str(), 2));
    assert_eq!(shown[&discarded.id], Reinspection::new(point.as_str(), 3));
    db.turn_retry(&point, None, None, None).unwrap().unwrap();
    db.iteration_append(&step).unwrap();
    db.iteration_append(&step).unwrap();
    db.iteration_append(&step).unwrap();
    let shown = db.session_reinspections(&sid).unwrap();
    assert_eq!(shown.len(), 1);
    assert_eq!(shown[&photo], Reinspection::new(first.as_str(), 1));
    let later = turn(&db, &sid, "inspect again");
    let state = db.turn_states(&later).unwrap()[0].state_id.clone();
    assert!(db.save_reinspection(&later, &state, &photo, 1).unwrap());
    db.iteration_append(&NewIteration {
        turn_id: later.clone(),
        ..Default::default()
    })
    .unwrap();
    assert_eq!(
        db.session_reinspections(&sid).unwrap()[&photo],
        Reinspection::new(later.as_str(), 1)
    );

    let child = db
        .session_fork_with_state(&sid, &point, "/fork", &mut |_, _| Ok(()))
        .unwrap()
        .unwrap();
    let copied = db.session_turns(&child).unwrap();
    let key = db.turn_attachments(&copied[0].meta.id).unwrap()[0]
        .info
        .id
        .clone();
    assert_ne!(key, photo);
    let shown = db.session_reinspections(&child).unwrap();
    assert_eq!(shown.len(), 1);
    assert_eq!(shown[&key], Reinspection::new(&copied[0].meta.id, 1));
}

#[test]
fn fork_skips_pending_shows_and_remaps_the_last_success() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db, "source");
    let point = db
        .turn_create(&NewTurn {
            session_id: sid.clone(),
            attachments: vec![NewAttachment {
                media_type: "image/png".into(),
                base64: Some("eA==".into()),
                ..Default::default()
            }],
            ..Default::default()
        })
        .unwrap();
    let photo = db.turn_attachments(&point).unwrap()[0].info.id.clone();
    let state = db.turn_retry(&point, None, None, None).unwrap().unwrap();
    let check = |has_success: bool| {
        let child = db
            .session_fork_with_state(&sid, &point, "/fork", &mut |_, _| Ok(()))
            .unwrap()
            .unwrap();
        let copied = &db.session_turns(&child).unwrap()[0].meta.id;
        let key = db.turn_attachments(copied).unwrap()[0].info.id.clone();
        assert_ne!(key, photo);
        let shown = db.session_reinspections(&child).unwrap();
        let replay = db
            .replay_reinspections(&child, copied, &[(&key, copied, 1)])
            .unwrap();
        if !has_success {
            assert!(shown.is_empty());
            assert!(replay.is_empty());
            return;
        }
        assert_eq!(shown.len(), 1);
        assert_eq!(shown[&key], Reinspection::new(copied.as_str(), 1));
        assert_eq!(replay.len(), 1);
        assert_eq!(replay[0].attachment.info.id, key);
        assert_eq!(replay[0].scope, Some((1, 1)));
    };
    assert!(db.save_reinspection(&point, &state, &photo, 1).unwrap());
    assert!(db.save_reinspection(&point, &state, "outside", 1).unwrap());
    check(false);
    db.iteration_append(&NewIteration {
        turn_id: point.clone(),
        ..Default::default()
    })
    .unwrap();
    check(true);
    assert!(db.save_reinspection(&point, &state, &photo, 2).unwrap());
    check(true);
    db.iteration_append(&NewIteration {
        turn_id: point.clone(),
        error: Some(StepError::new("failed")),
        ..Default::default()
    })
    .unwrap();
    check(true);
}

#[test]
fn fork_before_first_checkpoint_stays_empty_even_after_pruning() {
    let db = SqliteStore::memory().unwrap();
    let parent = db
        .session_create(&NewSession {
            root: "/work".into(),
            runtime_id: Some("toy".into()),
            ..Default::default()
        })
        .unwrap();
    let text = turn(&db, &parent, "text only");
    let first = turn(&db, &parent, "first capture");
    let mut row = RuntimeCheckpoint {
        identity: CheckpointIdentity {
            owner: "local".into(),
            session: parent.clone(),
            runtime: "toy".into(),
        },
        turn: first.clone(),
        generation: "writer".into(),
        codec: CheckpointCodec {
            id: "toy-data".into(),
            version: 1,
        },
        bytes: 42,
        sha256: "a".repeat(64),
        artifact: "first".into(),
        provenance: CheckpointProvenance::LocalCapture,
    };
    db.session_claim_checkpoint(&row.identity, &row.generation)
        .unwrap()
        .unwrap();
    let mut capture = |turn: String, artifact: String, previous: Option<&str>| {
        row.turn = turn;
        row.artifact = artifact;
        db.session_commit_checkpoint(previous, &row)
            .unwrap()
            .unwrap()
    };
    let fork = |session: &str, through: &str, expected: usize| {
        db.session_fork_with_state(session, through, "/fork", &mut |_, checkpoints| {
            assert_eq!(checkpoints.len(), expected);
            Ok(())
        })
    };
    capture(first.clone(), "first".into(), None);
    capture(first.clone(), "replacement".into(), Some("first"));
    assert!(fork(&parent, &text, 0).unwrap().is_some());
    assert!(fork(&parent, &first, 1).unwrap().is_some());

    let mut previous = "replacement".to_owned();
    let mut last = String::new();
    for i in 0..8 {
        last = turn(&db, &parent, "later capture");
        let artifact = format!("later-{i}");
        capture(last.clone(), artifact.clone(), Some(&previous));
        previous = artifact;
    }
    assert!(matches!(fork(&parent, &first, 0), Err(Error::Invalid(_))));
    assert!(fork(&parent, &text, 0).unwrap().is_some());

    let child = fork(&parent, &last, 8).unwrap().unwrap();
    let child_turns = db.session_turns(&child).unwrap();
    let id = |request| {
        &child_turns
            .iter()
            .find(|turn| turn.user_request.as_deref() == Some(request))
            .unwrap()
            .meta
            .id
    };
    assert!(fork(&child, id("text only"), 0).unwrap().is_some());
    assert!(matches!(
        fork(&child, id("first capture"), 0),
        Err(Error::Invalid(_))
    ));
}

#[test]
fn state_stage_error_rolls_back_the_fork_and_its_root() {
    let db = SqliteStore::memory().unwrap();
    let parent = session(&db, "parent");
    let selected = turn(&db, &parent, "read state");
    let mut child = String::new();
    let result = db.session_fork_with_state(&parent, &selected, "/fork", &mut |id, _| {
        child = id.into();
        Err(Error::Invalid("Cannot stage checkpoint."))
    });
    assert!(matches!(
        result,
        Err(Error::Invalid("Cannot stage checkpoint."))
    ));
    assert!(!child.is_empty());
    assert!(db.session_get(&child).unwrap().is_none());
    assert_eq!(
        db.session_roots().unwrap().into_keys().collect::<Vec<_>>(),
        [parent]
    );
}

#[test]
fn attachment_origin_survives_storage_and_a_fork() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db, "origin");
    let origin = AttachmentOrigin {
        author: "Bob".into(),
        delivery: "delivery-1".into(),
        version: 2,
    };
    let make = |filename: &str, origin: Option<AttachmentOrigin>| NewAttachment {
        media_type: "text/plain".into(),
        filename: Some(filename.into()),
        base64: Some("eA==".into()),
        origin,
        ..Default::default()
    };
    let source = db
        .turn_create(&NewTurn {
            session_id: sid.clone(),
            user_request: Some("compare".into()),
            attachments: vec![
                make("council.txt", Some(origin.clone())),
                make("own.txt", None),
            ],
            ..Default::default()
        })
        .unwrap();
    let origins = |turn: &str| {
        db.turn_attachments(turn)
            .unwrap()
            .into_iter()
            .map(|row| (row.info.filename.unwrap(), row.info.origin))
            .collect::<Vec<_>>()
    };
    let expected = [
        ("council.txt".to_owned(), Some(origin)),
        ("own.txt".to_owned(), None),
    ];
    assert_eq!(origins(&source), expected);
    let fork = db
        .session_fork_with_state(&sid, &source, "/fork", &mut |_, _| Ok(()))
        .unwrap()
        .unwrap();
    let copied = db.session_turns(&fork).unwrap()[0].meta.id.clone();
    assert_ne!(copied, source);
    assert_eq!(origins(&copied), expected);
}

#[test]
fn batched_turn_attachments_preserve_rows_without_over_limit_payloads() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db, "attachments");
    let make = |filename: &str, data: &str| NewAttachment {
        media_type: "text/plain".into(),
        filename: Some(filename.into()),
        base64: Some(data.into()),
        ..Default::default()
    };
    let first = db
        .turn_create(&NewTurn {
            session_id: sid.clone(),
            user_request: Some("listen".into()),
            attachments: vec![
                make("small.txt", "AAAAAAAAAAA="),
                make("large.txt", "AAAAAAAAAAAA"),
            ],
            ..Default::default()
        })
        .unwrap();
    let second = db
        .turn_create(&NewTurn {
            session_id: sid,
            user_request: Some("second.txt".into()),
            attachments: vec![
                make("second.txt", "eA=="),
                make("second.txt.second", "eQ=="),
            ],
            ..Default::default()
        })
        .unwrap();
    db.iteration_append(&NewIteration {
        turn_id: first.clone(),
        code: "print(1)".into(),
        attachments: vec![make("tool.txt", "eA==")],
        ..Default::default()
    })
    .unwrap();
    let ids = vec![
        second.clone(),
        first.clone(),
        first.clone(),
        "unknown".into(),
    ];
    let full = db
        .turns_attachments(&ids, &AttachmentReadOptions::default())
        .unwrap();
    assert_eq!(full.len(), 2);
    assert_eq!(full[&first], db.turn_attachments(&first).unwrap());
    assert_eq!(full[&second], db.turn_attachments(&second).unwrap());
    let limited = db
        .turns_attachments(
            &ids,
            &AttachmentReadOptions {
                inline_limit: Some(8),
                ..Default::default()
            },
        )
        .unwrap();
    assert_eq!(limited[&first][0], full[&first][0]);
    assert_eq!(limited[&first][1].info, full[&first][1].info);
    assert_eq!(limited[&first][0].info.size, 8);
    assert_eq!(limited[&first][1].info.size, 9);
    assert_eq!(limited[&first][1].base64, Nullable::Absent);
    assert!(
        serde_json::to_value(&limited[&first][1])
            .unwrap()
            .get("base64")
            .is_none()
    );
    let one = db
        .turns_attachments(
            &ids,
            &AttachmentReadOptions {
                attachment_id: Some(full[&second][0].info.id.clone()),
                ..Default::default()
            },
        )
        .unwrap();
    assert!(one[&first].is_empty());
    assert_eq!(one[&second], full[&second][..1]);
    assert!(
        db.turns_attachments(&[], &AttachmentReadOptions::default())
            .unwrap()
            .is_empty()
    );
}

#[test]
fn iteration_attachment_identity_uses_shared_fixture() {
    let fixture: serde_json::Value = serde_json::from_str(include_str!(
        "../../../../contract/fixtures/attachment-reference.json"
    ))
    .unwrap();
    let descriptor = &fixture["cases"][2]["descriptor"];
    let id = descriptor["attachment_id"].as_str().unwrap();
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db, "artifacts");
    let tid = turn(&db, &sid, "render");
    let artifact = NewAttachment {
        id: Some(id.into()),
        version: descriptor["version"].as_i64(),
        media_type: descriptor["media_type"].as_str().unwrap().into(),
        kind: Some(descriptor["kind"].as_str().unwrap().into()),
        filename: Some(descriptor["filename"].as_str().unwrap().into()),
        tool_call_id: Some(descriptor["tool_call_id"].as_str().unwrap().into()),
        storage_uri: Some("memory://plot".into()),
        size: descriptor["size"].as_i64(),
        ..Default::default()
    };
    let iter = db
        .iteration_append(&NewIteration {
            turn_id: tid.clone(),
            attachments: vec![artifact.clone()],
            ..Default::default()
        })
        .unwrap();
    let late = db
        .append_iteration_attachment(
            &iter,
            &NewAttachment {
                base64: Some("eA".into()),
                storage_uri: None,
                kind: None,
                ..artifact
            },
        )
        .unwrap()
        .unwrap();
    assert_eq!(late.turn_id, tid);
    assert_eq!(late.version, 2);
    assert_eq!(late.position, 0);
    let batch = db
        .iterations_attachments(&[iter.clone(), "missing".into(), iter.clone()])
        .unwrap();
    let meta = db
        .iterations_attachments_meta(std::slice::from_ref(&iter))
        .unwrap();
    let original = &batch[&iter][1];
    assert_eq!(original.info.id, id);
    assert_eq!(original.info.source, TurnAttachmentSource::Tool);
    let fields = serde_json::to_value(&original.info).unwrap();
    for key in [
        "tool_call_id",
        "kind",
        "media_type",
        "filename",
        "version",
        "audience",
        "size",
    ] {
        assert_eq!(fields[key], descriptor[key], "{key}");
    }
    assert_eq!(original.base64, Nullable::Null);
    assert!(!meta[&iter][1].has_bytes);
    assert_eq!(
        batch[&iter][0].base64.value().map(String::as_str),
        Some("eA==")
    );
    assert!(meta[&iter][0].has_bytes);
    assert_eq!(
        db.attachment_bytes(&late.id).unwrap().as_deref(),
        Some(b"x".as_slice())
    );
}

#[test]
fn interrupted_usage_counts_the_summary_once_and_excludes_cache_warms() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db, "summary");
    for with_step in [false, true] {
        let tid = turn(&db, &sid, "cancel");
        if with_step {
            db.iteration_append(&NewIteration {
                turn_id: tid.clone(),
                cost_usd: Some(0.25),
                request_health: Some(StoredHealth {
                    cache_warms: vec![warm(0.125)],
                    ..StoredHealth::default()
                }),
                ..Default::default()
            })
            .unwrap();
        }
        let finish = FinishTurn {
            status: Some(TurnStatus::Interrupted),
            cost: Some(TurnCost {
                total_cost: Some(if with_step { 0.875 } else { 0.5 }),
                ..Default::default()
            }),
            ..Default::default()
        };
        assert!(db.turn_finish(&tid, &finish).unwrap());
    }
    let usage = db.session_usage(&sid, false).unwrap().unwrap();
    assert_eq!(usage.iteration_count, 1);
    assert_eq!(usage.cost_usd, 1.25);
}

#[test]
fn a_fold_invalidates_the_measured_call_even_before_the_next_iteration() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db, "fold");
    let tid = turn(&db, &sid, "measure");
    let state = db.turn_states(&tid).unwrap()[0].state_id.clone();
    let measure = |input| {
        db.iteration_append(&NewIteration {
            turn_id: tid.clone(),
            tokens: Some(Tokens {
                input: Some(input),
                ..Default::default()
            }),
            ..Default::default()
        })
        .unwrap();
    };
    let health = || {
        db.session_usage(&sid, false)
            .unwrap()
            .unwrap()
            .health
            .unwrap()
    };
    measure(1200);
    assert!(!health().stale);
    let saved = db.append_fold(&tid, &state, (0, 0), &[], &intent("fold"));
    assert!(saved.unwrap().is_some());
    assert!(health().stale);
    assert!(
        db.save_pressure(
            &tid,
            &state,
            &Utilization {
                projected_input_tokens: Some(700),
                ..Utilization::default()
            }
        )
        .is_err()
    );
    assert!(db.session_pressure(&sid).unwrap().stale);
    measure(0);
    let pending = health();
    assert_eq!(pending.last_request_tokens, 1200);
    assert_eq!(pending.projected_input_tokens, None);
    measure(720);
    let reading = measured(720);
    assert!(db.save_pressure(&tid, &state, &reading).unwrap());
    let actual = health();
    assert!(!actual.stale);
    assert_eq!(actual.last_request_tokens, 720);
    assert_eq!(actual.projected_input_tokens, None);
}

#[test]
fn keeps_last_measured_health_per_attempt_and_warms_per_step() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db, "usage");
    let tid = turn(&db, &sid, "fork point");
    let warms = StoredHealth {
        cache_warms: vec![warm(0.01)],
        ..StoredHealth::default()
    };
    let health = |input: u64| StoredHealth {
        model_input_limit: Some(100),
        budget_tokens: Some(90),
        estimated_input_tokens: Some(input),
        cache_warms: warms.cache_warms.clone(),
        ..roots()
    };
    let step = |turn_id: &str, input, request_health| {
        db.iteration_append(&NewIteration {
            turn_id: turn_id.into(),
            tokens: Some(Tokens {
                input: Some(input),
                ..Default::default()
            }),
            request_health: Some(request_health),
            ..Default::default()
        })
        .unwrap()
    };
    let prior = step(&tid, 5, health(5));
    db.turn_retry(&tid, None, None, None).unwrap();
    let old = step(&tid, 9, health(9));
    let measured = step(&tid, 11, health(11));
    let warm_only = step(&tid, 0, health(0));
    let usage = db.session_usage(&sid, false).unwrap().unwrap();
    assert_eq!(usage.input_tokens, 20);
    let last = usage.health.unwrap();
    assert_eq!(last.last_request_tokens, 11);
    assert_eq!(last.iteration, 2);
    assert!(last.stale);
    assert_eq!(last.roots, roots().roots);
    assert_eq!(last.budget_remaining_tokens, Some(79));
    let later = turn(&db, &sid, "after fork");
    step(&later, 40, health(40));
    assert_eq!(
        db.session_usage(&sid, false)
            .unwrap()
            .unwrap()
            .health
            .unwrap()
            .last_request_tokens,
        40
    );

    let source = db
        .iterations_exact(
            &[
                prior.clone(),
                old.clone(),
                measured.clone(),
                warm_only.clone(),
            ],
            IterationReadOptions::default(),
        )
        .unwrap();
    assert_eq!(source[&prior].request_health, Some(health(5)));
    assert_eq!(source[&old].request_health, Some(warms.clone()));
    assert_eq!(source[&measured].request_health, Some(health(11)));
    assert_eq!(source[&warm_only].request_health, Some(warms.clone()));

    let fork = db
        .session_fork_with_state(&sid, &tid, "/fork", &mut |_, _| Ok(()))
        .unwrap()
        .unwrap();
    // Copied history supplies the last measurement but is not charged to the fork.
    assert!(db.session_usage(&fork, false).unwrap().is_none());
    let turns = db.session_turns(&fork).unwrap();
    let copied = db
        .turn_iterations(&turns[0].meta.id, IterationReadOptions::default())
        .unwrap();
    assert_eq!(copied[0].request_health, Some(warms.clone()));
    assert_eq!(copied[1].request_health, Some(health(11)));
    assert_eq!(copied[2].request_health, Some(warms.clone()));
    let (tokens, measurement) = db.session_last_measurement(&fork).unwrap().unwrap();
    assert_eq!(tokens, 11);
    assert_eq!(measurement.estimated_input_tokens, Some(11));
}

#[test]
fn transcript_search_pages_display_text_in_transcript_order() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db, "scope");
    let other = session(&db, "other scope");
    turn(&db, &other, "needle should never leak from another session");
    let first = turn(&db, &sid, "🌱 NEEDLE in request");
    let step = db
        .iteration_append(&NewIteration {
            turn_id: first.clone(),
            thinking: Some("needle in thought".into()),
            forms: vec![StoredCall {
                stdout: Some("needle in output".into()),
                ..StoredCall::default()
            }],
            ..Default::default()
        })
        .unwrap();
    db.turn_finish(
        &first,
        &FinishTurn {
            content: Some(vec![Block::Prose {
                id: "answer".into(),
                markdown: "needle in answer".into(),
            }]),
            ..Default::default()
        },
    )
    .unwrap();
    let second = turn(&db, &sid, "needle in second turn");
    let page = db
        .transcript_search(&sid, "needle", FindMode::default(), 0, 2)
        .unwrap();
    // Thinking and tool output are not what the person reads, so find skips them.
    assert_eq!(page.total, 3);
    assert_eq!(page.next_offset, Some(2));
    assert_eq!(page.hits[0].turn_id.as_str(), first);
    assert_eq!(page.hits[0].turn_position, 0);
    assert_eq!(page.hits[0].offsets[0], SearchOffset { start: 3, end: 9 });
    assert_eq!(page.hits[1].side, SearchSide::Reply);
    assert_eq!(page.hits[1].part.as_deref(), Some("answer"));
    assert!(
        page.hits
            .iter()
            .all(|hit| hit.part.as_deref() != Some(step.as_str()))
    );
    let page = db
        .transcript_search(&sid, "needle", FindMode::default(), 2, 10)
        .unwrap();
    assert_eq!(page.next_offset, None);
    assert_eq!(page.hits[0].turn_id.as_str(), second);
    assert_eq!(page.hits[0].turn_position, 1);
}

#[test]
fn transcript_search_matches_case_and_patterns() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db, "modes");
    turn(&db, &sid, "Needle needle NEEDLE, ünï 42 and 7");
    let find = |query: &str, match_case: bool, regex: bool| {
        let page = db
            .transcript_search(&sid, query, FindMode { match_case, regex }, 0, 10)
            .unwrap();
        let offsets = page
            .hits
            .iter()
            .map(|hit| hit.offsets.len())
            .collect::<Vec<_>>();
        (
            page.total,
            page.hits.first().map(|hit| hit.offsets[0].clone()),
            offsets,
        )
    };
    assert_eq!(find("needle", false, false).0, 3);
    assert_eq!(find("Needle", true, false).0, 1);
    assert_eq!(
        find("needle", true, false).1,
        Some(SearchOffset { start: 7, end: 13 })
    );
    assert_eq!(find(r"\d+", false, true).0, 2);
    assert_eq!(
        find("n[eE]+dle", true, false).0,
        0,
        "text find reads brackets as text"
    );
    assert_eq!(find("n[e]+dle", false, true).0, 3);
    assert_eq!(find("n[e]+dle", true, true).0, 1);
    assert_eq!(
        find("ÜNÏ", false, true).1,
        Some(SearchOffset { start: 22, end: 25 })
    );
    // Every hit sees all matches in its window, so the active one is among them.
    assert_eq!(find("needle", false, true).2, vec![3, 3, 3]);
    // Empty matches mark no text.
    assert_eq!(find("x*", false, true).0, 0);
    // Like VS Code, a pattern still being typed finds nothing; it is not an error.
    assert_eq!(find("(", false, true).0, 0);
}

#[test]
fn transcript_regex_reads_javascript_syntax_like_vs_code() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db, "vscode");
    turn(&db, &sid, "foo bar\nbaz foo-foo 2026 x\u{a0}y caf\u{e9}");
    let total = |query: &str| {
        db.transcript_search(
            &sid,
            query,
            FindMode {
                match_case: false,
                regex: true,
            },
            0,
            50,
        )
        .unwrap()
        .total
    };
    // Lookaround and backreferences, which a linear engine lacks.
    assert_eq!(total("foo(?= bar)"), 1);
    assert_eq!(total("(?<=-)foo"), 1);
    assert_eq!(total("(?<!-)foo"), 2);
    assert_eq!(total(r"(foo)-\1"), 1);
    // `^` and `$` meet each line, as with the `m` flag.
    assert_eq!(total("^baz"), 1);
    assert_eq!(total("bar$"), 1);
    // JavaScript classes: `\d` and `\w` are ASCII, `\s` takes a no-break space.
    assert_eq!(total(r"\d{4}"), 1);
    assert_eq!(total(r"x\sy"), 1);
    assert_eq!(total(r"caf\w"), 0);
    assert_eq!(total("caf."), 1);
    assert_eq!(total(r"\bbaz\b"), 1);
}

#[test]
fn search_hit_positions_follow_the_transcript_across_branches() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db, "branches");
    let other = session(&db, "other");
    for i in 0..3 {
        turn(&db, &other, &format!("other {i}"));
    }
    let mut asked = Vec::new();
    for round in 0..3 {
        for i in 0..4 {
            let request = if i == 2 {
                format!("quokka {round}")
            } else {
                format!("plain {round} {i}")
            };
            asked.push(turn(&db, &sid, &request));
        }
        db.session_fork(
            &sid,
            &ForkSession {
                root: format!("/branch-{round}"),
                ..Default::default()
            },
        )
        .unwrap()
        .unwrap();
    }
    db.turn_retry(&asked[6], None, None, None).unwrap();
    turn(&db, &other, "quokka other");
    let window = db.session_turn_window(&sid, 100, Some(0)).unwrap().turns;
    assert_eq!(
        window.iter().map(|t| &t.id).collect::<Vec<_>>(),
        asked.iter().collect::<Vec<_>>()
    );
    let found = db.session_search(Some("api"), "quokka", None).unwrap();
    let hits = &found.iter().find(|s| s.id == sid).unwrap().found.hits;
    let mut positions = hits
        .iter()
        .map(|h| (h.turn_id.to_string(), h.turn_position))
        .collect::<Vec<_>>();
    positions.sort_by_key(|p| p.1);
    assert_eq!(
        positions,
        [
            (asked[2].clone(), 2),
            (asked[6].clone(), 6),
            (asked[10].clone(), 10)
        ]
    );
    let hits = &found.iter().find(|s| s.id == other).unwrap().found.hits;
    assert_eq!(
        hits.iter().map(|h| h.turn_position).collect::<Vec<_>>(),
        [3]
    );
}

/// Find in a transcript reads requests and prose, not thinking, code or tool output,
/// and gives each match its own hit.
#[test]
fn transcript_search_reads_messages_and_prose_once_per_match() {
    let db = SqliteStore::memory().unwrap();
    let sid = session(&db, "Find");
    let tid = turn(&db, &sid, "needle and NEEDLE");
    let step = db
        .iteration_append(&NewIteration {
            turn_id: tid.clone(),
            code: "print('needle')".into(),
            forms: vec![StoredCall {
                src: Some("print('needle')".into()),
                stdout: Some("needle".into()),
                ..StoredCall::default()
            }],
            thinking: Some("a needle in thought".into()),
            assistant_prose: Some("Found the `needle`.".into()),
            ..Default::default()
        })
        .unwrap();
    let page = db
        .transcript_search(&sid, "needle", FindMode::default(), 0, 10)
        .unwrap();
    let hits = page
        .hits
        .iter()
        .map(|hit| (hit.side, hit.part.as_deref(), hit.occurrence))
        .collect::<Vec<_>>();
    assert_eq!(
        (page.total, hits),
        (
            3,
            vec![
                (SearchSide::Request, None, 0),
                (SearchSide::Request, None, 1),
                (SearchSide::Reply, Some(step.as_str()), 0),
            ]
        )
    );
    let second = &db
        .transcript_search(&sid, "needle", FindMode::default(), 1, 1)
        .unwrap()
        .hits[0];
    assert_eq!(second.occurrence, 1);
}
