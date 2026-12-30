use super::*;
use db::{AggregateStore as _, QueueStore as _, SessionStore as _, TurnStore as _};
use std::sync::Arc;
use vis_engine::queue::Admission;
use vis_gateway_core::turns::{Sharing, Submission};

struct Approval;
impl vis_gateway_core::turns::Handoff for Approval {
    fn guarded(&self, work: &mut dyn FnMut()) {
        work();
    }

    fn publish(
        &self,
        _: String,
        _: Vec<vis_gateway_core::turns::CopyFile>,
    ) -> vis_codec::future::BoxFuture<'_, ()> {
        Box::pin(std::future::ready(()))
    }
}

fn session(store: &vis_store_sqlite::SqliteStore) -> String {
    store
        .session_create(&db::NewSession {
            root: "/tmp".into(),
            ..Default::default()
        })
        .unwrap()
}

fn pending(turn: &Turn) -> db::PendingTurnInput {
    db::PendingTurnInput {
        turn_id: turn.turn_id.clone(),
        payload: vis_codec::json::to_string(&QueuedTurn {
            turn,
            input: &turn.input,
        })
        .unwrap(),
    }
}

fn turn(sid: &str, sharing: Option<Sharing>) -> Turn {
    SessionQueue::new(sid.to_owned())
        .submit(Admission {
            turn_id: "turn".into(),
            now: 1,
            previews: Default::default(),
            input: Submission {
                sharing,
                request: "masked request".into(),
                idempotency_key: Some("direct-key".into()),
                ..Default::default()
            },
        })
        .unwrap()
        .turn
}

#[cfg(all(unix, feature = "identity-bootstrap"))]
#[test]
fn shared_read_only_exposes_direct_turns_to_their_original_scope() {
    use db::IterationStore as _;
    use vis_contract::content::Block;

    let alice_in_a = DirectHistoryScope([1; 32]);
    let bob_in_b = DirectHistoryScope([2; 32]);
    let bob_in_a = DirectHistoryScope([3; 32]);
    let alice_in_changed_a = DirectHistoryScope([4; 32]);
    let mut unbound = Sharing::direct("space-a".into(), Arc::new(Approval));
    unbound.set_request_fingerprint("text before masking");
    let mut direct = unbound.clone();
    direct.bind_direct_history(alice_in_a);
    for (sharing, own_visible, other_visible) in [
        (None, true, true),
        (Some(direct), true, false),
        (Some(unbound), false, false),
        (
            Some(Sharing::new("other space".into(), 42, Arc::new(Approval))),
            false,
            false,
        ),
        (
            Some(Sharing::direct("space-a".into(), Arc::new(Approval))),
            false,
            false,
        ),
    ] {
        let store = vis_store_sqlite::SqliteStore::memory().unwrap();
        let sid = session(&store);
        let turn = turn(&sid, sharing);
        let assert_history = |status| {
            for (scope, visible) in [
                (alice_in_a, own_visible),
                (bob_in_b, other_visible),
                (bob_in_a, other_visible),
                (alice_in_changed_a, other_visible),
            ] {
                let history = shared_history(&store, &sid, scope).unwrap();
                if !visible {
                    assert!(history.turns.is_empty());
                    continue;
                }
                let [row] = history.turns.as_slice() else {
                    panic!("expected one turn");
                };
                assert_eq!(row.id, turn.turn_id);
                assert_eq!(row.status, status);
                assert_eq!(row.question, "masked request");
                assert_eq!(
                    row.answer.as_deref(),
                    (status == Status::Completed).then_some("final answer")
                );
            }
        };
        store
            .replace_session_queue(
                &sid,
                &db::QueueUpdate {
                    turns: vec![pending(&turn)],
                    ..Default::default()
                },
            )
            .unwrap();
        assert_history(Status::Queued);
        let launch = receipt(&turn, db::AggregateKind::LaunchedTurn).unwrap();
        let run = store
            .claim_recoverable_turn(
                &db::NewTurn {
                    id: Some(turn.turn_id.clone()),
                    session_id: sid.clone(),
                    user_request: Some(turn.presentation.request.clone()),
                    from_space: turn.input.sharing.is_some(),
                    status: Some(db::TurnStatus::Running),
                    ..Default::default()
                },
                &db::QueueUpdate::default(),
                Some(&launch),
                None,
            )
            .unwrap();
        assert_history(Status::Streaming);
        store
            .iteration_append(&db::NewIteration {
                turn_id: turn.turn_id.clone(),
                llm_routing: Some(db::Routing {
                    actual: Some(db::ModelRoute {
                        provider: Some("fixture".into()),
                        model: Some("fixture-model".into()),
                    }),
                    ..Default::default()
                }),
                ..Default::default()
            })
            .unwrap();
        assert!(
            store
                .turn_finish_run_and_forget(
                    &turn.turn_id,
                    &sid,
                    &run.state_id,
                    &db::FinishTurn {
                        status: Some(db::TurnStatus::Done),
                        content: Some(vec![Block::Prose {
                            id: "block_1".into(),
                            markdown: "final answer".into(),
                        }]),
                        ..Default::default()
                    },
                )
                .unwrap()
                .0
        );
        assert_history(Status::Completed);
    }
}

#[test]
fn direct_receipt_replay_matches_the_original_text_and_session() {
    let store = vis_store_sqlite::SqliteStore::memory().unwrap();
    let sid = session(&store);
    let mut sharing = Sharing::direct("space".into(), Arc::new(Approval));
    let original = "text before masking";
    sharing.set_request_fingerprint(original);
    let turn = turn(&sid, Some(sharing));
    let pending = pending(&turn);
    let restored = queued_turn(&pending.payload).unwrap();
    let fingerprint = |text: &str| vis_codec::etag::sha256(text.as_bytes());
    assert_eq!(
        restored
            .input
            .sharing
            .as_ref()
            .unwrap()
            .request_fingerprint(),
        Some(fingerprint(original))
    );
    assert!(!restored.input.sharing.unwrap().current());

    let assert_status = |status| {
        assert_eq!(
            shared_direct_status(&store, &sid, "direct-key", original),
            Some(SpaceTurn {
                id: turn.turn_id.clone(),
                status,
            })
        );
        assert_eq!(
            shared_direct_status(&store, &sid, "direct-key", "masked request"),
            None
        );
        assert_eq!(
            shared_direct_status(&store, "another-session", "direct-key", original),
            None
        );
        assert_eq!(shared_mention_status(&store, "direct-key"), None);
    };
    store
        .replace_session_queue(
            &sid,
            &db::QueueUpdate {
                turns: vec![pending],
                ..Default::default()
            },
        )
        .unwrap();
    assert_status(Status::Queued);

    let saved = receipt(&turn, db::AggregateKind::LaunchedTurn).unwrap();
    assert!(!saved.content.as_deref().unwrap().contains(original));
    let run = store
        .claim_recoverable_turn(
            &db::NewTurn {
                id: Some(turn.turn_id.clone()),
                session_id: sid.clone(),
                user_request: Some(turn.presentation.request.clone()),
                status: Some(db::TurnStatus::Running),
                ..Default::default()
            },
            &db::QueueUpdate::default(),
            Some(&saved),
            None,
        )
        .unwrap();
    assert_status(Status::Streaming);
    let replay = |session, text| {
        read_receipt_matching(&store, session, "direct-key", true, Some(fingerprint(text)))
    };
    assert!(replay("another-session", original).unwrap().is_none());
    assert!(matches!(
        replay(&sid, "masked request"),
        Err(db::Error::Invalid(_))
    ));
    assert!(matches!(
        replay(&sid, "text before masking "),
        Err(db::Error::Invalid(_))
    ));
    let replayed = replay(&sid, original).unwrap().unwrap();
    assert_eq!(replayed.turn_id.as_str(), turn.turn_id);
    assert_eq!(replayed.status, Status::Streaming);
    assert_eq!(
        read_receipt(&store, &sid, "direct-key", true).unwrap(),
        Some(replayed)
    );
    assert!(
        store
            .turn_finish_run_and_forget(
                &turn.turn_id,
                &sid,
                &run.state_id,
                &db::FinishTurn {
                    status: Some(db::TurnStatus::Done),
                    ..Default::default()
                }
            )
            .unwrap()
            .0
    );
    assert_status(Status::Completed);
    assert_eq!(
        replay(&sid, original).unwrap().unwrap().status,
        Status::Completed
    );
    assert!(matches!(
        replay(&sid, "changed"),
        Err(db::Error::Invalid(_))
    ));

    let mut sent = turn.clone();
    sent.status = Status::Sent;
    store
        .extension_aggregate_put(&receipt(&sent, db::AggregateKind::SentTurn).unwrap())
        .unwrap();
    assert_status(Status::Sent);
}

#[tokio::test]
async fn removed_shared_receipts_survive_reopening_the_queue() {
    for mention in [false, true] {
        let home = crate::store::tests::Shadow::new();
        let path = home.0.join("queue.db").to_string_lossy().into_owned();
        let (store, opened, worker) = NativeStore::start(path.clone(), home.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        let sid = store
            .call(|w| {
                w.db.session_create(&db::NewSession {
                    root: "/tmp".into(),
                    ..Default::default()
                })
            })
            .await
            .unwrap();
        let original = "text before masking";
        let mut queue = SessionQueue::new(sid.clone());
        queue.set_draining(true);
        let sharing = if mention {
            Sharing::new("space".into(), 1, Arc::new(Approval))
        } else {
            let mut sharing = Sharing::direct("space".into(), Arc::new(Approval));
            sharing.set_request_fingerprint(original);
            sharing
        };
        let input = turn(&sid, Some(sharing)).input;
        queue
            .submit(Admission {
                turn_id: "old-turn".into(),
                now: 1,
                input,
                previews: Default::default(),
            })
            .unwrap();
        let owner = db::PendingOwner::default();
        store
            .save_queue(sid.clone(), &queue, None, vec![], owner, None)
            .await
            .unwrap();
        assert_eq!(store.load_queue(sid.clone()).await.unwrap().0.len(), 1);
        queue.delete("old-turn").unwrap();
        store
            .save_queue(sid.clone(), &queue, None, vec![], owner, None)
            .await
            .unwrap();
        drop(store);
        worker.join().unwrap();

        let (store, opened, worker) = NativeStore::start(path, home.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        assert!(store.load_queue(sid.clone()).await.unwrap().0.is_empty());
        let key = "direct-key".to_owned();
        let replay = if mention {
            store.turn_receipt(sid.clone(), key.clone(), true).await
        } else {
            store
                .direct_turn_receipt(
                    sid.clone(),
                    key.clone(),
                    vis_codec::etag::sha256(original.as_bytes()),
                )
                .await
        };
        let replay = replay.unwrap().unwrap();
        assert_eq!(replay.turn_id.as_str(), "old-turn");
        assert_eq!(replay.status, Status::Cancelled);
        let source = if mention {
            ReceiptSource::Mention
        } else {
            ReceiptSource::Direct(vis_codec::etag::sha256(original.as_bytes()))
        };
        let status_sid = (!mention).then(|| sid.clone());
        let status = store
            .read(move |r| {
                Ok(shared_submission_status(
                    r.db,
                    status_sid.as_deref(),
                    &key,
                    source,
                ))
            })
            .await
            .unwrap();
        assert_eq!(
            status,
            Some(SpaceTurn {
                id: "old-turn".into(),
                status: Status::Cancelled
            })
        );
        let changed = store
            .direct_turn_receipt(
                sid,
                "direct-key".into(),
                vis_codec::etag::sha256(b"masked request"),
            )
            .await;
        assert!(changed.is_err());
        drop(store);
        worker.join().unwrap();
    }
}

#[test]
fn ordinary_receipt_keeps_its_wire_shape_and_cannot_replay_as_direct() {
    let store = vis_store_sqlite::SqliteStore::memory().unwrap();
    let sid = session(&store);
    let turn = turn(&sid, None);
    let row = receipt(&turn, db::AggregateKind::SentTurn).unwrap();
    assert_eq!(
        row.content,
        Some(vis_codec::json::to_string(&turn.wire()).unwrap())
    );
    store.extension_aggregate_put(&row).unwrap();
    assert_eq!(shared_mention_status(&store, "direct-key"), None);
    assert_eq!(
        shared_direct_status(&store, &sid, "direct-key", "masked request"),
        None
    );
    assert_eq!(
        read_receipt(&store, &sid, "direct-key", true).unwrap(),
        Some(turn.wire())
    );
    assert!(matches!(
        read_receipt_matching(
            &store,
            &sid,
            "direct-key",
            true,
            Some(vis_codec::etag::sha256(b"masked request"))
        ),
        Err(db::Error::Invalid(_))
    ));
}

#[test]
fn mention_status_reads_only_shared_receipts_by_key_across_sessions() {
    let store = vis_store_sqlite::SqliteStore::memory().unwrap();
    let sid = session(&store);
    let ordinary = turn(&sid, None);
    let save_queue = |turn| {
        store
            .replace_session_queue(
                &sid,
                &db::QueueUpdate {
                    turns: vec![pending(turn)],
                    ..Default::default()
                },
            )
            .unwrap();
    };
    save_queue(&ordinary);
    assert_eq!(shared_mention_status(&store, "direct-key"), None);

    let mention = turn(
        &sid,
        Some(Sharing::new("space".into(), 1, Arc::new(Approval))),
    );
    save_queue(&mention);
    assert_eq!(
        shared_mention_status(&store, "direct-key"),
        Some(Status::Queued)
    );
    assert_eq!(shared_mention_status(&store, "missing-key"), None);
    assert_eq!(
        shared_direct_status(&store, &sid, "direct-key", "masked request"),
        None
    );

    let row = receipt(&mention, db::AggregateKind::LaunchedTurn).unwrap();
    let run = store
        .claim_recoverable_turn(
            &db::NewTurn {
                id: Some(mention.turn_id.clone()),
                session_id: sid.clone(),
                status: Some(db::TurnStatus::Running),
                ..Default::default()
            },
            &db::QueueUpdate::default(),
            Some(&row),
            None,
        )
        .unwrap();
    assert_eq!(
        shared_mention_status(&store, "direct-key"),
        Some(Status::Streaming)
    );
    assert!(
        store
            .turn_finish_run_and_forget(
                &mention.turn_id,
                &sid,
                &run.state_id,
                &db::FinishTurn {
                    status: Some(db::TurnStatus::Done),
                    ..Default::default()
                }
            )
            .unwrap()
            .0
    );
    assert_eq!(
        shared_mention_status(&store, "direct-key"),
        Some(Status::Completed)
    );

    let mut sent = mention;
    sent.status = Status::Sent;
    let row = receipt(&sent, db::AggregateKind::SentTurn).unwrap();
    store.extension_aggregate_put(&row).unwrap();
    assert_eq!(
        shared_mention_status(&store, "direct-key"),
        Some(Status::Sent)
    );
}
