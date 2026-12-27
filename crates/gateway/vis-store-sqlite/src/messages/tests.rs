use crate::{SqliteStore, private::tests::Directory};
use vis_contract::gateway::StepUserInput;
use vis_store::*;

fn authors(store: &SqliteStore, turn: &str) -> Vec<(String, Option<String>, bool)> {
    store.read(|db|crate::rows(db,"SELECT author_kind,author_person_id,iteration_id IS NOT NULL FROM session_message WHERE turn_id=?1 ORDER BY position",[turn],|r|Ok((r.get(0)?,r.get(1)?,r.get(2)?)))).unwrap()
}

#[test]
fn two_people_keep_their_own_messages_across_delivery_restart_and_fork() {
    let dir = Directory::new();
    let store = SqliteStore::open(&dir.0).unwrap();
    let sid = store
        .session_create(&NewSession {
            root: "/work".into(),
            ..Default::default()
        })
        .unwrap();
    let turn = store
        .turn_create(&NewTurn {
            session_id: sid.clone(),
            author_person_id: Some("first".into()),
            user_request: Some("start".into()),
            status: Some(TurnStatus::Running),
            ..Default::default()
        })
        .unwrap();
    let input = StepUserInput {
        queued_turn_id: "queued".into(),
        author: Some(MessageAuthors::member(&sid, "forged")),
        request: "steer".into(),
        display_request: None,
        attachment_previews: None,
    };
    let queue = QueueUpdate {
        sent_attachments: vec![SentAttachments {
            queued_turn_id: "queued".into(),
            into_turn_id: turn.clone(),
            attachments: vec![NewAttachment {
                media_type: "text/plain".into(),
                base64: Some("YQ==".into()),
                ..Default::default()
            }],
        }],
        sent_messages: vec![SentMessage {
            into_turn_id: turn.clone(),
            author_person_id: Some("second".into()),
            queued_turn_id: input.queued_turn_id.as_str().to_owned(),
        }],
        ..Default::default()
    };
    store.replace_session_queue(&sid, &queue).unwrap();
    assert!(store.replace_session_queue(&sid, &queue).is_err());
    drop(store);
    let store = SqliteStore::open(&dir.0).unwrap();
    let mut expected = vec![
        ("person".into(), Some("first".into()), false),
        ("person".into(), Some("second".into()), false),
    ];
    assert_eq!(authors(&store, &turn), expected);
    let saved = |session: &str| {
        store
            .message_authors(session, std::slice::from_ref(&turn))
            .unwrap()
    };
    let labels = saved(&sid).remove(&turn).unwrap();
    assert_eq!(labels.initial, MessageAuthors::member(&sid, "first"));
    assert_eq!(
        labels.queued["queued"],
        MessageAuthors::member(&sid, "second")
    );
    assert_ne!(labels.initial, labels.queued["queued"]);
    assert_ne!(labels.initial, MessageAuthors::member("another", "first"));
    assert!(saved("another").is_empty());
    let indexed = || {
        store.read(|db|Ok(db.query_row("SELECT count(*) FROM transcript_request_fts WHERE transcript_request_fts MATCH 'steer'",[],|r|r.get::<_,usize>(0))?)).unwrap()
    };
    assert_eq!(indexed(), 0);
    store
        .iteration_append(&NewIteration {
            turn_id: turn.clone(),
            user_input: Some(vec![input]),
            ..Default::default()
        })
        .unwrap();
    assert_eq!(indexed(), 1);
    assert_eq!(saved(&sid)[&turn], labels);
    expected[1].2 = true;
    assert_eq!(authors(&store, &turn), expected);
    store
        .turn_finish(
            &turn,
            &FinishTurn {
                content: Some(answer()),
                status: Some(TurnStatus::Done),
                ..Default::default()
            },
        )
        .unwrap();
    let fork = store
        .session_fork_with_state(&sid, &turn, "/fork", &mut |_, _| Ok(()))
        .unwrap()
        .unwrap();
    let original = store.turn_states(&turn).unwrap().pop().unwrap().state_id;
    let retry = store.turn_retry(&turn, None, None, None).unwrap().unwrap();
    store
        .turn_finish(
            &turn,
            &FinishTurn {
                status: Some(TurnStatus::Done),
                content: Some(answer()),
                ..Default::default()
            },
        )
        .unwrap();
    assert_eq!(
        store
            .answer_sources(&sid, &turn, &retry)
            .unwrap()
            .unwrap()
            .messages
            .len(),
        1
    );
    let copy = store.session_turns_meta(&fork).unwrap();
    assert_eq!(authors(&store, &copy[0].id), expected);
    for (session, id) in [(&sid, &turn), (&fork, &copy[0].id)] {
        let state = if id == &turn {
            original.clone()
        } else {
            store.turn_states(id).unwrap().pop().unwrap().state_id
        };
        let sources = store.answer_sources(session, id, &state).unwrap().unwrap();
        let sources = sources.messages;
        assert_eq!(sources.len(), 2);
        assert!(sources[0].attachments.is_empty());
        assert_eq!(sources[1].attachments.len(), 1);
        let copy = &sources[1].attachments[0];
        assert!(copy.reported_origin.is_none());
        assert!(
            store
                .save_attachment_meta(
                    session,
                    &copy.attachment_id,
                    "origin",
                    &serde_json::json!({"delivery":"fake","version":8,"author":"fake"})
                )
                .is_err()
        );
    }
}

#[test]
fn answer_keeps_the_input_copy_not_the_latest_file_or_the_claimed_version() {
    let store = SqliteStore::memory().unwrap();
    let sid = store
        .session_create(&NewSession {
            root: "/work".into(),
            ..Default::default()
        })
        .unwrap();
    let mut copies = Vec::new();
    for (delivery, data) in [("first", "YQ=="), ("second", "Yg==")] {
        let turn = store
            .turn_create(&NewTurn {
                session_id: sid.clone(),
                user_request: Some("Review".into()),
                attachments: vec![NewAttachment {
                    filename: Some("review.txt".into()),
                    media_type: "text/plain".into(),
                    base64: Some(data.into()),
                    origin: Some(AttachmentOrigin {
                        author: "label".into(),
                        delivery: delivery.into(),
                        version: 42,
                    }),
                    ..Default::default()
                }],
                ..Default::default()
            })
            .unwrap();
        store
            .turn_finish(
                &turn,
                &FinishTurn {
                    status: Some(TurnStatus::Done),
                    content: Some(answer()),
                    ..Default::default()
                },
            )
            .unwrap();
        copies.push((turn, delivery));
    }
    let mut ids = Vec::new();
    for ((turn, delivery), version) in copies.into_iter().zip(1..) {
        let state = store.turn_states(&turn).unwrap().pop().unwrap().state_id;
        let sources = store.answer_sources(&sid, &turn, &state).unwrap().unwrap();
        let [message] = sources.messages.as_slice() else {
            panic!("one message")
        };
        let [copy] = message.attachments.as_slice() else {
            panic!("one copy")
        };
        assert_eq!(copy.version, version);
        let reported = copy.reported_origin.as_ref().unwrap();
        assert_eq!(reported.delivery, delivery);
        assert_eq!(reported.version, 42);
        ids.push(copy.attachment_id.clone());
    }
    assert_ne!(ids[0], ids[1]);
}

fn answer() -> Vec<vis_contract::content::Block> {
    vec![vis_contract::content::Block::Prose {
        id: "answer".into(),
        markdown: "Stored result".into(),
    }]
}

#[test]
fn answer_sources_are_bound_to_the_session_and_delivered_council_entries() {
    let store = SqliteStore::memory().unwrap();
    let session = || {
        store
            .session_create(&NewSession {
                root: "/work".into(),
                ..Default::default()
            })
            .unwrap()
    };
    let sid = session();
    let other = session();
    let send = |key: &str| {
        store
            .council_insert(
                &NewCouncilEntry {
                    space_id: Some("space".into()),
                    author_session_id: other.clone(),
                    activation_id: "active".into(),
                    title: Some(key.into()),
                    content: key.into(),
                    idempotency_key: key.into(),
                    fingerprint: key.into(),
                    ..Default::default()
                },
                std::slice::from_ref(&sid),
                false,
            )
            .unwrap()
            .entry
            .entry_id
    };
    let entries = [send("one"), send("two")];
    let ping = send("delivered");
    send("pending");
    let turn = store
        .turn_create(&NewTurn {
            session_id: sid.clone(),
            request_kind: vis_contract::gateway::RequestKind::Council,
            council_entry_id: Some(entries[0].cast_signed()),
            council_later_entry_ids: vec![entries[1].cast_signed()],
            attachments: vec![NewAttachment {
                audience: Some("user".into()),
                media_type: "text/plain".into(),
                base64: Some("YQ==".into()),
                ..Default::default()
            }],
            ..Default::default()
        })
        .unwrap();
    let state = store.turn_states(&turn).unwrap().pop().unwrap().state_id;
    let read = |session: &str| store.answer_sources(session, &turn, &state).unwrap();
    assert!(read(&sid).is_none());
    store
        .council_delivered(
            &sid,
            Some(&turn),
            &[entries[0].cast_signed(), ping.cast_signed()],
            10,
        )
        .unwrap();
    store
        .replace_session_queue(
            &sid,
            &QueueUpdate {
                sent_messages: vec![SentMessage {
                    into_turn_id: turn.clone(),
                    queued_turn_id: "unbound".into(),
                    author_person_id: None,
                }],
                ..Default::default()
            },
        )
        .unwrap();
    store
        .turn_finish(
            &turn,
            &FinishTurn {
                status: Some(TurnStatus::Done),
                content: Some(answer()),
                ..Default::default()
            },
        )
        .unwrap();
    assert!(read(&other).is_none());
    let labels = store
        .message_authors(&sid, std::slice::from_ref(&turn))
        .unwrap()
        .remove(&turn)
        .unwrap();
    assert_eq!(labels.initial, MessageAuthors::agent(&sid, &other));
    assert_eq!(labels.council.len(), 2);
    assert_eq!(labels.council[&entries[1]], labels.initial);
    let answer_inputs = read(&sid).unwrap();
    assert_eq!(answer_inputs.turn_council_pings, [ping]);
    let sources = answer_inputs.messages;
    assert_eq!(
        sources
            .iter()
            .map(|m| m.council_entry_id.unwrap())
            .collect::<Vec<_>>(),
        entries
    );
    assert!(sources.iter().all(|m| m.attachments.is_empty()));
}
