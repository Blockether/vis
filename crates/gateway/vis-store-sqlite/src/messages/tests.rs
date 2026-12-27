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
        request: "steer".into(),
        display_request: None,
        attachment_previews: None,
    };
    let queue = QueueUpdate {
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
    expected[1].2 = true;
    assert_eq!(authors(&store, &turn), expected);
    store
        .turn_finish(
            &turn,
            &FinishTurn {
                status: Some(TurnStatus::Done),
                ..Default::default()
            },
        )
        .unwrap();
    let fork = store
        .session_fork_with_state(&sid, &turn, "/fork", &mut |_, _| Ok(()))
        .unwrap()
        .unwrap();
    let copy = store.session_turns_meta(&fork).unwrap();
    assert_eq!(authors(&store, &copy[0].id), expected);
}
