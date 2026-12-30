use super::*;
use crate::private::tests::Directory;

const AUTHOR: [u8; 32] = [1; 32];
const READER: [u8; 32] = [2; 32];
const OUTSIDER: [u8; 32] = [3; 32];
const READMITTED: [u8; 32] = [4; 32];

fn post(key: u8, sent_at: i64) -> Post {
    Post {
        key: [key; 32],
        author: AUTHOR,
        sender: "Bob".into(),
        audience: vec![AUTHOR, READER],
        sent_at,
        file: File {
            name: "file.bin".into(),
            media_type: "application/octet-stream".into(),
            bytes: vec![0, 255, 13],
        },
    }
}

#[test]
fn chat_survives_restart_with_exact_file_and_original_audience() {
    let dir = Directory::new();
    let mut store = Spaces::open(&dir.0, "home").unwrap();
    let space = store.create().unwrap();
    let other_space = store.create().unwrap();
    let original = post(0, 123);
    let id = store.chat_post(&space, &original).unwrap();
    drop(store);

    let mut store = Spaces::open(&dir.0, "home").unwrap();
    let mut retry = post(0, 999);
    retry.sender = "Changed".into();
    retry.file.bytes.clear();
    retry.audience.push(OUTSIDER);
    assert_eq!(store.chat_post(&space, &retry).unwrap(), id);
    assert_eq!(
        store.chat_history(&space, &READER, 0).unwrap(),
        [Message {
            id,
            sender: "Bob".into(),
            author: Author::Human { mine: false },
            sent_at: 123,
            files: vec![Metadata {
                name: original.file.name.clone(),
                media_type: original.file.media_type.clone(),
                size: 3,
            }],
            text: None,
            mentions: vec![],
            target: None,
        }]
    );
    assert_eq!(
        store.chat_open(&space, &READER, id, 0).unwrap(),
        original.file
    );
    assert_eq!(
        store.chat_history(&space, &AUTHOR, 0).unwrap()[0].author,
        Author::Human { mine: true }
    );
    for stamp in [OUTSIDER, READMITTED] {
        assert!(store.chat_history(&space, &stamp, 0).unwrap().is_empty());
        assert!(store.chat_open(&space, &stamp, id, 0).is_err());
    }
    assert!(
        store
            .chat_history(&other_space, &READER, 0)
            .unwrap()
            .is_empty()
    );
    assert!(store.chat_open(&other_space, &READER, id, 0).is_err());
    assert!(store.chat_withdraw(&other_space, &AUTHOR, id).is_err());
    let mut other_gateway = Spaces::open(&dir.0, "other").unwrap();
    assert!(other_gateway.chat_post(&space, &original).is_err());
    assert!(
        other_gateway
            .chat_history(&space, &READER, 0)
            .unwrap()
            .is_empty()
    );
    assert!(other_gateway.chat_open(&space, &READER, id, 0).is_err());
    assert!(other_gateway.chat_withdraw(&space, &AUTHOR, id).is_err());
}

#[test]
fn withdrawal_removes_file_and_replay_cannot_restore_it() {
    let dir = Directory::new();
    let mut store = Spaces::open(&dir.0, "home").unwrap();
    let space = store.create().unwrap();
    let post = post(0, 123);
    let id = store.chat_post(&space, &post).unwrap();
    assert!(store.chat_withdraw(&space, &READER, id).is_err());
    assert!(store.chat_withdraw(&space, &READMITTED, id).is_err());
    assert_eq!(store.chat_open(&space, &READER, id, 0).unwrap(), post.file);

    store.chat_withdraw(&space, &AUTHOR, id).unwrap();
    drop(store);
    let mut store = Spaces::open(&dir.0, "home").unwrap();
    store.chat_withdraw(&space, &AUTHOR, id).unwrap();
    assert_eq!(store.chat_post(&space, &post).unwrap(), id);
    for (stamp, mine) in [(AUTHOR, true), (READER, false)] {
        assert!(store.chat_open(&space, &stamp, id, 0).is_err());
        assert_eq!(
            store.chat_history(&space, &stamp, 0).unwrap(),
            [Message {
                id,
                sender: "Bob".into(),
                author: Author::Human { mine },
                sent_at: 123,
                files: vec![],
                text: None,
                mentions: vec![],
                target: None,
            }]
        );
    }
    assert!(
        store
            .chat_history(&space, &READMITTED, 0)
            .unwrap()
            .is_empty()
    );
    assert!(store.chat_open(&space, &READMITTED, id, 0).is_err());
}

#[test]
fn chat_pages_visible_messages_in_append_order_not_clock_order() {
    let dir = Directory::new();
    let mut store = Spaces::open(&dir.0, "home").unwrap();
    let space = store.create().unwrap();
    let mut invisible = post(0, 123);
    invisible.audience = vec![AUTHOR];
    store.chat_post(&space, &invisible).unwrap();
    let ids: Vec<_> = (1..=53)
        .map(|key| {
            store
                .chat_post(&space, &post(key, i64::from(53 - key)))
                .unwrap()
        })
        .collect();
    let all = |rows: Vec<Message>| {
        rows.into_iter()
            .map(|message| message.id)
            .collect::<Vec<_>>()
    };
    assert_eq!(
        all(store.chat_history(&space, &READER, 0).unwrap()),
        ids[..51]
    );
    assert_eq!(
        all(store.chat_history(&space, &READER, ids[50]).unwrap()),
        ids[51..]
    );
    assert!(ids.windows(2).all(|pair| pair[0] < pair[1]));
}

#[test]
fn chat_sequence_is_local_and_survives_restart() {
    let dir = Directory::new();
    let mut store = Spaces::open(&dir.0, "home").unwrap();
    let left = store.create().unwrap();
    let right = store.create().unwrap();
    let first = post(0, 123);
    let mut private = post(1, 456);
    private.audience = vec![AUTHOR];
    private.file.bytes = vec![42];
    assert_eq!(store.chat_post(&left, &first).unwrap(), 1);
    assert_eq!(store.chat_post(&right, &private).unwrap(), 1);
    assert_eq!(store.chat_post(&left, &post(2, 0)).unwrap(), 2);
    drop(store);

    let mut store = Spaces::open(&dir.0, "home").unwrap();
    assert_eq!(store.chat_post(&left, &first).unwrap(), 1);
    assert_eq!(store.chat_open(&left, &READER, 1, 0).unwrap(), first.file);
    assert_eq!(
        store.chat_open(&right, &AUTHOR, 1, 0).unwrap(),
        private.file
    );
    assert!(store.chat_open(&right, &READER, 1, 0).is_err());
    assert!(store.chat_history(&right, &READER, 0).unwrap().is_empty());
    store.chat_withdraw(&left, &AUTHOR, 1).unwrap();
    assert_eq!(
        store.chat_open(&right, &AUTHOR, 1, 0).unwrap(),
        private.file
    );
    assert_eq!(store.chat_post(&right, &post(3, 0)).unwrap(), 2);
    assert_eq!(store.chat_history(&right, &READER, 1).unwrap()[0].id, 2);
}

#[test]
fn chat_retry_key_cannot_create_a_second_message() {
    let dir = Directory::new();
    let mut store = Spaces::open(&dir.0, "home").unwrap();
    let space = store.create().unwrap();
    let other = store.create().unwrap();
    let mut post = post(0, 123);
    let id = store.chat_post(&space, &post).unwrap();
    assert_eq!(store.chat_post(&space, &post).unwrap(), id);
    assert!(store.chat_post(&other, &post).is_err());
    post.author = READER;
    assert!(store.chat_post(&space, &post).is_err());
    assert_eq!(store.chat_history(&space, &READER, 0).unwrap().len(), 1);
    assert!(store.chat_history(&other, &READER, 0).unwrap().is_empty());
}

#[test]
fn chat_receipt_requires_the_original_author_in_the_audience() {
    let dir = Directory::new();
    let mut store = Spaces::open(&dir.0, "home").unwrap();
    let space = store.create().unwrap();
    let other = store.create().unwrap();
    let post = post(0, 123);
    assert_eq!(
        store.chat_receipt(&space, &AUTHOR, &post.key).unwrap(),
        None
    );
    let id = store.chat_post(&space, &post).unwrap();
    store.chat_withdraw(&space, &AUTHOR, id).unwrap();
    drop(store);

    let mut store = Spaces::open(&dir.0, "home").unwrap();
    assert_eq!(
        store.chat_receipt(&space, &AUTHOR, &post.key).unwrap(),
        Some(id)
    );
    assert_eq!(
        store.chat_receipt(&space, &READER, &post.key).unwrap(),
        None
    );
    assert_eq!(
        store.chat_receipt(&space, &READMITTED, &post.key).unwrap(),
        None
    );
    assert_eq!(
        store.chat_receipt(&other, &AUTHOR, &post.key).unwrap(),
        None
    );
    let other_gateway = Spaces::open(&dir.0, "other").unwrap();
    assert_eq!(
        other_gateway
            .chat_receipt(&space, &AUTHOR, &post.key)
            .unwrap(),
        None
    );

    store
        .db
        .execute(
            "DELETE FROM space_chat_audience WHERE space=?1 AND message=?2 AND stamp=?3",
            params![space.to_bytes(), id, AUTHOR],
        )
        .unwrap();
    assert_eq!(
        store.chat_receipt(&space, &AUTHOR, &post.key).unwrap(),
        None
    );
    assert!(store.chat_post(&space, &post).is_err());
}

#[test]
fn failed_audience_insert_rolls_back_whole_post() {
    let dir = Directory::new();
    let mut store = Spaces::open(&dir.0, "home").unwrap();
    let space = store.create().unwrap();
    let mut post = post(0, 123);
    post.audience.push(READER);
    assert!(store.chat_post(&space, &post).is_err());
    assert!(store.chat_history(&space, &AUTHOR, 0).unwrap().is_empty());
    post.audience.pop();
    let id = store.chat_post(&space, &post).unwrap();
    assert_eq!(store.chat_open(&space, &READER, id, 0).unwrap(), post.file);
}

fn text_post() -> TextPost {
    TextPost {
        key: [1; 32],
        author: AUTHOR,
        sender: "Bob".into(),
        audience: vec![AUTHOR, READER],
        sent_at: 4,
        text: "Hi @Alice!\nSee the file above.".into(),
        files: Vec::new(),
        mentions: vec!["Alice".into(), "Zoë, Jr.".into()],
        target: None,
        revision: None,
    }
}

#[test]
fn text_and_file_share_order_receipts_and_audience_rules() {
    let dir = Directory::new();
    let mut store = Spaces::open(&dir.0, "home").unwrap();
    let space = store.create().unwrap();
    let other = store.create().unwrap();
    let file_id = store.chat_post(&space, &post(0, 123)).unwrap();
    let text = text_post();
    let mut retry = text.clone();
    retry.audience = vec![READER];
    assert!(store.chat_write(&space, &retry).is_err());
    retry.audience = vec![AUTHOR, READER, READER];
    assert!(store.chat_write(&space, &retry).is_err());
    let id = store.chat_write(&space, &text).unwrap();
    assert_eq!(id, file_id + 1);
    assert_eq!(store.chat_post(&space, &post(1, 200)).unwrap(), id);
    let tail_id = store.chat_post(&space, &post(2, 0)).unwrap();
    assert_eq!(tail_id, id + 1);
    store.chat_withdraw(&space, &AUTHOR, file_id).unwrap();
    drop(store);

    let mut store = Spaces::open(&dir.0, "home").unwrap();
    retry.text.clear();
    retry.mentions.clear();
    retry.sender = "Changed".into();
    retry.audience = vec![AUTHOR, OUTSIDER];
    assert_eq!(store.chat_write(&space, &retry).unwrap(), id);
    assert_eq!(
        store.chat_receipt(&space, &AUTHOR, &text.key).unwrap(),
        Some(id)
    );
    assert_eq!(
        store.chat_receipt(&space, &READER, &text.key).unwrap(),
        None
    );
    assert!(store.chat_open(&space, &READER, id, 0).is_err());
    assert!(store.chat_withdraw(&space, &AUTHOR, id).is_err());
    let rows = store.chat_history(&space, &READER, 0).unwrap();
    assert_eq!(
        rows.iter().map(|message| message.id).collect::<Vec<_>>(),
        [file_id, id, tail_id]
    );
    assert!(rows[0].files.is_empty());
    assert!(rows[0].text.is_none());
    assert!(rows[0].mentions.is_empty());
    assert_eq!(
        rows[1],
        Message {
            id,
            sender: text.sender.clone(),
            author: Author::Human { mine: false },
            sent_at: text.sent_at,
            files: vec![],
            text: Some(text.text.clone()),
            mentions: text.mentions.clone(),
            target: None,
        }
    );
    assert_eq!(
        store.chat_history(&space, &AUTHOR, file_id).unwrap()[0].author,
        Author::Human { mine: true }
    );
    for stamp in [OUTSIDER, READMITTED] {
        assert!(store.chat_history(&space, &stamp, 0).unwrap().is_empty());
    }
    assert!(store.chat_history(&other, &READER, 0).unwrap().is_empty());
    assert!(store.chat_write(&other, &text).is_err());
    let mut other_gateway = Spaces::open(&dir.0, "other").unwrap();
    assert!(
        other_gateway
            .chat_history(&space, &READER, 0)
            .unwrap()
            .is_empty()
    );
    assert!(other_gateway.chat_write(&space, &text).is_err());
}

#[test]
fn targeted_text_retry_requires_the_same_target_revision_payload_and_audience() {
    let dir = Directory::new();
    let mut store = Spaces::open(&dir.0, "home").unwrap();
    let space = store.create().unwrap();
    let plain = text_post();
    let target = TextPost {
        key: [2; 32],
        target: Some("opaque-session-token".into()),
        revision: Some("original-grant-revision".into()),
        ..plain.clone()
    };
    let plain_id = store.chat_write(&space, &plain).unwrap();
    let stored_plain: String = store
        .db
        .query_row(
            "SELECT mentions FROM space_chat_text WHERE space=?1 AND message=?2",
            params![space.to_bytes(), plain_id],
            |row| row.get(0),
        )
        .unwrap();
    assert_eq!(
        serde_json::from_str::<Vec<String>>(&stored_plain).unwrap(),
        plain.mentions
    );
    let no_revision = TextPost {
        revision: None,
        ..target.clone()
    };
    let no_target = TextPost {
        target: None,
        ..target.clone()
    };
    for incomplete in [&no_revision, &no_target] {
        assert!(store.chat_write(&space, incomplete).is_err());
    }
    let id = store.chat_write(&space, &target).unwrap();
    drop(store);

    let mut store = Spaces::open(&dir.0, "home").unwrap();
    assert_eq!(store.chat_write(&space, &target).unwrap(), id);
    let mut reordered = target.clone();
    reordered.audience.reverse();
    assert_eq!(store.chat_write(&space, &reordered).unwrap(), id);
    for conflict in [
        no_target,
        no_revision,
        TextPost {
            revision: Some("new-grant-revision".into()),
            ..target.clone()
        },
        TextPost {
            audience: vec![AUTHOR, READMITTED],
            ..target.clone()
        },
        TextPost {
            audience: vec![AUTHOR, READER, OUTSIDER],
            ..target.clone()
        },
        TextPost {
            audience: vec![AUTHOR],
            ..target.clone()
        },
        TextPost {
            audience: vec![AUTHOR, READER, READER],
            ..target.clone()
        },
        TextPost {
            target: None,
            revision: None,
            ..target.clone()
        },
        TextPost {
            target: Some("different-token".into()),
            ..target.clone()
        },
        TextPost {
            text: "changed".into(),
            ..target.clone()
        },
        TextPost {
            mentions: vec![],
            ..target.clone()
        },
        TextPost {
            key: plain.key,
            ..target.clone()
        },
    ] {
        assert!(store.chat_write(&space, &conflict).is_err());
    }
    assert!(store.chat_post(&space, &post(2, 0)).is_err());
    let rows = store.chat_history(&space, &READER, 0).unwrap();
    assert_eq!(rows.len(), 2);
    assert_eq!(rows[0].target, None);
    assert_eq!(rows[1].target, target.target);
    assert_eq!(rows[1].text.as_deref(), Some(target.text.as_str()));
    assert_eq!(rows[1].mentions, target.mentions);
    assert!(store.chat_history(&space, &OUTSIDER, 0).unwrap().is_empty());
}

#[test]
fn human_uploads_match_receipts_byte_for_byte_and_withdraw_only_for_the_author() {
    let dir = Directory::new();
    let mut store = Spaces::open(&dir.0, "home").unwrap();
    let space = store.create().unwrap();
    for targeted in [false, true] {
        let post = TextPost {
            key: [u8::from(targeted) + 1; 32],
            target: targeted.then(|| "target".into()),
            revision: targeted.then(|| "revision".into()),
            text: String::new(),
            files: vec![test_file("a.txt", b"a"), test_file("b.txt", b"b")],
            ..text_post()
        };
        let id = store.chat_write(&space, &post).unwrap();
        assert_eq!(store.chat_write(&space, &post).unwrap(), id);
        let rows = store.chat_history(&space, &READER, id - 1).unwrap();
        assert_eq!(rows[0].text.as_deref(), Some(""));
        assert_eq!(rows[0].files.len(), 2);
        assert!(store.chat_has_uploads(&space, &AUTHOR, id).unwrap());
        assert!(!store.chat_has_uploads(&space, &READER, id).unwrap());
        for (index, file) in post.files.iter().enumerate() {
            assert_eq!(&store.chat_open(&space, &READER, id, index).unwrap(), file);
            assert!(store.chat_open(&space, &READMITTED, id, index).is_err());
        }
        let mut changed = post.clone();
        changed.files[0].bytes = b"x".to_vec();
        assert!(store.chat_write(&space, &changed).is_err());
        changed.files = post.files.iter().rev().cloned().collect();
        assert!(store.chat_write(&space, &changed).is_err());
        changed.files.clear();
        assert!(store.chat_write(&space, &changed).is_err());
        assert!(store.chat_withdraw(&space, &READER, id).is_err());
        store.chat_withdraw(&space, &AUTHOR, id).unwrap();
        store.chat_withdraw(&space, &AUTHOR, id).unwrap();
        assert!(!store.chat_has_uploads(&space, &AUTHOR, id).unwrap());
        assert!(store.chat_write(&space, &post).is_err());
        assert!(store.chat_write(&space, &changed).is_err());
        assert!(store.chat_open(&space, &READER, id, 0).is_err());
        let rows = store.chat_history(&space, &READER, id - 1).unwrap();
        assert!(rows[0].files.is_empty());
        assert_eq!(rows[0].target, post.target);
    }
}

#[test]
fn session_publication_is_one_ordered_chat_row_with_selected_files() {
    let dir = Directory::new();
    let mut store = Spaces::open(&dir.0, "home").unwrap();
    let space = store.create().unwrap();
    let other = store.create().unwrap();
    let before = store.chat_post(&space, &post(1, 200)).unwrap();
    let first = post(2, 0).file;
    let second = File {
        name: "result.txt".into(),
        media_type: "text/plain".into(),
        bytes: b"selected".to_vec(),
    };
    let files = [first, second];
    let publication = SessionPost {
        key: [2; 32],
        session: "session-1",
        sender: "Bob",
        audience: &[AUTHOR, READER],
        sent_at: 4,
        body: "selected text",
        files: &files,
    };
    assert!(
        store
            .chat_publish_session(&space, publication, || false)
            .is_err()
    );
    assert!(
        store
            .chat_history(&space, &READER, before)
            .unwrap()
            .is_empty()
    );
    assert!(store.chat_open(&space, &READER, before + 1, 0).is_err());
    let id = store
        .chat_publish_session(&space, publication, || true)
        .unwrap();
    assert_eq!(id, before + 1);
    let after = store.chat_post(&space, &post(3, 0)).unwrap();
    assert_eq!(after, id + 1);
    drop(store);

    let mut store = Spaces::open(&dir.0, "home").unwrap();
    let history = store.chat_history(&space, &READER, 0).unwrap();
    assert_eq!(
        history.iter().map(|message| message.id).collect::<Vec<_>>(),
        [before, id, after]
    );
    assert_eq!(history[0].author, Author::Human { mine: false });
    assert_eq!(
        history[1].author,
        Author::Session {
            id: "session-1".into()
        }
    );
    assert_eq!(history[1].sender, history[0].sender);
    assert_eq!(history[1].text.as_deref(), Some("selected text"));
    assert_eq!(
        history[1]
            .files
            .iter()
            .map(|file| file.name.as_str())
            .collect::<Vec<_>>(),
        ["file.bin", "result.txt"]
    );
    for (index, file) in files.iter().enumerate() {
        assert_eq!(&store.chat_open(&space, &READER, id, index).unwrap(), file);
    }
    assert!(store.chat_open(&space, &READER, id, 2).is_err());
    for stamp in [OUTSIDER, READMITTED] {
        assert!(store.chat_history(&space, &stamp, 0).unwrap().is_empty());
        assert!(store.chat_open(&space, &stamp, id, 0).is_err());
    }
    assert!(store.chat_open(&other, &READER, id, 0).is_err());
    let mut other_gateway = Spaces::open(&dir.0, "other").unwrap();
    assert!(
        other_gateway
            .chat_history(&space, &READER, 0)
            .unwrap()
            .is_empty()
    );
    assert!(other_gateway.chat_open(&space, &READER, id, 0).is_err());
    assert_eq!(
        store
            .chat_receipt(&space, &AUTHOR, &publication.key)
            .unwrap(),
        None
    );
    assert!(store.chat_post(&space, &post(2, 0)).is_err());
    assert!(store.chat_withdraw(&space, &AUTHOR, id).is_err());
}

#[test]
fn session_publication_with_only_files_has_no_text() {
    let dir = Directory::new();
    let mut store = Spaces::open(&dir.0, "home").unwrap();
    let space = store.create().unwrap();
    let files = [test_file("result.txt", b"selected")];
    let publication = SessionPost {
        key: [2; 32],
        session: "session-1",
        sender: "Session",
        audience: &[AUTHOR, READER],
        sent_at: 4,
        body: "",
        files: &files,
    };
    for invalid in [
        SessionPost {
            files: &[],
            ..publication
        },
        SessionPost {
            body: " ",
            ..publication
        },
    ] {
        assert!(
            store
                .chat_publish_session(&space, invalid, || true)
                .is_err()
        );
    }
    let id = store
        .chat_publish_session(&space, publication, || true)
        .unwrap();
    drop(store);

    let mut store = Spaces::open(&dir.0, "home").unwrap();
    assert_eq!(
        store
            .chat_publish_session(&space, publication, || true)
            .unwrap(),
        id
    );
    let changed = SessionPost {
        body: "added text",
        ..publication
    };
    assert!(
        store
            .chat_publish_session(&space, changed, || true)
            .is_err()
    );
    let rows = store.chat_history(&space, &READER, 0).unwrap();
    assert_eq!(rows.len(), 1);
    assert_eq!(rows[0].text, None);
    assert!(rows[0].mentions.is_empty());
    assert_eq!(rows[0].files.len(), 1);
    assert_eq!(store.chat_open(&space, &READER, id, 0).unwrap(), files[0]);
    assert!(store.chat_open(&space, &OUTSIDER, id, 0).is_err());
}

#[test]
fn session_retry_never_changes_the_original_content_or_audience() {
    let dir = Directory::new();
    let mut store = Spaces::open(&dir.0, "home").unwrap();
    let space = store.create().unwrap();
    let other = store.create().unwrap();
    let files = [post(2, 0).file];
    let publication = SessionPost {
        key: [2; 32],
        session: "session-1",
        sender: "Session",
        audience: &[AUTHOR, READER],
        sent_at: 4,
        body: "selected text",
        files: &files,
    };
    let duplicate = SessionPost {
        audience: &[AUTHOR, READER, READER],
        ..publication
    };
    assert!(
        store
            .chat_publish_session(&space, duplicate, || true)
            .is_err()
    );
    assert!(store.chat_history(&space, &AUTHOR, 0).unwrap().is_empty());
    let id = store
        .chat_publish_session(&space, publication, || true)
        .unwrap();
    let reordered = SessionPost {
        audience: &[READER, AUTHOR],
        sent_at: 999,
        ..publication
    };
    assert_eq!(
        store
            .chat_publish_session(&space, reordered, || true)
            .unwrap(),
        id
    );
    assert!(
        store
            .chat_publish_session(&space, reordered, || false)
            .is_err()
    );
    assert!(
        store
            .chat_publish_session(&other, publication, || true)
            .is_err()
    );
    let mut changed_files = files.clone();
    changed_files[0].bytes = b"altered".to_vec();
    for conflict in [
        SessionPost {
            session: "session-2",
            ..publication
        },
        SessionPost {
            sender: "Other name",
            ..publication
        },
        SessionPost {
            body: "other text",
            ..publication
        },
        SessionPost {
            files: &changed_files,
            ..publication
        },
        SessionPost {
            audience: &[AUTHOR, OUTSIDER],
            ..publication
        },
    ] {
        assert!(
            store
                .chat_publish_session(&space, conflict, || true)
                .is_err()
        );
    }
    let rows = store.chat_history(&space, &READER, 0).unwrap();
    assert_eq!(rows.len(), 1);
    assert_eq!(rows[0].sent_at, 4);
    assert!(store.chat_history(&space, &OUTSIDER, 0).unwrap().is_empty());
    assert_eq!(store.chat_open(&space, &READER, id, 0).unwrap(), files[0]);
}

fn test_file(name: &str, bytes: &[u8]) -> File {
    File {
        name: name.into(),
        media_type: "text/plain".into(),
        bytes: bytes.to_vec(),
    }
}

#[test]
fn result_files_require_safe_unique_names_and_fit_one_budget() {
    for name in [
        "",
        " ",
        ".",
        "..",
        "../escape",
        "sub/file",
        "sub\\file",
        "/absolute",
        "C:drive",
        "bad\nname",
        "nul\0byte",
    ] {
        assert!(
            validate_files(&[test_file(name, b"x")]).is_err(),
            "{name:?}"
        );
    }
    let mut invalid_media = test_file("file.txt", b"x");
    invalid_media.media_type = "text/plain\r\n".into();
    assert!(validate_files(&[invalid_media]).is_err());
    let mut files: Vec<_> = (0..8)
        .map(|id| test_file(&format!("{id}.txt"), b""))
        .collect();
    files[0].bytes.resize(1024 * 1024, 0);
    assert!(validate_files(&files).is_ok());
    files[7].bytes.push(1);
    assert!(validate_files(&files).is_err());
    files[7].bytes.clear();
    files.push(test_file("ninth.txt", b""));
    assert!(validate_files(&files).is_err());
    files.pop();
    files[7].name = files[0].name.clone();
    assert!(validate_files(&files).is_err());
}

#[test]
fn competing_reader_expires_login_before_session_commit() {
    use std::cell::RefCell;
    thread_local! {static READER:RefCell<Option<Spaces>>=const{RefCell::new(None)};}
    let dir = Directory::new();
    let mut writer = Spaces::open(&dir.0, "gateway").unwrap();
    let room = writer.create().unwrap();
    let reader = Spaces::open(&dir.0, "gateway").unwrap();
    reader
        .db
        .execute_batch("BEGIN; SELECT id FROM space;")
        .unwrap();
    READER.set(Some(reader));
    // Release the competing read transaction and expire the login at
    // the first lock wait. No sleep or dependency on scheduler timing.
    writer
        .db
        .busy_handler(Some(|_| READER.take().is_some()))
        .unwrap();
    let result = writer.chat_publish_session(
        &room,
        SessionPost {
            key: [7; 32],
            session: "session-1",
            sender: "Session",
            audience: &[[1; 32], [2; 32]],
            sent_at: 100,
            body: "answer",
            files: &[],
        },
        || READER.with_borrow(Option::is_some),
    );
    assert!(READER.take().is_none());
    assert!(result.is_err());
    assert!(writer.chat_history(&room, &[1; 32], 0).unwrap().is_empty());
}

#[test]
fn old_chat_shape_is_rejected_without_mutating_the_database() {
    use crate::spaces::{FILE, GENERATION};

    let dir = Directory::new();
    let path = dir.0.join(FILE);
    let db = crate::private::open(&dir.0, FILE).unwrap();
    db.execute_batch(
        "CREATE TABLE space (id BLOB PRIMARY KEY, gateway TEXT NOT NULL) STRICT;
         CREATE TABLE space_private_pin (space BLOB NOT NULL REFERENCES space(id),
            author BLOB NOT NULL, session TEXT NOT NULL,
            PRIMARY KEY(space,author,session)) STRICT, WITHOUT ROWID;
         CREATE TABLE space_chat (space BLOB NOT NULL REFERENCES space(id), id INTEGER NOT NULL,
            request_key BLOB NOT NULL UNIQUE, author BLOB NOT NULL, sender TEXT NOT NULL,
            sent_at INTEGER NOT NULL, name TEXT, media_type TEXT, bytes BLOB,
            PRIMARY KEY(space,id)) STRICT, WITHOUT ROWID;
         CREATE TABLE space_chat_audience (space BLOB NOT NULL, message INTEGER NOT NULL,
            stamp BLOB NOT NULL, PRIMARY KEY(space,stamp,message),
            FOREIGN KEY(space,message) REFERENCES space_chat(space,id)) STRICT, WITHOUT ROWID;
         CREATE TABLE space_chat_text (space BLOB NOT NULL, message INTEGER NOT NULL,
            body TEXT NOT NULL, mentions TEXT NOT NULL, PRIMARY KEY(space,message),
            FOREIGN KEY(space,message) REFERENCES space_chat(space,id)) STRICT, WITHOUT ROWID;
         INSERT INTO space VALUES (zeroblob(16),'home');
         INSERT INTO space_private_pin VALUES (zeroblob(16),zeroblob(32),'pinned');
         INSERT INTO space_chat VALUES
            (zeroblob(16),1,randomblob(32),zeroblob(32),'Person',123,NULL,NULL,NULL),
            (zeroblob(16),2,randomblob(32),zeroblob(32),'Person',124,'file.bin',
                'application/octet-stream',X'00FF');
         INSERT INTO space_chat_audience VALUES
            (zeroblob(16),1,zeroblob(32)), (zeroblob(16),2,zeroblob(32));
         INSERT INTO space_chat_text VALUES (zeroblob(16),1,'message','[]');",
    )
    .unwrap();
    drop(db);
    let original = std::fs::read(&path).unwrap();
    assert!(matches!(
        Spaces::open(&dir.0, "home"),
        Err(Error::Schema(error)) if error.stored_generation == Some(0)
            && error.generation == Some(GENERATION)
            && error.kind == "persistance/older-schema"
    ));
    assert_eq!(std::fs::read(&path).unwrap(), original);
}
