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
            mine: false,
            sent_at: 123,
            file: Some(Metadata {
                name: original.file.name.clone(),
                media_type: original.file.media_type.clone(),
                size: 3,
            }),
            text: None,
            mentions: vec![],
        }]
    );
    assert_eq!(store.chat_open(&space, &READER, id).unwrap(), original.file);
    assert!(store.chat_history(&space, &AUTHOR, 0).unwrap()[0].mine);
    for stamp in [OUTSIDER, READMITTED] {
        assert!(store.chat_history(&space, &stamp, 0).unwrap().is_empty());
        assert!(store.chat_open(&space, &stamp, id).is_err());
    }
    assert!(
        store
            .chat_history(&other_space, &READER, 0)
            .unwrap()
            .is_empty()
    );
    assert!(store.chat_open(&other_space, &READER, id).is_err());
    assert!(store.chat_withdraw(&other_space, &AUTHOR, id).is_err());
    let mut other_gateway = Spaces::open(&dir.0, "other").unwrap();
    assert!(other_gateway.chat_post(&space, &original).is_err());
    assert!(
        other_gateway
            .chat_history(&space, &READER, 0)
            .unwrap()
            .is_empty()
    );
    assert!(other_gateway.chat_open(&space, &READER, id).is_err());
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
    assert_eq!(store.chat_open(&space, &READER, id).unwrap(), post.file);

    store.chat_withdraw(&space, &AUTHOR, id).unwrap();
    drop(store);
    let mut store = Spaces::open(&dir.0, "home").unwrap();
    store.chat_withdraw(&space, &AUTHOR, id).unwrap();
    assert_eq!(store.chat_post(&space, &post).unwrap(), id);
    for (stamp, mine) in [(AUTHOR, true), (READER, false)] {
        assert!(store.chat_open(&space, &stamp, id).is_err());
        assert_eq!(
            store.chat_history(&space, &stamp, 0).unwrap(),
            [Message {
                id,
                sender: "Bob".into(),
                mine,
                sent_at: 123,
                file: None,
                text: None,
                mentions: vec![],
            }]
        );
    }
    assert!(
        store
            .chat_history(&space, &READMITTED, 0)
            .unwrap()
            .is_empty()
    );
    assert!(store.chat_open(&space, &READMITTED, id).is_err());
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
    assert_eq!(store.chat_open(&left, &READER, 1).unwrap(), first.file);
    assert_eq!(store.chat_open(&right, &AUTHOR, 1).unwrap(), private.file);
    assert!(store.chat_open(&right, &READER, 1).is_err());
    assert!(store.chat_history(&right, &READER, 0).unwrap().is_empty());
    store.chat_withdraw(&left, &AUTHOR, 1).unwrap();
    assert_eq!(store.chat_open(&right, &AUTHOR, 1).unwrap(), private.file);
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
    assert_eq!(store.chat_open(&space, &READER, id).unwrap(), post.file);
}

fn text_post() -> TextPost {
    TextPost {
        key: [1; 32],
        author: AUTHOR,
        sender: "Bob".into(),
        audience: vec![AUTHOR, READER],
        sent_at: 4,
        text: "Hi @Alice!\nSee the file above.".into(),
        mentions: vec!["Alice".into(), "Zoë, Jr.".into()],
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
    assert!(store.chat_open(&space, &READER, id).is_err());
    assert!(store.chat_withdraw(&space, &AUTHOR, id).is_err());
    let rows = store.chat_history(&space, &READER, 0).unwrap();
    assert_eq!(
        rows.iter().map(|message| message.id).collect::<Vec<_>>(),
        [file_id, id, tail_id]
    );
    assert!(rows[0].file.is_none());
    assert!(rows[0].text.is_none());
    assert!(rows[0].mentions.is_empty());
    assert_eq!(
        rows[1],
        Message {
            id,
            sender: text.sender.clone(),
            mine: false,
            sent_at: text.sent_at,
            file: None,
            text: Some(text.text.clone()),
            mentions: text.mentions.clone(),
        }
    );
    assert!(store.chat_history(&space, &AUTHOR, file_id).unwrap()[0].mine);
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
fn old_file_only_schema_accepts_text_after_reopen() {
    let dir = Directory::new();
    let mut store = Spaces::open(&dir.0, "home").unwrap();
    let space = store.create().unwrap();
    let file = post(0, 123);
    let file_id = store.chat_post(&space, &file).unwrap();
    // The original schema has only the message and audience tables.
    store
        .db
        .execute_batch("DROP TABLE IF EXISTS space_chat_text")
        .unwrap();
    drop(store);

    let mut store = Spaces::open(&dir.0, "home").unwrap();
    assert_eq!(
        store.chat_open(&space, &READER, file_id).unwrap(),
        file.file
    );
    let mut text = text_post();
    text.mentions.clear();
    let text_id = store.chat_write(&space, &text).unwrap();
    assert_eq!(text_id, file_id + 1);
    let rows = store.chat_history(&space, &READER, 0).unwrap();
    assert!(rows[0].text.is_none());
    assert_eq!(rows[1].text.as_deref(), Some(text.text.as_str()));
    assert!(rows[1].mentions.is_empty());
}
