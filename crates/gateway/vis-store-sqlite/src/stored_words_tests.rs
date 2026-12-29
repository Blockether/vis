//! The literal words and JSON of rows that a store already holds. Their types are also on the
//! wire. A new word or key there needs a new generation, or these tests are red.
use super::*;
use serde_json::json;
use vis_contract::projects::SpaceColor;
use vis_store::{NewAttachment, NewSession, NewTurn};

fn session(store: &SqliteStore) -> String {
    let new = NewSession {
        root: "/work".into(),
        ..Default::default()
    };
    store.session_create(&new).unwrap()
}

#[test]
fn each_stored_color_of_a_space_is_read_as_itself() {
    let store = SqliteStore::memory().unwrap();
    let id = store.space_create(None, "Space", None).unwrap().id;
    let words = [
        ("slate", SpaceColor::Slate),
        ("blue", SpaceColor::Blue),
        ("green", SpaceColor::Green),
        ("amber", SpaceColor::Amber),
        ("red", SpaceColor::Red),
        ("violet", SpaceColor::Violet),
        ("cyan", SpaceColor::Cyan),
        ("pink", SpaceColor::Pink),
    ];
    assert_eq!(words.map(|(_, color)| color), SpaceColor::ALL);
    for (word, color) in words {
        store
            .write(|db| Ok(db.execute("UPDATE space SET color=?2 WHERE id=?1", [&id, word])?))
            .unwrap();
        assert_eq!(store.space_get(&id).unwrap().unwrap().color, color);
    }
}

#[test]
fn the_stored_origin_of_a_file_is_read() {
    let store = SqliteStore::memory().unwrap();
    let file = NewAttachment {
        media_type: "text/plain".into(),
        base64: Some("eA==".into()),
        ..Default::default()
    };
    let turn = NewTurn {
        session_id: session(&store),
        user_request: Some("compare".into()),
        attachments: vec![file],
        ..Default::default()
    };
    let turn = store.turn_create(&turn).unwrap();
    store
        .write(|db| {
            Ok(db.execute(
                "INSERT INTO session_attachment_meta(attachment_id,key,value) SELECT id,'origin',
                 '{\"author\":\"Bob\",\"delivery\":\"delivery-1\",\"version\":2}' FROM session_attachment",
                [],
            )?)
        })
        .unwrap();
    let files = store.turn_attachments(&turn).unwrap();
    assert_eq!(
        json!(files[0].info.origin),
        json!({"author":"Bob","delivery":"delivery-1","version":2})
    );
}
