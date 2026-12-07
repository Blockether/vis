use vis_store::*;
use vis_store_sqlite::SqliteStore;

fn ping(sid: &str, activation: &str) -> CouncilRecipient {
    CouncilRecipient {
        session_id: sid.into(),
        activation_id: activation.into(),
    }
}
fn entry(author: &str, key: &str) -> NewCouncilEntry {
    NewCouncilEntry {
        group_id: Some("g".into()),
        author_session_id: author.into(),
        activation_id: "active".into(),
        source: "host".into(),
        content: "one entry".into(),
        idempotency_key: key.into(),
        fingerprint: key.into(),
        ..Default::default()
    }
}

#[test]
fn replay_preserves_frozen_recipients_and_implicit_reply_is_terminal() {
    let db = SqliteStore::memory().unwrap();
    let root = NewCouncilEntry {
        title: Some("task".into()),
        reply_required: true,
        ..entry("lead", "root")
    };
    let first = db
        .council_insert(&root, &[ping("child", "council-dispatch")], None)
        .unwrap();
    let id = first.entry.entry_id;
    assert!(db.council_wake_pending(id, "child").unwrap());
    let replay = db
        .council_insert(&root, &[ping("other", "council-dispatch")], None)
        .unwrap();
    assert!(!replay.inserted);
    assert_eq!(replay.entry, first.entry);
    db.council_hold(id, "child", true).unwrap();
    assert_eq!(db.council_held().unwrap()[0].0, "child");
    db.council_bind_wake(id, "child", "child-run").unwrap();
    assert_eq!(
        db.council_pending("child", "child-run", "g", 0, 10)
            .unwrap()[0]
            .entry_id,
        id
    );
    db.council_delivered("child", &[id]).unwrap();
    let reply = NewCouncilEntry {
        thread_id: Some(id),
        content: "å".repeat(1100),
        ..entry("child", "reply")
    };
    let followup = db
        .council_insert(&reply, &[], Some(&mut |sid| ping(sid, "old-activation")))
        .unwrap();
    assert_eq!(followup.entry.reply_to, Some(id));
    let pending = db
        .council_pending("lead", "new-activation", "g", 999, 10)
        .unwrap();
    assert_eq!(pending[0].content.chars().count(), 1025);
    assert_eq!(pending[0].content_bytes, 2200);
    let obligation = &db.council_obligation_states("child", &[id]).unwrap()[&id];
    assert_eq!(obligation.reply_entry_id, Some(followup.entry.entry_id));
    assert!(obligation.has_reply);
    let late = NewCouncilEntry {
        thread_id: Some(id),
        reply_to: Some(id),
        ..entry("child", "late")
    };
    assert_eq!(
        db.council_insert(&late, &[], None).unwrap().entry.reply_to,
        None
    );
    let outsider = NewCouncilEntry {
        thread_id: Some(id),
        reply_to: Some(id),
        ..entry("other", "late")
    };
    assert!(db.council_insert(&outsider, &[], None).is_err());
    let CouncilPage::Entries(rows) = db.council_page("g", Some(id), false, 0, 2).unwrap() else {
        panic!("expected entries")
    };
    assert_eq!(
        rows.iter().map(|e| e.entry_id).collect::<Vec<_>>(),
        [id, followup.entry.entry_id]
    );
}
