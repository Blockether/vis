use vis_store::*;
use vis_store_sqlite::SqliteStore;

fn ping(sid: &str) -> String {
    sid.into()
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
    let first = db.council_insert(&root, &[ping("child")], false).unwrap();
    let id = first.entry.entry_id;
    let replay = db.council_insert(&root, &[ping("other")], false).unwrap();
    assert!(!replay.inserted);
    assert_eq!(replay.entry, first.entry);
    assert_eq!(
        db.council_pending("child", "g", 10).unwrap()[0].entry_id,
        id
    );
    db.council_delivered("child", Some("child-run"), &[id], 7)
        .unwrap();
    let reply = NewCouncilEntry {
        thread_id: Some(id),
        content: "å".repeat(1100),
        ..entry("child", "reply")
    };
    let followup = db.council_insert(&reply, &[], true).unwrap();
    assert_eq!(followup.entry.reply_to, Some(id));
    let pending = db.council_pending("lead", "g", 10).unwrap();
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
        db.council_insert(&late, &[], false).unwrap().entry.reply_to,
        None
    );
    let outsider = NewCouncilEntry {
        thread_id: Some(id),
        reply_to: Some(id),
        ..entry("other", "late")
    };
    assert!(db.council_insert(&outsider, &[], false).is_err());
    let CouncilPage::Entries(rows) = db.council_page("g", Some(id), false, 0, 2).unwrap() else {
        panic!("expected entries")
    };
    assert_eq!(
        rows.iter().map(|e| e.entry_id).collect::<Vec<_>>(),
        [id, followup.entry.entry_id]
    );
}

fn root(key: &str) -> NewCouncilEntry {
    NewCouncilEntry {
        title: Some(key.into()),
        ..entry("lead", key)
    }
}

fn pending_ids(db: &SqliteStore, sid: &str) -> Vec<i64> {
    db.council_pending(sid, "g", 10)
        .unwrap()
        .iter()
        .map(|p| p.entry_id)
        .collect()
}

fn send(db: &SqliteStore, entry: &NewCouncilEntry) -> i64 {
    db.council_insert(entry, &[ping("child")], false)
        .unwrap()
        .entry
        .entry_id
}

#[test]
fn a_ping_sent_during_the_last_model_call_arrives_in_the_next_turn() {
    let db = SqliteStore::memory().unwrap();
    let id = send(&db, &root("late"));
    // Turn A ends without another model call: nothing marks the ping.
    assert_eq!(db.council_interrupt("child", "turn-a", None).unwrap(), 0);
    assert_eq!(pending_ids(&db, "child"), [id]);
    db.council_delivered("child", Some("turn-b"), &[id], 42)
        .unwrap();
    let reply = &db.council_get(id).unwrap().unwrap();
    assert_eq!(reply.ping, ["child"]);
}

#[test]
fn a_ping_to_a_paused_queue_arrives_after_resume() {
    let db = SqliteStore::memory().unwrap();
    let id = send(
        &db,
        &NewCouncilEntry {
            reply_required: true,
            ..root("paused")
        },
    );
    // A paused queue admits nothing; the ping waits for the recipient.
    assert_eq!(pending_ids(&db, "child"), [id]);
    db.council_delivered("child", Some("turn-resumed"), &[id], 42)
        .unwrap();
    let replies = db.council_get(id).unwrap().unwrap().replies.unwrap();
    assert_eq!(replies[0].state, "delivered");
    assert_eq!(
        replies[0].delivered_turn_id.as_deref(),
        Some("turn-resumed")
    );
    assert_eq!(replies[0].delivered_at, Some(42));
}

#[test]
fn a_resumed_turn_does_not_see_a_delivered_ping_again() {
    let db = SqliteStore::memory().unwrap();
    let id = send(&db, &root("once"));
    assert_eq!(pending_ids(&db, "child"), [id]);
    assert_eq!(
        db.council_delivered("child", Some("turn-a"), &[id], 1)
            .unwrap(),
        1
    );
    // A resumed turn starts with its cursor at zero; state still stops the ping.
    assert!(pending_ids(&db, "child").is_empty());
    assert_eq!(
        db.council_delivered("child", Some("turn-a"), &[id], 2)
            .unwrap(),
        0
    );
}

#[test]
fn an_interrupt_ends_only_what_the_turn_saw_or_its_own_task() {
    let db = SqliteStore::memory().unwrap();
    let required = |key| NewCouncilEntry {
        reply_required: true,
        ..root(key)
    };
    let seen = send(&db, &required("seen"));
    let task = send(&db, &required("task"));
    let later = send(&db, &required("later"));
    db.council_delivered("child", Some("turn-a"), &[seen], 1)
        .unwrap();
    assert_eq!(
        db.council_interrupt("child", "turn-a", Some(task)).unwrap(),
        2
    );
    assert_eq!(pending_ids(&db, "child"), [later]);
    assert_eq!(db.council_unavailable(later, "child").unwrap(), 1);
    assert!(pending_ids(&db, "child").is_empty());
}
