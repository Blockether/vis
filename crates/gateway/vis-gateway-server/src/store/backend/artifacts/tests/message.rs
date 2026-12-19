use super::super::message::Session;
use super::*;
use vis_store::{CouncilStore, NewCouncilEntry};
use vis_store_sqlite::SqliteStore;

fn entry() -> NewCouncilEntry {
    NewCouncilEntry {
        group_id: Some("space:a".into()),
        author_session_id: "sending".into(),
        activation_id: "active".into(),
        source: "host".into(),
        title: Some("Review".into()),
        content: "review".into(),
        idempotency_key: "once".into(),
        ..Default::default()
    }
}

fn session<'a>(db: &Archive, id: &'a str, subject: &str, action: Action) -> Session<'a> {
    Session {
        id,
        request: db.admit(access(subject, action)).unwrap(),
    }
}

#[test]
fn restart_resolves_only_the_original_revision_from_current_grants() {
    archive(|dir, mut db| {
        let s = snapshot();
        let d = s.descriptor();
        let next = s.next(actor("owner"), "text/plain", b"new").unwrap();
        let id = {
            let council = SqliteStore::open(dir).unwrap();
            publish(&mut db, &s);
            db.replace(vec![grant("owner", Publish, d), grant("reader", Fetch, d)]);
            let id: i64 = db
                .attach(
                    &council,
                    session(&db, "sending", "owner", Publish),
                    session(&db, "receiving", "reader", Fetch),
                    entry(),
                    d,
                )
                .unwrap();
            publish(&mut db, &next);
            id
        };
        drop(db);
        let council = SqliteStore::open(dir).unwrap();
        let mut db = Archive::open(dir, "gateway").unwrap();
        let read = |db: &Archive, id| {
            let mut out = None;
            let result = db.read_attachment(
                &council,
                session(db, "receiving", "reader", Fetch),
                id,
                |bytes| out = Some(bytes),
            );
            assert_eq!(result.is_ok(), out.is_some());
            out
        };
        assert_eq!(read(&db, id), None);
        db.replace(vec![grant("reader", Fetch, next.descriptor())]);
        assert_eq!(read(&db, id), None);
        db.replace(vec![
            grant("reader", Fetch, next.descriptor()),
            grant("reader", Fetch, d),
        ]);
        assert_eq!(read(&db, id + 1), None);
        assert_eq!(read(&db, id), Some(s.bytes().to_vec()));
    });
}

#[test]
fn expired_authority_rolls_back_both_message_and_ping() {
    let council = SqliteStore::memory().unwrap();
    let recipients = ["receiving".into()];
    let send = |live| council.council_insert_guarded(&entry(), &recipients, false, || live);
    assert!(send(false).is_err());
    assert!(council.council_replay("sending", "once").unwrap().is_none());
    let pending = || council.council_pending("receiving", "space:a", 1).unwrap();
    assert!(pending().is_empty());
    assert!(send(true).unwrap().inserted);
    assert_eq!(pending().len(), 1);
    assert!(send(false).is_err());
    assert_eq!(pending().len(), 1);
}

#[test]
fn only_the_addressed_session_can_use_the_message_reference() {
    archive(|_, mut db| {
        let council = SqliteStore::memory().unwrap();
        let s = snapshot();
        let d = s.descriptor();
        publish(&mut db, &s);
        db.replace(vec![
            grant("owner", Publish, d),
            grant("reader", Fetch, d),
            grant("other", Fetch, d),
        ]);
        let receiver = |db: &Archive| session(db, "receiving", "reader", Fetch);
        let send = |db: &Archive| {
            db.attach(
                &council,
                session(db, "sending", "owner", Publish),
                receiver(db),
                entry(),
                d,
            )
        };
        let reference = send(&db).unwrap();
        let again = send(&db).unwrap();
        let message = council
            .council_replay("sending", "once")
            .unwrap()
            .unwrap()
            .entry;
        assert_eq!(message.ping, ["receiving"]);
        assert_eq!(message.content, "review");
        assert!(message.source_ref.is_none());
        for link in [reference, again] {
            let mut received = None;
            db.read_attachment(&council, receiver(&db), link, |bytes| {
                received = Some(bytes)
            })
            .unwrap();
            assert_eq!(received.as_deref(), Some(s.bytes()));
        }
        for wrong in [
            session(&db, "other-session", "reader", Fetch),
            session(&db, "receiving", "other", Fetch),
            session(&db, "receiving", "reader", List),
        ] {
            assert!(
                db.read_attachment(&council, wrong, reference, |_| panic!("wrong recipient"))
                    .is_err()
            );
        }
        let empty = SqliteStore::memory().unwrap();
        assert!(
            db.read_attachment(&empty, receiver(&db), reference, |_| panic!(
                "missing message"
            ))
            .is_err()
        );
        let queued = receiver(&db);
        db.replace(vec![]);
        assert!(
            db.read_attachment(&council, receiver(&db), reference, |_| panic!("revoked"))
                .is_err()
        );
        let membership = NonZeroU64::new(2).unwrap();
        db.replace(vec![Grant {
            membership,
            ..grant("reader", Fetch, d)
        }]);
        let rejoined = Session {
            id: "receiving",
            request: db
                .admit(Access {
                    membership: Some(membership),
                    ..access("reader", Fetch)
                })
                .unwrap(),
        };
        for stale in [queued, rejoined] {
            assert!(
                db.read_attachment(&council, stale, reference, |_| panic!("stale membership"))
                    .is_err()
            );
        }
    });
}

#[test]
fn publication_requires_both_grants_and_cannot_rebind_an_existing_message() {
    archive(|_, mut db| {
        let council = SqliteStore::memory().unwrap();
        let s = snapshot();
        let next = s.next(actor("owner"), "text/plain", b"new").unwrap();
        let d = s.descriptor();
        let send = |db: &Archive, message, id, descriptor: &Descriptor| {
            db.attach(
                &council,
                session(db, "sending", "owner", Publish),
                session(db, id, "reader", Fetch),
                message,
                descriptor,
            )
        };
        let grants = |d: &Descriptor| vec![grant("owner", Publish, d), grant("reader", Fetch, d)];
        db.replace(grants(d));
        assert!(send(&db, entry(), "receiving", d).is_err());
        publish(&mut db, &s);
        assert!(send(&db, entry(), "receiving", d).is_err());
        db.replace(vec![grant("reader", Fetch, d)]);
        assert!(send(&db, entry(), "receiving", d).is_err());
        db.replace(grants(d));
        let wrong = NewCouncilEntry {
            group_id: Some("space:b".into()),
            ..entry()
        };
        assert!(send(&db, wrong, "receiving", d).is_err());
        assert!(council.council_replay("sending", "once").unwrap().is_none());
        let original = send(&db, entry(), "receiving", d).unwrap();
        assert!(send(&db, entry(), "other", d).is_err());
        publish(&mut db, &next);
        db.replace(grants(next.descriptor()));
        assert!(send(&db, entry(), "receiving", next.descriptor()).is_err());
        db.replace(grants(d));
        db.read_attachment(
            &council,
            session(&db, "receiving", "reader", Fetch),
            original,
            |bytes| assert_eq!(bytes, s.bytes()),
        )
        .unwrap();
    });
}
