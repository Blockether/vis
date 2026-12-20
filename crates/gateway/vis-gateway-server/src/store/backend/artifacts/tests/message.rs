use super::super::message::{Binding, Session};
use super::*;
use vis_store::{CouncilStore, NewCouncilEntry};
use vis_store_sqlite::SqliteStore;

fn bindings() -> Vec<Binding> {
    [
        ("sending", "owner"),
        ("receiving", "reader"),
        ("other-session", "reader"),
        ("other", "reader"),
    ]
    .into_iter()
    .map(|(id, subject)| Binding {
        id: id.into(),
        subject: subject.into(),
        gateway: "gateway".into(),
        scope: "space:a".into(),
        membership: NonZeroU64::MIN,
        incarnation: NonZeroU64::MIN,
        expires_at: u64::MAX,
    })
    .collect()
}

fn replace(db: &mut Archive, grants: Vec<Grant>) {
    db.replace_bound(grants, bindings()).unwrap();
}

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
        current: &|| true,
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
            replace(
                &mut db,
                vec![grant("owner", Publish, d), grant("reader", Fetch, d)],
            );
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
        replace(&mut db, vec![grant("reader", Fetch, next.descriptor())]);
        assert_eq!(read(&db, id), None);
        replace(
            &mut db,
            vec![
                grant("reader", Fetch, next.descriptor()),
                grant("reader", Fetch, d),
            ],
        );
        assert_eq!(read(&db, id + 1), None);
        assert_eq!(read(&db, id), Some(s.bytes().to_vec()));
        let grants = || vec![grant("reader", Fetch, d)];
        let mut removed = bindings();
        removed.remove(1);
        db.replace_bound(grants(), removed).unwrap();
        assert_eq!(read(&db, id), None);
        drop(db);
        let mut db = Archive::open(dir, "gateway").unwrap();
        assert!(db.replace_bound(grants(), bindings()).is_err());
        assert_eq!(read(&db, id), None);
        let mut rows = bindings();
        rows[1].incarnation = NonZeroU64::new(2).unwrap();
        db.replace_bound(grants(), rows).unwrap();
        assert_eq!(read(&db, id), None);
        assert!(db.replace_bound(grants(), bindings()).is_err());
        assert_eq!(read(&db, id), None);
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
fn grants_alone_do_not_bind_sessions_to_users() {
    archive(|_, mut db| {
        let council = SqliteStore::memory().unwrap();
        let s = snapshot();
        let d = s.descriptor();
        publish(&mut db, &s);
        db.replace(vec![grant("owner", Publish, d), grant("reader", Fetch, d)]);
        let send = |db: &Archive| {
            db.attach(
                &council,
                session(db, "sending", "owner", Publish),
                session(db, "receiving", "reader", Fetch),
                entry(),
                d,
            )
        };
        assert!(send(&db).is_err());
        assert!(council.council_replay("sending", "once").unwrap().is_none());
        let grants = || {
            vec![
                grant("owner", Publish, d),
                grant("reader", Fetch, d),
                grant("other", Fetch, d),
            ]
        };
        let second = NonZeroU64::new(2).unwrap();
        for index in [0, 1] {
            for change in 0..6 {
                let mut rows = bindings();
                for row in &mut rows {
                    row.incarnation = NonZeroU64::new((index * 6 + change + 1) as u64).unwrap();
                }
                match change {
                    0 => rows[index].gateway = "elsewhere".into(),
                    1 => rows[index].scope = "space:b".into(),
                    2 => rows[index].membership = second,
                    3 => rows[index].subject = "other".into(),
                    4 => rows[index].expires_at = 0,
                    _ => rows.push(bindings().remove(index)),
                }
                let result = db.replace_bound(grants(), rows);
                assert_eq!(result.is_err(), matches!(change, 0 | 4 | 5));
                assert!(send(&db).is_err());
            }
        }
        assert!(council.council_replay("sending", "once").unwrap().is_none());
        let current = || {
            let mut rows = bindings();
            for row in &mut rows {
                row.incarnation = NonZeroU64::new(13).unwrap();
            }
            rows
        };
        db.replace_bound(grants(), current()).unwrap();
        let id = send(&db).unwrap();
        let read = |db: &Archive, subject| {
            db.read_attachment(
                &council,
                session(db, "receiving", subject, Fetch),
                id,
                |_| panic!("reassigned session"),
            )
        };
        let mut rows = current();
        rows[1].subject = "other".into();
        assert!(db.replace_bound(grants(), rows).is_err());
        assert!(read(&db, "reader").is_err());
        let mut rows = current();
        rows[0].incarnation = NonZeroU64::new(14).unwrap();
        db.replace_bound(grants(), rows).unwrap();
        assert!(send(&db).is_err());
        let mut rows = current();
        rows[0].incarnation = NonZeroU64::new(14).unwrap();
        rows[1].incarnation = NonZeroU64::new(14).unwrap();
        rows[1].subject = "other".into();
        db.replace_bound(grants(), rows).unwrap();
        assert!(read(&db, "reader").is_err());
        assert!(read(&db, "other").is_err());
        let mut rows = current();
        rows[0].incarnation = NonZeroU64::new(14).unwrap();
        rows[1].incarnation = NonZeroU64::new(15).unwrap();
        db.replace_bound(grants(), rows).unwrap();
        assert!(send(&db).is_err());
        assert!(read(&db, "reader").is_err());
        db.replace(grants());
        assert!(read(&db, "reader").is_err());
    });
}

#[test]
fn only_the_addressed_session_can_use_the_message_reference() {
    archive(|_, mut db| {
        let council = SqliteStore::memory().unwrap();
        let s = snapshot();
        let d = s.descriptor();
        publish(&mut db, &s);
        replace(
            &mut db,
            vec![
                grant("owner", Publish, d),
                grant("reader", Fetch, d),
                grant("other", Fetch, d),
            ],
        );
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
        let expired = Session {
            current: &|| false,
            ..session(&db, "sending", "owner", Publish)
        };
        assert!(
            db.attach(&council, expired, receiver(&db), entry(), d)
                .is_err()
        );
        assert!(council.council_replay("sending", "once").unwrap().is_none());
        let reference = send(&db).unwrap();
        let expired = Session {
            current: &|| false,
            ..receiver(&db)
        };
        assert!(
            db.read_attachment(&council, expired, reference, |_| panic!(
                "expired credential"
            ))
            .is_err()
        );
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
        replace(&mut db, vec![]);
        assert!(
            db.read_attachment(&council, receiver(&db), reference, |_| panic!("revoked"))
                .is_err()
        );
        let membership = NonZeroU64::new(2).unwrap();
        let mut rows = bindings();
        rows[1].membership = membership;
        rows[1].incarnation = membership;
        db.replace_bound(
            vec![Grant {
                membership,
                ..grant("reader", Fetch, d)
            }],
            rows,
        )
        .unwrap();
        let rejoined = Session {
            current: &|| true,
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
        replace(&mut db, grants(d));
        assert!(send(&db, entry(), "receiving", d).is_err());
        publish(&mut db, &s);
        assert!(send(&db, entry(), "receiving", d).is_err());
        replace(&mut db, vec![grant("reader", Fetch, d)]);
        assert!(send(&db, entry(), "receiving", d).is_err());
        replace(&mut db, grants(d));
        let wrong = NewCouncilEntry {
            group_id: Some("space:b".into()),
            ..entry()
        };
        assert!(send(&db, wrong, "receiving", d).is_err());
        assert!(council.council_replay("sending", "once").unwrap().is_none());
        let original = send(&db, entry(), "receiving", d).unwrap();
        assert!(send(&db, entry(), "other", d).is_err());
        publish(&mut db, &next);
        replace(&mut db, grants(next.descriptor()));
        assert!(send(&db, entry(), "receiving", next.descriptor()).is_err());
        replace(&mut db, grants(d));
        db.read_attachment(
            &council,
            session(&db, "receiving", "reader", Fetch),
            original,
            |bytes| assert_eq!(bytes, s.bytes()),
        )
        .unwrap();
    });
}
