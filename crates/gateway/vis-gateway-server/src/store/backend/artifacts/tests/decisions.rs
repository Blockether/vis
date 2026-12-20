use super::*;
use crate::policy_cases::{Case, cases};

fn request(case: Case, action: Action) -> Access<'static> {
    Access {
        membership: case.role.map(|_| NonZeroU64::MIN),
        ..access(case.caller, action)
    }
}

#[test]
fn publication_requires_source_and_scope_even_for_privileged_roles() {
    for case in cases() {
        let id = format!("artifacts.publish.{}.{}", case.label, case.direction);
        archive(|_, mut db| {
            let own = Snapshot::first("gateway", actor(case.caller), "own", "text/plain", b"own")
                .unwrap();
            let other =
                Snapshot::first("gateway", actor(case.peer), "other", "text/plain", b"other")
                    .unwrap();
            // Vary one condition at a time; even a matching grant cannot
            // change who published the snapshot.
            for (s, read, action) in [
                (&own, false, Publish),
                (&own, true, Fetch),
                (&other, true, Publish),
            ] {
                db.replace(vec![Grant {
                    source_read: read,
                    ..grant(case.caller, action, s.descriptor())
                }]);
                assert!(
                    db.admit(request(case, Publish))
                        .and_then(|r| db.publish(r, s))
                        .is_err(),
                    "{id}"
                );
            }
            for (who, s) in [(case.caller, &own), (case.peer, &other)] {
                db.replace(vec![grant(who, Publish, s.descriptor())]);
                if who == case.caller {
                    assert_eq!(
                        db.admit(request(case, Publish))
                            .and_then(|r| db.publish(r, s))
                            .is_ok(),
                        case.active,
                        "{id}"
                    );
                    if case.active {
                        continue;
                    }
                }
                // Fresh positive control, after granting the inactive caller membership.
                db.publish(db.admit(access(who, Publish)).unwrap(), s)
                    .unwrap();
            }
        });
        eprintln!("policy-case: {id}");
    }
}

// Archive requests are single-use, not HTTP download links. Compare pending
// and fresh reads against the same grant snapshot before and after reopening.
#[test]
fn reopening_preserves_the_snapshot_but_not_pending_reads() {
    archive(|dir, mut db| {
        let s = snapshot();
        publish(&mut db, &s);
        let d = s.descriptor();
        let both = || vec![grant("alice", Fetch, d), grant("bob", Fetch, d)];
        let survivor = || vec![grant("bob", Fetch, d)];
        let pending = |db: &Archive, subject| db.admit(access(subject, Fetch)).unwrap();
        let read = |db: &Archive, subject| fetch(db, pending(db, subject), d);
        let original = Some(b"\0old".to_vec());

        db.replace(both());
        assert_eq!(read(&db, "alice"), original);
        let revoked = pending(&db, "alice");
        let before_removal = pending(&db, "alice");
        db.replace(survivor());
        assert_eq!(fetch(&db, revoked, d), None);
        assert_eq!(read(&db, "alice"), None);
        assert_eq!(read(&db, "bob"), original);

        let before_restart = pending(&db, "bob");
        drop(db);
        let mut reopened = Archive::open(dir, "gateway").unwrap();
        reopened.replace(survivor());
        assert_eq!(fetch(&reopened, before_removal, d), None);
        assert_eq!(fetch(&reopened, before_restart, d), None);
        assert_eq!(read(&reopened, "alice"), None);
        assert_eq!(read(&reopened, "bob"), original);
    });
}

#[test]
fn content_rights_are_independent_and_old_requests_stay_closed() {
    for case in cases() {
        let content = format!("artifacts.content.{}.{}", case.label, case.direction);
        let stale = format!("artifacts.stale.{}.{}", case.label, case.direction);
        archive(|_, mut db| {
            let mut source = b"original".to_vec();
            let s = Snapshot::first("gateway", actor(case.peer), "file", "text/plain", &source)
                .unwrap();
            let d = s.descriptor();
            db.replace(vec![grant(case.peer, Publish, d)]);
            db.publish(db.admit(access(case.peer, Publish)).unwrap(), &s)
                .unwrap();
            source.fill(0);
            for (visible, readable) in [(false, false), (true, false), (false, true), (true, true)]
            {
                let mut grants = vec![grant(case.peer, List, d), grant(case.peer, Fetch, d)];
                for (allow, action) in [(visible, List), (readable, Fetch)] {
                    if allow {
                        grants.push(grant(case.caller, action, d));
                    }
                }
                db.replace(grants);
                let rows = db.admit(request(case, List)).map(|r| list(&db, r));
                let bytes = db
                    .admit(request(case, Fetch))
                    .ok()
                    .and_then(|r| fetch(&db, r, d));
                assert_eq!(rows.is_ok(), case.active, "{content}");
                let expected = if case.active && visible {
                    std::slice::from_ref(d)
                } else {
                    &[]
                };
                assert_eq!(rows.unwrap_or_default().as_slice(), expected, "{content}");
                assert_eq!(
                    bytes.as_deref(),
                    (case.active && readable).then_some(b"original".as_slice()),
                    "{content}"
                );
            }
            // An unrelated user never held a ticket. Try the peer's old one instead.
            let former = if case.label == "unrelated" {
                case.peer
            } else {
                case.caller
            };
            let original = || vec![grant(former, Fetch, d)];
            db.replace(original());
            let old = db.admit(access(former, Fetch)).unwrap();
            assert!(
                fetch(&db, db.admit(access(former, Fetch)).unwrap(), d).is_some(),
                "{stale}"
            );
            db.replace(vec![]);
            db.replace(original());
            // Same subject, membership and grant. Only the ticket is stale.
            assert!(fetch(&db, old, d).is_none(), "{stale}");
            assert_eq!(
                fetch(&db, db.admit(access(former, Fetch)).unwrap(), d).as_deref(),
                Some(b"original".as_slice()),
                "{stale}"
            );
            // Fresh tickets on both sides isolate membership generation.
            let next = NonZeroU64::new(2).unwrap();
            db.replace(vec![Grant {
                membership: next,
                ..grant(case.caller, Fetch, d)
            }]);
            assert!(
                fetch(&db, db.admit(access(case.caller, Fetch)).unwrap(), d).is_none(),
                "{stale}"
            );
            let fresh = db
                .admit(Access {
                    membership: Some(next),
                    ..access(case.caller, Fetch)
                })
                .unwrap();
            assert_eq!(
                fetch(&db, fresh, d).as_deref(),
                Some(b"original".as_slice()),
                "{stale}"
            );
        });
        eprintln!("policy-case: {content}\npolicy-case: {stale}");
    }
}
