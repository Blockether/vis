use super::*;
use Action::{Fetch, List, Publish};

mod decisions;
#[cfg(all(unix, feature = "identity-bootstrap"))]
mod host;
mod message;

fn actor(subject: &str) -> Actor<'_> {
    Actor::User {
        audience: "gateway",
        subject,
    }
}
fn access(subject: &str, allowed: Action) -> Access<'_> {
    Access {
        actor: actor(subject),
        scope: "space:a",
        membership: Some(NonZeroU64::MIN),
        allowed,
        expires_at: u64::MAX,
    }
}
fn grant(subject: &str, action: Action, d: &Descriptor) -> Grant {
    Grant {
        subject: subject.into(),
        scope: "space:a".into(),
        membership: NonZeroU64::MIN,
        descriptor: d.clone(),
        source_read: true,
        action,
        expires_at: u64::MAX,
    }
}
fn snapshot() -> Snapshot {
    Snapshot::first(
        "gateway",
        actor("owner"),
        "data.bin",
        "application/octet-stream",
        b"\0old",
    )
    .unwrap()
}
fn archive(test: impl FnOnce(&Path, Archive)) {
    let (_, dir) = crate::host::runtime::scratch::create("vis-ext-").unwrap();
    test(&dir, Archive::open(&dir, "gateway").unwrap());
    std::fs::remove_dir_all(dir).unwrap();
}
fn publish(db: &mut Archive, s: &Snapshot) {
    db.replace(vec![grant("owner", Publish, s.descriptor())]);
    db.publish(db.admit(access("owner", Publish)).unwrap(), s)
        .unwrap();
}
fn fetch(db: &Archive, request: Request, d: &Descriptor) -> Option<Vec<u8>> {
    let mut result = None;
    let status = db.fetch(request, d, |bytes| result = Some(bytes));
    assert_eq!(status.is_ok(), result.is_some());
    result
}
fn list(db: &Archive, request: Request) -> Vec<Descriptor> {
    let mut result = None;
    db.list(request, |rows| result = Some(rows)).unwrap();
    result.unwrap()
}

#[test]
fn exact_revisions_outlive_the_source_and_the_worker() {
    archive(|dir, mut db| {
        let (old, new) = {
            let first = snapshot();
            let next = first.next(actor("owner"), "text/plain", b"new").unwrap();
            publish(&mut db, &first);
            publish(&mut db, &next);
            (first.descriptor().clone(), next.descriptor().clone())
        };
        let grants = || {
            vec![
                grant("reader", Fetch, &old),
                grant("reader", Fetch, &new),
                grant("reader", List, &old),
            ]
        };
        db.replace(grants());
        let stale = db.admit(access("reader", Fetch)).unwrap();
        drop(db);
        let mut db = Archive::open(dir, "gateway").unwrap();
        assert!(fetch(&db, db.admit(access("reader", Fetch)).unwrap(), &old).is_none());
        db.replace(grants());
        assert!(fetch(&db, stale, &old).is_none());
        assert_eq!(
            list(&db, db.admit(access("reader", List)).unwrap()),
            std::slice::from_ref(&old)
        );
        for (d, bytes) in [(&old, b"\0old".as_slice()), (&new, b"new")] {
            assert_eq!(
                fetch(&db, db.admit(access("reader", Fetch)).unwrap(), d).unwrap(),
                bytes
            );
            assert!(
                fetch(
                    &db,
                    db.admit(Access {
                        scope: "space:b",
                        ..access("reader", Fetch)
                    })
                    .unwrap(),
                    d
                )
                .is_none()
            );
        }
    });
}

#[test]
fn publish_requires_the_same_publisher_source_revision_and_scope() {
    archive(|_, mut db| {
        let s = snapshot();
        let d = s.descriptor();
        for bad in [
            Grant {
                source_read: false,
                ..grant("owner", Publish, d)
            },
            grant("owner", Fetch, d),
            Grant {
                scope: "space:b".into(),
                ..grant("owner", Publish, d)
            },
            Grant {
                expires_at: 1,
                ..grant("owner", Publish, d)
            },
        ] {
            db.replace(vec![bad]);
            assert!(
                db.publish(db.admit(access("owner", Publish)).unwrap(), &s)
                    .is_err()
            );
        }
        db.replace(vec![grant("reader", Publish, d)]);
        assert!(
            db.publish(db.admit(access("reader", Publish)).unwrap(), &s)
                .is_err()
        );
        db.replace(vec![grant("owner", Publish, d)]);
        let swapped =
            Snapshot::first("gateway", actor("owner"), d.name(), d.media_type(), b"fake").unwrap();
        assert!(
            db.publish(db.admit(access("owner", Publish)).unwrap(), &swapped)
                .is_err()
        );
        assert!(
            db.publish(db.admit(access("owner", List)).unwrap(), &s)
                .is_err()
        );
        publish(&mut db, &s);
        assert!(
            db.publish(db.admit(access("owner", Publish)).unwrap(), &s)
                .is_err()
        );
    });
}

#[test]
fn possession_and_cross_row_rights_never_disclose_metadata_or_bytes() {
    archive(|_, mut db| {
        let s = snapshot();
        let d = s.descriptor();
        publish(&mut db, &s);
        for actor in [
            Actor::Unidentified,
            Actor::MachineOperator,
            Actor::User {
                audience: "other",
                subject: "reader",
            },
        ] {
            assert!(
                db.admit(Access {
                    actor,
                    ..access("reader", Fetch)
                })
                .is_err()
            );
        }
        assert!(
            db.admit(Access {
                membership: None,
                ..access("reader", Fetch)
            })
            .is_err()
        );
        assert!(
            db.admit(Access {
                expires_at: 1,
                ..access("reader", Fetch)
            })
            .is_err()
        );
        for bad in [
            vec![],
            vec![grant("other", Fetch, d), grant("other", List, d)],
            vec![
                Grant {
                    source_read: false,
                    ..grant("reader", Fetch, d)
                },
                Grant {
                    source_read: false,
                    ..grant("reader", List, d)
                },
                grant("reader", Publish, d),
            ],
            vec![
                Grant {
                    expires_at: 1,
                    ..grant("reader", Fetch, d)
                },
                Grant {
                    expires_at: 1,
                    ..grant("reader", List, d)
                },
            ],
        ] {
            db.replace(bad);
            assert!(list(&db, db.admit(access("reader", List)).unwrap()).is_empty());
            assert!(fetch(&db, db.admit(access("reader", Fetch)).unwrap(), d).is_none());
        }
        db.replace(vec![grant("reader", List, d)]);
        assert!(fetch(&db, db.admit(access("reader", List)).unwrap(), d).is_none());
        assert!(fetch(&db, db.admit(access("reader", Fetch)).unwrap(), d).is_none());
        assert_eq!(
            list(&db, db.admit(access("reader", List)).unwrap()),
            std::slice::from_ref(d)
        );
    });
}

#[test]
fn a_shared_digest_does_not_authorize_another_publication() {
    archive(|_, mut db| {
        let first = snapshot();
        let second = Snapshot::first(
            "gateway",
            actor("owner"),
            "private.bin",
            first.descriptor().media_type(),
            first.bytes(),
        )
        .unwrap();
        publish(&mut db, &first);
        publish(&mut db, &second);
        assert_eq!(first.descriptor().digest(), second.descriptor().digest());
        db.replace(vec![
            grant("reader", List, first.descriptor()),
            grant("reader", Fetch, first.descriptor()),
        ]);
        assert_eq!(
            list(&db, db.admit(access("reader", List)).unwrap()),
            std::slice::from_ref(first.descriptor())
        );
        assert!(
            fetch(
                &db,
                db.admit(access("reader", Fetch)).unwrap(),
                second.descriptor()
            )
            .is_none()
        );
        assert_eq!(
            fetch(
                &db,
                db.admit(access("reader", Fetch)).unwrap(),
                first.descriptor()
            )
            .unwrap(),
            first.bytes()
        );
    });
}

#[test]
fn direct_handles_require_both_fetch_grants_and_die_on_replacement_or_restart() {
    archive(|_, mut db| {
        let s = snapshot();
        let d = s.descriptor();
        publish(&mut db, &s);
        let mint = |db: &Archive| {
            db.handle(
                db.admit(access("reader", Fetch)).unwrap(),
                db.admit(access("provider", Fetch)).unwrap(),
                d,
            )
        };
        let grants = || vec![grant("reader", Fetch, d), grant("provider", Fetch, d)];
        for single in grants() {
            db.replace(vec![single]);
            assert!(mint(&db).is_err());
        }
        db.replace(grants());
        let h = mint(&db).unwrap();
        assert!(h.matches("gateway", "reader", "provider", "space:a"));
        assert!(!h.matches("gateway", "reader", "provider", "session:a"));
        assert!(!h.matches("gateway", "other", "provider", "space:a"));
        assert!(!h.matches("gateway", "reader", "other", "space:a"));
        assert!(h.guard().is_some());
        db.replace(grants());
        assert!(h.guard().is_none());
        let fresh = mint(&db).unwrap();
        assert_ne!(h.token(), fresh.token());
        drop(db);
        assert!(fresh.guard().is_none());
    });
}

// The host supplies the membership generation. A fresh membership starts
// with no history, even if a grant from the old membership is still stored.
#[test]
fn rejoining_separates_old_gap_and_current_revisions() {
    for restart in [false, true] {
        archive(|dir, mut db| {
            let old = snapshot();
            let gap = old.next(actor("owner"), "text/plain", b"gap").unwrap();
            let new = gap.next(actor("owner"), "text/plain", b"current").unwrap();
            publish(&mut db, &old);
            let previous = || {
                vec![
                    grant("reader", List, old.descriptor()),
                    grant("reader", Fetch, old.descriptor()),
                ]
            };
            db.replace(previous());
            let admit = |action| access("reader", action);
            let pending = db.admit(admit(Fetch)).unwrap();
            let page = db.admit(admit(List)).unwrap();
            assert_eq!(
                fetch(&db, db.admit(admit(Fetch)).unwrap(), old.descriptor()).unwrap(),
                old.bytes()
            );
            db.replace(vec![]);
            publish(&mut db, &gap);
            for action in [List, Fetch] {
                assert!(
                    db.admit(Access {
                        membership: None,
                        ..admit(action)
                    })
                    .is_err()
                );
            }
            if restart {
                drop(db);
                db = Archive::open(dir, "gateway").unwrap();
            }
            publish(&mut db, &new);
            db.replace(previous());
            assert!(fetch(&db, pending, old.descriptor()).is_none());
            assert!(db.list(page, |_| panic!("stale page")).is_err());

            let membership = NonZeroU64::new(2).unwrap();
            let fresh = |action| Access {
                membership: Some(membership),
                ..admit(action)
            };
            // Independent choices for historical metadata and bytes. Current
            // content is always shared, so an empty result cannot pass.
            for mask in 0_u8..16 {
                let mut grants = previous();
                for (bit, action, revision) in [
                    (1, List, &old),
                    (2, Fetch, &old),
                    (4, List, &gap),
                    (8, Fetch, &gap),
                    (16, List, &new),
                    (16, Fetch, &new),
                ] {
                    if (mask | 16) & bit != 0 {
                        grants.push(Grant {
                            membership,
                            ..grant("reader", action, revision.descriptor())
                        });
                    }
                }
                db.replace(grants);
                let rows = list(&db, db.admit(fresh(List)).unwrap());
                let case = format!("restart={restart} grants={mask:04b}");
                let listed = [mask & 1 != 0, mask & 4 != 0, true];
                let readable = [mask & 2 != 0, mask & 8 != 0, true];
                assert_eq!(
                    rows.len(),
                    listed.iter().filter(|&&yes| yes).count(),
                    "{case}"
                );
                for (index, revision) in [&old, &gap, &new].into_iter().enumerate() {
                    let d = revision.descriptor();
                    assert_eq!(rows.contains(d), listed[index], "{case} list {index}");
                    let bytes = fetch(&db, db.admit(fresh(Fetch)).unwrap(), d);
                    assert_eq!(
                        bytes.as_deref(),
                        readable[index].then_some(revision.bytes()),
                        "{case} fetch {index}"
                    );
                }
            }
        });
    }
}

#[test]
fn removal_and_rejoin_fence_pending_work() {
    archive(|_, mut db| {
        let s = snapshot();
        let d = s.descriptor();
        let grants = || {
            vec![
                grant("owner", Publish, d),
                grant("reader", Fetch, d),
                grant("reader", List, d),
            ]
        };
        db.replace(grants());
        let pending = db.admit(access("owner", Publish)).unwrap();
        db.replace(vec![]);
        db.replace(grants());
        assert!(db.publish(pending, &s).is_err());
        assert!(list(&db, db.admit(access("reader", List)).unwrap()).is_empty());
        publish(&mut db, &s);
        db.replace(grants());
        let pending = db.admit(access("reader", Fetch)).unwrap();
        let page = db.admit(access("reader", List)).unwrap();
        db.replace(vec![]);
        db.replace(grants());
        assert!(fetch(&db, pending, d).is_none());
        assert!(db.list(page, |_| panic!("stale metadata")).is_err());
        let rejoined = || Access {
            membership: NonZeroU64::new(2),
            ..access("reader", Fetch)
        };
        assert!(fetch(&db, db.admit(rejoined()).unwrap(), d).is_none());
        db.replace(vec![Grant {
            membership: NonZeroU64::new(2).unwrap(),
            ..grant("reader", Fetch, d)
        }]);
        assert_eq!(
            fetch(&db, db.admit(rejoined()).unwrap(), d).unwrap(),
            s.bytes()
        );
    });
}
