use super::*;
use vis_store_sqlite::spaces::membership::Role;
use vis_store_sqlite::spaces::membership::history::Backlog::FromJoin;

fn now() -> Option<i64> {
    Some(100)
}

#[test]
fn exact_host_recipient_scope_role_and_deadline() {
    fixture("audience", |path| {
        let owner = party(1, Kind::Human).0.human_id().unwrap();
        let a = party(5, Kind::Gateway).0;
        let b = party(9, Kind::Gateway).0;
        let session = |g: &vis_crypto::genesis::Genesis, sid: &str| {
            Address::verified(Participant::Session(g.session(sid).unwrap()), g).unwrap()
        };
        let target = session(&a, "same");
        let mut db = Spaces::open(path, "home").unwrap();
        let space = db.create_owned(owner).unwrap();
        let other = db.create_owned(owner).unwrap();
        let issuer = db
            .membership(&space, &Address::person(owner))
            .unwrap()
            .unwrap();
        assert!(
            db.invite(&issuer, &target, Guest, FromJoin, 100, now)
                .is_err()
        );
        assert!(
            db.invite(&issuer, &target, Owner, FromJoin, 200, now)
                .is_err()
        );
        let expired = db
            .invite(&issuer, &target, Member, FromJoin, 101, now)
            .unwrap();
        let invite = db
            .invite(&issuer, &target, Guest, FromJoin, 200, now)
            .unwrap();
        for wrong in [
            session(&a, "other"),
            session(&b, "same"),
            Address::person(owner),
        ] {
            assert!(db.accept_invitation(&space, &wrong, invite, now).is_err());
            assert!(
                db.membership(&space, &wrong).unwrap().is_none() || wrong == Address::person(owner)
            );
        }
        assert!(db.accept_invitation(&other, &target, invite, now).is_err());
        let mut foreign = Spaces::open(path, "elsewhere").unwrap();
        assert!(
            foreign
                .accept_invitation(&space, &target, invite, now)
                .is_err()
        );
        for t in [None, Some(99), Some(101)] {
            assert!(
                db.accept_invitation(&space, &target, expired, || t)
                    .is_err()
            );
            assert!(db.membership(&space, &target).unwrap().is_none());
        }
        db.accept_invitation(&space, &target, invite, || Some(199))
            .unwrap();
        let member = db.membership(&space, &target).unwrap().unwrap();
        assert_eq!(member.role(), Guest);
        assert_eq!(member.generation(), 2);
    });
}

#[test]
fn revocation_and_membership_changes_survive_reopen() {
    fixture("revoke", |path| {
        let owner = party(1, Kind::Human).0.human_id().unwrap();
        let home = Address::person(owner);
        let admin = Address::person(party(5, Kind::Human).0.human_id().unwrap());
        let target = Address::person(party(9, Kind::Human).0.human_id().unwrap());
        let host = party(13, Kind::Gateway).0;
        let session = Address::verified(
            Participant::Session(host.session("selected").unwrap()),
            &host,
        )
        .unwrap();
        let open = || Spaces::open(path, "home").unwrap();
        let mut db = open();
        let space = db.create_owned(owner).unwrap();
        let member = |db: &Spaces, who: &Address| db.membership(&space, who).unwrap().unwrap();
        db.change(&member(&db, &home), Join(&admin, Admin)).unwrap();
        let manager = member(&db, &admin);
        assert!(
            db.invite(&manager, &session, Guest, FromJoin, 200, now)
                .is_err()
        );
        let former = db
            .invite(&manager, &target, Member, FromJoin, 200, now)
            .unwrap();
        let revoked = db
            .invite(&member(&db, &home), &target, Member, FromJoin, 200, now)
            .unwrap();
        assert!(db.revoke_invitation(&manager, revoked, now).is_err());
        db.revoke_invitation(&member(&db, &home), revoked, now)
            .unwrap();
        db.change(&member(&db, &home), Remove(&admin)).unwrap();
        db.change(&member(&db, &home), Join(&admin, Admin)).unwrap();
        drop(db);
        let mut db = open();
        for invalid in [former, revoked] {
            assert!(db.accept_invitation(&space, &target, invalid, now).is_err());
        }
        let sibling = db
            .invite(&member(&db, &home), &target, Member, FromJoin, 200, now)
            .unwrap();
        let fresh = db
            .invite(&member(&db, &admin), &target, Guest, FromJoin, 200, now)
            .unwrap();
        db.accept_invitation(&space, &target, fresh, now).unwrap();
        db.change(&member(&db, &home), Remove(&target)).unwrap();
        assert!(db.accept_invitation(&space, &target, sibling, now).is_err());
        assert!(db.membership(&space, &target).unwrap().is_none());
    });
}

// BEGIN IMMEDIATE precedes the read, so the four schedules with two reads
// before the first commit cannot occur. Hold each writer in turn at its last
// time check while the other connection starts the identical command.
#[test]
fn one_invite_two_redeemers() {
    fixture("race", |path| {
        let owner = party(1, Kind::Human).0.human_id().unwrap();
        let target = Address::person(party(5, Kind::Human).0.human_id().unwrap());
        let open = || Spaces::open(path, "home").unwrap();
        for reverse in [false, true] {
            let mut a = open();
            let mut b = open();
            let space = a.create_owned(owner).unwrap();
            let issuer = a
                .membership(&space, &Address::person(owner))
                .unwrap()
                .unwrap();
            let invite = a
                .invite(&issuer, &target, Member, FromJoin, 200, now)
                .unwrap();
            let (first, second) = if reverse {
                (&mut b, &mut a)
            } else {
                (&mut a, &mut b)
            };
            first
                .accept_invitation(&space, &target, invite, || {
                    // Do not release the writer until SQLite itself observes contention.
                    let blocked = std::thread::scope(|s| {
                        s.spawn(|| second.accept_invitation(&space, &target, invite, now))
                            .join()
                            .unwrap()
                    });
                    assert!(matches!(blocked, Err(vis_store_sqlite::Error::Sqlite(e))
                    if e.sqlite_error_code() == Some(rusqlite::ErrorCode::DatabaseBusy)));
                    Some(110)
                })
                .unwrap();
            // Retry the losing attempt after the winning commit, not on a stale read.
            assert!(matches!(
                second.accept_invitation(&space, &target, invite, || Some(111)),
                Err(vis_store_sqlite::Error::Invalid(_))
            ));
            drop((a, b));
            let mut db = open();
            let granted = db.membership(&space, &target).unwrap().unwrap();
            assert_eq!(granted.role(), Role::Member);
            assert_eq!(granted.generation(), 2);
            assert!(
                db.accept_invitation(&space, &target, invite, || Some(112))
                    .is_err()
            );
            assert_eq!(db.membership(&space, &target).unwrap(), Some(granted));
            let raw = rusqlite::Connection::open(path.join("council-spaces.sqlite")).unwrap();
            let counts: (i64, i64, i64) = raw
                .query_row(
                    "SELECT count(*),count(consumed_at),min(consumed_at)
                FROM space_invite WHERE space=?1",
                    [space.to_bytes()],
                    |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
                )
                .unwrap();
            assert_eq!(counts, (1, 1, 110));
        }
    });
}
