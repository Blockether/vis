use super::*;
use vis_store_sqlite::spaces::membership::Role;
use vis_store_sqlite::spaces::membership::history::Backlog::FromJoin;

fn now() -> Option<i64> {
    Some(100)
}

#[test]
fn owner_invitation_joins_the_person_and_local_session_or_neither() {
    use std::fmt::Write;
    use vis_store_sqlite::spaces::membership::history::{Backlog, View};
    fixture("paired-join", |path| {
        let owner = party(1, Kind::Human).0.human_id().unwrap();
        let home = Address::person(owner);
        let person = Address::person(party(5, Kind::Human).0.human_id().unwrap());
        let host = party(9, Kind::Gateway).0;
        let other = party(13, Kind::Gateway).0;
        let mut gateway = String::new();
        for byte in host.id().as_bytes() {
            write!(gateway, "{byte:02x}").unwrap();
        }
        let address = |g: &vis_crypto::genesis::Genesis, id: &str| {
            Address::verified(Participant::Session(g.session(id).unwrap()), g).unwrap()
        };
        let sessions = [address(&host, "chosen"), address(&host, "another")];
        let foreign = address(&other, "chosen");
        let mut db = Spaces::open(path, &gateway).unwrap();
        let space = db.create_owned(owner).unwrap();
        let get = |db: &Spaces, who| db.membership(&space, who).unwrap().unwrap();
        let admin = Address::person(party(17, Kind::Human).0.human_id().unwrap());
        db.change(&get(&db, &home), Join(&admin, Admin)).unwrap();
        let issuer = get(&db, &home);
        for (actor, role, backlog) in [
            (get(&db, &admin), Member, FromJoin),
            (issuer.clone(), Admin, FromJoin),
            (issuer.clone(), Guest, FromJoin),
            (issuer.clone(), Member, Backlog::All),
        ] {
            let invitation = db.invite(&actor, &person, role, backlog, 200, now).unwrap();
            assert!(
                db.accept_invitation_with_sessions(&space, &person, &sessions, invitation, now)
                    .is_err()
            );
        }
        let invitation = db
            .invite(&issuer, &person, Member, FromJoin, 200, now)
            .unwrap();
        let removed = address(&host, "removed");
        db.change(&issuer, Join(&removed, Member)).unwrap();
        db.change(&get(&db, &home), Remove(&removed)).unwrap();
        db.change(&get(&db, &home), Join(&removed, Member)).unwrap();
        assert!(
            db.accept_invitation_with_sessions(&space, &person, &sessions, invitation, now)
                .is_err()
        );
        assert!(db.membership(&space, &person).unwrap().is_none());
        let invitation = db
            .invite(&get(&db, &home), &person, Member, FromJoin, 200, now)
            .unwrap();
        db.append_entry(&get(&db, &home), None, "before acceptance")
            .unwrap();
        let mut too_many: Vec<_> = (0..101)
            .map(|i| address(&host, &format!("choice-{i}")))
            .collect();
        let absent = |db: &Spaces| {
            for who in std::iter::once(&person).chain(&sessions) {
                assert!(db.membership(&space, who).unwrap().is_none());
            }
        };
        for invalid in [&foreign, &home, &removed, &sessions[0]] {
            let choices = [sessions[0].clone(), invalid.clone()];
            assert!(
                db.accept_invitation_with_sessions(&space, &person, &choices, invitation, now)
                    .is_err()
            );
            absent(&db);
        }
        for choices in [&[][..], too_many.as_slice()] {
            assert!(
                db.accept_invitation_with_sessions(&space, &person, choices, invitation, now)
                    .is_err()
            );
            absent(&db);
        }
        for time in [None, Some(99), Some(200)] {
            assert!(
                db.accept_invitation_with_sessions(&space, &person, &sessions, invitation, || time)
                    .is_err()
            );
            absent(&db);
        }
        let (person_generation, pins) = db
            .accept_invitation_with_sessions(&space, &person, &sessions, invitation, || Some(199))
            .unwrap();
        assert_eq!(pins.len(), sessions.len());
        let members = std::iter::once(&person).chain(&sessions);
        for (who, generation) in members.zip(std::iter::once(person_generation).chain(pins)) {
            let joined = get(&db, who);
            assert_eq!(joined.role(), Member);
            assert_eq!(joined.generation().cast_unsigned(), generation);
            db.history(&joined, View::Timeline, None, |entries, _| {
                assert!(entries.is_empty())
            })
            .unwrap();
        }
        db.change(&get(&db, &home), Remove(&person)).unwrap();
        for session in &sessions {
            db.change(&get(&db, &home), Remove(session)).unwrap();
        }
        assert!(
            db.accept_invitation_with_sessions(&space, &person, &sessions, invitation, || Some(
                199
            ))
            .is_err()
        );
        let invitation = db
            .invite(&get(&db, &home), &person, Member, FromJoin, 200, now)
            .unwrap();
        too_many.pop();
        let (_, pins) = db
            .accept_invitation_with_sessions(&space, &person, &too_many, invitation, now)
            .unwrap();
        assert_eq!(pins.len(), 100);
    });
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
