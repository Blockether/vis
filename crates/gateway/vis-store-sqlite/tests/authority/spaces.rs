#[path = "spaces/history.rs"]
mod history;
#[path = "spaces/invitations.rs"]
mod invitations;
#[path = "spaces/links.rs"]
mod links;
#[path = "spaces/questions.rs"]
mod questions;

use super::{Kind, party};
use std::{fs, path::Path};
use vis_crypto::genesis::Participant;
use vis_store_sqlite::spaces::{
    Spaces,
    membership::{Address, Change::*, Role::*},
};

fn fixture(name: &str, run: impl FnOnce(&Path)) {
    let path = std::env::temp_dir()
        .canonicalize()
        .unwrap()
        .join(format!("vis-members-{name}-{}", std::process::id()));
    let builder = &mut fs::DirBuilder::new();
    #[cfg(unix)]
    std::os::unix::fs::DirBuilderExt::mode(builder, 0o700);
    builder.create(&path).unwrap();
    run(&path);
    fs::remove_dir_all(path).unwrap();
}

#[test]
fn a_session_without_a_live_link_leaves_the_roster() {
    fixture("retire", |path| {
        let owner = party(1, Kind::Human).0.human_id().unwrap();
        let host = party(9, Kind::Gateway).0;
        let mut db = Spaces::open(path, "home").unwrap();
        let person = Address::person(owner);
        let mut join = |name: &str| {
            let space = db.create_owned(owner).unwrap();
            let seat = Participant::Session(host.session(name).unwrap());
            let session = Address::verified(seat, &host).unwrap();
            let actor = db.membership(&space, &person).unwrap().unwrap();
            db.change(&actor, Join(&session, Member)).unwrap();
            (space, session)
        };
        let (old, same) = join("same");
        let (live, _) = join("same");
        join("gone");
        let keep = [(live.clone(), "same".to_owned())];
        for _ in 0..2 {
            db.retire_sessions(&host, &keep).unwrap();
            assert_eq!(db.local_sessions("home", &host).unwrap(), keep);
        }
        assert!(db.membership(&old, &same).unwrap().is_none());
        assert!(db.membership(&old, &person).unwrap().is_some());
        // Another gateway cannot retire these sessions.
        let foreign = party(13, Kind::Gateway).0;
        db.retire_sessions(&foreign, &[]).unwrap();
        assert_eq!(db.local_sessions("home", &host).unwrap(), keep);
    });
}

#[test]
fn project_membership_epoch_keeps_departures_without_changing_other_generations() {
    fixture("epoch", |path| {
        let owner = party(1, Kind::Human).0.human_id().unwrap();
        let host = party(9, Kind::Gateway).0;
        let owner_address = Address::person(owner);
        let session = |name| {
            Address::verified(Participant::Session(host.session(name).unwrap()), &host).unwrap()
        };
        let a = session("a");
        let b = session("b");
        let mut db = Spaces::open(path, "home").unwrap();
        let space = db.create_owned(owner).unwrap();
        let member = |db: &Spaces, address: &Address| db.membership(&space, address).unwrap();
        let actor = |db: &Spaces| member(db, &owner_address).unwrap();
        assert_eq!(db.chat_membership_epoch(&space).unwrap(), 1);
        db.change(&actor(&db), Join(&a, Member)).unwrap();
        let epoch = db.chat_membership_epoch(&space).unwrap();
        let original = (
            actor(&db).generation(),
            member(&db, &a).unwrap().generation(),
        );

        db.change(&actor(&db), Join(&b, Member)).unwrap();
        db.change(&actor(&db), Remove(&b)).unwrap();
        assert!(member(&db, &b).is_none());
        assert_eq!(
            (
                actor(&db).generation(),
                member(&db, &a).unwrap().generation()
            ),
            original
        );
        assert_eq!(db.chat_membership_epoch(&space).unwrap(), epoch + 2);

        db.retire_sessions(&host, &[]).unwrap();
        assert!(member(&db, &a).is_none());
        assert_eq!(db.chat_membership_epoch(&space).unwrap(), epoch + 3);
        assert!(
            Spaces::open(path, "other")
                .unwrap()
                .chat_membership_epoch(&space)
                .is_err()
        );
    });
}

#[test]
fn only_the_owner_can_select_a_session_and_only_on_its_host() {
    fixture("owner", |path| {
        let owner = party(1, Kind::Human).0.human_id().unwrap();
        let admin = Address::person(party(5, Kind::Human).0.human_id().unwrap());
        let first = party(9, Kind::Gateway).0;
        let second = party(13, Kind::Gateway).0;
        let selected = Participant::Session(first.session("same").unwrap());
        assert!(Address::verified(selected, &second).is_err());
        let session = Address::verified(selected, &first).unwrap();
        let other = Address::verified(
            Participant::Session(second.session("same").unwrap()),
            &second,
        )
        .unwrap();
        let home = Address::person(owner);
        let open = || Spaces::open(path, "home").unwrap();
        let mut db = open();
        let space = db.create_owned(owner).unwrap();
        let member = |db: &Spaces, who: &Address| db.membership(&space, who).unwrap().unwrap();
        let initial = member(&db, &home);
        assert_eq!(initial.role(), Owner);
        for forbidden in [
            Leave,
            Remove(&home),
            SetRole(&home, Admin),
            Join(&admin, Owner),
        ] {
            assert!(db.change(&initial, forbidden).is_err());
        }
        db.change(&initial, Join(&admin, Admin)).unwrap();
        let manager = member(&db, &admin);
        for forbidden in [Join(&session, Guest), Remove(&home), SetRole(&admin, Owner)] {
            assert!(db.change(&manager, forbidden).is_err());
        }
        db.change(&member(&db, &home), Join(&session, Member))
            .unwrap();
        drop(db);
        let mut db = open();
        let current = member(&db, &session);
        assert_eq!(current.role(), Member);
        assert!(db.change(&current, Join(&other, Guest)).is_err());
        assert!(db.change(&current, SetRole(&session, Admin)).is_err());
        assert!(db.membership(&space, &other).unwrap().is_none());
        let separate = db.create_owned(owner).unwrap();
        assert!(db.membership(&separate, &session).unwrap().is_none());
        let empty = db.create().unwrap();
        assert!(db.membership(&empty, &home).unwrap().is_none());
        let mut foreign = Spaces::open(path, "other").unwrap();
        assert!(foreign.membership(&space, &home).unwrap().is_none());
        assert!(
            foreign
                .change(&member(&db, &home), Remove(&session))
                .is_err()
        );
        assert_eq!(member(&db, &session), current);
        db.change(&member(&db, &home), Join(&other, Member))
            .unwrap();
        assert_eq!(
            db.local_sessions("home", &first).unwrap(),
            [(space.clone(), "same".into())]
        );
        assert!(db.local_sessions("other", &first).is_err());
        let local = member(&db, &session);
        let remote = member(&db, &other);
        let check =
            |db: &mut Spaces, members: &[_]| db.with_session_roster("home", &first, members, || ());
        assert!(check(&mut db, &[]).is_err());
        assert!(check(&mut db, &[remote]).is_err());
        assert!(check(&mut db, &[local.clone(), local.clone()]).is_err());
        check(&mut db, &[local]).unwrap();
        db.change(&member(&db, &home), SetRole(&session, Guest))
            .unwrap();
        assert!(db.local_sessions("home", &first).unwrap().is_empty());
        check(&mut db, &[]).unwrap();
    });
}

#[test]
fn role_changes_departure_and_rejoin_never_revive_old_decisions() {
    fixture("lifecycle", |path| {
        let owner = party(1, Kind::Human).0.human_id().unwrap();
        let home = Address::person(owner);
        let admin = Address::person(party(5, Kind::Human).0.human_id().unwrap());
        let user = Address::person(party(9, Kind::Human).0.human_id().unwrap());
        let open = || Spaces::open(path, "home").unwrap();
        let mut db = open();
        let mut peer = open();
        let space = db.create_owned(owner).unwrap();
        let member = |who: &Address| peer.membership(&space, who).unwrap().unwrap();
        db.change(&member(&home), Join(&admin, Admin)).unwrap();
        let approval = member(&admin);
        db.change(&approval, Join(&user, Guest)).unwrap();
        let guest = member(&user);
        assert!(db.change(&member(&admin), Join(&user, Guest)).is_err());
        assert!(db.change(&member(&admin), SetRole(&user, Admin)).is_err());
        db.change(&member(&admin), SetRole(&user, Member)).unwrap();
        let promoted = member(&user);
        assert_eq!(promoted.role(), Member);
        assert!(promoted.generation() > guest.generation());
        assert!(db.change(&guest, Leave).is_err());
        db.change(&promoted, Leave).unwrap();
        assert!(peer.membership(&space, &user).unwrap().is_none());
        assert!(db.change(&approval, Join(&user, Guest)).is_err());
        db.change(&member(&admin), Join(&user, Member)).unwrap();
        let rejoined = member(&user);
        assert!(rejoined.generation() > promoted.generation());
        let queued = member(&admin);
        db.change(&member(&home), Remove(&admin)).unwrap();
        db.change(&member(&home), Join(&admin, Admin)).unwrap();
        assert!(peer.change(&queued, Remove(&user)).is_err());
        db.change(
            &db.membership(&space, &admin).unwrap().unwrap(),
            Remove(&user),
        )
        .unwrap();
        drop(db);
        assert!(open().membership(&space, &user).unwrap().is_none());
        assert!(peer.change(&rejoined, Leave).is_err());
    });
}
