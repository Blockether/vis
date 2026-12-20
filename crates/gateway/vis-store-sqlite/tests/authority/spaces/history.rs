use super::*;
use vis_store_sqlite::spaces::membership::{
    Membership,
    history::{Backlog, Cursor, Entry, View},
};

fn now() -> Option<i64> {
    Some(10)
}

fn page(
    db: &mut Spaces,
    reader: &Membership,
    view: View<'_>,
    cursor: Option<&Cursor>,
) -> (Vec<Entry>, Option<Cursor>) {
    let mut result = None;
    db.history(reader, view, cursor, |rows, next| {
        result = Some((rows, next))
    })
    .unwrap();
    result.unwrap()
}

fn denied(db: &mut Spaces, reader: &Membership, view: View<'_>, cursor: Option<&Cursor>) {
    assert!(
        db.history(reader, view, cursor, |_, _| panic!("unauthorized delivery"))
            .is_err()
    );
}

#[test]
fn acceptance_not_issue_sets_the_boundary_for_every_reader() {
    fixture("history-boundary", |path| {
        let owner = party(1, Kind::Human).0.human_id().unwrap();
        let home = Address::person(owner);
        let target = Address::person(party(5, Kind::Human).0.human_id().unwrap());
        let open = || Spaces::open(path, "home").unwrap();
        let mut db = open();
        let space = db.create_owned(owner).unwrap();
        let get = |db: &Spaces, who: &Address| db.membership(&space, who).unwrap().unwrap();
        let author = get(&db, &home);
        let root = db.append_entry(&author, None, "secret needle").unwrap();
        let invite = db
            .invite(&author, &target, Member, Backlog::default(), 20, now)
            .unwrap();
        db.append_entry(&author, Some(root), "pending needle")
            .unwrap();
        db.accept_invitation(&space, &target, invite, now).unwrap();
        let reader = get(&db, &target);
        let reply = db
            .append_entry(&author, Some(root), "visible needle")
            .unwrap();
        let last = db.append_entry(&author, None, "new thread").unwrap();
        assert!(db.append_entry(&reader, Some(root), "probe").is_err());
        for view in [
            View::Thread(root),
            View::Entry(root),
            View::Search("secret"),
        ] {
            let (rows, next) = page(&mut db, &reader, view, None);
            assert!(rows.is_empty() && next.is_none());
        }
        for view in [
            View::Thread(reply),
            View::Entry(reply),
            View::Search("needle"),
            View::Events,
        ] {
            let (rows, _) = page(&mut db, &reader, view, None);
            assert_eq!(rows.len(), 1);
            assert_eq!(rows[0].id, reply);
            assert_eq!(rows[0].body, "visible needle");
            assert_eq!(rows[0].root, None);
        }
        let cursor = page(&mut db, &reader, View::Events, None).1.unwrap();
        drop(db);
        let mut db = open();
        let (rows, _) = page(&mut db, &reader, View::Events, Some(&cursor));
        assert_eq!(rows[0].id, last);
        denied(&mut db, &author, View::Events, Some(&cursor));
        denied(
            &mut Spaces::open(path, "foreign").unwrap(),
            &reader,
            View::Timeline,
            None,
        );
        let mut peer = open();
        peer.change(&get(&peer, &home), Remove(&target)).unwrap();
        peer.append_entry(&author, None, "after removal").unwrap();
        for view in [
            View::Entry(reply),
            View::Timeline,
            View::Thread(reply),
            View::Search("needle"),
            View::Events,
        ] {
            denied(&mut db, &reader, view, None);
            denied(&mut db, &reader, view, Some(&cursor));
        }
        peer.change(&get(&peer, &home), Join(&target, Member))
            .unwrap();
        let fresh = get(&db, &target);
        denied(&mut db, &reader, View::Events, None);
        denied(&mut db, &fresh, View::Events, Some(&cursor));
        assert!(page(&mut db, &fresh, View::Timeline, None).0.is_empty());
    });
}

// Space roles are not gateway roles. Model the visible suffix by position in
// the fixture, independent of stored IDs, timestamps and cursor arithmetic.
#[test]
fn shared_thread_matches_the_invited_history_in_both_directions() {
    for (direction, reader_id, owner_id) in [("alice_to_bob", 1, 5), ("bob_to_alice", 5, 1)] {
        for role in [Member, Guest] {
            for (policy, start) in [("from_join", 3), ("selected", 1), ("all", 0)] {
                let case = format!("thread-{direction}-{role:?}-{policy}");
                fixture(&case, |path| {
                    let owner = party(owner_id, Kind::Human).0.human_id().unwrap();
                    let target =
                        Address::person(party(reader_id, Kind::Human).0.human_id().unwrap());
                    let open = || Spaces::open(path, "home").unwrap();
                    let mut db = open();
                    let space = db.create_owned(owner).unwrap();
                    let author = db
                        .membership(&space, &Address::person(owner))
                        .unwrap()
                        .unwrap();
                    let root = db.append_entry(&author, None, "original").unwrap();
                    let selected = db.append_entry(&author, Some(root), "selected").unwrap();
                    let backlog = match policy {
                        "from_join" => Backlog::FromJoin,
                        "selected" => Backlog::From(selected),
                        "all" => Backlog::All,
                        _ => unreachable!(),
                    };
                    let invite = db.invite(&author, &target, role, backlog, 20, now).unwrap();
                    db.append_entry(&author, Some(root), "pending").unwrap();
                    db.accept_invitation(&space, &target, invite, now).unwrap();
                    let latest = db.append_entry(&author, Some(root), "shared").unwrap();
                    drop(db);

                    let mut db = open();
                    let reader = db.membership(&space, &target).unwrap().unwrap();
                    let history = ["original", "selected", "pending", "shared"];
                    for (who, floor) in [(&reader, start), (&author, 0)] {
                        let (rows, next) = page(&mut db, who, View::Thread(latest), None);
                        let cursor = next.expect("nonempty thread has a resume cursor");
                        let (tail, end) = page(&mut db, who, View::Thread(latest), Some(&cursor));
                        assert!(tail.is_empty() && end.is_none(), "{case}");
                        let bodies: Vec<_> = rows.iter().map(|row| row.body.as_str()).collect();
                        assert_eq!(bodies, history[floor..], "{case}");
                        assert_eq!(
                            rows.last().unwrap().root,
                            (floor == 0).then_some(root),
                            "{case}"
                        );
                    }
                });
            }
        }
    }
}

#[test]
fn only_the_owner_can_share_a_backlog_in_the_same_space() {
    fixture("history-share", |path| {
        let owner = party(1, Kind::Human).0.human_id().unwrap();
        let home = Address::person(owner);
        let target = Address::person(party(5, Kind::Human).0.human_id().unwrap());
        let admin = Address::person(party(9, Kind::Human).0.human_id().unwrap());
        let open = || Spaces::open(path, "home").unwrap();
        let mut db = open();
        let space = db.create_owned(owner).unwrap();
        let other = db.create_owned(owner).unwrap();
        let get = |db: &Spaces, who: &Address| db.membership(&space, who).unwrap().unwrap();
        let foreign = db.membership(&other, &home).unwrap().unwrap();
        let wrong = db.append_entry(&foreign, None, "other space").unwrap();
        let root = db.append_entry(&get(&db, &home), None, "private").unwrap();
        let start = db
            .append_entry(&get(&db, &home), Some(root), "selected")
            .unwrap();
        db.change(&get(&db, &home), Join(&admin, Admin)).unwrap();
        assert!(
            db.invite(
                &get(&db, &home),
                &target,
                Member,
                Backlog::From(wrong),
                20,
                now
            )
            .is_err()
        );
        for policy in [Backlog::From(start), Backlog::All] {
            assert!(
                db.invite(&get(&db, &admin), &target, Member, policy, 20, now)
                    .is_err()
            );
            let invite = db
                .invite(&get(&db, &home), &target, Member, policy, 20, now)
                .unwrap();
            drop(db);
            db = open();
            db.accept_invitation(&space, &target, invite, now).unwrap();
            let user = get(&db, &target);
            let (rows, cursor) = page(&mut db, &user, View::Thread(start), None);
            let expected = if matches!(policy, Backlog::All) {
                vec![root, start]
            } else {
                vec![start]
            };
            assert_eq!(rows.iter().map(|r| r.id).collect::<Vec<_>>(), expected);
            assert_eq!(
                rows.last().unwrap().root,
                (expected.len() == 2).then_some(root)
            );
            assert!(page(&mut db, &user, View::Entry(wrong), None).0.is_empty());
            db.change(&get(&db, &home), SetRole(&target, Guest))
                .unwrap();
            let guest = get(&db, &target);
            denied(&mut db, &user, View::Events, None);
            denied(&mut db, &guest, View::Timeline, cursor.as_ref());
            assert_eq!(
                page(&mut db, &guest, View::Timeline, None).0.len(),
                expected.len()
            );
            db.change(&guest, Leave).unwrap();
        }
        db.change(&get(&db, &home), Join(&target, Member)).unwrap();
        let rejoined = get(&db, &target);
        assert!(page(&mut db, &rejoined, View::Timeline, None).0.is_empty());
    });
}

#[test]
fn expired_disclosure_rolls_back_before_a_direct_join() {
    fixture("history-expired", |path| {
        let owner = party(1, Kind::Human).0.human_id().unwrap();
        let home = Address::person(owner);
        let user = Address::person(party(5, Kind::Human).0.human_id().unwrap());
        let mut db = Spaces::open(path, "home").unwrap();
        let space = db.create_owned(owner).unwrap();
        let author = db.membership(&space, &home).unwrap().unwrap();
        db.append_entry(&author, None, "old").unwrap();
        let expired = db
            .invite(&author, &user, Member, Backlog::All, 20, now)
            .unwrap();
        assert!(
            db.accept_invitation(&space, &user, expired, || Some(20))
                .is_err()
        );
        assert!(db.membership(&space, &user).unwrap().is_none());
        db.change(&author, Join(&user, Member)).unwrap();
        let reader = db.membership(&space, &user).unwrap().unwrap();
        assert!(page(&mut db, &reader, View::Timeline, None).0.is_empty());
        let visible = db.append_entry(&author, None, "current").unwrap();
        let (rows, cursor) = page(&mut db, &reader, View::Events, None);
        assert_eq!(rows[0].id, visible);
        assert!(!format!("{:?}", rows[0]).contains("current"));
        assert!(!format!("{cursor:?}").contains("after"));
    });
}

#[test]
fn removal_is_serialized_with_delivery_and_stops_the_next_page() {
    fixture("history-race", |path| {
        let owner = party(1, Kind::Human).0.human_id().unwrap();
        let home = Address::person(owner);
        let target = Address::person(party(5, Kind::Human).0.human_id().unwrap());
        let mut db = Spaces::open(path, "home").unwrap();
        let space = db.create_owned(owner).unwrap();
        let get = |who: &Address| db.membership(&space, who).unwrap().unwrap();
        let initial = get(&home);
        db.change(&initial, Join(&target, Member)).unwrap();
        let reader = db.membership(&space, &target).unwrap().unwrap();
        let author = db.membership(&space, &home).unwrap().unwrap();
        for _ in 0..33 {
            db.append_entry(&author, None, "event").unwrap();
        }
        let mut peer = Spaces::open(path, "home").unwrap();
        let mut cursor = None;
        db.history(&reader, View::Timeline, None, |rows, next| {
            assert_eq!(rows.len(), 32);
            cursor = next;
            let conflict = peer.change(&author, Remove(&target));
            assert!(matches!(
                conflict, Err(vis_store_sqlite::Error::Sqlite(e))
                    if e.sqlite_error_code() == Some(rusqlite::ErrorCode::DatabaseBusy)
            ));
        })
        .unwrap();
        peer.change(&author, Remove(&target)).unwrap();
        denied(&mut db, &reader, View::Timeline, Some(&cursor.unwrap()));
    });
}
