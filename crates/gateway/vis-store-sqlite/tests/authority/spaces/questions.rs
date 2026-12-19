use super::*;
use vis_store_sqlite::spaces::membership::{
    Membership,
    history::View,
    questions::{
        Kind::{Answer, Question},
        QuestionId,
    },
};

fn hidden(db: &mut Spaces, reader: &Membership, id: QuestionId) {
    assert!(
        db.deliver_question(reader, id, |_, _, _| panic!("unexpected disclosure"))
            .is_err()
    );
}

#[test]
fn exact_host_and_recipient_only_with_no_history_in_either_direction() {
    fixture("directed", |path| {
        let owner = party(1, Kind::Human).0.human_id().unwrap();
        let home = Address::person(owner);
        let session = |n| {
            let gateway = party(n, Kind::Gateway).0;
            Address::verified(
                Participant::Session(gateway.session("same").unwrap()),
                &gateway,
            )
            .unwrap()
        };
        let target = session(5);
        let other = session(9);
        let open = || Spaces::open(path, "local").unwrap();
        let mut db = open();
        let space = db.create_owned(owner).unwrap();
        let get = |db: &Spaces, who: &Address| db.membership(&space, who).unwrap().unwrap();
        let sender = get(&db, &home);
        db.append_entry(&sender, None, "unrelated private context")
            .unwrap();
        db.change(&sender, Join(&target, Member)).unwrap();
        let recipient = get(&db, &target);
        db.change(&get(&db, &home), Join(&other, Member)).unwrap();
        let bystander = get(&db, &other);
        let second = db.create_owned(owner).unwrap();
        let foreign = db.membership(&second, &home).unwrap().unwrap();
        assert!(db.ask(&sender, &sender, "self").is_err());
        assert!(db.ask(&foreign, &recipient, "wrong space").is_err());
        assert!(db.ask(&sender, &recipient, "  ").is_err());
        let id = db.ask(&sender, &recipient, "direct question").unwrap();
        drop(db);
        let mut db = open();
        let mut alien = Spaces::open(path, "alien").unwrap();
        assert!(alien.ask(&sender, &recipient, "wrong gateway").is_err());
        hidden(&mut alien, &recipient, id);
        assert!(alien.answer(&recipient, id, "spoof").is_err());
        assert_eq!(db.inbox(&recipient, Question, None).unwrap(), [id]);
        for wrong in [&sender, &bystander, &foreign] {
            assert!(db.inbox(wrong, Question, None).unwrap().is_empty());
            hidden(&mut db, wrong, id);
            assert!(db.answer(wrong, id, "spoof").is_err());
        }
        db.deliver_question(&recipient, id, |kind, from, text| {
            assert_eq!((kind, from, text), (Question, &home, "direct question"));
        })
        .unwrap();
        assert!(db.answer(&recipient, id, "  ").is_err());
        db.answer(&recipient, id, "direct answer").unwrap();
        assert!(open().answer(&recipient, id, "replace").is_err());
        drop(db);
        let mut db = open();
        assert!(db.inbox(&recipient, Question, None).unwrap().is_empty());
        assert_eq!(db.inbox(&sender, Answer, None).unwrap(), [id]);
        for wrong in [&recipient, &bystander, &foreign] {
            hidden(&mut db, wrong, id);
            assert!(db.inbox(wrong, Answer, None).unwrap().is_empty());
        }
        db.deliver_question(&sender, id, |kind, from, text| {
            assert_eq!((kind, from, text), (Answer, &target, "direct answer"));
        })
        .unwrap();
        for reader in [&sender, &recipient, &bystander] {
            db.history(reader, View::Search("direct"), None, |rows, _| {
                assert!(rows.is_empty())
            })
            .unwrap();
        }
    });
}

#[test]
fn queued_questions_and_answers_die_on_either_membership_change() {
    fixture("routing-stale", |path| {
        let owner = party(1, Kind::Human).0.human_id().unwrap();
        let home = Address::person(owner);
        let user = Address::person(party(5, Kind::Human).0.human_id().unwrap());
        let mut db = Spaces::open(path, "home").unwrap();
        let mut peer = Spaces::open(path, "home").unwrap();
        let space = db.create_owned(owner).unwrap();
        let get = |store: &Spaces, who: &Address| store.membership(&space, who).unwrap().unwrap();
        db.change(&get(&peer, &home), Join(&user, Member)).unwrap();
        for sender_removed in [false, true] {
            let old = get(&peer, &user);
            let leader = get(&peer, &home);
            let (a, b) = if sender_removed {
                (&old, &leader)
            } else {
                (&leader, &old)
            };
            let pending = db.ask(a, b, "waiting").unwrap();
            let answered = db.ask(a, b, "ready").unwrap();
            db.answer(b, answered, "queued answer").unwrap();
            assert_eq!(peer.inbox(b, Question, None).unwrap(), [pending]);
            assert_eq!(peer.inbox(a, Answer, None).unwrap(), [answered]);
            db.change(&leader, Remove(&user)).unwrap();
            hidden(&mut peer, b, pending);
            hidden(&mut peer, a, answered);
            assert!(peer.answer(b, pending, "late").is_err());
            assert!(peer.ask(a, b, "stale").is_err());
            let leader = get(&peer, &home);
            db.change(&leader, Join(&user, Member)).unwrap();
            let fresh = get(&peer, &user);
            for reader in [&fresh, &leader] {
                hidden(&mut peer, reader, pending);
                hidden(&mut peer, reader, answered);
                assert!(peer.answer(reader, pending, "replay").is_err());
            }
        }
    });
}
