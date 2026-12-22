use super::*;
use std::fmt::Write;
use vis_store_sqlite::spaces::membership::history::View;

#[test]
fn replacing_links_is_atomic_and_only_new_links_start_without_history() {
    fixture("links", |path| {
        let owner = party(1, Kind::Human).0.human_id().unwrap();
        let home = Address::person(owner);
        let reader = Address::person(party(5, Kind::Human).0.human_id().unwrap());
        let host = party(9, Kind::Gateway).0;
        let other = party(13, Kind::Gateway).0;
        let mut gateway = String::new();
        for byte in host.id().as_bytes() {
            write!(gateway, "{byte:02x}").unwrap();
        }
        let session = |g: &vis_crypto::genesis::Genesis, id: &str| {
            Address::verified(Participant::Session(g.session(id).unwrap()), g).unwrap()
        };
        let [a, b, c] = ["a", "b", "c"].map(|id| session(&host, id));
        let foreign = session(&other, "a");
        let mut db = Spaces::open(path, &gateway).unwrap();
        let space = db.create_owned(owner).unwrap();
        let get = |db: &Spaces, who| db.membership(&space, who).unwrap().unwrap();
        db.change(&get(&db, &home), Join(&reader, Member)).unwrap();
        let first = get(&db, &home);
        let recipient = get(&db, &reader);
        let links = [a.clone(), b.clone()];
        let pins = db
            .replace_linked_sessions(&first, &recipient, &[], &links, || true)
            .unwrap();
        let before = [(a.clone(), pins[0]), (b.clone(), pins[1])];
        let admin = get(&db, &home);
        let member = get(&db, &reader);
        let next = [c.clone(), b.clone()];
        db.append_entry(&admin, None, "before update").unwrap();
        assert!(
            db.replace_linked_sessions(&first, &member, &before, &next, || true)
                .is_err()
        );
        assert!(
            db.replace_linked_sessions(&admin, &recipient, &before, &next, || true)
                .is_err()
        );
        assert!(
            db.replace_linked_sessions(&member, &admin, &before, &next, || true)
                .is_err()
        );
        assert!(
            db.replace_linked_sessions(&admin, &get(&db, &a), &before, &next, || true)
                .is_err()
        );
        let other_space = db.create_owned(owner).unwrap();
        let other_owner = db.membership(&other_space, &home).unwrap().unwrap();
        assert!(
            db.replace_linked_sessions(&other_owner, &member, &before, &next, || true)
                .is_err()
        );
        let too_many: Vec<_> = (0..101)
            .map(|i| session(&host, &format!("choice-{i}")))
            .collect();
        for invalid in [
            vec![foreign],
            vec![reader.clone()],
            vec![c.clone(), c.clone()],
            vec![b.clone(), b.clone()],
            too_many,
        ] {
            assert!(
                db.replace_linked_sessions(&admin, &member, &before, &invalid, || true)
                    .is_err()
            );
        }
        for invalid in [
            vec![(a.clone(), pins[1])],
            vec![before[0].clone(); 2],
            vec![before[0].clone(); 101],
        ] {
            assert!(
                db.replace_linked_sessions(&admin, &member, &invalid, &[], || true)
                    .is_err()
            );
        }
        assert!(
            db.replace_linked_sessions(&admin, &member, &[], &links, || true)
                .is_err()
        );
        assert!(
            db.replace_linked_sessions(&admin, &member, &before, &next, || false)
                .is_err()
        );
        assert_eq!(get(&db, &home), admin);
        assert!(db.membership(&space, &c).unwrap().is_none());
        assert_eq!(
            db.replace_linked_sessions(&admin, &member, &before, &[b.clone(), a.clone()], || true)
                .unwrap(),
            [pins[1], pins[0]]
        );
        let updated = db
            .replace_linked_sessions(&admin, &member, &before, &next, || true)
            .unwrap();
        assert!(db.membership(&space, &a).unwrap().is_none());
        assert_eq!(
            updated,
            [get(&db, &c).generation().cast_unsigned(), pins[1]]
        );
        for (who, count) in [(&b, 1), (&c, 0)] {
            db.history(&get(&db, who), View::Timeline, None, |entries, _| {
                assert_eq!(entries.len(), count)
            })
            .unwrap();
        }
        let selected = [(c.clone(), updated[0]), (b.clone(), updated[1])];
        assert!(
            db.replace_linked_sessions(
                &get(&db, &home),
                &get(&db, &reader),
                &selected,
                &[],
                || true
            )
            .unwrap()
            .is_empty()
        );
        assert_eq!(get(&db, &reader).generation(), member.generation());
        assert!(db.local_sessions(&gateway, &host).unwrap().is_empty());
        let rejoined = db
            .replace_linked_sessions(
                &get(&db, &home),
                &get(&db, &reader),
                &[],
                std::slice::from_ref(&b),
                || true,
            )
            .unwrap();
        assert_ne!(rejoined[0], pins[1]);
        db.history(&get(&db, &b), View::Timeline, None, |entries, _| {
            assert!(entries.is_empty())
        })
        .unwrap();
    });
}
