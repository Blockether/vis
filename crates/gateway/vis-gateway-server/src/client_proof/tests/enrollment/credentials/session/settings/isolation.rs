use super::*;
use crate::client_proof::tests::{pair, verified_genesis};
use vis_crypto::genesis::{Kind, Participant};
use vis_store::{NewTurn, SettingScope, SettingStore, TurnStore};
use vis_store_sqlite::spaces::{
    Spaces,
    membership::{Address, Change::Join, Role::Member},
};

// Only the fixture host uses raw storage. Both clients use the same policy;
// it grants access to the project, so only verified ownership separates them.
#[test]
fn private_preferences_survive_moves_without_following_other_members() {
    council::with_clients(|clients| {
        let (_, home) = crate::host::runtime::scratch::create("vis-private-settings-").unwrap();
        let path = home.join("sessions");
        let store = SqliteStore::open(&path).unwrap();
        let input = NewSession {
            root: "/fixture".into(),
            ..Default::default()
        };
        let legacy = store.session_create(&input).unwrap();
        let seed = |id: &str| {
            store
                .session_set_model_pref(
                    id,
                    Some("fixture-provider"),
                    Some("fixture-model"),
                    Some("fixture-account"),
                )
                .unwrap();
            store
                .set_scoped_setting(
                    SettingScope::Session,
                    id,
                    "credential",
                    Some(&"fixture-only".into()),
                )
                .unwrap();
        };
        seed(&legacy);
        store
            .set_scoped_setting(SettingScope::Session, &legacy, "bash", Some(&false.into()))
            .unwrap();
        let gateway = clients.client(0).target.gateway;
        let rows = [0, 1].map(|i| {
            let human = clients.client(i).target.human;
            (human, session::provision(&store, gateway, human).unwrap())
        });
        let pins = Pins(gateway, rows.to_vec());
        let project = store
            .project_create(&NewProject {
                owner_id: Some(rows[0].1.clone()),
                name: "shared context".into(),
                ..Default::default()
            })
            .unwrap()
            .id;
        let [first, second] =
            ["first", "second"].map(|name| store.group_create(&project, name, None).unwrap().id);
        let [alice, bob] = [0, 1].map(|i| {
            let c = clients.client(i);
            let id = Sessions {
                authority: c.authority,
                store: &store,
                members: &pins,
            }
            .create(c.credential, c.target, c.parties, &input)
            .unwrap();
            assert!(
                store
                    .scoped_settings(SettingScope::Session, &id)
                    .unwrap()
                    .is_empty()
            );
            assert!(
                store
                    .session_get(&id)
                    .unwrap()
                    .unwrap()
                    .model_pref
                    .is_none()
            );
            id
        });
        seed(&alice);
        store.session_set_group(&alice, Some(&first)).unwrap();
        assert!(store.session_set_group(&bob, Some(&first)).is_err());
        // A shared grant does not make Bob an owner. Give his positive
        // control a distinct private project, not a second owner row.
        let other = store
            .project_create(&NewProject {
                owner_id: Some(rows[1].1.clone()),
                name: "other".into(),
                ..Default::default()
            })
            .unwrap();
        store.session_set_project(&bob, Some(&other.id)).unwrap();
        let host = Host::default();
        let call = |db: &SqliteStore, i, resource: Resource<'_>, request: Request<'_>| {
            let c = clients.client(i);
            Sessions {
                authority: c.authority,
                store: db,
                members: &pins,
            }
            .settings(c.credential, c.target, c.parties, &host, resource, request)
        };
        let off = vec![("bash".into(), Some(false.into()))];
        let reset = vec![("bash".into(), None)];
        let empty = Settings::new();
        let sid = Resource::Session(&alice);
        let read = |db: &SqliteStore| call(db, 0, sid, Request::Effective(&empty)).unwrap();
        call(
            &store,
            0,
            Resource::PrivateSpace(&first),
            Request::Edit(&off),
        )
        .unwrap();
        assert!(!read(&store).bash);
        // Match the identities enrolled by with_clients. Both humans and the
        // hosted session join one explicit Space, not the local group.
        let gateway_doc = verified_genesis(Kind::Gateway, pair(1), pair(2));
        assert_eq!(gateway_doc.id(), gateway);
        let people = [3, 7].map(|seed| {
            verified_genesis(Kind::Human, pair(seed), pair(seed + 1))
                .human_id()
                .unwrap()
        });
        assert_eq!(people.map(|p| p.id()), rows.each_ref().map(|r| r.0));
        let open = || Spaces::open(&home, "fixture").unwrap();
        let mut spaces = open();
        assert!(spaces.ids().unwrap().is_empty());
        let shared = spaces.create_owned(people[0]).unwrap();
        let hosted = Address::verified(
            Participant::Session(gateway_doc.session(&alice).unwrap()),
            &gateway_doc,
        )
        .unwrap();
        for member in [Address::person(people[1]), hosted] {
            let owner = spaces
                .membership(&shared, &Address::person(people[0]))
                .unwrap()
                .unwrap();
            spaces.change(&owner, Join(&member, Member)).unwrap();
        }
        drop(spaces);
        let check_shared = |db: &SqliteStore| {
            let spaces = open();
            assert_eq!(spaces.ids().unwrap(), std::slice::from_ref(&shared));
            assert_eq!(
                spaces.local_sessions("fixture", &gateway_doc).unwrap(),
                [(shared.clone(), alice.clone())]
            );
            for i in [0, 1] {
                for request in [
                    Request::Effective(&empty),
                    Request::Edit(&off),
                    Request::Edit(&reset),
                ] {
                    assert!(call(db, i, Resource::PrivateSpace(shared.as_str()), request).is_err());
                }
            }
            assert!(
                db.scoped_settings(SettingScope::Group, shared.as_str())
                    .unwrap()
                    .is_empty()
            );
            assert_eq!(
                db.scoped_settings(SettingScope::Group, &first).unwrap(),
                Settings::from([("bash".into(), false.into())])
            );
            assert!(
                db.scoped_settings(SettingScope::Group, &second)
                    .unwrap()
                    .is_empty()
            );
        };
        check_shared(&store);
        assert!(!read(&store).bash);
        store.session_set_group(&alice, Some(&second)).unwrap();
        assert!(read(&store).bash);
        call(&store, 0, sid, Request::Edit(&off)).unwrap();
        drop(store);
        let store = SqliteStore::open(&path).unwrap();
        assert!(!read(&store).bash);
        check_shared(&store);
        let own = Resource::Session(&bob);
        assert_eq!(
            call(&store, 1, own, Request::Effective(&empty)).unwrap(),
            ALL
        );
        assert!(!call(&store, 1, own, Request::Edit(&off)).unwrap().bash);
        assert!(call(&store, 1, own, Request::Edit(&reset)).unwrap().bash);
        assert!(!read(&store).bash);
        let turn = store
            .turn_create(&NewTurn {
                session_id: alice.clone(),
                user_request: Some("fixture".into()),
                ..Default::default()
            })
            .unwrap();
        let fork = store
            .session_fork_with_state(&alice, &turn, "/fork", &mut |_, _| Ok(()))
            .unwrap()
            .unwrap();
        for (i, id) in [
            (0, &legacy),
            (1, &legacy),
            (1, &alice),
            (0, &bob),
            (0, &fork),
            (1, &fork),
        ] {
            for request in [
                Request::Effective(&empty),
                Request::Edit(&off),
                Request::Edit(&reset),
            ] {
                assert!(call(&store, i, Resource::Session(id), request).is_err());
            }
        }
        assert!(
            store
                .scoped_settings(SettingScope::Session, &bob)
                .unwrap()
                .is_empty()
        );
        assert!(!read(&store).bash);
        for key in ["provider", "account", "credential"] {
            for i in [0, 1] {
                let value = Settings::from([(key.into(), "substitute".into())]);
                assert!(call(&store, i, sid, Request::Effective(&value)).is_err());
                for change in [Some("substitute".into()), None] {
                    assert!(
                        call(&store, i, sid, Request::Edit(&vec![(key.into(), change)])).is_err()
                    );
                }
            }
        }
        assert!(call(&store, 0, sid, Request::Edit(&reset)).unwrap().bash);
        store.session_set_group(&alice, Some(&first)).unwrap();
        assert!(!read(&store).bash);
        for id in [&legacy, &alice, &fork] {
            let stored = store.scoped_settings(SettingScope::Session, id).unwrap();
            assert_eq!(stored["credential"], "fixture-only");
            assert_eq!(stored.get("bash"), (id != &alice).then_some(&false.into()));
            let pref = store.session_get(id).unwrap().unwrap().model_pref.unwrap();
            assert_eq!(pref.account.as_deref(), Some("fixture-account"));
        }
        assert!(host.overlay.borrow().is_empty());
        drop(store);
        fs::remove_dir_all(home).unwrap();
    });
}
