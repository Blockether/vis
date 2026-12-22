mod events;
mod models;
mod settings;
use super::*;
use crate::client_proof::{
    authority::Authority,
    session::{self, Members, Sessions},
};
use std::fs;
use vis_store::{NewSession, SessionStore};
use vis_store_sqlite::SqliteStore;

struct Pins(IdentityId, Vec<(IdentityId, String)>);
impl Members for Pins {
    fn owner(&self, gateway: IdentityId, human: IdentityId) -> Result<String, Invalid> {
        if gateway != self.0 {
            return Err(Invalid);
        }
        self.1
            .iter()
            .find(|(id, _)| *id == human)
            .map(|(_, pin)| pin.clone())
            .ok_or(Invalid)
    }
}

// The private host consumes membership pins, not roles or HTTP headers.
// Compare the role policy separately against the same expected visibility.
#[test]
fn discovery_matches_private_session_ownership() {
    use crate::policy_cases::cases;
    use vis_gateway_core::membership::{Action, Actor, allows};
    use vis_store_sqlite::ownership::session::browse::{Item, Page, Query, View};

    council::with_clients(|clients| {
        let store = SqliteStore::memory().unwrap();
        let gateway = clients.client(0).target.gateway;
        let names = ["alice", "bob"];
        let rows = [0, 1].map(|i| {
            let human = clients.client(i).target.human;
            (human, session::provision(&store, gateway, human).unwrap())
        });
        let pins = Pins(gateway, rows.to_vec());
        let ids = [0, 1].map(|i| {
            let c = clients.client(i);
            let sessions = Sessions {
                authority: c.authority,
                store: &store,
                members: &pins,
            };
            let input = NewSession {
                root: "/workspace".into(),
                title: Some(format!("sentinel {}", names[i])),
                ..Default::default()
            };
            sessions
                .create(c.credential, c.target, c.parties, &input)
                .unwrap()
        });
        for case in cases() {
            let id = format!("http.discovery.{}.{}", case.label, case.direction);
            let i = usize::from(case.caller == "bob");
            let peer = 1 - i;
            let members = case
                .role
                .map(|role| (case.caller, role))
                .into_iter()
                .collect();
            let actor = Actor::User {
                audience: "local",
                subject: case.caller,
            };
            for (owner, expected) in [(case.caller, case.active), (case.peer, false)] {
                assert_eq!(
                    allows(
                        "local",
                        &members,
                        actor,
                        Action::ReadPrivate {
                            gateway: "local",
                            owner
                        }
                    ),
                    expected,
                    "policy: {id} {owner}"
                );
            }
            let mut current = rows.to_vec();
            if case.role.is_none() {
                current.remove(i);
            }
            let live = Pins(gateway, current);
            let c = clients.client(i);
            let sessions = Sessions {
                authority: c.authority,
                store: &store,
                members: &live,
            };
            for (text, session, visible) in [
                ("", None, true),
                ("sentinel", None, true),
                (names[i], None, true),
                (names[peer], None, false),
                ("", Some(ids[i].as_str()), true),
                ("", Some(ids[peer].as_str()), false),
            ] {
                for offset in [0, 1] {
                    let query = Query {
                        view: View::Sessions,
                        project: None,
                        group: None,
                        session,
                        text,
                        limit: 1,
                        offset,
                    };
                    let page = sessions.browse(c.credential, c.target, c.parties, query);
                    if !case.active {
                        assert!(page.is_err(), "{id} {query:?}");
                        continue;
                    }
                    let items = if visible && offset == 0 {
                        vec![Item::Session {
                            id: ids[i].clone(),
                            title: Some(format!("sentinel {}", names[i])),
                        }]
                    } else {
                        vec![]
                    };
                    assert_eq!(
                        page.unwrap(),
                        Page {
                            total: u64::from(visible),
                            items
                        },
                        "{id} {query:?}"
                    );
                }
            }
            eprintln!("policy-case: {id}");
        }
    });
}

#[test]
fn private_session_owner_survives_reopen_and_cannot_be_substituted() {
    let (_, db_dir) = crate::host::runtime::scratch::create("vis-owned-").unwrap();
    let gateway = history(Kind::Gateway, 1, 2);
    let owner = Parties {
        gateway: &gateway,
        human: &history(Kind::Human, 3, 4),
        client: &history(Kind::Client, 5, 6),
    };
    let member = Parties {
        gateway: &gateway,
        human: &history(Kind::Human, 7, 8),
        client: &history(Kind::Client, 9, 10),
    };
    fs::write(db_dir.join("host-slot"), empty_seal()).unwrap();
    let mut db = ledger(&db_dir).unwrap();
    let mut registry = host(&gateway);
    let a = enroll(&mut db, &mut registry, &owner, 5);
    let b = target(&member, Surface::Native);
    assert!(restore_approval(&db, b, &member, &registry).is_err());
    let e = Enrollment::issue(b, [9; 32], &member, &registry).unwrap();
    let human = sign(&e, b.human, 7, Purpose::ClientEnrollment);
    let proof = sign(&e, b.client, 9, Purpose::ClientProof);
    e.finish(b, &member, &mut registry, &human, &proof).unwrap();
    provision(&mut db, registry.rows.last().unwrap()).unwrap();
    let auth = Authority::new(db, registry);
    let first = restart::login(&auth, &owner, 5, 0, None);
    let second = restart::login(&auth, &member, 9, 0, None);
    let path = db_dir.join("sessions");
    let store = SqliteStore::open(&path).unwrap();
    let mut pins = Pins(
        a.gateway,
        [a, b]
            .map(|t| {
                (
                    t.human,
                    session::provision(&store, t.gateway, t.human).unwrap(),
                )
            })
            .into(),
    );
    let input = NewSession {
        root: db_dir.to_str().unwrap().into(),
        title: Some("Private".into()),
        ..Default::default()
    };
    let legacy = store.session_create(&input).unwrap();
    let sessions = Sessions {
        authority: &auth,
        store: &store,
        members: &pins,
    };
    let sid = sessions.create(&first, a, &owner, &input).unwrap();
    let other = sessions.create(&second, b, &member, &input).unwrap();
    for forged in [
        NewSession {
            provider: Some("private-provider".into()),
            ..input.clone()
        },
        NewSession {
            model: Some("private-model".into()),
            ..input.clone()
        },
        NewSession {
            owner_id: Some(pins.1[0].1.clone()),
            ..input.clone()
        },
        NewSession {
            parent_session_id: Some(sid.clone()),
            ..input.clone()
        },
        NewSession {
            id: Some("11111111-2222-4333-8444-555555555555".into()),
            ..input.clone()
        },
    ] {
        assert!(sessions.create(&second, b, &member, &forged).is_err());
    }
    assert!(sessions.create(&second, a, &owner, &input).is_err());
    drop(store);
    let store = SqliteStore::open(&path).unwrap();
    let sessions = Sessions {
        authority: &auth,
        store: &store,
        members: &pins,
    };
    for (t, p, c, own, foreign) in [
        (a, &owner, &first, &sid, &other),
        (b, &member, &second, &other, &sid),
    ] {
        let saved = sessions.resume(c, t, p, own).unwrap();
        assert_eq!(
            saved.owner_id.as_deref(),
            Some(pins.owner(t.gateway, t.human).unwrap().as_str())
        );
        for id in [foreign, &legacy] {
            assert!(sessions.resume(c, t, p, id).is_err());
        }
    }
    use vis_store_sqlite::ownership::session::browse::{Query, View};
    let query = Query {
        view: View::Sessions,
        project: None,
        group: None,
        session: None,
        text: "Private",
        limit: 1,
        offset: 0,
    };
    assert_eq!(sessions.browse(&first, a, &owner, query).unwrap().total, 1);
    assert_eq!(
        sessions
            .browse(
                &second,
                b,
                &member,
                Query {
                    session: Some(&sid),
                    ..query
                }
            )
            .unwrap()
            .total,
        0
    );
    assert!(sessions.browse(&second, a, &owner, query).is_err());
    assert!(sessions.resume(&second, a, &owner, &sid).is_err());
    pins.1[1].1 = pins.1[0].1.clone();
    let sessions = Sessions {
        authority: &auth,
        store: &store,
        members: &pins,
    };
    assert!(sessions.resume(&second, b, &member, &sid).is_err());
    assert!(sessions.create(&second, b, &member, &input).is_err());
    assert!(sessions.browse(&second, b, &member, query).is_err());
    pins.1.clear();
    let sessions = Sessions {
        authority: &auth,
        store: &store,
        members: &pins,
    };
    assert!(sessions.resume(&first, a, &owner, &sid).is_err());
    assert!(sessions.browse(&first, a, &owner, query).is_err());
    drop(store);
    drop(auth);
    fs::remove_dir_all(db_dir).unwrap();
}
