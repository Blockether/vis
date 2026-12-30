use super::super::{
    host::{Caller, Policy, policy::Review},
    message::Session,
};
use super::*;
use crate::store::backend::council::{Assigned, Ownership, Roster, identity as key};
use crate::store::backend::project::{Projects, Right};
use std::sync::atomic::Ordering;
use vis_crypto::{
    Algorithm, IdentityId, Material, SecretSeed,
    genesis::{Genesis, Kind, Participant, body},
    jws::{Context, Purpose, SigningPair},
};
use vis_store::NewCouncilEntry;
use vis_store_sqlite::{
    SqliteStore,
    spaces::{
        Spaces,
        membership::{Address, Change, Role},
    },
};

use crate::{
    client_proof::session::{self, Members},
    identity_files::bootstrap::SessionPins,
};

fn create(
    pins: &SessionPins<impl Fn(IdentityId) -> bool>,
    store: &SqliteStore,
    gateway: IdentityId,
    human: IdentityId,
) -> String {
    pins.provision(store, human).unwrap();
    let binding = vis_store_sqlite::ownership::session::Binding {
        row: pins.owner(gateway, human).unwrap(),
        subject: session::label(gateway, human),
    };
    binding
        .create(
            store,
            &vis_store::NewSession {
                root: "/private".into(),
                ..Default::default()
            },
        )
        .unwrap()
}

fn pair(seed: u8) -> SigningPair {
    SigningPair {
        ml: SecretSeed::import(Algorithm::MlDsa65, Material::Seed, vec![seed; 32]).unwrap(),
        ed: SecretSeed::import(Algorithm::Ed25519, Material::Seed, vec![!seed; 32]).unwrap(),
    }
}

fn identity(kind: Kind, seed: u8) -> Genesis {
    let keys = pair(seed);
    let backup = pair(seed + 1);
    let doc = body(
        kind,
        &keys.public_keys().unwrap(),
        &backup.public_keys().unwrap(),
    )
    .unwrap();
    let signer = IdentityId::from_genesis(&doc).unwrap();
    let context = |purpose| Context {
        signer,
        epoch: 0,
        purpose,
    };
    Genesis::verify(
        kind,
        signer,
        &doc,
        &keys.sign(context(Purpose::Genesis), &doc).unwrap(),
        &backup
            .sign(context(Purpose::GenesisRecovery), &doc)
            .unwrap(),
    )
    .unwrap()
}

#[test]
fn project_permissions_are_independent_and_bound_to_the_current_actor() {
    use Right::*;
    crate::client_proof::tests::enrollment::credentials::council::with_clients(|clients| {
        let host = identity(Kind::Gateway, 1);
        let owner = identity(Kind::Human, 3).human_id().unwrap();
        let id = "12345678-1234-1234-1234-123456789abc";
        let mut projects = Projects::new(&key(host.id()));
        assert!(projects.replace(owner, "/private", &[]).is_err());
        let other_id = "12345678-1234-1234-1234-123456789abd";
        let client = clients.client(0);
        let pin = client
            .authority
            .interactive(client.credential, client.target, client.parties, |proof| {
                let all = [Read, Write, Execute, Manage, Share];
                assert!(projects.resolve(proof, id).is_err());
                for granted in all {
                    let pin = projects.replace(owner, id, &[(granted, u64::MAX)]).unwrap();
                    let pin = if granted == Manage {
                        assert!(projects.resolve(proof, id).is_err());
                        projects.accept(proof, id, &pin).unwrap()
                    } else {
                        pin
                    };
                    let row = projects.resolve(proof, id).unwrap();
                    for requested in all {
                        assert_eq!(row.deadline(&pin, requested).is_ok(), granted == requested);
                    }
                    assert!(
                        projects
                            .replace(owner, id, &[(granted, 1), (granted, u64::MAX)])
                            .is_err()
                    );
                    assert!(projects.resolve(proof, id).is_err());
                }
                let rights = [(Read, u64::MAX), (Share, u64::MAX - 1)];
                let pin = projects.replace(owner, id, &rights).unwrap();
                let upper = id.to_ascii_uppercase();
                assert!(projects.resolve(proof, &upper).is_err());
                assert!(projects.replace(owner, &upper, &rights).is_err());
                assert!(projects.resolve(proof, id).is_err());
                let renewed = projects.replace(owner, id, &rights).unwrap();
                assert!(
                    projects
                        .resolve(proof, id)
                        .unwrap()
                        .publication(&pin)
                        .is_err()
                );
                let pin = renewed;
                let other_pin = projects.replace(owner, other_id, &rights).unwrap();
                assert!(
                    projects
                        .resolve(proof, other_id)
                        .unwrap()
                        .publication(&pin)
                        .is_err()
                );
                let row = projects.resolve(proof, id).unwrap();
                assert!(row.publication(&other_pin).is_err());
                assert_eq!(row.publication(&pin).unwrap(), u64::MAX - 1);
                let mut foreign = Projects::new(&key(identity(Kind::Gateway, 15).id()));
                foreign.replace(owner, id, &rights).unwrap();
                assert!(foreign.resolve(proof, id).is_err());
                pin
            })
            .unwrap();
        let other = clients.client(1);
        other
            .authority
            .interactive(other.credential, other.target, other.parties, |proof| {
                assert!(projects.resolve(proof, id).is_err());
                let reader = identity(Kind::Human, 7).human_id().unwrap();
                let own = projects.replace(reader, id, &[(Read, u64::MAX)]).unwrap();
                let row = projects.resolve(proof, id).unwrap();
                assert!(row.deadline(&pin, Read).is_err());
                assert!(row.deadline(&own, Read).is_ok());
            })
            .unwrap();
    });
}

#[test]
fn managers_can_only_replace_their_own_bounded_grants() {
    use Right::*;
    crate::client_proof::tests::enrollment::credentials::council::enrolled([5, 9, 13], |clients| {
        archive(|dir, unused| {
            drop(unused);
            let gateway = key(identity(Kind::Gateway, 1).id());
            let mut db = Archive::open(dir, &gateway).unwrap();
            let manager = identity(Kind::Human, 3).human_id().unwrap();
            let reader = identity(Kind::Human, 7).human_id().unwrap();
            let peer = identity(Kind::Human, 11).human_id().unwrap();
            let id = "12345678-1234-1234-1234-123456789abc";
            let other = "12345678-1234-1234-1234-123456789abd";
            let until = u64::MAX - 1;
            let mandate = [(Manage, until), (Share, until), (Read, until)];
            let rights = [(Read, until), (Share, until)];
            // A live decision reads the recipient revision at request time.
            let revision = |db: &Archive, actor, target| {
                db.recipient_revision(clients.client(actor), target, id)
                    .unwrap_or(u64::MAX)
            };
            let change = |db: &mut Archive,
                          actor,
                          pin: &crate::store::backend::project::Pin,
                          target,
                          rights: &[(Right, u64)]| {
                let seen = revision(db, actor, target);
                db.manage_project(clients.client(actor), target, id, pin, seen, rights)
            };
            // A queued decision keeps the revision it saw when it was prepared.
            let queued = |db: &mut Archive,
                          actor,
                          pin: &crate::store::backend::project::Pin,
                          seen: u64,
                          target,
                          rights: &[(Right, u64)]| {
                db.manage_project(clients.client(actor), target, id, pin, seen, rights)
            };
            let can_publish = |db: &Archive, pin: &crate::store::backend::project::Pin| {
                let c = clients.client(1);
                c.authority
                    .interactive(c.credential, c.target, c.parties, |proof| {
                        db.projects
                            .resolve(proof, id)
                            .and_then(|row| row.publication(pin))
                            .is_ok()
                    })
                    .unwrap()
            };
            let other_pin = db.replace_project(manager, other, &mandate).unwrap();
            assert!(change(&mut db, 0, &other_pin, reader, &rights).is_err());
            for missing in 0..3 {
                let mut limited = mandate;
                limited[missing].1 = 0;
                let offer = db.replace_project(manager, id, &limited).unwrap();
                let accepted = db.accept_project(clients.client(0), id, &offer);
                assert_eq!(accepted.is_ok(), missing != 0);
                let limited_pin = accepted.unwrap_or(offer);
                assert!(change(&mut db, 0, &limited_pin, reader, &rights).is_err());
                // Each of Manage, Share and the requested right bounds Read.
                limited[missing].1 = until - 1;
                let offer = db.replace_project(manager, id, &limited).unwrap();
                let accepted = db.accept_project(clients.client(0), id, &offer).unwrap();
                assert!(change(&mut db, 0, &accepted, reader, &[(Read, until)]).is_err());
                change(&mut db, 0, &accepted, reader, &[(Read, until - 1)]).unwrap();
            }
            let pending = db.replace_project(manager, id, &mandate).unwrap();
            assert!(change(&mut db, 0, &pending, reader, &rights).is_err());
            assert!(db.accept_project(clients.client(1), id, &pending).is_err());
            assert!(
                db.accept_project(clients.client(0), other, &pending)
                    .is_err()
            );
            db.replace_project(manager, id, &[]).unwrap();
            let next = db.replace_project(manager, id, &mandate).unwrap();
            assert!(db.accept_project(clients.client(0), id, &pending).is_err());
            assert!(change(&mut db, 0, &next, reader, &rights).is_err());
            let accepted = db.accept_project(clients.client(0), id, &next).unwrap();
            assert!(db.accept_project(clients.client(0), id, &next).is_err());
            let peer_pin = db.replace_project(peer, id, &mandate).unwrap();
            let peer_pin = db.accept_project(clients.client(2), id, &peer_pin).unwrap();
            assert!(change(&mut db, 0, &accepted, manager, &[]).is_err());
            assert!(change(&mut db, 0, &accepted, peer, &rights).is_err());
            let queued_grant = accepted.clone();
            let grant_seen = revision(&db, 0, reader);
            let first = change(&mut db, 0, &accepted, reader, &rights).unwrap();
            let queued_withdrawal = accepted.clone();
            let withdrawal_seen = revision(&db, 0, reader);
            for right in [Write, Execute, Manage] {
                assert!(change(&mut db, 0, &accepted, reader, &[(right, until)]).is_err());
            }
            assert!(change(&mut db, 0, &accepted, reader, &[(Read, u64::MAX)]).is_err());
            assert!(change(&mut db, 0, &accepted, reader, &[(Read, 0)]).is_err());
            assert!(change(&mut db, 0, &accepted, reader, &[rights[0]; 2]).is_err());
            assert!(change(&mut db, 2, &peer_pin, reader, &[]).is_err());
            assert!(change(&mut db, 1, &first, peer, &rights).is_err());
            assert!(can_publish(&db, &first));
            change(&mut db, 0, &accepted, reader, &[]).unwrap();
            assert!(!can_publish(&db, &first));
            assert!(queued(&mut db, 0, &queued_grant, grant_seen, reader, &rights).is_err());
            let second = change(&mut db, 0, &accepted, reader, &rights).unwrap();
            assert!(queued(&mut db, 0, &queued_withdrawal, withdrawal_seen, reader, &[]).is_err());
            assert!(!can_publish(&db, &first));
            assert!(can_publish(&db, &second));
            let before_cascade = db
                .recipient_revision(clients.client(2), reader, id)
                .unwrap();
            db.replace_project(manager, &id.to_ascii_uppercase(), &[])
                .unwrap();
            assert!(!can_publish(&db, &second));
            assert!(queued(&mut db, 2, &peer_pin, before_cascade, reader, &rights).is_err());
            let offer = db.replace_project(manager, id, &mandate).unwrap();
            let accepted = db.accept_project(clients.client(0), id, &offer).unwrap();
            assert!(!can_publish(&db, &second));
            let peer_seen = db
                .recipient_revision(clients.client(2), reader, id)
                .unwrap();
            let delegated = change(&mut db, 0, &accepted, reader, &rights).unwrap();
            // Queue a grant before a host withdrawal, then verify it cannot restore access.
            let host_seen = db
                .recipient_revision(clients.client(0), reader, id)
                .unwrap();
            db.replace_project(reader, id, &[]).unwrap();
            assert!(!can_publish(&db, &delegated));
            assert!(queued(&mut db, 0, &accepted, host_seen, reader, &rights).is_err());

            assert!(queued(&mut db, 2, &peer_pin, peer_seen, reader, &rights).is_err());
            let restored = change(&mut db, 2, &peer_pin, reader, &rights).unwrap();
            assert!(can_publish(&db, &restored));
            let other_offer = db.replace_project(manager, other, &mandate).unwrap();
            clients.logout(0);
            assert!(
                db.accept_project(clients.client(0), other, &other_offer)
                    .is_err()
            );
            assert!(change(&mut db, 0, &accepted, reader, &rights).is_err());
        });
    });
}

#[tokio::test]
async fn direct_project_grants_do_not_share_same_root_histories() {
    use crate::client_proof::tests::enrollment::credentials::council::with_clients;
    use crate::store::{
        backend::Backend,
        project_admin::{Action, ProjectAdmin},
    };
    use Right::*;
    use std::os::unix::fs::DirBuilderExt;
    use vis_store::{NewTurn, TurnStore};
    use vis_store_sqlite::ownership::session::browse::{Item, Query, View};

    let (_, dir) = crate::host::runtime::scratch::create("vis-project-").unwrap();
    std::fs::DirBuilder::new()
        .mode(0o700)
        .create(dir.join("council"))
        .unwrap();
    let gateway = identity(Kind::Gateway, 1).id();
    let people = [3, 7].map(|seed| identity(Kind::Human, seed).human_id().unwrap());
    let id = "12345678-1234-1234-1234-123456789abc";
    let other = "12345678-1234-1234-1234-123456789abd";
    let (store, mut admin, worker) =
        ProjectAdmin::fixture(Backend::SqliteMemory, dir.clone(), gateway)
            .await
            .unwrap();
    assert!(
        admin
            .grant(people[0], id, vec![(Manage, u64::MAX)])
            .await
            .is_err()
    );
    let home = dir.clone();
    let root = home.join("shared");
    std::fs::create_dir(&root).unwrap();
    let open = || std::fs::File::open(&root).unwrap();
    assert!(admin.bind_root(&id.to_uppercase(), open()).await.is_err());
    let regular = std::fs::File::create(home.join("regular")).unwrap();
    assert!(admin.bind_root(id, regular).await.is_err());
    let base = dir.join("personal");
    std::fs::DirBuilder::new()
        .mode(0o700)
        .create(&base)
        .unwrap();
    assert!(admin.bind_root(id, open()).await.is_err());
    admin
        .protect_personal(std::fs::File::open(base).unwrap())
        .await
        .unwrap();
    admin.bind_root(id, open()).await.unwrap();
    assert!(
        admin
            .bind_root(id, std::fs::File::open(&home).unwrap())
            .await
            .is_err()
    );
    let unbound = admin
        .grant(people[0], other, vec![(Read, u64::MAX)])
        .await
        .unwrap();
    assert!(admin.bind_root(other, open()).await.is_err());
    let old = admin
        .grant(people[0], id, vec![(Read, u64::MAX)])
        .await
        .unwrap();
    let read = admin
        .grant(people[0], id, vec![(Read, u64::MAX)])
        .await
        .unwrap();
    let write = admin
        .grant(people[1], id, vec![(Write, u64::MAX), (Read, 1)])
        .await
        .unwrap();
    let queued = write.clone();
    let (pending, pending_names, pending_download) = store
        .call(move |mut requests| {
            let mut pending = None;
            with_clients(|clients| {
                let db = SqliteStore::memory().unwrap();
                let members =
                    SessionPins::open(&home, gateway, |id| people.iter().any(|p| p.id() == id))
                        .unwrap();
                // Both owners work in the same root. Neither session is shared.
                let ids = [0, 1].map(|i| {
                    let c = clients.client(i);
                    members.provision(&db, c.target.human).unwrap();
                    session::Sessions {
                        authority: c.authority,
                        store: &db,
                        members: &members,
                    }
                    .create(
                        c.credential,
                        c.target,
                        c.parties,
                        &vis_store::NewSession {
                            root: root.to_str().unwrap().into(),
                            ..Default::default()
                        },
                    )
                    .unwrap()
                });
                let text = ["private alpha", "private beta"];
                let turns = [0, 1].map(|i| {
                    db.turn_create(&NewTurn {
                        session_id: ids[i].clone(),
                        user_request: Some(text[i].into()),
                        ..Default::default()
                    })
                    .unwrap()
                });
                // The host chooses the file. No request supplies a host path.
                let file = root.join("note");
                requests
                    .perform(&clients.client(1), id, &write, Action::Write, || {
                        std::fs::write(&file, b"shared")?;
                        Ok(())
                    })
                    .unwrap();
                requests
                    .perform(&clients.client(0), id, &read, Action::Read, || {
                        assert_eq!(std::fs::read(&file)?, b"shared");
                        Ok(())
                    })
                    .unwrap();
                for (actor, project, pin, path) in [
                    (0, other, &read, "note"),
                    (0, other, &unbound, "note"),
                    (1, id, &read, "note"),
                    (1, id, &write, "note"),
                    (0, id, &old, "note"),
                    (0, id, &read, "../note"),
                    (0, id, &read, "/note"),
                    (0, id, &read, "a//note"),
                    (0, id, &read, r"a\note"),
                ] {
                    assert!(matches!(
                        requests.file_size(clients.client(actor), project, pin, path),
                        Err(vis_store::Error::Closed)
                    ));
                }
                let nested = root.join("nested");
                std::fs::create_dir(&nested).unwrap();
                std::fs::write(nested.join("note"), b"ok").unwrap();
                std::os::unix::fs::symlink(&nested, root.join("alias")).unwrap();
                std::os::unix::fs::symlink(&file, root.join("link")).unwrap();
                std::fs::hard_link(&file, root.join("copy")).unwrap();
                for path in ["missing", "nested", "alias/note", "link", "copy", "note"] {
                    assert!(matches!(
                        requests.file_size(clients.client(0), id, &read, path),
                        Err(vis_store::Error::Closed)
                    ));
                }
                let list = |requests: &mut crate::store::project_admin::Requests<'_>,
                            query: &str| {
                    let mut names = None;
                    requests
                        .file_names(clients.client(0), id, &read, query)
                        .unwrap()
                        .publish(requests, clients.client(0), |rows, _| names = Some(rows))
                        .unwrap();
                    names.unwrap()
                };
                assert!(list(&mut requests, "").is_empty());
                std::fs::remove_file(root.join("copy")).unwrap();
                std::fs::write(root.join("alpha.txt"), b"ok").unwrap();
                assert_eq!(list(&mut requests, ""), ["alpha.txt", "note"]);
                assert_eq!(list(&mut requests, "pha"), ["alpha.txt"]);
                assert!(list(&mut requests, "missing").is_empty());
                let suggest = |requests: &mut crate::store::project_admin::Requests<'_>,
                               query: &str| {
                    let mut names = None;
                    requests
                        .file_suggestions(clients.client(0), id, &read, query)
                        .unwrap()
                        .publish(requests, clients.client(0), |rows, _| names = Some(rows))
                        .unwrap();
                    names.unwrap()
                };
                std::fs::create_dir(root.join(".hidden")).unwrap();
                std::fs::write(root.join(".hidden/note"), b"").unwrap();
                std::fs::write(nested.join(".note"), b"").unwrap();
                let extra = root.join(".hidden/extra");
                std::fs::hard_link(&file, &extra).unwrap();
                assert_eq!(suggest(&mut requests, "NtE"), ["nested/note"]);
                assert_eq!(suggest(&mut requests, "pha"), ["alpha.txt"]);
                std::fs::remove_file(&extra).unwrap();
                let excluded = root.join(
                    r"skip
ame",
                );
                std::fs::write(&excluded, b"").unwrap();
                std::fs::hard_link(&excluded, &extra).unwrap();
                assert_eq!(suggest(&mut requests, "NtE"), ["note", "nested/note"]);
                assert_eq!(suggest(&mut requests, "d/nt"), ["nested/note"]);
                assert_eq!(
                    suggest(&mut requests, ""),
                    ["alpha.txt", "nested/note", "note"]
                );
                // Search, preview and download hide dot names too.
                assert_eq!(list(&mut requests, "note"), ["nested/note", "note"]);
                // Another spelling is refused, also on a volume that ignores case.
                for path in [".hidden/note", "nested/.note", "NOTE", "Nested/note"] {
                    assert!(matches!(
                        requests.file_size(clients.client(0), id, &read, path),
                        Err(vis_store::Error::Closed)
                    ));
                }
                // A folder that changes its spelling after the open stops the reply.
                let size = requests
                    .file_size(clients.client(0), id, &read, "nested/note")
                    .unwrap();
                let preview = requests
                    .file_size(clients.client(0), id, &read, "nested/note")
                    .unwrap()
                    .preview(&mut requests, clients.client(0))
                    .unwrap();
                let renamed = root.join("Nested");
                std::fs::rename(&nested, &renamed).unwrap();
                assert!(
                    size.publish(&mut requests, clients.client(0), |_| panic!(
                        "renamed folder"
                    ))
                    .is_err()
                );
                assert!(
                    preview
                        .publish(&mut requests, clients.client(0), |_| panic!(
                            "renamed folder"
                        ))
                        .is_err()
                );
                std::fs::rename(&renamed, &nested).unwrap();
                std::fs::remove_dir_all(root.join(".hidden")).unwrap();
                std::fs::remove_file(nested.join(".note")).unwrap();
                for n in 0..32 {
                    std::fs::write(root.join(format!("row-{n}")), b"").unwrap();
                }
                let page = |requests: &mut crate::store::project_admin::Requests<'_>,
                            query: &str| {
                    let mut page = None;
                    requests
                        .file_names(clients.client(0), id, &read, query)
                        .unwrap()
                        .publish(requests, clients.client(0), |rows, more| {
                            page = Some((rows, more))
                        })
                        .unwrap();
                    page.unwrap()
                };
                let (rows, more) = page(&mut requests, "row-");
                assert_eq!((rows.len(), more), (32, false));
                let mut racing = requests
                    .file_suggestions(clients.client(0), id, &read, "row-")
                    .unwrap();
                let late = nested.join("row-late");
                racing.after_rescan = Some(Box::new(move || std::fs::write(late, b"").unwrap()));
                assert!(
                    racing
                        .publish(&mut requests, clients.client(0), |_, _| panic!(
                            "late entry"
                        ))
                        .is_err()
                );
                std::fs::remove_file(nested.join("row-late")).unwrap();
                let full = requests
                    .file_suggestions(clients.client(0), id, &read, "row-")
                    .unwrap();
                std::fs::write(root.join("row-extra"), b"").unwrap();
                assert!(
                    full.publish(&mut requests, clients.client(0), |_, _| panic!(
                        "stale root"
                    ))
                    .is_err()
                );
                // One more match: the first 32 by name, and a sign that others exist.
                let mut all: Vec<_> = (0..32).map(|n| format!("row-{n}")).collect();
                all.push("row-extra".into());
                all.sort();
                assert_eq!(page(&mut requests, "row-"), (all[..32].to_vec(), true));
                // The match past the page gets the same last check as the page.
                let mut racing = requests
                    .file_names(clients.client(0), id, &read, "row-")
                    .unwrap();
                let past = root.join(&all[32]);
                racing.after_rescan = Some(Box::new(move || std::fs::write(past, b"new").unwrap()));
                assert!(
                    racing
                        .publish(&mut requests, clients.client(0), |_, _| panic!(
                            "stale count"
                        ))
                        .is_err()
                );
                let mut suggested = None;
                requests
                    .file_suggestions(clients.client(0), id, &read, "row-")
                    .unwrap()
                    .publish(&mut requests, clients.client(0), |rows, more| {
                        suggested = Some((rows.len(), more))
                    })
                    .unwrap();
                assert_eq!(suggested, Some((32, true)));
                std::fs::remove_file(root.join("row-extra")).unwrap();
                for n in 0..32 {
                    std::fs::remove_file(root.join(format!("row-{n}"))).unwrap();
                }
                for (actor, project, pin) in [(0, other, &unbound), (1, id, &write), (0, id, &old)]
                {
                    assert!(matches!(
                        requests.file_suggestions(clients.client(actor), project, pin, ""),
                        Err(vis_store::Error::Closed)
                    ));
                    assert!(matches!(
                        requests.file_names(clients.client(actor), project, pin, ""),
                        Err(vis_store::Error::Closed)
                    ));
                }
                let names = requests
                    .file_names(clients.client(0), id, &read, "")
                    .unwrap();
                std::fs::remove_file(root.join("alpha.txt")).unwrap();
                assert!(
                    names
                        .publish(&mut requests, clients.client(0), |_, _| panic!())
                        .is_err()
                );
                let names = requests
                    .file_names(clients.client(0), id, &read, "")
                    .unwrap();
                assert!(
                    names
                        .publish(&mut requests, clients.client(1), |_, _| panic!())
                        .is_err()
                );
                assert_eq!(list(&mut requests, "note"), ["nested/note", "note"]);
                assert_eq!(list(&mut requests, "ed/no"), ["nested/note"]);
                let deep = nested.join("d/d/d/d/d/d/d");
                std::fs::create_dir_all(&deep).unwrap();
                std::fs::write(deep.join("note"), b"ok").unwrap();
                assert_eq!(list(&mut requests, "note").len(), 3);
                std::fs::create_dir(deep.join("overflow")).unwrap();
                assert!(matches!(
                    requests.file_names(clients.client(0), id, &read, "note"),
                    Err(vis_store::Error::Closed)
                ));
                std::fs::remove_dir_all(nested.join("d")).unwrap();
                for dir in ["left", "right"] {
                    let folder = nested.join(dir);
                    std::fs::create_dir(&folder).unwrap();
                    for i in 0..512 {
                        std::fs::write(folder.join(i.to_string()), b"").unwrap();
                    }
                }
                assert!(matches!(
                    requests.file_names(clients.client(0), id, &read, "note"),
                    Err(vis_store::Error::Closed)
                ));
                for dir in ["left", "right"] {
                    std::fs::remove_dir_all(nested.join(dir)).unwrap();
                }
                let empty_names = requests
                    .file_names(clients.client(0), id, &read, "not-found")
                    .unwrap();
                let suggestions = requests
                    .file_suggestions(clients.client(0), id, &read, "d/nt")
                    .unwrap();
                let nested_names = requests
                    .file_names(clients.client(0), id, &read, "note")
                    .unwrap();
                let preview = requests
                    .file_size(clients.client(0), id, &read, "nested/note")
                    .unwrap()
                    .preview(&mut requests, clients.client(0))
                    .unwrap();
                preview
                    .publish(&mut requests, clients.client(0), |text| {
                        assert_eq!(text, "ok")
                    })
                    .unwrap();
                let nested_download = requests
                    .file_size(clients.client(0), id, &read, "nested/note")
                    .unwrap()
                    .download(&mut requests, clients.client(0))
                    .unwrap();
                let nested_size = requests
                    .file_size(clients.client(0), id, &read, "nested/note")
                    .unwrap();
                std::fs::rename(&nested, root.join("original")).unwrap();
                std::os::unix::fs::symlink(root.join("original"), &nested).unwrap();
                assert!(
                    empty_names
                        .publish(&mut requests, clients.client(0), |_, _| panic!(
                            "moved directory"
                        ))
                        .is_err()
                );
                assert!(
                    suggestions
                        .publish(&mut requests, clients.client(0), |_, _| panic!())
                        .is_err()
                );
                assert!(
                    nested_names
                        .publish(&mut requests, clients.client(0), |_, _| panic!())
                        .is_err()
                );
                assert!(
                    nested_download
                        .publish(&mut requests, clients.client(0), |_| panic!())
                        .is_err()
                );
                assert!(
                    nested_size
                        .publish(&mut requests, clients.client(0), |_| panic!())
                        .is_err()
                );
                for actor in [0, 1] {
                    let size = requests
                        .file_size(clients.client(0), id, &read, "note")
                        .unwrap();
                    let mut published = None;
                    let result = size.publish(&mut requests, clients.client(actor), |n| {
                        published = Some(n)
                    });
                    assert_eq!(result.is_ok(), actor == 0);
                    assert_eq!(published, (actor == 0).then_some(6));
                }
                let stale = requests
                    .file_size(clients.client(0), id, &read, "note")
                    .unwrap();
                let select = |requests: &mut crate::store::project_admin::Requests<'_>| {
                    requests
                        .file_size(clients.client(0), id, &read, "note")
                        .unwrap()
                };
                assert!(
                    select(&mut requests)
                        .download(&mut requests, clients.client(1))
                        .is_err()
                );
                let preview = select(&mut requests)
                    .preview(&mut requests, clients.client(0))
                    .unwrap();
                assert!(
                    preview
                        .publish(&mut requests, clients.client(1), |_| panic!())
                        .is_err()
                );
                let preview = select(&mut requests)
                    .preview(&mut requests, clients.client(0))
                    .unwrap();
                let replacement = root.join("replacement");
                std::fs::write(&replacement, b"equal!").unwrap();
                std::fs::rename(replacement, &file).unwrap();
                assert!(
                    preview
                        .publish(&mut requests, clients.client(0), |_| panic!())
                        .is_err()
                );
                assert!(
                    stale
                        .publish(&mut requests, clients.client(0), |_| panic!(
                            "replaced file"
                        ))
                        .is_err()
                );
                let stale = requests
                    .file_size(clients.client(0), id, &read, "note")
                    .unwrap();
                {
                    use std::os::fd::AsRawFd;
                    let writer = std::fs::File::options()
                        .read(true)
                        .write(true)
                        .open(&file)
                        .unwrap();
                    // SAFETY: map one byte of our six-byte fixture. Keep it mapped
                    // until after publication; no Rust references alias this mapping.
                    let mapped = unsafe {
                        libc::mmap(
                            std::ptr::null_mut(),
                            1,
                            libc::PROT_READ | libc::PROT_WRITE,
                            libc::MAP_SHARED,
                            writer.as_raw_fd(),
                            0,
                        )
                    };
                    assert_ne!(mapped, libc::MAP_FAILED);
                    // SAFETY: the mapping is writable and at least one byte long.
                    unsafe { mapped.cast::<u8>().write_volatile(b'x') };
                    let buffered = select(&mut requests)
                        .download(&mut requests, clients.client(0))
                        .unwrap();
                    // SAFETY: still mapped. A second store need not change timestamps.
                    unsafe { mapped.cast::<u8>().write_volatile(b'y') };
                    let result = buffered.publish(&mut requests, clients.client(0), |_| ());
                    // SAFETY: release our mapping exactly once.
                    assert_eq!(unsafe { libc::munmap(mapped, 1) }, 0);
                    assert!(result.is_err(), "published stale mapped bytes");
                }
                let download = select(&mut requests)
                    .download(&mut requests, clients.client(0))
                    .unwrap();
                std::fs::write(&file, b"edited").unwrap();
                assert!(
                    download
                        .publish(&mut requests, clients.client(0), |_| panic!())
                        .is_err()
                );
                assert!(
                    stale
                        .publish(&mut requests, clients.client(0), |_| panic!(
                            "same-size edit"
                        ))
                        .is_err()
                );
                let stale = requests
                    .file_size(clients.client(0), id, &read, "note")
                    .unwrap();
                std::fs::write(&file, b"changed").unwrap();
                assert!(
                    stale
                        .publish(&mut requests, clients.client(0), |_| panic!("stale size"))
                        .is_err()
                );
                for binary in [b"a\0b".as_slice(), &[255]] {
                    std::fs::write(&file, binary).unwrap();
                    assert!(
                        select(&mut requests)
                            .preview(&mut requests, clients.client(0))
                            .is_err()
                    );
                    select(&mut requests)
                        .download(&mut requests, clients.client(0))
                        .unwrap()
                        .publish(&mut requests, clients.client(0), |data| {
                            assert_eq!(data, binary)
                        })
                        .unwrap();
                }
                let large = std::fs::File::create(&file).unwrap();
                large.set_len(2 * 1024 * 1024 + 1).unwrap();
                assert!(
                    select(&mut requests)
                        .preview(&mut requests, clients.client(0))
                        .is_err()
                );
                large.set_len(16 * 1024 * 1024 + 1).unwrap();
                assert!(
                    select(&mut requests)
                        .download(&mut requests, clients.client(0))
                        .is_err()
                );
                std::fs::write(&file, b"shared").unwrap();
                pending = Some((
                    requests
                        .file_size(clients.client(0), id, &read, "note")
                        .unwrap(),
                    requests
                        .file_names(clients.client(0), id, &read, "")
                        .unwrap(),
                    select(&mut requests)
                        .download(&mut requests, clients.client(0))
                        .unwrap(),
                ));
                for (i, pin, denied) in [(0, &read, Action::Write), (1, &write, Action::Read)] {
                    let peer = 1 - i;
                    for (actor, project, generation, action) in [
                        (i, id, pin, denied),
                        (0, id, &old, Action::Read),
                        (
                            peer,
                            id,
                            pin,
                            if peer == 0 {
                                Action::Read
                            } else {
                                Action::Write
                            },
                        ),
                        (i, other, pin, Action::Read),
                        (i, other, pin, Action::Write),
                        (i, "..", pin, Action::Read),
                        (i, root.to_str().unwrap(), pin, Action::Write),
                        (i, id, pin, Action::Execute),
                    ] {
                        assert!(
                            requests
                                .perform(
                                    &clients.client(actor),
                                    project,
                                    generation,
                                    action,
                                    || panic!()
                                )
                                .is_err()
                        );
                    }
                    assert!(
                        requests
                            .revision(clients.client(i), people[peer], id)
                            .is_err()
                    );
                    let c = clients.client(i);
                    let sessions = session::Sessions {
                        authority: c.authority,
                        store: &db,
                        members: &members,
                    };
                    for j in [i, peer] {
                        let query = Query {
                            view: View::Sessions,
                            project: None,
                            group: None,
                            session: Some(&ids[j]),
                            text: "",
                            limit: 1,
                            offset: 0,
                        };
                        let page = sessions
                            .browse(c.credential, c.target, c.parties, query)
                            .unwrap();
                        assert_eq!(page.total, u64::from(i == j));
                        assert_eq!(page.items.len(), usize::from(i == j));
                        for (session, needle) in [(Some(ids[j].as_str()), ""), (None, text[j])] {
                            let hits = sessions
                                .browse(
                                    c.credential,
                                    c.target,
                                    c.parties,
                                    Query {
                                        view: View::History,
                                        session,
                                        text: needle,
                                        ..query
                                    },
                                )
                                .unwrap();
                            assert_eq!(hits.total, u64::from(i == j));
                            let expected = (i == j).then(|| Item::Turn {
                                session: ids[i].clone(),
                                turn: turns[i].clone(),
                            });
                            assert_eq!(hits.items, expected.as_slice());
                        }
                        assert_eq!(
                            sessions
                                .resume(c.credential, c.target, c.parties, &ids[j])
                                .is_ok(),
                            i == j
                        );
                    }
                }
            });
            Ok(pending.unwrap())
        })
        .await
        .unwrap();
    admin.withdraw(people[0], id).await.unwrap();
    let renewed = admin
        .grant(people[0], id, vec![(Read, u64::MAX)])
        .await
        .unwrap();
    admin.withdraw(people[1], id).await.unwrap();
    store
        .call(move |mut requests| {
            with_clients(|clients| {
                assert!(
                    pending_download
                        .publish(&mut requests, clients.client(0), |_| panic!())
                        .is_err()
                );
                assert!(
                    pending_names
                        .publish(&mut requests, clients.client(0), |_, _| panic!())
                        .is_err()
                );
                assert!(
                    pending
                        .publish(&mut requests, clients.client(0), |_| panic!())
                        .is_err()
                );
                assert!(
                    requests
                        .perform(&clients.client(1), id, &queued, Action::Write, || panic!())
                        .is_err()
                );
            });
            Ok(())
        })
        .await
        .unwrap();
    // Replacing the spelling must not redirect a live project to another directory.
    let path = dir.join("shared");
    std::fs::rename(&path, dir.join("moved")).unwrap();
    std::fs::create_dir(&path).unwrap();
    std::fs::write(path.join("note"), b"not the approved directory").unwrap();
    let current = renewed.clone();
    let shutdown_blocked = admin.shutdown_blocked();
    let (pending, detached_names) = store
        .call(move |mut requests| {
            let mut size = None;
            with_clients(|clients| {
                let original = requests
                    .file_size(clients.client(0), id, &current, "note")
                    .unwrap();
                let mut bytes = None;
                original
                    .publish(&mut requests, clients.client(0), |n| {
                        assert!(shutdown_blocked());
                        bytes = Some(n);
                    })
                    .unwrap();
                assert_eq!(bytes, Some(6));
                assert!(!shutdown_blocked());
                size = Some((
                    requests
                        .file_size(clients.client(0), id, &current, "note")
                        .unwrap(),
                    requests
                        .file_names(clients.client(0), id, &current, "no-results")
                        .unwrap(),
                ));
            });
            Ok(size.unwrap())
        })
        .await
        .unwrap();
    admin.detach_root(id).await.unwrap();
    assert!(
        admin
            .bind_root(id, std::fs::File::open(dir.join("shared")).unwrap())
            .await
            .is_err()
    );
    store
        .call(move |mut requests| {
            with_clients(|clients| {
                assert!(
                    detached_names
                        .publish(&mut requests, clients.client(0), |_, _| panic!())
                        .is_err()
                );
                assert!(
                    requests
                        .file_size(clients.client(0), id, &renewed, "note")
                        .is_err()
                );
                assert!(
                    pending
                        .publish(&mut requests, clients.client(0), |_| panic!())
                        .is_err()
                );
            });
            Ok(())
        })
        .await
        .unwrap();
    drop((store, admin));
    worker.join().unwrap();
    std::fs::remove_dir_all(dir).unwrap();
}

#[tokio::test]
async fn host_admin_controls_the_live_worker_and_restart_starts_empty() {
    use crate::client_proof::tests::enrollment::credentials::council::with_clients;
    use crate::store::{
        backend::Backend,
        project_admin::{Action, ProjectAdmin, ProjectStore},
    };
    use Right::*;
    let (_, dir) = crate::host::runtime::scratch::create("vis-ext-").unwrap();
    let host = identity(Kind::Gateway, 1);
    let manager = identity(Kind::Human, 3).human_id().unwrap();
    let reader = identity(Kind::Human, 7).human_id().unwrap();
    let id = "12345678-1234-1234-1234-123456789abc";
    let rights = vec![
        (Read, u64::MAX),
        (Write, u64::MAX),
        (Execute, u64::MAX),
        (Share, u64::MAX),
    ];
    use std::os::unix::fs::DirBuilderExt;
    std::fs::DirBuilder::new()
        .mode(0o700)
        .create(dir.join("council"))
        .unwrap();
    let open = || ProjectAdmin::fixture(Backend::SqliteMemory, dir.clone(), host.id());
    let (store, mut admin, worker) = open().await.unwrap();
    // If the request handle implements the legacy Store, both impls match.
    trait Restricted<Marker> {
        fn check(&self) {}
    }
    impl<T> Restricted<()> for T {}
    impl<T: vis_gateway_core::store::Store> Restricted<u8> for T {}
    Restricted::check(&store);
    assert!(open().await.is_err());
    let base = dir.join("personal");
    let shared = dir.join("analytics");
    std::fs::DirBuilder::new()
        .mode(0o700)
        .create(&base)
        .unwrap();
    std::fs::create_dir(&shared).unwrap();
    std::fs::write(shared.join("report"), "42").unwrap();
    admin
        .protect_personal(std::fs::File::open(base).unwrap())
        .await
        .unwrap();
    admin
        .bind_root(id, std::fs::File::open(shared).unwrap())
        .await
        .unwrap();
    let grant = |store: ProjectStore, offer| async move {
        store
            .call(move |mut requests| {
                let mut last: Option<(
                    crate::store::backend::project::Pin,
                    crate::store::backend::project::Pin,
                )> = None;
                with_clients(|clients| {
                    let Ok(mandate) = requests.accept(clients.client(0), id, &offer) else {
                        return;
                    };
                    for right in [Write, Execute, Read] {
                        let seen = requests.revision(clients.client(0), reader, id).unwrap();
                        let pin = requests
                            .manage(
                                clients.client(0),
                                reader,
                                id,
                                &mandate,
                                seen,
                                &[(right, u64::MAX)],
                            )
                            .unwrap();
                        for (needed, action) in [
                            (Read, Action::Read),
                            (Write, Action::Write),
                            (Execute, Action::Execute),
                        ] {
                            let mut committed = false;
                            let result =
                                requests.perform(&clients.client(1), id, &pin, action, || {
                                    committed = true;
                                    Ok(())
                                });
                            assert_eq!(result.is_ok(), needed == right);
                            assert_eq!(committed, needed == right);
                        }
                        assert!(
                            requests
                                .perform(&clients.client(0), id, &pin, Action::Read, || panic!())
                                .is_err()
                        );
                        last = Some((pin, mandate.clone()));
                    }
                    use crate::store::project_admin::picker::{Picker, Query, Reply};
                    let mut picker = Picker::default();
                    let selection = picker.select(&mut requests, clients.client(1), id).unwrap();
                    let mut key = None;
                    picker
                        .request(
                            &mut requests,
                            clients.client(1),
                            id,
                            &selection,
                            Query::Prepare("report"),
                            |reply| {
                                if let Reply::Ticket(v) = reply {
                                    key = Some(v)
                                }
                            },
                        )
                        .unwrap();
                    let seen = requests.revision(clients.client(0), reader, id).unwrap();
                    let renewed = requests
                        .manage(
                            clients.client(0),
                            reader,
                            id,
                            &mandate,
                            seen,
                            &[(Read, u64::MAX)],
                        )
                        .unwrap();
                    assert!(
                        requests
                            .perform(
                                &clients.client(1),
                                id,
                                &last.as_ref().unwrap().0,
                                Action::Read,
                                || panic!()
                            )
                            .is_err()
                    );
                    // Same login and rights, new assignment. Only a fresh selection works.
                    assert!(
                        picker
                            .request(
                                &mut requests,
                                clients.client(1),
                                id,
                                &selection,
                                Query::Redeem(&key.unwrap()),
                                |_| panic!("old grant")
                            )
                            .is_err()
                    );
                    picker.select(&mut requests, clients.client(1), id).unwrap();
                    last = Some((renewed, mandate));
                });
                Ok(last)
            })
            .await
            .unwrap()
    };
    let restore =
        |store: ProjectStore, (mandate, stale_seen): (crate::store::backend::project::Pin, u64)| async move {
            store
                .call(move |mut requests| {
                    let mut restored = None;
                    with_clients(|clients| {
                        assert!(
                            requests
                                .manage(
                                    clients.client(0),
                                    reader,
                                    id,
                                    &mandate,
                                    stale_seen,
                                    &[(Read, u64::MAX)]
                                )
                                .is_err()
                        );
                        // A fresh live request reads the new recipient revision.
                        let seen = requests.revision(clients.client(0), reader, id).unwrap();
                        restored = Some(
                            requests
                                .manage(
                                    clients.client(0),
                                    reader,
                                    id,
                                    &mandate,
                                    seen,
                                    &[(Read, u64::MAX)],
                                )
                                .unwrap(),
                        );
                    });
                    Ok(restored.unwrap())
                })
                .await
                .unwrap()
        };
    let active = |store: ProjectStore, pin| async move {
        store
            .call(move |mut requests| {
                let mut committed = false;
                with_clients(|clients| {
                    let result =
                        requests.perform(&clients.client(1), id, &pin, Action::Read, || {
                            committed = true;
                            Ok(())
                        });
                    assert_eq!(result.is_ok(), committed);
                });
                Ok(committed)
            })
            .await
            .unwrap()
    };
    let offer = admin
        .appoint(manager, id, u64::MAX, rights.clone())
        .await
        .unwrap();
    assert!(!active(store.clone(), offer.clone()).await);
    let (pin, mandate) = grant(store.clone(), offer.clone()).await.unwrap();
    assert!(active(store.clone(), pin.clone()).await);
    // The host withdraws only the reader's delegated row; the manager's mandate stays.
    let stale_seen = store
        .clone()
        .call(move |mut requests| {
            let mut seen = None;
            with_clients(|clients| {
                seen = Some(requests.revision(clients.client(0), reader, id).unwrap())
            });
            Ok(seen.unwrap())
        })
        .await
        .unwrap();
    admin.withdraw(reader, id).await.unwrap();
    assert!(!active(store.clone(), pin.clone()).await);
    let restored = restore(store.clone(), (mandate, stale_seen)).await;
    assert!(active(store.clone(), restored.clone()).await);
    assert!(!active(store.clone(), pin.clone()).await);
    let pin = restored;
    admin.withdraw(manager, id).await.unwrap();
    assert!(!active(store.clone(), pin).await);
    assert!(grant(store.clone(), offer).await.is_none());
    let renewed = admin
        .appoint(manager, id, u64::MAX, rights.clone())
        .await
        .unwrap();
    let (pin, _mandate) = grant(store.clone(), renewed).await.unwrap();
    let other = "12345678-1234-1234-1234-123456789abd";
    let pending = admin
        .appoint(manager, other, u64::MAX, rights)
        .await
        .unwrap();
    drop(admin);
    assert!(!active(store.clone(), pin.clone()).await);
    drop(store);
    worker.join().unwrap();
    let (store, admin, worker) = open().await.unwrap();
    store
        .call(move |mut requests| {
            with_clients(|clients| {
                assert!(requests.accept(clients.client(0), other, &pending).is_err())
            });
            Ok(())
        })
        .await
        .unwrap();
    assert!(!active(store.clone(), pin).await);
    drop((store, admin));
    worker.join().unwrap();
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn host_requires_current_person_and_session_in_the_same_space() {
    crate::client_proof::tests::enrollment::credentials::council::with_clients(|clients| {
        check_clients(clients, Scenario::Logout)
    });
}

#[test]
fn cached_message_cannot_restore_access_after_session_rejoin() {
    crate::client_proof::tests::enrollment::credentials::council::with_clients(|clients| {
        check_clients(clients, Scenario::Session)
    });
}

#[test]
fn identical_attachment_does_not_make_direct_messages_interchangeable() {
    crate::client_proof::tests::enrollment::credentials::council::enrolled([5, 9, 13], |clients| {
        check_clients(clients, Scenario::SeparateShares)
    });
}

#[test]
fn renewed_fetch_approval_selects_only_one_attachment_revision_after_restart() {
    crate::client_proof::tests::enrollment::credentials::council::with_clients(|clients| {
        check_clients(clients, Scenario::Revisions)
    });
}

#[test]
fn separate_personal_stores_can_exchange_only_the_reviewed_attachment() {
    crate::client_proof::tests::enrollment::credentials::council::with_clients(|clients| {
        check_clients(clients, Scenario::Personal)
    });
}

enum Scenario {
    Personal,
    Revisions,
    SeparateShares,
    Logout,
    Session,
}

fn check_clients<const N: usize>(
    clients: crate::client_proof::tests::enrollment::credentials::council::Clients<'_, N>,
    scenario: Scenario,
) {
    archive(|dir, unused| {
        drop(unused);
        let host = identity(Kind::Gateway, 1);
        let gateway = key(host.id());
        let owner = identity(Kind::Human, 3).human_id().unwrap();
        let reader = identity(Kind::Human, 7).human_id().unwrap();
        let author = key(owner.id());
        let recipient = key(reader.id());
        let mut spaces = Spaces::open(dir, &gateway).unwrap();
        let space = spaces.create_owned(owner).unwrap();
        let scope = space.as_str();
        let mut db = Archive::open(dir, &gateway).unwrap();
        let council = if matches!(scenario, Scenario::SeparateShares | Scenario::Revisions) {
            SqliteStore::open(dir).unwrap()
        } else {
            SqliteStore::memory().unwrap()
        };
        let store = SqliteStore::memory().unwrap();
        let active = std::sync::atomic::AtomicBool::new(true);
        let pins = SessionPins::open(dir, host.id(), |id| {
            id == owner.id() || active.load(Ordering::SeqCst)
        })
        .unwrap();
        use vis_store::{NavigationStore, NewProject};
        use vis_store_sqlite::ownership::session::{Binding, CouncilProject, PersonalPin};
        let second = SqliteStore::memory().unwrap();
        let personal = matches!(scenario, Scenario::Personal);
        let recipient_store = if personal { &second } else { &store };
        let setup = |sessions: &SqliteStore, human: IdentityId, root: &str| {
            if !personal {
                return (create(&pins, sessions, host.id(), human), None);
            }
            pins.provision(sessions, human).unwrap();
            let binding = Binding {
                row: pins.owner(host.id(), human).unwrap(),
                subject: session::label(host.id(), human),
            };
            let project = sessions
                .project_create(&NewProject {
                    owner_id: Some(binding.row.clone()),
                    name: "Personal".into(),
                    root: Some(root.into()),
                    ..Default::default()
                })
                .unwrap();
            let id = binding
                .create_personal(sessions, &project.id, root, || true)
                .unwrap();
            (id, Some(project.id))
        };
        let (from, source) = setup(&store, owner.id(), "/author/files");
        let (to, destination) = setup(recipient_store, reader.id(), "/reader/files");
        let sending = host.session(&from).unwrap();
        let receiving = host.session(&to).unwrap();
        let address = |session| Address::verified(Participant::Session(session), &host).unwrap();
        let change = |spaces: &mut Spaces, change| {
            let admin = spaces
                .membership(&space, &Address::person(owner))
                .unwrap()
                .unwrap();
            spaces.change(&admin, change).unwrap();
        };
        let person = Address::person(reader);
        let sender = address(sending);
        let target = address(receiving);
        change(&mut spaces, Change::Join(&person, Role::Member));
        change(&mut spaces, Change::Join(&sender, Role::Member));
        change(&mut spaces, Change::Join(&target, Role::Member));
        let n = |value| NonZeroU64::new(value).unwrap();
        let assigned = |_: &vis_codec::id::SharedSpaceId, id: &str| {
            Some(Assigned {
                owner: if id == from {
                    owner
                } else if id == to {
                    reader
                } else {
                    return None;
                },
                members: &pins,
                project: if id == from {
                    source.as_deref().map(|project| {
                        CouncilProject::Personal(PersonalPin {
                            project,
                            root: "/author/files",
                        })
                    })
                } else {
                    destination.as_deref().map(|project| {
                        CouncilProject::Personal(PersonalPin {
                            project,
                            root: "/reader/files",
                        })
                    })
                },
                store: if id == to { recipient_store } else { &store },
                expires_at: u64::MAX,
            })
        };
        let roster = Roster::load(&host, &spaces).unwrap();
        assert!(roster.resolve(&host, &spaces, |_, _| None).is_err());
        let mut rows = roster.resolve(&host, &spaces, assigned).unwrap();
        rows.sort_by_key(|row| row.incarnation);
        assert_eq!(rows.len(), 2);
        let access = |subject, membership, allowed| Access {
            actor: Actor::User {
                audience: &gateway,
                subject,
            },
            scope,
            membership: Some(n(membership)),
            allowed,
            expires_at: u64::MAX,
        };
        let publish = access(&author, 1, Publish);
        let snapshot =
            Snapshot::first(&gateway, publish.actor, "notes", "text/plain", b"shared").unwrap();
        let d = snapshot.descriptor();
        // The approved copy belongs to a separate publishing project.
        // Personal sessions never receive Share on their private directories.
        let project_id = "12345678-1234-1234-1234-123456789abc";
        if let Some(personal_id) = source.as_deref() {
            assert_ne!(personal_id, project_id);
            db.replace_project(
                owner,
                personal_id,
                &[(Right::Read, u64::MAX), (Right::Write, u64::MAX)],
            )
            .unwrap();
        }
        let rights = [(Right::Read, u64::MAX), (Right::Share, u64::MAX)];
        let pin = db.replace_project(owner, project_id, &rights).unwrap();
        let review = |author, reader| Review {
            project: pin.clone(),
            author,
            reader,
            snapshot: &snapshot,
            source_read_until: u64::MAX,
            publish_until: u64::MAX,
            fetch_until: u64::MAX,
        };
        let mut policy = Policy::default();
        policy.replace(&host, [review(&rows[0], &rows[1])]).unwrap();
        let grants = |_: crate::store::backend::council::Locked<'_>| Ok(());
        if personal {
            db.dispatch(
                (
                    clients.client(0),
                    Caller {
                        session: &from,
                        incarnation: rows[0].incarnation,
                        access: access(&author, 1, Publish),
                    },
                ),
                &host,
                &mut spaces,
                assigned,
                || Ok(&policy),
                |attachments| {
                    assert!(attachments.linked(&host, &from, rows[0].incarnation.get()));
                    assert!(!attachments.linked(&host, &from, rows[1].incarnation.get()));
                    assert!(!attachments.linked(&host, &to, rows[1].incarnation.get()));
                    Ok(())
                },
            )
            .unwrap();
            let mut swapped = [rows[0], rows[1]];
            swapped[1].store = &store;
            assert!(
                db.with_sessions(&host, &mut spaces, &swapped, grants, |_, _| -> Result<()> {
                    panic!("wrong store")
                })
                .is_err()
            );
            swapped[1] = rows[1];
            swapped[1].project = rows[0].project;
            assert!(
                db.with_sessions(&host, &mut spaces, &swapped, grants, |_, _| -> Result<()> {
                    panic!("wrong project")
                })
                .is_err()
            );
            swapped[1].project = None;
            assert!(
                db.with_sessions(&host, &mut spaces, &swapped, grants, |_, _| -> Result<()> {
                    panic!("missing project")
                })
                .is_err()
            );
        }
        let receiver = |db: &Archive| Session {
            current: &|| true,
            id: to.as_str(),
            request: db.admit(access(&recipient, 2, Fetch)).unwrap(),
        };
        // Both humans are members, but the author does not own the receiving session.
        let wrong = [
            rows[0],
            Ownership {
                owner,
                membership: n(1),
                ..rows[1]
            },
        ];
        assert!(
            db.with_sessions(&host, &mut spaces, &wrong, grants, |_, _| Ok(()))
                .is_err()
        );
        let other_space = spaces.create_owned(owner).unwrap();
        // Reject unrelated or stale callers before consulting resource policy.
        for (client, requested, member, session_generation) in [
            (1, scope, 1, 3),
            (0, other_space.as_str(), 1, 3),
            (0, "local-project", 1, 3),
            (0, scope, 2, 3),
            (0, scope, 1, 4),
        ] {
            assert!(
                db.dispatch(
                    (
                        clients.client(client),
                        Caller {
                            session: &from,
                            incarnation: n(session_generation),
                            access: Access {
                                scope: requested,
                                ..access(&author, member, Publish)
                            }
                        }
                    ),
                    &host,
                    &mut spaces,
                    assigned,
                    || panic!("loaded policy without current membership"),
                    |_| -> Result<()> { panic!("admitted invalid caller") },
                )
                .is_err()
            );
        }
        let message = |key: &str| NewCouncilEntry {
            activation_id: "active".into(),
            title: Some("Review".into()),
            content: "review".into(),
            ..NewCouncilEntry::new(scope.into(), from.clone(), key.into())
        };
        let publish_copy = |db: &mut Archive,
                            spaces: &mut Spaces,
                            policy: &Policy,
                            client,
                            key: &str,
                            copy: &Snapshot| {
            db.dispatch(
                (
                    clients.client(client),
                    Caller {
                        session: &from,
                        incarnation: n(3),
                        access: access(&author, 1, Publish),
                    },
                ),
                &host,
                spaces,
                assigned,
                || Ok(policy),
                |db| {
                    db.attach(
                        &council,
                        (to.as_str(), access(&recipient, 2, Fetch)),
                        message(key),
                        copy,
                        project_id,
                    )
                },
            )
        };
        let send = |db: &mut Archive, spaces: &mut Spaces, policy: &Policy, client| {
            publish_copy(db, spaces, policy, client, "once", &snapshot)
        };
        for grants in [
            vec![],
            vec![rights[0]],
            vec![rights[1]],
            vec![(Right::Read, 0), rights[1]],
            vec![rights[0], (Right::Share, 0)],
        ] {
            let limited = db.replace_project(owner, project_id, &grants).unwrap();
            let mut reviewed = Policy::default();
            reviewed
                .replace(
                    &host,
                    [Review {
                        project: limited,
                        ..review(&rows[0], &rows[1])
                    }],
                )
                .unwrap();
            assert!(send(&mut db, &mut spaces, &reviewed, 0).is_err());
        }
        let previous_pin = db.replace_project(owner, project_id, &rights).unwrap();
        let mut old = Policy::default();
        old.replace(
            &host,
            [Review {
                project: previous_pin.clone(),
                ..review(&rows[0], &rows[1])
            }],
        )
        .unwrap();
        db.replace_project(owner, project_id, &[]).unwrap();
        let (pin, mandate) = if matches!(scenario, Scenario::SeparateShares) {
            let manager = identity(Kind::Human, 11).human_id().unwrap();
            let offer = db
                .replace_project(
                    manager,
                    project_id,
                    &[rights[0], rights[1], (Right::Manage, u64::MAX)],
                )
                .unwrap();
            let accepted = db
                .accept_project(clients.client(2), project_id, &offer)
                .unwrap();
            let seen = db
                .recipient_revision(clients.client(2), owner, project_id)
                .unwrap();
            (
                db.manage_project(
                    clients.client(2),
                    owner,
                    project_id,
                    &accepted,
                    seen,
                    &rights,
                )
                .unwrap(),
                Some(accepted),
            )
        } else {
            (
                db.replace_project(owner, project_id, &rights).unwrap(),
                None,
            )
        };
        assert!(send(&mut db, &mut spaces, &old, 0).is_err());
        assert!(send(&mut db, &mut spaces, &policy, 0).is_err());
        let review = |author, reader| Review {
            project: pin.clone(),
            ..review(author, reader)
        };
        policy.replace(&host, [review(&rows[0], &rows[1])]).unwrap();
        let mut stale = Policy::default();
        let previous = Ownership {
            incarnation: n(1),
            ..rows[1]
        };
        stale.replace(&host, [review(&rows[0], &previous)]).unwrap();
        assert!(send(&mut db, &mut spaces, &stale, 0).is_err());
        // Neither reviewed pair matches both current incarnations.
        let old_sender = Ownership {
            incarnation: n(1),
            ..rows[0]
        };
        let mut crossed = Policy::default();
        crossed
            .replace(
                &host,
                [review(&rows[0], &previous), review(&old_sender, &rows[1])],
            )
            .unwrap();
        assert!(send(&mut db, &mut spaces, &crossed, 0).is_err());
        for (source_read_until, publish_until, fetch_until) in [
            (0, u64::MAX, u64::MAX),
            (u64::MAX, 0, u64::MAX),
            (u64::MAX, u64::MAX, 0),
        ] {
            let mut partial = Policy::default();
            partial
                .replace(
                    &host,
                    [Review {
                        source_read_until,
                        publish_until,
                        fetch_until,
                        ..review(&rows[0], &rows[1])
                    }],
                )
                .unwrap();
            assert!(send(&mut db, &mut spaces, &partial, 0).is_err());
        }
        assert!(send(&mut db, &mut spaces, &policy, 1).is_err());
        assert!(!db.db.contains(revision(scope, d)).unwrap());
        if personal {
            // Neither participant's private writer may double as the message store.
            for alias in [&store, recipient_store] {
                assert!(
                    db.dispatch(
                        (
                            clients.client(0),
                            Caller {
                                session: &from,
                                incarnation: n(3),
                                access: access(&author, 1, Publish)
                            }
                        ),
                        &host,
                        &mut spaces,
                        assigned,
                        || Ok(&policy),
                        |attachments| attachments.attach(
                            alias,
                            (&to, access(&recipient, 2, Fetch)),
                            message("alias"),
                            &snapshot,
                            project_id
                        )
                    )
                    .is_err()
                );
                assert!(!db.db.contains(revision(scope, d)).unwrap());
            }
            let private = Snapshot::first(
                &gateway,
                publish.actor,
                "notes",
                "text/plain",
                b"private draft",
            )
            .unwrap();
            assert!(publish_copy(&mut db, &mut spaces, &policy, 0, "private", &private).is_err());
            assert!(
                !db.db
                    .contains(revision(scope, private.descriptor()))
                    .unwrap()
            );
        }
        let id = send(&mut db, &mut spaces, &policy, 0).unwrap();
        assert_eq!(send(&mut db, &mut spaces, &policy, 0).unwrap(), id);
        assert!(
            db.read_attachment(&council, receiver(&db), id, |_| panic!("retained access"))
                .is_err()
        );
        if matches!(scenario, Scenario::Revisions) {
            let next = snapshot
                .next(publish.actor, "text/plain", b"edited")
                .unwrap();
            let mut successor = Policy::default();
            successor
                .replace(
                    &host,
                    [Review {
                        snapshot: &next,
                        ..review(&rows[0], &rows[1])
                    }],
                )
                .unwrap();
            assert!(publish_copy(&mut db, &mut spaces, &policy, 0, "edit", &next).is_err());
            let next_revision = || revision(scope, next.descriptor());
            assert!(!db.db.contains(next_revision()).unwrap());
            // Even an approved edit cannot reuse the first message's key to stage bytes.
            assert!(publish_copy(&mut db, &mut spaces, &successor, 0, "once", &next).is_err());
            assert!(!db.db.contains(next_revision()).unwrap());
            let edited = publish_copy(&mut db, &mut spaces, &successor, 0, "edit", &next).unwrap();
            assert_ne!(id, edited);
            assert!(db.db.contains(next_revision()).unwrap());
            // The same conflict must fail when both revisions are already durable.
            assert!(publish_copy(&mut db, &mut spaces, &successor, 0, "once", &next).is_err());
            assert!(publish_copy(&mut db, &mut spaces, &policy, 0, "edit", &snapshot).is_err());
            assert_eq!(send(&mut db, &mut spaces, &policy, 0).unwrap(), id);
            assert_eq!(
                publish_copy(&mut db, &mut spaces, &successor, 0, "edit", &next).unwrap(),
                edited
            );
            drop((db, spaces, council, policy, successor));
            let mut db = Archive::open(dir, &gateway).unwrap();
            let mut spaces = Spaces::open(dir, &gateway).unwrap();
            let council = SqliteStore::open(dir).unwrap();
            let mut renewed = Policy::default();
            for (copy, allowed, denied) in [(&snapshot, id, edited), (&next, edited, id)] {
                renewed
                    .replace(
                        &host,
                        [Review {
                            snapshot: copy,
                            source_read_until: 0,
                            publish_until: 0,
                            ..review(&rows[0], &rows[1])
                        }],
                    )
                    .unwrap();
                for entry in [allowed, denied] {
                    let mut delivered = None;
                    let result = db.dispatch(
                        (
                            clients.client(1),
                            Caller {
                                session: &to,
                                incarnation: rows[1].incarnation,
                                access: access(&recipient, 2, Fetch),
                            },
                        ),
                        &host,
                        &mut spaces,
                        assigned,
                        || Ok(&renewed),
                        |db| db.read_attachment(&council, entry, |bytes| delivered = Some(bytes)),
                    );
                    assert_eq!(result.is_ok(), entry == allowed);
                    assert_eq!(
                        delivered.as_deref(),
                        (entry == allowed).then_some(copy.bytes())
                    );
                }
            }
            return;
        }
        if matches!(scenario, Scenario::SeparateShares) {
            for stale_first in [true, false] {
                let mut decisions = [previous_pin.clone(), pin.clone()];
                if !stale_first {
                    decisions.reverse();
                }
                let mut mixed = Policy::default();
                mixed
                    .replace(
                        &host,
                        decisions.map(|project| Review {
                            project,
                            ..review(&rows[0], &rows[1])
                        }),
                    )
                    .unwrap();
                assert_eq!(send(&mut db, &mut spaces, &mixed, 0).unwrap(), id);
            }
            let outsider = identity(Kind::Human, 11).human_id().unwrap();
            let subject = key(outsider.id());
            let third = create(&pins, &store, host.id(), outsider.id());
            let session = host.session(&third).unwrap();
            let person = Address::person(outsider);
            let hosted = address(session);
            change(&mut spaces, Change::Join(&person, Role::Member));
            change(&mut spaces, Change::Join(&hosted, Role::Member));
            let all = |space: &vis_codec::id::SharedSpaceId, sid: &str| {
                if sid == third {
                    Some(Assigned {
                        owner: outsider,
                        members: &pins,
                        project: None,
                        store: &store,
                        expires_at: u64::MAX,
                    })
                } else {
                    assigned(space, sid)
                }
            };
            let roster = Roster::load(&host, &spaces).unwrap();
            let members = roster.resolve(&host, &spaces, all).unwrap();
            let other = members.iter().find(|row| row.session == session).unwrap();
            let other_access = || access(&subject, other.membership.get(), Fetch);
            let read = |db: &mut Archive,
                        spaces: &mut Spaces,
                        council: &SqliteStore,
                        policy: &Policy,
                        entry,
                        client: usize| {
                let (sid, generation, request) = if client == 1 {
                    (&to, rows[1].incarnation, access(&recipient, 2, Fetch))
                } else {
                    (&third, other.incarnation, other_access())
                };
                let mut out = None;
                let result = db.dispatch(
                    (
                        clients.client(client),
                        Caller {
                            session: sid,
                            incarnation: generation,
                            access: request,
                        },
                    ),
                    &host,
                    spaces,
                    all,
                    || Ok(policy),
                    |db| db.read_attachment(council, entry, |bytes| out = Some(bytes)),
                );
                assert_eq!(result.is_ok(), out.is_some());
                out
            };
            assert_eq!(read(&mut db, &mut spaces, &council, &policy, id, 2), None);
            // Give the third person a separate message for the very same revision.
            let mut both = Policy::default();
            both.replace(&host, [review(&rows[0], &rows[1]), review(&rows[0], other)])
                .unwrap();
            let share_again = |db: &mut Archive, spaces: &mut Spaces| {
                db.dispatch(
                    (
                        clients.client(0),
                        Caller {
                            session: &from,
                            incarnation: rows[0].incarnation,
                            access: access(&author, 1, Publish),
                        },
                    ),
                    &host,
                    spaces,
                    all,
                    || Ok(&both),
                    |db| {
                        db.attach(
                            &council,
                            (&third, other_access()),
                            message("second"),
                            &snapshot,
                            project_id,
                        )
                    },
                )
            };
            let second = share_again(&mut db, &mut spaces).unwrap();
            assert_ne!(id, second);
            // Revoking publication does not retract separately approved immutable copies.
            let mandate = mandate.as_ref().unwrap();
            let seen = db
                .recipient_revision(clients.client(2), owner, project_id)
                .unwrap();
            db.manage_project(
                clients.client(2),
                owner,
                &project_id.to_ascii_uppercase(),
                mandate,
                seen,
                &[],
            )
            .unwrap();
            assert!(share_again(&mut db, &mut spaces).is_err());
            for (client, own, foreign) in [(1, id, second), (2, second, id)] {
                assert_eq!(
                    read(&mut db, &mut spaces, &council, &both, own, client).as_deref(),
                    Some(snapshot.bytes())
                );
                assert_eq!(
                    read(&mut db, &mut spaces, &council, &both, foreign, client),
                    None
                );
            }
            // Reopen the durable stores without carrying forward either approval.
            drop((db, spaces, council, both, policy));
            let mut db = Archive::open(dir, &gateway).unwrap();
            let mut spaces = Spaces::open(dir, &gateway).unwrap();
            let council = SqliteStore::open(dir).unwrap();
            let mut renewed = Policy::default();
            let mut fetch = |policy: &Policy, entry, client| {
                read(&mut db, &mut spaces, &council, policy, entry, client)
            };
            assert_eq!(fetch(&renewed, id, 1), None);
            assert_eq!(fetch(&renewed, second, 2), None);
            for (client, own, reader, denied_client, denied_entry) in
                [(1, id, &rows[1], 2, second), (2, second, other, 1, id)]
            {
                renewed
                    .replace(
                        &host,
                        [Review {
                            source_read_until: 0,
                            publish_until: 0,
                            ..review(&rows[0], reader)
                        }],
                    )
                    .unwrap();
                assert_eq!(
                    fetch(&renewed, own, client).as_deref(),
                    Some(snapshot.bytes())
                );
                assert_eq!(fetch(&renewed, denied_entry, client), None);
                assert_eq!(fetch(&renewed, denied_entry, denied_client), None);
                assert_eq!(fetch(&renewed, own, denied_client), None);
            }
            return;
        }
        // The same person has a separate generation in another space. A role
        // change there must not interrupt this pair or revive the previous proof.
        let other_change = |spaces: &mut Spaces, change| {
            let admin = spaces
                .membership(&other_space, &Address::person(owner))
                .unwrap()
                .unwrap();
            spaces.change(&admin, change).unwrap();
        };
        other_change(&mut spaces, Change::Join(&person, Role::Member));
        other_change(&mut spaces, Change::Join(&target, Role::Member));
        assert_eq!(send(&mut db, &mut spaces, &policy, 0).unwrap(), id);
        other_change(&mut spaces, Change::SetRole(&person, Role::Admin));
        assert!(
            db.dispatch(
                (
                    clients.client(1),
                    Caller {
                        session: &to,
                        incarnation: n(3),
                        access: Access {
                            scope: other_space.as_str(),
                            ..access(&recipient, 2, Fetch)
                        }
                    }
                ),
                &host,
                &mut spaces,
                assigned,
                || panic!("stale person generation"),
                |_| Ok(())
            )
            .is_err()
        );
        assert_eq!(send(&mut db, &mut spaces, &policy, 0).unwrap(), id);
        other_change(&mut spaces, Change::Remove(&target));
        let reader_generation = std::sync::atomic::AtomicU64::new(4);
        let mut read = |client, sid: &str, policy: &Policy, out: &mut Option<Vec<u8>>| {
            db.dispatch(
                (
                    clients.client(client),
                    Caller {
                        session: sid,
                        incarnation: n(reader_generation.load(Ordering::SeqCst)),
                        access: access(&recipient, 2, Fetch),
                    },
                ),
                &host,
                &mut spaces,
                assigned,
                || Ok(policy),
                |db| db.read_attachment(&council, id, |bytes| *out = Some(bytes)),
            )
        };
        let mut out = None;
        assert!(read(1, &to, &crossed, &mut out).is_err());
        assert!(read(1, &from, &policy, &mut out).is_err());
        assert!(read(0, &to, &policy, &mut out).is_err());
        assert!(out.is_none());
        read(1, &to, &policy, &mut out).unwrap();
        assert_eq!(out.take().as_deref(), Some(snapshot.bytes()));
        let mut restricted = Policy::default();
        restricted
            .replace(
                &host,
                [Review {
                    source_read_until: 0,
                    publish_until: 0,
                    ..review(&rows[0], &rows[1])
                }],
            )
            .unwrap();
        read(1, &to, &restricted, &mut out).unwrap();
        assert_eq!(out.take().as_deref(), Some(snapshot.bytes()));
        assert!(
            restricted
                .replace(
                    &host,
                    [review(&rows[0], &rows[1]), review(&rows[1], &rows[0])]
                )
                .is_err()
        );
        assert!(read(1, &to, &restricted, &mut out).is_err());
        assert!(out.is_none());
        if matches!(scenario, Scenario::Session) {
            // A separate roster writer changes membership while the client stays logged in.
            let mut writer = Spaces::open(dir, &gateway).unwrap();
            change(&mut writer, Change::Remove(&target));
            assert!(read(1, &to, &policy, &mut out).is_err());
            assert!(out.is_none());
            change(&mut writer, Change::Join(&target, Role::Member));
            assert!(read(1, &to, &policy, &mut out).is_err());
            assert!(out.is_none());
            // Even a new approval for the same bytes cannot retarget the old message.
            let current = Roster::load(&host, &writer).unwrap();
            let owners = current.resolve(&host, &writer, assigned).unwrap();
            let rejoined = owners.iter().find(|row| row.session == receiving).unwrap();
            assert_ne!(rejoined.incarnation, rows[1].incarnation);
            reader_generation.store(rejoined.incarnation.get(), Ordering::SeqCst);
            let mut renewed = Policy::default();
            renewed
                .replace(&host, [review(&rows[0], rejoined)])
                .unwrap();
            assert!(read(1, &to, &renewed, &mut out).is_err());
            assert!(out.is_none());
            return;
        }
        clients.logout(1);
        assert!(read(1, &to, &policy, &mut out).is_err());
        assert!(out.is_none());
        assert!(
            db.with_sessions(
                &host,
                &mut spaces,
                &rows,
                |_| Err::<(), _>(denied()),
                |_, _| -> Result<()> { panic!("unavailable grants") }
            )
            .is_err()
        );
        let reject = |db: &mut Archive, spaces: &mut Spaces, rows: &[Ownership<'_>]| {
            assert!(
                db.with_sessions(&host, spaces, rows, grants, |_, _| -> Result<()> {
                    panic!("stale roster")
                })
                .is_err()
            );
        };
        active.store(false, Ordering::SeqCst);
        reject(&mut db, &mut spaces, &rows);
        active.store(true, Ordering::SeqCst);
        change(&mut spaces, Change::Remove(&target));
        reject(&mut db, &mut spaces, &rows);
        change(&mut spaces, Change::Join(&target, Role::Member));
        reject(&mut db, &mut spaces, &rows);
        // Dispatch resolves the new incarnation, but cannot renew the old decision.
        assert!(send(&mut db, &mut spaces, &policy, 0).is_err());
        rows[1].incarnation = n(6);
        change(&mut spaces, Change::SetRole(&person, Role::Guest));
        rows[1].membership = n(7);
        reject(&mut db, &mut spaces, &rows);
        change(&mut spaces, Change::Remove(&person));
        reject(&mut db, &mut spaces, &rows);
    });
}

#[test]
fn council_cannot_reenter_the_session_writer_through_an_alias() {
    archive(|dir, _| {
        let sessions_dir = dir.join("sessions");
        let store = SqliteStore::open(&sessions_dir).unwrap();
        let alias_dir = dir.join("alias");
        std::fs::create_dir(&alias_dir).unwrap();
        std::fs::hard_link(store.path().unwrap(), alias_dir.join("store.db")).unwrap();
        for path in [&sessions_dir, &alias_dir] {
            let alias = SqliteStore::open(path).unwrap();
            assert!(super::super::host::separate_store(&store, &alias).is_err());
        }
        super::super::host::separate_store(&store, &SqliteStore::memory().unwrap()).unwrap();
    });
}

#[test]
fn one_hosted_session_has_one_owner_across_spaces() {
    archive(|dir, unused| {
        drop(unused);
        let host = identity(Kind::Gateway, 1);
        let gateway = key(host.id());
        let alice = identity(Kind::Human, 2).human_id().unwrap();
        let bob = identity(Kind::Human, 3).human_id().unwrap();
        let store = SqliteStore::memory().unwrap();
        let pins = SessionPins::open(dir, host.id(), |_| true).unwrap();
        let shared = create(&pins, &store, host.id(), alice.id());
        pins.provision(&store, bob.id()).unwrap();
        let session = host.session(&shared).unwrap();
        let address = Address::verified(Participant::Session(session), &host).unwrap();
        let mut spaces = Spaces::open(dir, &gateway).unwrap();
        let mut db = Archive::open(dir, &gateway).unwrap();
        let first = spaces.create_owned(alice).unwrap();
        let second = spaces.create_owned(bob).unwrap();
        let admin = |spaces: &Spaces, space, owner| {
            spaces
                .membership(space, &Address::person(owner))
                .unwrap()
                .unwrap()
        };
        for (space, owner) in [(&first, alice), (&second, bob)] {
            spaces
                .change(
                    &admin(&spaces, space, owner),
                    Change::Join(&address, Role::Member),
                )
                .unwrap();
        }
        spaces
            .change(
                &admin(&spaces, &second, bob),
                Change::Join(&Address::person(alice), Role::Member),
            )
            .unwrap();
        let assignment = |space, owner, generation| Ownership {
            space,
            owner,
            members: &pins,
            project: None,
            store: &store,
            session,
            membership: NonZeroU64::new(generation).unwrap(),
            incarnation: NonZeroU64::new(2).unwrap(),
            expires_at: u64::MAX,
        };
        let policy = Policy::default();
        let rows = [assignment(&first, alice, 1), assignment(&second, bob, 1)];
        assert!(
            db.with_sessions(
                &host,
                &mut spaces,
                &rows,
                |_| Ok(&policy),
                |_, _| -> Result<()> { panic!("conflicting owners admitted") }
            )
            .is_err()
        );
        let roster = Roster::load(&host, &spaces).unwrap();
        let rows = roster
            .resolve(&host, &spaces, |_, id| {
                (id == shared).then_some(Assigned {
                    owner: alice,
                    members: &pins,
                    project: None,
                    store: &store,
                    expires_at: u64::MAX,
                })
            })
            .unwrap();
        assert_eq!(rows.len(), 2);
        assert!(
            rows.iter()
                .any(|row| row.space == &second && row.membership.get() == 3)
        );
        db.with_sessions(&host, &mut spaces, &rows, |_| Ok(&policy), |_, _| Ok(()))
            .unwrap();
        // Missing the second space must not retire its live assignment.
        assert!(
            db.with_sessions(
                &host,
                &mut spaces,
                &rows[..1],
                |_| Ok(&policy),
                |_, _| Ok(())
            )
            .is_err()
        );
        db.with_sessions(&host, &mut spaces, &rows, |_| Ok(&policy), |_, _| Ok(()))
            .unwrap();
    });
}
