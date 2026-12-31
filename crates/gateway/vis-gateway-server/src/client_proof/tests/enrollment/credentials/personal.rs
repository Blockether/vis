use super::*;
use crate::store::project_admin::picker::TextFormat;
use crate::{
    client_proof::{authority::Authority, session},
    identity_files::bootstrap::personal::{Membership, Personal, Policy},
};
use std::{fs, os::unix::fs::DirBuilderExt, path::Path, sync::atomic::Ordering};
use vis_gateway_core::membership::Role;
use vis_store::{NavigationStore, NewSession, SessionStore};
use vis_store_sqlite::SqliteStore;

mod managed;
mod removal;

#[derive(Clone, Copy)]
pub(crate) struct Limits {
    role: Role,
    serial: u8,
    returning: bool,
    quota: bool,
    isolated: bool,
}
impl Policy for Limits {
    fn active(&self, _: IdentityId, _: IdentityId) -> Result<Membership, Invalid> {
        if self.serial == 0 {
            return Err(Invalid);
        }
        Ok(Membership {
            role: self.role,
            admission: [self.serial; 32],
            returning: self.returning,
        })
    }
    fn reserve(&self, _: IdentityId, _: IdentityId, _: [u8; 32]) -> Result<(), Invalid> {
        self.quota.then_some(()).ok_or(Invalid)
    }
    fn isolated(&self, _: IdentityId, _: IdentityId, _: &Path) -> Result<(), Invalid> {
        self.isolated.then_some(()).ok_or(Invalid)
    }
}
pub(crate) const LIVE: Limits = Limits {
    role: Role::Member,
    serial: 1,
    returning: false,
    quota: true,
    isolated: true,
};
fn private(path: &Path) {
    fs::DirBuilder::new().mode(0o700).create(path).unwrap();
}

#[test]
fn two_devices_one_project_no_guest_or_implicit_restoration() {
    let (_, dir) = crate::host::runtime::scratch::create("vis-personal-").unwrap();
    let dir = dir.canonicalize().unwrap();
    let base = dir.join("personal");
    private(&base);
    let gateway = history(Kind::Gateway, 1, 2);
    let bob = Parties {
        gateway: &gateway,
        human: &history(Kind::Human, 3, 4),
        client: &history(Kind::Client, 5, 6),
    };
    let phone = Parties {
        client: &history(Kind::Client, 7, 8),
        ..bob
    };
    let alice = Parties {
        gateway: &gateway,
        human: &history(Kind::Human, 9, 10),
        client: &history(Kind::Client, 11, 12),
    };
    fs::write(dir.join("host-slot"), empty_seal()).unwrap();
    let mut db = ledger(&dir).unwrap();
    let mut registry = host(&gateway);
    let b = enroll(&mut db, &mut registry, &bob, 5);
    let p = enroll(&mut db, &mut registry, &phone, 7);
    let a = target(&alice, Surface::Native);
    let e = Enrollment::issue(a, [11; 32], &alice, &registry).unwrap();
    let human = sign(&e, a.human, 9, Purpose::ClientEnrollment);
    let proof = sign(&e, a.client, 11, Purpose::ClientProof);
    e.finish(a, &alice, &mut registry, &human, &proof).unwrap();
    provision(&mut db, registry.rows.last().unwrap()).unwrap();
    let auth = Authority::new(db, registry);
    let first = restart::login(&auth, &bob, 5, 0, None);
    let second = restart::login(&auth, &phone, 7, 0, None);
    let owner = restart::login(&auth, &alice, 11, 0, None);
    let enter = |policy: Limits| Personal::enter(&auth, &first, b, &bob, &base, &policy);
    assert!(Personal::enter(&auth, &first, a, &alice, &base, &LIVE).is_err());
    assert!(
        enter(Limits {
            role: Role::Guest,
            ..LIVE
        })
        .is_err()
    );
    assert!(
        enter(Limits {
            quota: false,
            ..LIVE
        })
        .is_err()
    );
    assert_eq!(fs::read_dir(&base).unwrap().count(), 0);
    let own = Personal::enter(
        &auth,
        &owner,
        a,
        &alice,
        &base,
        &Limits {
            role: Role::Owner,
            ..LIVE
        },
    )
    .unwrap();
    let client = || crate::client_proof::authority::Client {
        authority: &auth,
        credential: &first,
        target: b,
        parties: &bob,
    };
    assert!(Personal::create_session(client(), &base, &LIVE, &own.id).is_err());
    assert!(!base.join(session::label(b.gateway, b.human)).exists());
    assert!(
        Personal::create_session(
            crate::client_proof::authority::Client {
                target: a,
                parties: &alice,
                ..client()
            },
            &base,
            &LIVE,
            &own.id
        )
        .is_err()
    );
    let root = |t: Target| base.join(session::label(t.gateway, t.human));
    let areas = ["files", "runtime", "artifacts", "checkpoints"];
    for area in areas {
        fs::write(root(a).join(area).join("private"), b"Alice").unwrap();
    }
    let store = SqliteStore::open(root(a).join("sessions")).unwrap();
    let project = store.project_get(&own.id).unwrap().unwrap();
    let sid = store
        .session_create(&NewSession {
            root: project.root.unwrap(),
            owner_id: Some(project.owner_id),
            title: Some("history".into()),
            ..Default::default()
        })
        .unwrap();
    drop(store);
    let failed = dir.join("denied");
    private(&failed);
    let attempt = |policy: Limits| Personal::enter(&auth, &first, b, &bob, &failed, &policy);
    assert!(
        attempt(Limits {
            isolated: false,
            ..LIVE
        })
        .is_err()
    );
    assert!(attempt(LIVE).is_err()); // incomplete publication needs host repair
    let other = enter(LIVE).unwrap();
    assert_ne!(own, other);
    assert!(Personal::create_session(client(), &base, &LIVE, &own.id).is_err());
    assert!(Personal::session_title(client(), &base, &LIVE, &other.id, &sid).is_err());
    for area in areas {
        assert_eq!(fs::read_dir(root(b).join(area)).unwrap().count(), 0);
    }
    let store = SqliteStore::open(root(b).join("sessions")).unwrap();
    assert!(store.session_get(&sid).unwrap().is_none());
    assert!(store.project_get(&own.id).unwrap().is_none());
    assert_eq!(
        store.project_get(&other.id).unwrap().unwrap().session_count,
        0
    );
    drop(store);
    assert_eq!(
        other,
        Personal::enter(&auth, &second, p, &phone, &base, &LIVE).unwrap()
    );
    assert_eq!(
        other,
        enter(Limits {
            role: Role::Admin,
            ..LIVE
        })
        .unwrap()
    );
    for denied in [
        Limits {
            role: Role::Guest,
            ..LIVE
        },
        Limits { serial: 0, ..LIVE },
        Limits { serial: 2, ..LIVE },
        Limits {
            quota: false,
            ..LIVE
        },
        Limits {
            isolated: false,
            ..LIVE
        },
    ] {
        assert!(enter(denied).is_err());
    }
    struct Revocable(std::sync::atomic::AtomicBool);
    impl Policy for Revocable {
        fn active(&self, gateway: IdentityId, human: IdentityId) -> Result<Membership, Invalid> {
            if !self.0.load(Ordering::SeqCst) {
                return Err(Invalid);
            }
            LIVE.active(gateway, human)
        }
        fn reserve(
            &self,
            gateway: IdentityId,
            human: IdentityId,
            admission: [u8; 32],
        ) -> Result<(), Invalid> {
            LIVE.reserve(gateway, human, admission)
        }
        fn isolated(
            &self,
            gateway: IdentityId,
            human: IdentityId,
            path: &Path,
        ) -> Result<(), Invalid> {
            LIVE.isolated(gateway, human, path)
        }
    }
    let policy = Revocable(std::sync::atomic::AtomicBool::new(true));
    let session = Personal::create_session(client(), &base, &policy, &other.id).unwrap();
    let result = Personal::history(client(), &base, &policy, &other.id, &session, |_, _| {
        policy.0.store(false, Ordering::SeqCst);
        || panic!("published after removal")
    });
    assert!(!policy.0.load(Ordering::SeqCst));
    assert!(result.is_err());
    let key = root(b).join("sessions/secret.key");
    fs::remove_file(&key).unwrap();
    assert!(enter(LIVE).is_err());
    assert!(!key.exists());
    assert_eq!(
        own,
        Personal::enter(&auth, &owner, a, &alice, &base, &LIVE).unwrap()
    );
    let files = root(a).join("files");
    fs::rename(&files, root(a).join("saved")).unwrap();
    std::os::unix::fs::symlink(root(b).join("files"), &files).unwrap();
    assert!(Personal::enter(&auth, &owner, a, &alice, &base, &LIVE).is_err());
    fs::remove_dir_all(dir).unwrap();
}

#[test]
fn concurrent_entry_and_restart() {
    use std::{io::Write, process::Command};
    const CHILD: &str = "VIS_TEST_PERSONAL_WORKER";
    let (_, dir) = crate::host::runtime::scratch::create("vis-race-").unwrap();
    let dir = dir.canonicalize().unwrap();
    if let Ok(worker) = std::env::var(CHILD) {
        assert!(matches!(worker.as_str(), "one" | "two" | "restart"));
        let parent = std::env::current_dir().unwrap();
        let gateway = history(Kind::Gateway, 1, 2);
        let bob = Parties {
            gateway: &gateway,
            human: &history(Kind::Human, 3, 4),
            client: &history(Kind::Client, 5, 6),
        };
        fs::write(dir.join("host-slot"), empty_seal()).unwrap();
        let mut db = ledger(&dir).unwrap();
        let mut registry = host(&gateway);
        let b = enroll(&mut db, &mut registry, &bob, 5);
        let auth = Authority::new(db, registry);
        let first = restart::login(&auth, &bob, 5, 0, None);
        let project =
            Personal::enter(&auth, &first, b, &bob, &parent.join("projects"), &LIVE).unwrap();
        fs::File::create_new(parent.join(worker))
            .unwrap()
            .write_all(project.id.as_bytes())
            .unwrap();
    } else {
        private(&dir.join("projects"));
        let launch = |name: &str| {
            Command::new(std::env::current_exe().unwrap())
                .current_dir(&dir)
                .args([
                    "--exact",
                    concat!(module_path!(), "::concurrent_entry_and_restart")
                        .split_once("::")
                        .unwrap()
                        .1,
                ])
                .env(CHILD, name)
                .spawn()
                .unwrap()
        };
        for mut child in [launch("one"), launch("two")] {
            assert!(child.wait().unwrap().success());
        }
        assert!(launch("restart").wait().unwrap().success());
        let id = fs::read(dir.join("one")).unwrap();
        assert_eq!(id, fs::read(dir.join("two")).unwrap());
        assert_eq!(id, fs::read(dir.join("restart")).unwrap());
    }
    fs::remove_dir_all(dir).unwrap();
}

#[test]
fn a_returning_identity_gets_a_new_personal_namespace() {
    council::with_clients(|clients| {
        let (_, dir) = crate::host::runtime::scratch::create("vis-personal-return-").unwrap();
        let base = dir.canonicalize().unwrap();
        let main = base.join("main");
        private(&main);
        let store = SqliteStore::open(&main).unwrap();
        let client = || clients.client(1);
        let enter = |policy: Limits| {
            let c = client();
            Personal::enter_files(
                c.authority,
                c.credential,
                c.target,
                c.parties,
                &base,
                &policy,
            )
            .unwrap()
        };
        let project = |policy: Limits| {
            let c = client();
            Personal::enter(
                c.authority,
                c.credential,
                c.target,
                c.parties,
                &base,
                &policy,
            )
            .unwrap()
        };
        let original = enter(LIVE);
        let old_project = project(LIVE);
        let old_pin = original.main_pin(&base);
        let old_root = old_pin.files().unwrap();
        let old_row = old_pin.row(&store).unwrap();
        fs::write(old_root.join("private"), b"prior admission").unwrap();
        let old_session =
            Personal::create_session(client(), &base, &LIVE, &old_project.id).unwrap();

        let returning = Limits {
            serial: 2,
            returning: true,
            ..LIVE
        };
        let fresh = enter(returning);
        let new_project = project(returning);
        let new_pin = fresh.main_pin(&base);
        let new_root = new_pin.files().unwrap();
        let new_row = new_pin.row(&store).unwrap();
        assert_ne!(old_root, new_root);
        assert_ne!(old_row, new_row);
        assert_ne!(original.owner_pin(), fresh.owner_pin());
        assert_ne!(old_project, new_project);
        assert_eq!(
            fs::read(old_root.join("private")).unwrap(),
            b"prior admission"
        );
        assert!(fs::read_dir(&new_root).unwrap().next().is_none());
        assert!(Personal::sessions(client(), &base, &returning, &old_project.id, 0).is_err());
        assert_eq!(
            Personal::sessions(client(), &base, &returning, &new_project.id, 0)
                .unwrap()
                .total,
            0
        );
        assert!(
            Personal::session_title(client(), &base, &returning, &new_project.id, &old_session)
                .is_err()
        );
        assert_eq!(
            enter(returning).main_pin(&base).row(&store).unwrap(),
            new_row
        );
        store
            .project_create(&vis_store::NewProject {
                owner_id: Some(new_row.clone()),
                root: Some(new_root.to_str().unwrap().into()),
                name: "Personal".into(),
                ..Default::default()
            })
            .unwrap();
        drop(store);
        let store = SqliteStore::open(&main).unwrap();
        let target = client().target;
        let membership = returning.active(target.gateway, target.human).unwrap();
        let existing = crate::identity_files::bootstrap::personal::MainPin::existing;
        assert_eq!(
            existing(&base, target.gateway, target.human, membership, &store).unwrap(),
            (new_root, new_row)
        );
        assert!(
            existing(
                &base,
                target.gateway,
                target.human,
                Membership {
                    returning: false,
                    ..membership
                },
                &store
            )
            .is_err()
        );
        drop(store);
        fs::remove_dir_all(base).unwrap();
    });
}

#[tokio::test]
async fn restart_binds_existing_member_files_before_the_first_request() {
    use crate::{
        client_proof::site::{projects::Projects, seats::Seats},
        host::runtime::member,
        store::{backend::Backend, project_admin::ProjectAdmin},
    };
    let (_, dir) = crate::host::runtime::scratch::create("vis-seat-").unwrap();
    let dir = dir.canonicalize().unwrap();
    let base = dir.join("personal");
    let main = dir.join("main");
    private(&base);
    private(&main);
    private(&dir.join("council"));
    member::reserve(&base).unwrap();
    let mut setup = None;
    council::with_clients(|clients| {
        let c = clients.client(1);
        let files =
            Personal::enter_files(c.authority, c.credential, c.target, c.parties, &base, &LIVE)
                .unwrap();
        let pin = files.main_pin(&base);
        let row = pin.row(&SqliteStore::open(&main).unwrap()).unwrap();
        setup = Some((c.target, pin.files().unwrap(), row));
    });
    let (target, files, row) = setup.unwrap();
    let (store, admin, worker) =
        ProjectAdmin::fixture(Backend::SqliteMemory, dir.clone(), target.gateway)
            .await
            .unwrap();
    let projects = Projects::start(store, admin).await.unwrap();
    let db = SqliteStore::open(&main).unwrap();
    let live = LIVE.active(target.gateway, target.human).unwrap();
    let existing = |membership| {
        crate::identity_files::bootstrap::personal::MainPin::existing(
            &base,
            target.gateway,
            target.human,
            membership,
            &db,
        )
    };
    assert!(existing(live).is_err());
    db.project_create(&vis_store::NewProject {
        owner_id: Some(row.clone()),
        root: Some(files.to_str().unwrap().into()),
        name: "Personal".into(),
        ..Default::default()
    })
    .unwrap();
    assert!(
        existing(Membership {
            admission: [2; 32],
            ..live
        })
        .is_err()
    );
    assert!(
        existing(Membership {
            role: Role::Guest,
            ..live
        })
        .is_err()
    );
    let swapped = files.with_file_name("original");
    fs::rename(&files, &swapped).unwrap();
    private(&files);
    assert!(existing(live).is_err());
    fs::remove_dir(&files).unwrap();
    fs::rename(&swapped, &files).unwrap();
    drop(db);
    let seats = Seats::new(
        &projects,
        crate::client_proof::site::council::MainStore::Remote(main),
    );
    seats
        .restore(&base, target.gateway, vec![(target.human, live)])
        .unwrap();
    assert!(
        member::bind(&files, "different-row").is_err(),
        "missing binding at startup"
    );
    member::bind(&files, &row).unwrap();
    drop((seats, projects));
    worker.join().unwrap();
    fs::remove_dir_all(dir).unwrap();
}

#[tokio::test]
async fn changed_personal_note_cannot_publish_after_review() {
    use crate::store::{
        backend::Backend,
        project_admin::{ProjectAdmin, Right},
    };
    use std::{fs::File, os::unix::fs::FileExt};

    let (_, dir) = crate::host::runtime::scratch::create("vis-note-review-").unwrap();
    let base = dir.join("personal");
    private(&base);
    private(&dir.join("council"));
    let mut setup = None;
    council::with_people(|clients, people| {
        let c = clients.client(1);
        let personal =
            Personal::enter_files(c.authority, c.credential, c.target, c.parties, &base, &LIVE)
                .unwrap();
        let files = base
            .join(session::label(c.target.gateway, c.target.human))
            .join("files");
        setup = Some((c.target.gateway, people[1], personal, files));
    });
    let (gateway, owner, personal, files) = setup.unwrap();
    let (store, mut admin, worker) =
        ProjectAdmin::fixture(Backend::SqliteMemory, dir.clone(), gateway)
            .await
            .unwrap();
    admin
        .protect_personal(File::open(&base).unwrap())
        .await
        .unwrap();
    let project = admin.bind_personal(personal).await.unwrap();
    let pin = admin
        .grant(
            owner,
            &project,
            vec![(Right::Read, u64::MAX), (Right::Write, u64::MAX)],
        )
        .await
        .unwrap();
    store
        .call(move |mut requests| {
            council::with_clients(|clients| {
                let owner = || clients.client(1);
                let name = requests
                    .save_attachment(TextFormat::Text, owner(), &project, &pin, "before")
                    .unwrap();
                let preview = |requests: &mut crate::store::project_admin::Requests<'_>| {
                    requests
                        .file_size(owner(), &project, &pin, &name)
                        .unwrap()
                        .preview(requests, owner())
                        .unwrap()
                };
                let note = preview(&mut requests);
                let mut shown = None;
                note.review(&mut requests, owner(), |text| shown = Some(text.to_owned()))
                    .unwrap();
                assert_eq!(shown.as_deref(), Some("before"));
                // Overwrite in place, keeping the inode and length unchanged.
                File::options()
                    .write(true)
                    .open(files.join(&name))
                    .unwrap()
                    .write_all_at(b"edited", 0)
                    .unwrap();
                assert!(
                    note.publish(&mut requests, owner(), |_| panic!("published stale note"))
                        .is_err()
                );
                let mut fresh = None;
                preview(&mut requests)
                    .publish(&mut requests, owner(), |text| fresh = Some(text))
                    .unwrap();
                assert_eq!(fresh.as_deref(), Some("edited"));
            });
            Ok(())
        })
        .await
        .unwrap();
    drop((store, admin));
    worker.join().unwrap();
    fs::remove_dir_all(dir).unwrap();
}

#[tokio::test]
async fn withdrawing_analytics_keeps_personal_notes_private_and_writable() {
    use crate::store::{
        backend::Backend,
        project_admin::{ProjectAdmin, Right::*},
    };
    use std::fs::File;
    let (_, dir) = crate::host::runtime::scratch::create("vis-project-notes-").unwrap();
    let dir = dir.canonicalize().unwrap();
    let base = dir.join("personal");
    private(&base);
    private(&dir.join("council"));
    let analytics = "11111111-2222-4333-8444-555555555555";
    let shared = dir.join("analytics");
    private(&shared);
    fs::write(shared.join("report"), "42").unwrap();
    let mut setup = None;
    council::with_people(|clients, people| {
        let c = clients.client(1);
        let personal =
            Personal::enter_files(c.authority, c.credential, c.target, c.parties, &base, &LIVE)
                .unwrap();
        let files = base
            .join(session::label(c.target.gateway, c.target.human))
            .join("files");
        setup = Some((c.target.gateway, people, personal, files));
    });
    let (gateway, people, personal, files) = setup.unwrap();
    File::open(&base).unwrap().try_lock().unwrap();
    let (store, mut admin, worker) =
        ProjectAdmin::fixture(Backend::SqliteMemory, dir.clone(), gateway)
            .await
            .unwrap();
    assert!(
        admin
            .bind_root(analytics, File::open(&dir).unwrap())
            .await
            .is_err()
    );
    admin
        .protect_personal(File::open(&base).unwrap())
        .await
        .unwrap();
    assert!(
        admin
            .protect_personal(File::open(&shared).unwrap())
            .await
            .is_err()
    );
    assert!(
        admin
            .bind_root(analytics, File::open(&files).unwrap())
            .await
            .is_err()
    );
    admin
        .bind_root(analytics, File::open(&shared).unwrap())
        .await
        .unwrap();
    let personal = admin.bind_personal(personal).await.unwrap();
    let alias = "11111111-2222-4333-8444-555555555556";
    for path in [
        &dir,
        &base,
        &files,
        &files.parent().unwrap().join("sessions"),
    ] {
        assert!(
            admin
                .bind_root(alias, File::open(path).unwrap())
                .await
                .is_err(),
            "Personal overlap"
        );
    }
    assert!(
        admin
            .grant(people[0], &personal.to_uppercase(), vec![(Read, u64::MAX)])
            .await
            .is_err()
    );
    assert!(
        admin
            .grant(people[0], &personal, vec![(Read, u64::MAX)])
            .await
            .is_err()
    );
    assert!(
        admin
            .appoint(people[1], &personal, u64::MAX, vec![])
            .await
            .is_err()
    );
    assert!(
        admin
            .grant(people[1], &personal, vec![(Share, u64::MAX)])
            .await
            .is_err()
    );
    let own = admin
        .grant(
            people[1],
            &personal,
            vec![(Read, u64::MAX), (Write, u64::MAX)],
        )
        .await
        .unwrap();
    let read = admin
        .grant(people[1], analytics, vec![(Read, u64::MAX)])
        .await
        .unwrap();
    let project = personal.clone();
    let pin = own.clone();
    check_project_picker(&store, analytics, personal.clone(), read.clone(), &shared).await;
    assert_eq!(fs::read_dir(&files).unwrap().count(), 1);
    let stale = read.clone();
    let (note, pending) = store
        .call(move |mut requests| {
            let mut result = None;
            council::with_clients(|clients| {
                let bob = || clients.client(1);
                let alice = || clients.client(0);
                assert!(
                    requests
                        .save_attachment(TextFormat::Text, bob(), &project, &pin, "a\0b")
                        .is_err()
                );
                assert!(
                    requests
                        .save_attachment(
                            TextFormat::Text,
                            bob(),
                            &project,
                            &pin,
                            &"x".repeat(2 * 1024 * 1024 + 1)
                        )
                        .is_err()
                );
                let note = requests
                    .save_attachment(TextFormat::Text, bob(), &project, &pin, "private")
                    .unwrap();
                assert!(requests.file_size(alice(), &project, &pin, &note).is_err());
                assert!(requests.file_names(alice(), &project, &pin, "").is_err());
                assert!(
                    requests
                        .save_attachment(TextFormat::Text, alice(), &project, &pin, "foreign")
                        .is_err()
                );
                assert!(
                    requests
                        .save_attachment(TextFormat::Text, bob(), analytics, &pin, "wrong project")
                        .is_err()
                );
                assert!(
                    requests
                        .save_attachment(TextFormat::Text, bob(), analytics, &read, "read only")
                        .is_err()
                );
                assert!(requests.execution(&bob(), analytics, &read).is_err());
                assert!(
                    requests
                        .file_size(bob(), analytics, &read, "../personal")
                        .is_err()
                );
                let preview = |requests: &mut crate::store::project_admin::Requests<'_>| {
                    requests
                        .file_size(bob(), analytics, &read, "report")
                        .unwrap()
                        .preview(requests, bob())
                        .unwrap()
                };
                let mut value = None;
                preview(&mut requests)
                    .publish(&mut requests, bob(), |v| value = Some(v))
                    .unwrap();
                assert_eq!(value.as_deref(), Some("42"));
                result = Some((note, preview(&mut requests)));
            });
            Ok(result.unwrap())
        })
        .await
        .unwrap();
    assert_eq!(fs::read_to_string(files.join(&note)).unwrap(), "private");
    assert_eq!(fs::read_dir(&shared).unwrap().count(), 1);
    admin.withdraw(people[1], analytics).await.unwrap();
    let project = personal.clone();
    let pin = own.clone();
    store
        .call(move |mut requests| {
            council::with_clients(|clients| {
                let bob = || clients.client(1);
                assert!(
                    pending
                        .publish(&mut requests, bob(), |_| panic!("stale read"))
                        .is_err()
                );
                assert!(
                    requests
                        .file_size(bob(), analytics, &stale, "report")
                        .is_err()
                );
                let next = requests
                    .save_attachment(TextFormat::Text, bob(), &project, &pin, "result")
                    .unwrap();
                assert_ne!(next, note);
                let mut value = None;
                requests
                    .file_size(bob(), &project, &pin, &next)
                    .unwrap()
                    .preview(&mut requests, bob())
                    .unwrap()
                    .publish(&mut requests, bob(), |v| value = Some(v))
                    .unwrap();
                assert_eq!(value.as_deref(), Some("result"));
                clients.logout(1);
                assert!(
                    requests
                        .save_attachment(TextFormat::Text, bob(), &project, &pin, "logged out")
                        .is_err()
                );
            });
            Ok(())
        })
        .await
        .unwrap();
    let renewed = admin
        .grant(people[1], &personal, vec![(Write, u64::MAX)])
        .await
        .unwrap();
    let project = personal.clone();
    let current = renewed.clone();
    store
        .call(move |mut requests| {
            council::with_clients(|clients| {
                let bob = || clients.client(1);
                assert!(
                    requests
                        .save_attachment(TextFormat::Text, bob(), &project, &own, "stale")
                        .is_err()
                );
                let name = requests
                    .save_attachment(TextFormat::Text, bob(), &project, &current, "write only")
                    .unwrap();
                assert!(
                    requests
                        .file_size(bob(), &project, &current, &name)
                        .is_err()
                );
            });
            Ok(())
        })
        .await
        .unwrap();
    admin.detach_root(&personal).await.unwrap();
    assert!(
        admin
            .grant(people[0], &personal, vec![(Read, u64::MAX)])
            .await
            .is_err()
    );
    assert!(
        admin
            .bind_root(alias, File::open(&files).unwrap())
            .await
            .is_err()
    );
    store
        .call(move |mut requests| {
            council::with_clients(|clients| {
                assert!(
                    requests
                        .save_attachment(
                            TextFormat::Text,
                            clients.client(1),
                            &personal,
                            &renewed,
                            "detached"
                        )
                        .is_err()
                );
            });
            Ok(())
        })
        .await
        .unwrap();
    assert_eq!(fs::read_dir(&files).unwrap().count(), 4);
    drop((store, admin));
    worker.join().unwrap();
    fs::remove_dir_all(dir).unwrap();
}

async fn check_project_picker(
    store: &crate::store::project_admin::ProjectStore,
    analytics: &'static str,
    personal_id: String,
    selected: crate::store::project_admin::Pin,
    shared: &Path,
) {
    let report = shared.join("report");
    store
        .call(move |mut requests| {
            council::with_clients(|mut clients| {
                let file = || clients.client(1);
                let names = requests
                    .file_names(file(), analytics, &selected, "")
                    .unwrap();
                let suggestions = requests
                    .file_suggestions(file(), analytics, &selected, "rep")
                    .unwrap();
                let stat = requests
                    .file_size(file(), analytics, &selected, "report")
                    .unwrap();
                let download = requests
                    .file_size(file(), analytics, &selected, "report")
                    .unwrap()
                    .download(&mut requests, file())
                    .unwrap();
                use crate::store::project_admin::picker::{Picker, Query::*, Reply};
                let mut picker = Picker::default();
                let id = picker.select(&mut requests, file(), analytics).unwrap();
                let c = file();
                let resumed = c
                    .authority
                    .resume(c.target, c.parties, c.credential.ticket())
                    .unwrap();
                let same = || crate::client_proof::authority::Client {
                    credential: &resumed,
                    ..c
                };
                let mut ask = |query| {
                    let mut value = None;
                    picker
                        .request(&mut requests, same(), analytics, &id, query, |reply| {
                            value = Some(reply)
                        })
                        .unwrap();
                    value.unwrap()
                };
                for query in [Search(""), Search("port"), Suggest("rep")] {
                    assert!(matches!(ask(query),Reply::Names(v, false) if v==["report"]));
                }
                assert!(matches!(ask(Size("report")), Reply::Size(2)));
                assert!(matches!(ask(Preview("report")),Reply::Preview(v) if v=="42"));
                let denied = |_| panic!("picker published denied data");
                for (project, key, path) in [
                    (analytics, id.as_str(), "../report"),
                    (analytics, "guess", "report"),
                    (&personal_id, &id, "report"),
                    (analytics, &id, "missing"),
                    (analytics, &id, "report\n"),
                ] {
                    assert!(matches!(
                        picker.request(&mut requests, file(), project, key, Size(path), denied),
                        Err(vis_store::Error::Closed)
                    ));
                }
                let issue = |picker: &mut Picker,
                             requests: &mut crate::store::project_admin::Requests<'_>,
                             id: &str| {
                    let mut key = None;
                    picker
                        .request(
                            requests,
                            file(),
                            analytics,
                            id,
                            Prepare("report"),
                            |reply| {
                                if let Reply::Ticket(v) = reply {
                                    key = Some(v)
                                }
                            },
                        )
                        .unwrap();
                    key.unwrap()
                };
                let key = issue(&mut picker, &mut requests, &id);
                let mut bytes = None;
                picker
                    .request(
                        &mut requests,
                        same(),
                        analytics,
                        &id,
                        Redeem(&key),
                        |reply| {
                            if let Reply::Bytes(v) = reply {
                                bytes = Some(v)
                            }
                        },
                    )
                    .unwrap();
                assert_eq!(bytes.unwrap(), b"42");
                assert!(
                    picker
                        .request(&mut requests, file(), analytics, &id, Redeem(&key), denied)
                        .is_err()
                );
                let key = issue(&mut picker, &mut requests, &id);
                picker.expire();
                assert!(
                    picker
                        .request(&mut requests, file(), analytics, &id, Redeem(&key), denied)
                        .is_err()
                );
                let key = issue(&mut picker, &mut requests, &id);
                fs::write(&report, "changed").unwrap();
                assert!(
                    picker
                        .request(&mut requests, file(), analytics, &id, Redeem(&key), denied)
                        .is_err()
                );
                fs::write(&report, "42").unwrap();
                let key = issue(&mut picker, &mut requests, &id);
                assert!(
                    picker
                        .request(
                            &mut requests,
                            file(),
                            analytics,
                            &id,
                            SaveAttachment(TextFormat::Text, "forbidden"),
                            denied
                        )
                        .is_err()
                );
                let own = picker.select(&mut requests, file(), &personal_id).unwrap();
                assert!(
                    picker
                        .request(
                            &mut requests,
                            file(),
                            &personal_id,
                            &id,
                            SaveAttachment(TextFormat::Text, "stale"),
                            denied
                        )
                        .is_err()
                );
                let mut saved = None;
                picker
                    .request(
                        &mut requests,
                        same(),
                        &personal_id,
                        &own,
                        SaveAttachment(TextFormat::Text, "result"),
                        |reply| {
                            if let Reply::Saved(name) = reply {
                                saved = Some(name)
                            }
                        },
                    )
                    .unwrap();
                let mut value = None;
                picker
                    .request(
                        &mut requests,
                        file(),
                        &personal_id,
                        &own,
                        Preview(&saved.unwrap()),
                        |reply| {
                            if let Reply::Preview(text) = reply {
                                value = Some(text)
                            }
                        },
                    )
                    .unwrap();
                assert_eq!(value.as_deref(), Some("result"));
                let next = picker.select(&mut requests, file(), analytics).unwrap();
                assert!(
                    picker
                        .request(&mut requests, file(), analytics, &id, Search(""), denied)
                        .is_err()
                );
                assert!(
                    picker
                        .request(
                            &mut requests,
                            file(),
                            analytics,
                            &next,
                            Redeem(&key),
                            denied
                        )
                        .is_err()
                );
                assert!(
                    picker
                        .request(
                            &mut requests,
                            clients.client(0),
                            analytics,
                            &next,
                            Search(""),
                            denied
                        )
                        .is_err()
                );
                assert!(
                    picker
                        .select(&mut requests, clients.client(0), &personal_id)
                        .is_err()
                );
                let id = picker.select(&mut requests, file(), analytics).unwrap();
                let key = issue(&mut picker, &mut requests, &id);
                clients.login_again(1, 9);
                assert!(
                    picker
                        .request(
                            &mut requests,
                            clients.client(1),
                            analytics,
                            &id,
                            Redeem(&key),
                            denied
                        )
                        .is_err()
                );
                let bob = || clients.client(1);
                assert!(
                    names
                        .publish(&mut requests, bob(), |_, _| panic!("listing crossed login"))
                        .is_err()
                );
                assert!(
                    suggestions
                        .publish(&mut requests, bob(), |_, _| panic!(
                            "suggestion crossed login"
                        ))
                        .is_err()
                );
                assert!(stat.preview(&mut requests, bob()).is_err());
                assert!(
                    download
                        .publish(&mut requests, bob(), |_| panic!("bytes crossed login"))
                        .is_err()
                );
                assert!(
                    requests
                        .file_size(bob(), analytics, &selected, "report")
                        .is_ok()
                );
            });
            Ok(())
        })
        .await
        .unwrap();
}
