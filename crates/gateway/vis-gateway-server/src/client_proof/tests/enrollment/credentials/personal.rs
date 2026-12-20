use super::*;
use crate::{
    client_proof::{authority::Authority, session},
    identity_files::bootstrap::personal::{Membership, Personal, Policy},
};
use std::{fs, os::unix::fs::DirBuilderExt, path::Path};
use vis_gateway_core::membership::Role;
use vis_store::{NavigationStore, NewSession, SessionStore};
use vis_store_sqlite::SqliteStore;

#[derive(Clone, Copy)]
struct Limits {
    role: Role,
    serial: u8,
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
        })
    }
    fn reserve(&self, _: IdentityId, _: IdentityId, _: [u8; 32]) -> Result<(), Invalid> {
        self.quota.then_some(()).ok_or(Invalid)
    }
    fn isolated(&self, _: IdentityId, _: IdentityId, _: &Path) -> Result<(), Invalid> {
        self.isolated.then_some(()).ok_or(Invalid)
    }
}
const LIVE: Limits = Limits {
    role: Role::Member,
    serial: 1,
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
