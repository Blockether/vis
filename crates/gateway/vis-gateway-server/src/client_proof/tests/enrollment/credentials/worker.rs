use super::*;
use crate::client_proof::{
    authority::Authority,
    session::{Members, Sessions, provision as owner_row},
    worker::{Caller, Grant, Policy, Worker},
};
use std::{
    cell::Cell,
    fs,
    path::{Path, PathBuf},
    process::Command,
};
use vis_guest::jail::Jail;
use vis_store::NewSession;
use vis_store_sqlite::SqliteStore;
struct HostPolicy {
    gateway: IdentityId,
    owners: [(IdentityId, String); 2],
    entry: PathBuf,
    active: Cell<bool>,
    revision: Cell<u8>,
    moved: Cell<bool>,
}
impl Members for HostPolicy {
    fn owner(&self, gateway: IdentityId, human: IdentityId) -> Result<String, Invalid> {
        if gateway != self.gateway {
            return Err(Invalid);
        }
        self.owners
            .iter()
            .find(|(id, _)| *id == human)
            .map(|(_, row)| row.clone())
            .ok_or(Invalid)
    }
}
impl Policy for HostPolicy {
    fn execution(&self, t: Target, _: &str) -> Result<Grant, Invalid> {
        if !self.active.get() {
            return Err(Invalid);
        }
        let project = if (t.human == self.owners[0].0) ^ self.moved.get() {
            "11111111-2222-4333-8444-555555555555"
        } else {
            "11111111-2222-4333-8444-555555555556"
        };
        Ok(Grant {
            project: project.into(),
            generation: [self.revision.get(); 32],
            entry: self.entry.clone(),
        })
    }
}
fn probe(dir: &Path, entry: &Path) {
    let source = dir.join("probe.c");
    let outside = dir.join("private");
    fs::write(&outside, b"private").unwrap();
    fs::write(
        &source,
        r#"
#include <fcntl.h>
#include <stdlib.h>
#include <unistd.h>
#include <errno.h>
int main(void) {
    if (getenv("HOME")) return 1;
    int file = open("workspace", O_CREAT | O_EXCL | O_WRONLY, 0600);
    if (file < 0 || write(file, "ok", 2)!=2 || close(file)) return 2;
    if (open("workspace", O_RDONLY)<0) return 3;
    if (open(PRIVATE_FILE,O_RDONLY)>=0 || (errno!=EPERM && errno!=EACCES)) return 4;
    if (open(PRIVATE_FILE,O_WRONLY)>=0 || (errno!=EPERM && errno!=EACCES)) return 5;
    if (fork()>=0 || (errno!=EPERM && errno!=EACCES)) return 6;
    char c; int n, count=0;
    while ((n=read(0,&c,1))>0) count++;
    if(count==2) { sleep(5); return 0; }
    while(count-->0) if(write(1,"x",1)!=1) return 7;
    return n!=0 || write(1,"x",1)!=1;
}
"#,
    )
    .unwrap();
    assert!(
        Command::new("/usr/bin/cc")
            .arg(source)
            .arg(format!("-DPRIVATE_FILE={:?}", outside))
            .arg("-o")
            .arg(entry)
            .status()
            .unwrap()
            .success()
    );
}
#[test]
fn requires_live_owner_and_project() {
    exercise(None);
}
#[test]
#[ignore = "requires pinned VIS_JAIL_TEST_RESOURCES and macOS cc"]
fn real_private_worker() {
    exercise(Some(
        std::env::var_os("VIS_JAIL_TEST_RESOURCES").unwrap().into(),
    ));
}
fn exercise(resources: Option<PathBuf>) {
    let (_, dir) = crate::host::runtime::scratch::create("vis-worker-").unwrap();
    let gateway = history(Kind::Gateway, 1, 2);
    let alice = Parties {
        gateway: &gateway,
        human: &history(Kind::Human, 3, 4),
        client: &history(Kind::Client, 5, 6),
    };
    let bob = Parties {
        gateway: &gateway,
        human: &history(Kind::Human, 7, 8),
        client: &history(Kind::Client, 9, 10),
    };
    fs::write(dir.join("host-slot"), empty_seal()).unwrap();
    let mut db = ledger(&dir).unwrap();
    let mut registry = host(&gateway);
    let a = enroll(&mut db, &mut registry, &alice, 5);
    let b = target(&bob, Surface::Native);
    let e = Enrollment::issue(b, [9; 32], &bob, &registry).unwrap();
    let human = sign(&e, b.human, 7, Purpose::ClientEnrollment);
    let proof = sign(&e, b.client, 9, Purpose::ClientProof);
    e.finish(b, &bob, &mut registry, &human, &proof).unwrap();
    provision(&mut db, registry.rows.last().unwrap()).unwrap();
    let auth = Authority::new(db, registry);
    let first = restart::login(&auth, &alice, 5, 0, None);
    let second = restart::login(&auth, &bob, 9, 0, None);
    let store = SqliteStore::open(dir.join("sessions")).unwrap();
    let policy = HostPolicy {
        gateway: a.gateway,
        owners: [a, b].map(|t| (t.human, owner_row(&store, t.gateway, t.human).unwrap())),
        entry: dir.join("probe"),
        active: Cell::new(false),
        revision: Cell::new(1),
        moved: Cell::new(false),
    };
    let sessions = Sessions {
        authority: &auth,
        store: &store,
        members: &policy,
    };
    let input = NewSession {
        root: dir.to_str().unwrap().into(),
        ..Default::default()
    };
    let sid = sessions.create(&first, a, &alice, &input).unwrap();
    let other = sessions.create(&second, b, &bob, &input).unwrap();
    let left = Caller {
        target: a,
        credential: &first,
        parties: &alice,
    };
    let right = Caller {
        target: b,
        credential: &second,
        parties: &bob,
    };
    assert!(Worker::bind(&sessions, &policy, &left, &sid).is_err());
    policy.active.set(true);
    assert!(Worker::bind(&sessions, &policy, &right, &sid).is_err());
    assert!(Worker::bind(&sessions, &policy, &left, &other).is_err());
    let mut l = Worker::bind(&sessions, &policy, &left, &sid).unwrap();
    let mut r = Worker::bind(&sessions, &policy, &right, &other).unwrap();
    assert!(Jail::load(&dir, &dir).is_err());
    if let Some(resources) = resources {
        probe(&dir, &policy.entry);
        let jail = Jail::load(&resources, &dir).unwrap();
        assert_eq!(&**l.step(&left, &jail).unwrap(), b"x");
        assert!(l.step(&right, &jail).is_err());
        assert!(r.step(&left, &jail).is_err());
        assert_eq!(&**l.step(&left, &jail).unwrap(), b"xx");
        assert_eq!(&**r.step(&right, &jail).unwrap(), b"x");
        let start = std::time::Instant::now();
        assert!(l.step(&left, &jail).is_err());
        assert!(start.elapsed() < std::time::Duration::from_secs(4));
        policy.moved.set(true);
        assert!(l.step(&left, &jail).is_err());
        let mut moved = Worker::bind(&sessions, &policy, &left, &sid).unwrap();
        assert_eq!(&**moved.step(&left, &jail).unwrap(), b"x");
        policy.revision.set(2);
        assert!(moved.step(&left, &jail).is_err());
        policy.active.set(false);
        assert!(r.step(&right, &jail).is_err());
    }
    drop(store);
    drop(auth);
    fs::remove_dir_all(dir).unwrap();
}
