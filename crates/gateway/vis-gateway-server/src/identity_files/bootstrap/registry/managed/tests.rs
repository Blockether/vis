use super::*;
use std::{
    fs,
    os::unix::fs::MetadataExt,
    sync::atomic::{AtomicBool, Ordering},
};

struct Host {
    member: Membership,
    grant: AtomicBool,
    withdraw: bool,
}

impl Host {
    fn new(role: Role, granted: bool) -> Self {
        Self {
            member: Membership {
                role,
                admission: [1; 32],
                returning: false,
            },
            grant: AtomicBool::new(granted),
            withdraw: false,
        }
    }
}

impl personal::Policy for Host {
    fn active(&self, _: IdentityId, _: IdentityId) -> Result<Membership, Invalid> {
        Ok(self.member)
    }
    fn reserve(&self, _: IdentityId, _: IdentityId, _: [u8; 32]) -> Result<(), Invalid> {
        Ok(())
    }
    fn isolated(&self, _: IdentityId, _: IdentityId, root: &Path) -> Result<(), Invalid> {
        for dir in personal::AREAS {
            assert_eq!(root.join(dir).metadata().unwrap().mode() & 0o777, 0o700);
        }
        if self.withdraw {
            self.grant.store(false, Ordering::SeqCst);
        }
        Ok(())
    }
}

impl Policy for Host {
    fn granted(&self, _: IdentityId, _: IdentityId, _: Membership) -> bool {
        self.grant.load(Ordering::SeqCst)
    }
}

fn actor() -> Actor {
    Actor {
        gateway: IdentityId::from_genesis(b"{}").unwrap(),
        human: IdentityId::from_genesis(br#"{"user":1}"#).unwrap(),
    }
}

fn run(base: &Path, host: &Host, request: Request<'_>) -> Result<Managed, Invalid> {
    let pins = lock(base)?;
    actor().resolve(&pins, base, host, request, || true)
}

#[test]
fn grant_is_explicit_and_never_extends_to_guest() {
    let (_, base) = crate::host::runtime::scratch::create("vis-managed-").unwrap();
    for role in [Role::Admin, Role::Member, Role::Guest] {
        assert!(run(&base, &Host::new(role, false), Request::Create("Demo")).is_err());
    }
    assert!(
        run(
            &base,
            &Host::new(Role::Guest, true),
            Request::Create("Demo")
        )
        .is_err()
    );
    assert_eq!(base.read_dir().unwrap().count(), 0);
    for role in [Role::Admin, Role::Member] {
        let mut host = Host::new(role, true);
        let project = run(&base, &host, Request::Create("Demo")).unwrap();
        let open = || Request::Open(&project.id);
        assert_eq!(run(&base, &host, open()).unwrap(), project);
        host.grant.store(false, Ordering::SeqCst);
        assert!(run(&base, &host, open()).is_err());
        host.grant.store(true, Ordering::SeqCst);
        host.member.admission = [2; 32];
        assert!(run(&base, &host, open()).is_err());
    }
    fs::remove_dir_all(base).unwrap();
}

#[test]
fn withdrawal_or_expired_proof_before_publish_leaves_no_pin() {
    let (_, base) = crate::host::runtime::scratch::create("vis-managed-").unwrap();
    let mut host = Host::new(Role::Member, true);
    host.withdraw = true;
    assert!(run(&base, &host, Request::Create("Demo")).is_err());
    let pins = lock(&base).unwrap();
    assert!(
        actor()
            .resolve(
                &pins,
                &base,
                &Host::new(Role::Owner, false),
                Request::Create("Demo"),
                || false
            )
            .is_err()
    );
    assert!(base.read_dir().unwrap().all(|e| e.unwrap().path().is_dir()));
    fs::remove_dir_all(base).unwrap();
}

#[test]
fn same_display_name_concurrently_creates_separate_private_projects() {
    let (_, base) = crate::host::runtime::scratch::create("vis-managed-").unwrap();
    let host = Host::new(Role::Owner, false);
    for value in [
        "",
        " ",
        ".",
        "..",
        "/tmp",
        "../Demo",
        "C:\\Demo",
        "file:Demo",
        "a\0b",
        &"a".repeat(256),
    ] {
        assert!(run(&base, &host, Request::Create(value)).is_err());
        assert!(run(&base, &host, Request::Open(value)).is_err());
    }
    assert_eq!(base.read_dir().unwrap().count(), 0);
    let [one, two] = std::thread::scope(|s| {
        let jobs =
            [(); 2].map(|()| s.spawn(|| run(&base, &host, Request::Create("Demo")).unwrap()));
        jobs.map(|job| job.join().unwrap())
    });
    assert_ne!(one.id, two.id);
    assert!(!base.join("Demo").exists());
    for project in [&one, &two] {
        assert_eq!(
            run(&base, &host, Request::Open(&project.id)).unwrap(),
            *project
        );
    }
    let mut roots = 0;
    for entry in base.read_dir().unwrap() {
        let root = entry.unwrap().path();
        if root.is_dir() {
            roots += 1;
            assert_eq!(root.metadata().unwrap().mode() & 0o777, 0o700);
            assert_eq!(root.join("files").read_dir().unwrap().count(), 0);
            fs::rename(root.join("files"), root.join("original")).unwrap();
            personal::create(&root.join("files")).unwrap();
        }
    }
    assert_eq!(roots, 2);
    for project in [&one, &two] {
        assert!(run(&base, &host, Request::Open(&project.id)).is_err());
    }
    fs::remove_dir_all(base).unwrap();
}

#[test]
fn managed_creation_accepts_only_a_name() {
    use serde_json::json;
    let parse = |value| requested_name(&serde_json::to_vec(&value).unwrap());
    assert_eq!(
        parse(json!({"createManaged":{"name":"Analysis"}})).unwrap(),
        "Analysis"
    );
    for invalid in [
        json!([{"name":"Analysis"}]),
        json!({"createManaged":["Analysis"]}),
        json!({"createManaged":{"name":"Analysis"},"role":"Owner"}),
    ] {
        assert!(parse(invalid).is_err());
    }
    for field in ["path", "owner", "role", "id"] {
        assert!(parse(json!({"createManaged":{"name":"Analysis", (field):"other"}})).is_err());
    }
    assert!(requested_name(br#"{"createManaged":{"name":"A","name":"B"}}"#).is_err());
}
