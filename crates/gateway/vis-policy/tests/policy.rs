// The Windows host uses a separate folder model, not Unix path grants.
#![cfg(not(windows))]

use std::path::Path;
use vis_policy::{
    Access, Egress, Grants, Policy, Profile, Refusal, Rule, Scope, WorkerPaths,
    extension_grant_permitted,
};

fn literal(path: &str) -> Rule {
    Rule::literal(path.into()).unwrap()
}
const fn setup() -> (&'static str, &'static str) {
    ("/work/main", "/session/scratch")
}

#[test]
fn host_doors_apply_roots_denies_scope_and_search_rules() {
    let (main, scratch) = setup();
    let scope = Scope {
        root: Path::new(main),
        scratch: Some(Path::new(scratch)),
    };
    let blocked = Rule::glob(main.into(), "secret*.txt").unwrap();
    let policy = Policy {
        enabled: true,
        read_only: vec!["/books".into()],
        process_read: vec!["/toolchain".into()],
        no_search: vec!["/books".into()],
        deny_read: vec![blocked.clone()],
        ..Policy::default()
    };
    let refuse = |path, access, held| policy.file_refusal(scope, Path::new(path), access, held);
    assert_eq!(
        refuse("/work/main/secret1.txt", Access::Write, false),
        Some(Refusal::DenyRead(&blocked))
    );
    assert_eq!(
        refuse("/work/main/secret1.txt", Access::Read, true),
        Some(Refusal::Held)
    );
    assert_eq!(
        refuse("/work/main2/file", Access::Read, false),
        Some(Refusal::OutsideRoots)
    );
    assert_eq!(
        refuse("/toolchain/private", Access::Read, false),
        Some(Refusal::OutsideRoots)
    );
    assert_eq!(
        refuse("/books/ref", Access::Write, false),
        Some(Refusal::OutsideRoots)
    );
    assert_eq!(refuse("/books/ref", Access::Read, false), None);
    assert!(!policy.default_search(Path::new("/books")));
    assert!(!Policy::default().default_search(Path::new("/")));
}

#[test]
fn child_write_grant_keeps_other_roots_readable_and_does_not_expand_access() {
    let (main, scratch) = setup();
    let scope = Scope {
        root: Path::new(main),
        scratch: Some(Path::new(scratch)),
    };
    let parent = Policy {
        enabled: true,
        read_write: vec!["/work/two".into()],
        ..Policy::default()
    };
    let requested = Rule::glob(main.into(), "output/*.txt").unwrap();
    let child = parent.restrict(
        Grants {
            write: vec![requested, literal("/other")],
            ..Grants::default()
        },
        scope.root,
    );
    let refuse = |path, access| child.file_refusal(scope, Path::new(path), access, false);
    assert_eq!(refuse("/work/two/part", Access::Read), None);
    assert_eq!(refuse("/work/main/output/file.txt", Access::Write), None);
    assert_eq!(
        refuse("/work/main/output/file.md", Access::Write),
        Some(Refusal::WriteGrant)
    );
    assert_eq!(refuse("/other", Access::Write), Some(Refusal::OutsideRoots));
    assert_eq!(refuse("/session/scratch/keep", Access::Write), None);
    let profile = child
        .profile(
            &["/work/main".into(), "/work/three".into()],
            scope.scratch,
            Egress::Off,
        )
        .unwrap();
    assert!(
        profile
            .read_only
            .iter()
            .any(|p| p == Path::new("/work/three"))
    );
    assert!(
        !profile
            .read_write
            .iter()
            .any(|p| p == Path::new("/work/three"))
    );
}

#[test]
fn project_ceiling_and_worker_manifest_do_not_add_authority() {
    let parent = Policy {
        enabled: true,
        deny_read: vec![literal("/closed")],
        ..Policy::default()
    };
    let root = Path::new("/work");
    let mut candidate = parent.clone();
    candidate.keychain = true;
    assert!(parent.require_bounded(&candidate, root).is_err());
    candidate.keychain = false;
    candidate.network.allow_private = true;
    assert!(parent.require_bounded(&candidate, root).is_err());
    candidate.network.allow_private = false;
    candidate.deny_read.clear();
    assert!(parent.require_bounded(&candidate, root).is_err());
    assert!(!extension_grant_permitted(
        Path::new("/home/user"),
        Path::new("/home/user"),
        Path::new("/home/user/.vis")
    ));
    assert!(extension_grant_permitted(
        Path::new("/home/user/input"),
        Path::new("/home/user"),
        Path::new("/home/user/.vis")
    ));
    let host = WorkerPaths {
        run_directory: "/tmp/run".into(),
        boot_read_paths: vec!["/approved/boot".into()],
    };
    let mut requested = host.clone();
    requested.boot_read_paths.push("/other".into());
    assert!(
        Profile::default()
            .for_worker(&requested, &host, None)
            .is_err()
    );
    let profile = Profile::default().for_worker(&host, &host, None).unwrap();
    assert!(profile.unix_connect.is_empty());
    assert_eq!(profile.read_only, [Path::new("/approved/boot")]);
    assert_eq!(profile.read_write, [Path::new("/tmp/run")]);
}

#[test]
fn isolated_worker_profile_grants_only_approved_boot_and_scratch() {
    let root = Path::new("/approved/runtime");
    let host = WorkerPaths {
        run_directory: "/scratch/worker".into(),
        boot_read_paths: vec![root.join("bin"), root.join("lib")],
    };
    let mut request = host.clone();
    request.boot_read_paths.pop();
    let profile = Profile::for_isolated_worker(&request, &host, root).unwrap();
    assert_eq!(profile.read_only, [root.join("bin")]);
    assert_eq!(
        profile.read_write,
        std::slice::from_ref(&host.run_directory)
    );
    assert_eq!(profile.exec_root.as_deref(), Some(root));
    assert_eq!(profile.egress, Egress::Off);
    assert!(profile.inbound.is_empty());
    assert!(profile.unix_connect.is_empty());
    assert!(profile.unix_socket_dirs.is_empty());
    assert!(profile.exec_files.is_empty());
    assert!(!profile.keychain && !profile.landlock_shell && !profile.program && !profile.display);

    for path in [
        "/",
        "/approved",
        "/approved/runtime-extra",
        "/approved/runtime/../other",
        "relative",
    ] {
        let mut paths = host.clone();
        paths.boot_read_paths.push(path.into());
        assert!(Profile::for_isolated_worker(&request, &paths, root).is_err());
    }
    let mut widened = host.clone();
    widened.boot_read_paths.push(root.join("extra"));
    assert!(Profile::for_isolated_worker(&widened, &host, root).is_err());
    for path in [
        "/",
        "/approved",
        "/approved/runtime",
        "/approved/runtime/scratch",
        "relative",
    ] {
        let paths = WorkerPaths {
            run_directory: path.into(),
            ..host.clone()
        };
        assert!(Profile::for_isolated_worker(&paths, &paths, root).is_err());
    }
    assert!(Profile::for_isolated_worker(&request, &host, Path::new("/")).is_err());
    let other = WorkerPaths {
        run_directory: "/scratch/other".into(),
        ..request
    };
    assert!(Profile::for_isolated_worker(&other, &host, root).is_err());
}

#[test]
fn file_tools_apply_deny_rules_with_the_jail_off_and_read_only_roots_with_it_on() {
    let (main, _) = setup();
    let scope = Scope {
        root: Path::new(main),
        scratch: None,
    };
    let off = Policy {
        enabled: false,
        deny_read: vec![Rule::glob(main.into(), "**/.env*").unwrap()],
        deny_write: vec![literal("/work/main/deploy/production")],
        ..Policy::default()
    };
    let refused = |policy: &Policy, path: &str, access| {
        policy
            .file_refusal(scope, Path::new(path), access, false)
            .map(|r| r.to_string())
    };
    for path in ["/work/main/.env", "/work/main/sub/.env.local"] {
        assert!(refused(&off, path, Access::Read).is_some_and(|r| r.contains("deny_read")));
    }
    let production = "/work/main/deploy/production/app.cfg";
    assert_eq!(refused(&off, production, Access::Read), None);
    assert!(refused(&off, production, Access::Write).is_some_and(|r| r.contains("deny_write")));
    assert_eq!(refused(&off, "/elsewhere/file", Access::Write), None);

    let on = Policy {
        enabled: true,
        read_only: vec!["/books".into()],
        read_write: vec!["/cache".into()],
        ..off
    };
    assert_eq!(refused(&on, "/books/a.txt", Access::Read), None);
    assert_eq!(
        on.file_refusal(scope, Path::new("/books/a.txt"), Access::Write, false),
        Some(Refusal::OutsideRoots)
    );
    assert_eq!(refused(&on, "/cache/x", Access::Write), None);
    assert_eq!(
        on.file_refusal(scope, Path::new("/elsewhere/file"), Access::Read, false),
        Some(Refusal::OutsideRoots)
    );
}
