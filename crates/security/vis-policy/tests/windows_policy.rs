#![cfg(windows)]

use std::path::Path;
use vis_policy::{Access, Policy, Refusal, Rule, Scope, extension_grant_permitted, split_glob};

#[test]
fn rule_matches_plain_and_verbatim_paths() {
    for (root, target) in [
        (r"C:\work", r"\\?\C:\work\src\nested\a.rs"),
        (r"\\?\C:\work", r"C:/work/src\nested\a.rs"),
        (
            r"\\server\share\work",
            r"\\?\UNC\server\share\work\src\nested\a.rs",
        ),
        (
            r"\\?\UNC\server\share\work",
            r"\\server\share\work/src\nested\a.rs",
        ),
    ] {
        let target = Path::new(target);
        assert!(Rule::literal(root.into()).unwrap().covers(target));
        let rule = Rule::glob(root.into(), r"src/**\*.rs").unwrap();
        assert!(rule.covers(target));
        assert!(rule.covers(&target.join("child")));
        assert!(!rule.covers(&target.with_extension("txt")));
        assert!(!rule.covers(Path::new(r"D:\work\src\nested\a.rs")));
        assert!(!rule.as_str().starts_with(r"\\?\"));
    }
    let (root, glob) = split_glob(r"\\?\C:\*.rs").unwrap();
    let rule = Rule::glob(root.into(), glob).unwrap();
    assert!(rule.covers(Path::new(r"C:\file.rs")));
    assert!(!rule.covers(Path::new(r"C:\dir\file.rs")));
    assert!(Rule::glob(root.into(), r"..\*.rs").is_err());
}

#[test]
fn scopes_and_policy_bounds_accept_both_path_forms() {
    let policy = Policy {
        enabled: true,
        read_write: vec![r"\\?\C:\second".into()],
        read_only: vec![r"\\server\share\books".into()],
        no_search: vec![r"\\?\UNC\server\share\books".into()],
        ..Policy::default()
    };
    let root_dir = Path::new(r"\\?\C:\work");
    let scope = Scope {
        root: root_dir,
        scratch: Some(Path::new(r"C:\scratch")),
    };
    let refusal = |path, access| policy.file_refusal(scope, Path::new(path), access, false);
    assert_eq!(refusal(r"C:\work\new", Access::Write), None);
    assert_eq!(refusal(r"C:\second\new", Access::Write), None);
    assert_eq!(refusal(r"\\?\C:\scratch\new", Access::Write), None);
    assert_eq!(
        refusal(r"\\?\UNC\server\share\books\one", Access::Read),
        None
    );
    assert_eq!(
        refusal(r"\\?\UNC\server\share\books\one", Access::Write),
        Some(Refusal::OutsideRoots)
    );
    assert_eq!(
        refusal(r"C:\workshop\new", Access::Read),
        Some(Refusal::OutsideRoots)
    );
    assert!(!policy.default_search(Path::new(r"\\server\share\books")));

    let desired = Policy {
        enabled: true,
        read_write: vec![r"C:\work\new".into(), r"C:\second\new".into()],
        read_only: vec![r"\\?\UNC\server\share\books\one".into()],
        ..Policy::default()
    };
    assert!(policy.require_bounded(&desired, root_dir).is_ok());
    let grants = [
        Rule::literal(r"C:\work\new".into()).unwrap(),
        Rule::literal(r"\\?\C:\second\new".into()).unwrap(),
        Rule::literal(r"C:\workshop\new".into()).unwrap(),
    ];
    assert_eq!(
        policy.outside_write_rules(&grants, root_dir),
        vec![&grants[2]]
    );
    assert!(!extension_grant_permitted(
        Path::new(r"C:\users\one"),
        Path::new(r"\\?\C:\users\one"),
        Path::new(r"\\?\C:\users\one\.vis"),
    ));
}
