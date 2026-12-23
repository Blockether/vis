use super::*;
use crate::client_proof::authority::{
    Client,
    picker::{Directory, Membership, Operator, Scope},
};
use std::sync::{Arc, Mutex};
use vis_gateway_core::PathAction::{Attach, Browse};
use vis_gateway_core::membership::Role;

struct Roles(
    Mutex<Option<(Role, u64)>>,
    Mutex<Option<Box<dyn FnMut() + Send>>>,
    Directory,
);

impl Membership for Arc<Roles> {
    fn installation(&self) -> &[Directory] {
        std::slice::from_ref(&self.2)
    }

    fn current<T>(
        &self,
        _: IdentityId,
        _: IdentityId,
        use_role: impl FnOnce(Role, u64) -> Result<T, Invalid>,
    ) -> Result<T, Invalid> {
        let current = self.0.try_lock().map_err(|_| Invalid)?;
        let (role, epoch) = current.ok_or(Invalid)?;
        if let Some(change) = self.1.lock().unwrap().as_mut() {
            change();
        }
        use_role(role, epoch)
    }
}

#[test]
fn picker_requires_operator_and_continuous_owner_for_each_device() {
    let (_, dir) = crate::host::runtime::scratch::create("vis-picker-").unwrap();
    std::fs::write(dir.join("host-slot"), empty_seal()).unwrap();
    let gateway = history(Kind::Gateway, 1, 2);
    let human = history(Kind::Human, 3, 4);
    let base = dir.canonicalize().unwrap();
    let work = base.join("work");
    let private = work.join("private");
    let public = work.join("public");
    for path in [private.join("keys"), public.clone(), base.join("other")] {
        std::fs::create_dir_all(path).unwrap();
    }
    std::os::unix::fs::symlink(&private, work.join("alias")).unwrap();
    let devices = [5, 7].map(|key| history(Kind::Client, key, key + 1));
    let parties = devices.each_ref().map(|client| Parties {
        gateway: &gateway,
        human: &human,
        client,
    });
    // A runtime home and valid client registry cannot select an identity root.
    assert!(
        crate::client_proof::authority::picker::single_owner(
            ledger(&dir).unwrap(),
            host(&gateway),
            &dir
        )
        .is_err()
    );
    let mut registry = host(&gateway);
    let mut db = ledger(&dir).unwrap();
    let first = enroll(&mut db, &mut registry, &parties[0], 5);
    let second = enroll(&mut db, &mut registry, &parties[1], 7);
    let home = work.join("installation/home");
    std::fs::create_dir_all(home.join("runtimes")).unwrap();
    let roles = Arc::new(Roles(
        Mutex::new(Some((Role::Owner, 1))),
        Mutex::new(None),
        Directory::pin(&home).unwrap(),
    ));
    let mut operator = Operator::new(db, registry, roles.clone());
    let login =
        [0, 1].map(|i| restart::login(operator.authority(), &parties[i], [5, 7][i], 0, None));
    macro_rules! device {
        ($i:expr) => {
            Client {
                authority: operator.authority(),
                credential: &login[$i],
                target: [first, second][$i],
                parties: &parties[$i],
            }
        };
    }
    assert!(operator.picker().begin(device!(0)).is_err());
    assert!(
        operator
            .approve(first, Scope::Scoped(dir.join("host-slot")))
            .is_err()
    );
    operator
        .approve(first, Scope::Scoped(work.clone()))
        .unwrap();
    let old = operator.picker().begin(device!(0)).unwrap();
    macro_rules! path {
        ($name:expr, $action:expr) => {
            operator.picker().directory(device!(0), $name, $action)
        };
    }
    assert!(path!("public", Browse).is_err());
    assert!(operator.protect(&[]).is_err());
    #[cfg(target_os = "macos")]
    assert!(operator.protect(&["/System/Volumes/Data".into()]).is_err());
    assert!(operator.protect(&[base.join("missing")]).is_err());
    operator.protect(std::slice::from_ref(&private)).unwrap();
    assert!(operator.protect(&[base.join("other")]).is_err());
    assert!(path!("", Browse).is_ok());
    assert!(path!("", Attach).is_err());
    assert!(path!("installation", Attach).is_err());
    for denied in [
        "installation/home",
        "installation/home/runtimes",
        "private",
        "private/keys",
        "alias",
        "../other",
        "/",
        "public/..",
        "public//x",
    ] {
        assert!(path!(denied, Browse).is_err());
    }
    let parent = path!("", Browse).unwrap();
    assert!(
        operator
            .picker()
            .finish_directory(device!(0), parent, Attach)
            .is_err()
    );
    let selected = path!("public", Attach).unwrap();
    operator
        .picker()
        .finish_directory(device!(0), selected, Attach)
        .unwrap();
    let stale = path!("public", Browse).unwrap();
    std::fs::rename(&public, work.join("old")).unwrap();
    std::fs::create_dir(&public).unwrap();
    assert!(
        operator
            .picker()
            .finish_directory(device!(0), stale, Browse)
            .is_err()
    );
    let queued = path!("public", Browse).unwrap();
    assert!(operator.approve(first, Scope::Full).is_err());
    let mut swapped = device!(0);
    swapped.credential = &login[1];
    assert!(operator.picker().begin(swapped).is_err());
    assert!(operator.picker().begin(device!(1)).is_err());
    assert!(operator.picker().confirm(device!(1), &old).is_err());
    operator.withdraw(first).unwrap();
    assert!(operator.picker().begin(device!(0)).is_err());
    operator.approve(first, Scope::Full).unwrap();
    assert!(operator.picker().confirm(device!(0), &old).is_err());
    assert!(
        operator
            .picker()
            .finish_directory(device!(0), queued, Browse)
            .is_err()
    );
    let host_name = |name: &str| {
        base.join(name)
            .strip_prefix("/")
            .unwrap()
            .to_str()
            .unwrap()
            .to_owned()
    };
    assert!(path!(&host_name("work/installation"), Attach).is_err());
    assert!(path!(&host_name("work/installation/home"), Browse).is_err());
    #[cfg(target_os = "macos")]
    {
        assert!(path!("System/Volumes/Data", Attach).is_err());
        assert!(path!("System/Volumes", Attach).is_err());
        assert!(path!("System", Attach).is_err());
        assert!(path!("System/Volumes/Data/private", Browse).is_err());
        assert!(path!("system/volumes/data", Browse).is_err());
    }
    assert!(path!(&host_name("other"), Attach).is_ok());
    assert!(path!(&host_name("work"), Attach).is_err());
    assert!(path!(&host_name("work/private/keys"), Browse).is_err());
    assert!(path!(&host_name("work/alias"), Browse).is_err());
    let racing = path!(&host_name("other"), Attach).unwrap();
    let source = private.clone();
    let moved = base.join("other/moved");
    let mut calls = 0;
    *roles.1.lock().unwrap() = Some(Box::new(move || {
        calls += 1;
        if calls == 2 {
            std::fs::rename(&source, &moved).unwrap();
        }
    }));
    assert!(
        operator
            .picker()
            .finish_directory(device!(0), racing, Attach)
            .is_err()
    );
    *roles.1.lock().unwrap() = None;
    std::fs::rename(base.join("other/moved"), &private).unwrap();
    let queued = path!(&host_name("other"), Attach).unwrap();
    std::fs::rename(&private, work.join("moved")).unwrap();
    std::fs::create_dir(&private).unwrap();
    assert!(
        operator
            .picker()
            .finish_directory(device!(0), queued, Attach)
            .is_err()
    );
    assert!(path!(&host_name("work/moved"), Browse).is_err());
    let pending = operator.picker().begin(device!(0)).unwrap();
    operator.picker().confirm(device!(0), &pending).unwrap();
    for role in [
        Some(Role::Admin),
        Some(Role::Member),
        Some(Role::Guest),
        None,
    ] {
        *roles.0.lock().unwrap() = role.map(|r| (r, 1));
        assert!(operator.picker().confirm(device!(0), &pending).is_err());
        assert!(operator.approve(second, Scope::Full).is_err());
    }
    *roles.0.lock().unwrap() = Some((Role::Owner, 2));
    assert!(operator.picker().begin(device!(0)).is_err());
    operator.approve(second, Scope::Full).unwrap();
    let pending = operator.picker().begin(device!(1)).unwrap();
    operator.withdraw(first).unwrap();
    operator.approve(first, Scope::Full).unwrap();
    assert!(operator.picker().confirm(device!(0), &pending).is_err());
    let before_restart = operator.picker().begin(device!(0)).unwrap();
    operator.authority().revoke(second).unwrap();
    assert!(operator.picker().confirm(device!(1), &pending).is_err());
    operator.withdraw(second).unwrap();
    assert!(operator.approve(second, Scope::Full).is_err());
    drop(operator);

    // Reopen the anchored ledger with the same gateway and enrollment.
    let mut restored = host(&gateway);
    assert_eq!(approve(&mut restored, &parties[0], 5), first);
    assert_eq!(approve(&mut restored, &parties[1], 7), second);
    operator = Operator::new(ledger(&dir).unwrap(), restored, roles.clone());
    assert!(operator.picker().begin(device!(0)).is_err());
    operator.approve(first, Scope::Full).unwrap();
    assert!(
        operator
            .picker()
            .confirm(device!(0), &before_restart)
            .is_err()
    );
    let current = operator.picker().begin(device!(0)).unwrap();
    operator.authority().logout(&login[0]).unwrap();
    assert!(operator.picker().confirm(device!(0), &current).is_err());
    let fresh = restart::login(operator.authority(), &parties[0], 5, 0, None);
    let mut next = device!(0);
    next.credential = &fresh;
    assert!(operator.picker().confirm(next, &current).is_err());
    drop(operator);
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn host_folders_publish_only_live_allowlisted_attach_choices() {
    use crate::client_proof::authority::picker::Folders;
    use serde_json::json;
    let (_, dir) = crate::host::runtime::scratch::create("vis-folders-").unwrap();
    std::fs::write(dir.join("host-slot"), empty_seal()).unwrap();
    let work = dir.canonicalize().unwrap().join("work");
    for name in [
        "public/sub",
        "a\u{202e}b",
        " spaces",
        "second",
        "other",
        "private",
        "installation/home",
    ] {
        std::fs::create_dir_all(work.join(name)).unwrap();
    }
    std::os::unix::fs::symlink(work.join("public"), work.join("alias")).unwrap();
    let gateway = history(Kind::Gateway, 1, 2);
    let human = history(Kind::Human, 3, 4);
    let devices = [5, 7].map(|key| history(Kind::Client, key, key + 1));
    let parties = devices.each_ref().map(|client| Parties {
        gateway: &gateway,
        human: &human,
        client,
    });
    let mut registry = host(&gateway);
    let mut db = ledger(&dir).unwrap();
    let targets = [0, 1].map(|i| enroll(&mut db, &mut registry, &parties[i], [5, 7][i]));
    let roles = Arc::new(Roles(
        Mutex::new(Some((Role::Owner, 1))),
        Mutex::new(None),
        Directory::pin(&work.join("installation/home")).unwrap(),
    ));
    let mut operator = Operator::new(db, registry, roles.clone());
    operator.protect(&[work.join("private")]).unwrap();
    for target in targets {
        operator
            .approve(target, Scope::Scoped(work.clone()))
            .unwrap();
    }
    let login =
        [0, 1].map(|i| restart::login(operator.authority(), &parties[i], [5, 7][i], 0, None));
    macro_rules! device {
        ($i:expr) => {
            Client {
                authority: operator.authority(),
                credential: &login[$i],
                target: targets[$i],
                parties: &parties[$i],
            }
        };
    }
    for name in [
        "",
        "public/sub",
        "a\u{202e}b",
        " spaces",
        "private",
        "installation",
        "alias",
        "public",
        "../work/public",
    ] {
        assert!(Folders::new(&operator.picker(), device!(0), &["public", name]).is_err());
    }
    let folders = Folders::new(&operator.picker(), device!(0), &["public", "second"]).unwrap();
    let list = br#"{"hostFolders":true}"#;
    let choose = br#"{"chooseFolder":"public"}"#;
    let deny = |_| panic!("unexpected folder response");
    let reject = |_| panic!("unexpected folder binding");
    for body in [
        r#"{"hostFolders":false}"#,
        r#"{"hostFolders":true,"hostFolders":true}"#,
        r#"{"hostFolders":true,"chooseFolder":"public"}"#,
        r#"{"chooseFolder":"other"}"#,
        r#"{"chooseFolder":"public","chooseFolder":"public"}"#,
        r#"{"chooseFolder":"public/sub"}"#,
        r#"{"chooseFolder":"public","root":"/"}"#,
        r#"["hostFolders",true]"#,
    ] {
        assert!(
            folders
                .dispatch(&operator.picker(), device!(0), body.as_bytes(), deny)
                .is_err()
        );
        assert!(
            folders
                .bind(&operator.picker(), device!(0), body.as_bytes(), reject)
                .is_err()
        );
    }
    assert!(
        folders
            .dispatch(&operator.picker(), device!(1), list, deny)
            .is_err()
    );
    assert!(
        folders
            .dispatch(&operator.picker(), device!(0), choose, deny)
            .is_err()
    );
    assert!(
        folders
            .bind(&operator.picker(), device!(1), choose, reject)
            .is_err()
    );
    assert!(
        folders
            .bind(&operator.picker(), device!(0), list, reject)
            .is_err()
    );
    assert!(
        folders
            .bind(&operator.picker(), device!(0), choose, |_| Err(Invalid))
            .is_err()
    );
    let mut response = None;
    folders
        .dispatch(&operator.picker(), device!(0), list, |value| {
            assert!(roles.0.try_lock().is_err());
            response = Some(value);
        })
        .unwrap();
    assert_eq!(response, Some(json!({"folders":["public","second"]})));
    let mut bound = None;
    folders
        .bind(&operator.picker(), device!(0), choose, |folder| {
            assert!(roles.0.try_lock().is_err());
            bound = Some(folder);
            Ok(())
        })
        .unwrap();
    let bound = bound.unwrap();
    let selected = std::fs::File::open(work.join("public")).unwrap();
    bound.verify().unwrap();
    bound.matches(&selected).unwrap();
    assert!(bound.allows(targets[0], &login[0]));
    assert!(!bound.allows(targets[1], &login[0]));
    assert!(!bound.allows(targets[0], &login[1]));
    assert!(
        bound
            .matches(&std::fs::File::open(work.join("second")).unwrap())
            .is_err()
    );
    std::fs::rename(work.join("second"), work.join("old")).unwrap();
    std::fs::create_dir(work.join("second")).unwrap();
    assert!(
        folders
            .bind(&operator.picker(), device!(0), choose, reject)
            .is_err()
    );
    drop(folders);
    bound.verify().unwrap();
    std::fs::rename(work.join("private"), work.join("moved")).unwrap();
    std::fs::create_dir(work.join("private")).unwrap();
    assert!(bound.verify().is_err());
    std::fs::remove_dir(work.join("private")).unwrap();
    std::fs::rename(work.join("moved"), work.join("private")).unwrap();
    bound.verify().unwrap();
    std::fs::rename(work.join("public"), work.join("original")).unwrap();
    std::fs::create_dir(work.join("public")).unwrap();
    assert!(bound.verify().is_err());
    assert!(
        bound
            .matches(&std::fs::File::open(work.join("public")).unwrap())
            .is_err()
    );
    let fresh = Folders::new(&operator.picker(), device!(0), &["public"]).unwrap();
    let mut lease = None;
    fresh
        .bind(&operator.picker(), device!(0), choose, |folder| {
            lease = Some(folder);
            Ok(())
        })
        .unwrap();
    let lease = lease.unwrap();
    lease.verify().unwrap();
    assert_eq!(
        lease
            .while_current(|| {
                assert!(roles.0.try_lock().is_err());
                lease.verify().unwrap();
                42
            })
            .unwrap(),
        42
    );
    for role in [Some((Role::Member, 1)), None, Some((Role::Owner, 2))] {
        *roles.0.lock().unwrap() = role;
        assert!(lease.while_current(|| panic!("stale owner")).is_err());
    }
    *roles.0.lock().unwrap() = Some((Role::Owner, 1));
    operator.withdraw(targets[0]).unwrap();
    assert!(lease.verify().is_err());
    assert!(!lease.allows(targets[0], &login[0]));
    assert!(lease.while_current(|| panic!("withdrawn grant")).is_err());
    operator
        .approve(targets[0], Scope::Scoped(work.clone()))
        .unwrap();
    assert!(
        fresh
            .dispatch(&operator.picker(), device!(0), list, deny)
            .is_err()
    );
    let fresh = Folders::new(&operator.picker(), device!(0), &["public"]).unwrap();
    operator.authority().logout(&login[0]).unwrap();
    let next = restart::login(operator.authority(), &parties[0], 5, 0, None);
    assert!(lease.verify().is_err());
    assert!(
        fresh
            .bind(
                &operator.picker(),
                Client {
                    credential: &next,
                    ..device!(0)
                },
                choose,
                reject
            )
            .is_err()
    );
    assert!(
        fresh
            .dispatch(
                &operator.picker(),
                Client {
                    credential: &next,
                    ..device!(0)
                },
                list,
                deny
            )
            .is_err()
    );
    let mut shutdown = None;
    let second = Folders::new(&operator.picker(), device!(1), &["public"]).unwrap();
    second
        .bind(&operator.picker(), device!(1), choose, |folder| {
            shutdown = Some(folder);
            Ok(())
        })
        .unwrap();
    let shutdown = shutdown.unwrap();
    shutdown.verify().unwrap();
    drop(operator);
    assert!(shutdown.verify().is_err());
    assert!(
        shutdown
            .while_current(|| panic!("stopped operator"))
            .is_err()
    );
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn scoped_authority_keeps_to_its_root_and_never_falls_back() {
    let (_, dir) = crate::host::runtime::scratch::create("vis-scope-").unwrap();
    std::fs::write(dir.join("host-slot"), empty_seal()).unwrap();
    let base = dir.canonicalize().unwrap();
    let work = base.join("work");
    let keys = work.join("private/keys");
    for path in [
        keys.clone(),
        work.join("public"),
        base.join("other"),
        base.join("home"),
    ] {
        std::fs::create_dir_all(path).unwrap();
    }
    std::fs::write(keys.join("seal"), "kept").unwrap();
    let gateway = history(Kind::Gateway, 1, 2);
    let human = history(Kind::Human, 3, 4);
    let device = history(Kind::Client, 5, 6);
    let parties = Parties {
        gateway: &gateway,
        human: &human,
        client: &device,
    };
    let mut registry = host(&gateway);
    let mut db = ledger(&dir).unwrap();
    let target = enroll(&mut db, &mut registry, &parties, 5);
    let roles = Arc::new(Roles(
        Mutex::new(Some((Role::Owner, 1))),
        Mutex::new(None),
        Directory::pin(&base.join("home")).unwrap(),
    ));
    let mut operator = Operator::new(db, registry, roles);
    operator.protect(&[work.join("private")]).unwrap();
    let login = restart::login(operator.authority(), &parties, 5, 0, None);
    macro_rules! device {
        () => {
            Client {
                authority: operator.authority(),
                credential: &login,
                target,
                parties: &parties,
            }
        };
    }
    macro_rules! open {
        ($name:expr) => {
            operator.picker().directory(device!(), $name, Attach)
        };
    }
    let outside = base.join("other");
    let outside = outside.strip_prefix("/").unwrap().to_str().unwrap();

    // A scope that cannot be pinned leaves no grant at all.
    for bad in [base.join("missing"), keys.join("seal")] {
        assert!(operator.approve(target, Scope::Scoped(bad)).is_err());
        assert!(operator.picker().begin(device!()).is_err());
    }
    // A scope inside protected storage opens nothing, not even the rest of the host.
    for inside in [work.join("private"), keys.clone()] {
        operator.approve(target, Scope::Scoped(inside)).unwrap();
        for name in ["", "keys", "public", outside] {
            assert!(open!(name).is_err(), "{name}");
        }
        operator.withdraw(target).unwrap();
    }
    operator
        .approve(target, Scope::Scoped(work.clone()))
        .unwrap();
    assert!(open!("public").is_ok());
    assert!(open!(outside).is_err());
    assert!(open!("private").is_err());
    operator.withdraw(target).unwrap();
    operator.approve(target, Scope::Full).unwrap();
    assert!(open!(outside).is_ok());
    assert_eq!(std::fs::read_to_string(keys.join("seal")).unwrap(), "kept");
    drop(operator);
    std::fs::remove_dir_all(dir).unwrap();
}

// The owner keeps one role and epoch. A second person may join later.
struct Household {
    owner: IdentityId,
    member: Mutex<Option<IdentityId>>,
    home: Directory,
}

impl Membership for Arc<Household> {
    fn installation(&self) -> &[Directory] {
        std::slice::from_ref(&self.home)
    }

    fn current<T>(
        &self,
        _: IdentityId,
        human: IdentityId,
        use_role: impl FnOnce(Role, u64) -> Result<T, Invalid>,
    ) -> Result<T, Invalid> {
        let member = self.member.try_lock().map_err(|_| Invalid)?;
        if human == self.owner {
            use_role(Role::Owner, 1)
        } else if *member == Some(human) {
            use_role(Role::Member, 1)
        } else {
            Err(Invalid)
        }
    }
}

#[test]
fn adding_a_member_keeps_the_owner_folder_and_gives_the_member_none() {
    use crate::client_proof::authority::picker::Folders;
    let (_, dir) = crate::host::runtime::scratch::create("vis-join-").unwrap();
    std::fs::write(dir.join("host-slot"), empty_seal()).unwrap();
    let base = dir.canonicalize().unwrap();
    for name in ["work", "private", "home"] {
        std::fs::create_dir(base.join(name)).unwrap();
    }
    let gateway = history(Kind::Gateway, 1, 2);
    let alice = history(Kind::Human, 3, 4);
    let bob = history(Kind::Human, 7, 8);
    let devices = [5, 9].map(|key| history(Kind::Client, key, key + 1));
    let parties = [(&alice, &devices[0]), (&bob, &devices[1])].map(|(human, client)| Parties {
        gateway: &gateway,
        human,
        client,
    });
    let mut registry = host(&gateway);
    let mut db = ledger(&dir).unwrap();
    let owner = enroll(&mut db, &mut registry, &parties[0], 5);
    let member = target(&parties[1], Surface::Native);
    let request = Enrollment::issue(member, [9; 32], &parties[1], &registry).unwrap();
    let consent = sign(&request, member.human, 7, Purpose::ClientEnrollment);
    let proof = sign(&request, member.client, 9, Purpose::ClientProof);
    request
        .finish(member, &parties[1], &mut registry, &consent, &proof)
        .unwrap();
    provision(&mut db, registry.rows.last().unwrap()).unwrap();
    let roles = Arc::new(Household {
        owner: owner.human,
        member: Mutex::new(None),
        home: Directory::pin(&base.join("home")).unwrap(),
    });
    let mut operator = Operator::new(db, registry, roles.clone());
    operator.protect(&[base.join("private")]).unwrap();
    operator.approve(owner, Scope::Full).unwrap();
    let login =
        [0, 1].map(|i| restart::login(operator.authority(), &parties[i], [5, 9][i], 0, None));
    macro_rules! device {
        ($i:expr, $target:expr) => {
            Client {
                authority: operator.authority(),
                credential: &login[$i],
                target: $target,
                parties: &parties[$i],
            }
        };
    }
    let work = base.join("work");
    let work = work.strip_prefix("/").unwrap().to_str().unwrap();
    let pending = operator.picker().begin(device!(0, owner)).unwrap();
    let selected = operator
        .picker()
        .directory(device!(0, owner), work, Attach)
        .unwrap();
    // Folder names are single components, so offer a child of the temp root.
    let scoped = |operator: &mut Operator<_, _>| {
        operator.withdraw(owner).unwrap();
        operator
            .approve(owner, Scope::Scoped(base.clone()))
            .unwrap();
    };
    operator
        .picker()
        .finish_directory(device!(0, owner), selected, Attach)
        .unwrap();
    operator
        .picker()
        .confirm(device!(0, owner), &pending)
        .unwrap();
    scoped(&mut operator);
    let folders = Folders::new(&operator.picker(), device!(0, owner), &["work"]).unwrap();
    let choose = br#"{"chooseFolder":"work"}"#;
    let mut bound = None;
    folders
        .bind(&operator.picker(), device!(0, owner), choose, |folder| {
            bound = Some(folder);
            Ok(())
        })
        .unwrap();
    let bound = bound.unwrap();
    let pending = operator.picker().begin(device!(0, owner)).unwrap();

    *roles.member.lock().unwrap() = Some(member.human);

    // Same login, approval and folder. Nothing is asked again.
    operator
        .picker()
        .confirm(device!(0, owner), &pending)
        .unwrap();
    bound.while_current(|| ()).unwrap();
    assert!(bound.allows(owner, &login[0]));
    assert!(!bound.allows(member, &login[1]));
    assert!(operator.approve(member, Scope::Full).is_err());
    assert!(
        operator
            .approve(member, Scope::Scoped(base.clone()))
            .is_err()
    );
    assert!(operator.picker().begin(device!(1, member)).is_err());
    assert!(operator.picker().begin(device!(1, owner)).is_err());
    assert!(
        folders
            .bind(&operator.picker(), device!(1, member), choose, |_| panic!(
                "member bound a folder"
            ))
            .is_err()
    );
    drop(operator);
    std::fs::remove_dir_all(dir).unwrap();
}
