#![cfg(unix)]

use std::{
    cell::RefCell,
    fs,
    os::unix::{
        fs::{DirBuilderExt, symlink},
        net::UnixListener,
    },
    path::{Path, PathBuf},
    sync::atomic::{AtomicU64, Ordering},
    time::{SystemTime, UNIX_EPOCH},
};
use vis_jail_native::files::{Authority, Error, FileDoor, Identity, resolve_rule};
use vis_policy::{Access, Policy, Rule, Scope};

struct Temp(PathBuf);
impl Temp {
    fn new() -> Self {
        let nonce = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap()
            .as_nanos();
        // The clock alone is not unique: parallel tests can read the same instant.
        static SEQ: AtomicU64 = AtomicU64::new(0);
        let seq = SEQ.fetch_add(1, Ordering::Relaxed);
        let path = Path::new("/tmp").join(format!("vis-file-{}-{nonce}-{seq}", std::process::id()));
        fs::DirBuilder::new().mode(0o700).create(&path).unwrap();
        Self(path.canonicalize().unwrap())
    }
}
impl Drop for Temp {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

struct Host {
    policy: RefCell<Policy>,
    locked: Option<Identity>,
    reject: RefCell<Option<String>>,
}
impl Default for Host {
    fn default() -> Self {
        Self {
            policy: RefCell::new(Policy {
                enabled: true,
                ..Policy::default()
            }),
            locked: None,
            reject: RefCell::new(None),
        }
    }
}
impl Authority for Host {
    fn policy(&self) -> Policy {
        self.policy.borrow().clone()
    }
    fn held(&self, _: &Path, identity: Option<Identity>) -> bool {
        self.locked.is_some() && self.locked == identity
    }
    fn gate(&self, _: Access, _: &Path) -> Result<(), String> {
        self.reject.borrow().clone().map_or(Ok(()), Err)
    }
}

#[test]
fn file_door_resolves_the_target_before_authorizing() {
    let tmp = Temp::new();
    let cwd = tmp.0.join("project");
    fs::create_dir(&cwd).unwrap();
    let source = tmp.0.join("outside");
    fs::create_dir(&source).unwrap();
    let alias = cwd.join("alias");
    symlink(&source, &alias).unwrap();
    let host = Host::default();
    let door = FileDoor {
        scope: Scope {
            workspace: &cwd,
            scratch: None,
        },
        home: &tmp.0,
    };
    assert!(matches!(
        door.resolve(&host, Path::new("alias/missing"), Access::Write),
        Err(Error::Permission { .. })
    ));
    assert_eq!(
        resolve_rule("~/project/alias/*.txt", &cwd, &tmp.0)
            .unwrap()
            .root(),
        source
    );
    let path = cwd.join("data");
    fs::write(&path, "inside").unwrap();
    let inside = cwd.join("inside-alias");
    symlink(&path, &inside).unwrap();
    let mut read = door
        .open(&host, Path::new("inside-alias"), Access::Read)
        .unwrap();
    assert_eq!(read.target(), path);
    assert_eq!(read.read_at_most(3).unwrap(), b"ins");
    let _socket = UnixListener::bind(cwd.join("socket")).unwrap();
    assert!(door.open(&host, Path::new("socket"), Access::Read).is_err());
}

#[test]
fn file_door_rechecks_identity_without_truncating_the_replacement() {
    let temp = Temp::new();
    let file = temp.0.join("one");
    let old = temp.0.join("old");
    fs::write(&file, "old contents").unwrap();
    let host = Host::default();
    let door = FileDoor {
        scope: Scope {
            workspace: &temp.0,
            scratch: None,
        },
        home: &temp.0,
    };
    let mut opened = door.open(&host, &file, Access::Write).unwrap();
    fs::rename(&file, &old).unwrap();
    fs::write(&file, "replacement").unwrap();
    assert!(matches!(opened.rewrite(b"changed"), Err(Error::Changed(_))));
    assert_eq!(fs::read_to_string(&file).unwrap(), "replacement");
    assert_eq!(fs::read_to_string(&old).unwrap(), "old contents");
}

#[test]
fn held_hard_links_and_policy_changes_refuse_a_write() {
    let tmp = Temp::new();
    let path = tmp.0.join("file");
    let alias = tmp.0.join("alias");
    fs::write(&path, "contents").unwrap();
    fs::hard_link(&path, &alias).unwrap();
    let held = Host {
        locked: Some(Identity::from(&path.metadata().unwrap())),
        ..Host::default()
    };
    let host = Host::default();
    let door = FileDoor {
        scope: Scope {
            workspace: &tmp.0,
            scratch: None,
        },
        home: &tmp.0,
    };
    assert!(
        door.open(&held, &alias, Access::Write)
            .unwrap_err()
            .to_string()
            .contains("keeps the file locked")
    );
    let mut opened = door.open(&host, &path, Access::Write).unwrap();
    *host.reject.borrow_mut() = Some("Gate refused access".into());
    assert!(matches!(
        opened.rewrite(b"test"),
        Err(Error::Permission { .. })
    ));
    *host.reject.borrow_mut() = None;
    host.policy
        .borrow_mut()
        .deny_read
        .push(Rule::literal(path.clone()).unwrap());
    assert!(matches!(
        opened.rewrite(b"test"),
        Err(Error::Permission { .. })
    ));
    assert_eq!(fs::read_to_string(&path).unwrap(), "contents");
    host.policy.borrow_mut().deny_read.clear();
    opened.rewrite(b"ok").unwrap();
    assert_eq!(fs::read_to_string(&path).unwrap(), "ok");
}
