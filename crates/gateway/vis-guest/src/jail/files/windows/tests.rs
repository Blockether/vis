use super::{file_info, named_identity, plain_disk_path};
use crate::jail::files::{Authority, Error, FileDoor, Identity, real_or_missing, resolve_rule};
use std::{
    cell::RefCell,
    fs::{self, File},
    io,
    os::windows::process::CommandExt,
    path::{Path, PathBuf},
    process::Command,
    sync::{
        Arc,
        atomic::{AtomicU64, Ordering},
    },
    time::{SystemTime, UNIX_EPOCH},
};
use vis_policy::{Access, Policy, Rule, Scope};

struct Temp(PathBuf);
impl Temp {
    fn new() -> Self {
        static SEQ: AtomicU64 = AtomicU64::new(0);
        let nonce = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap()
            .as_nanos();
        let seq = SEQ.fetch_add(1, Ordering::Relaxed);
        let path =
            std::env::temp_dir().join(format!("vis-file-{}-{nonce}-{seq}", std::process::id()));
        fs::create_dir(&path).unwrap();
        Self(plain_disk_path(path.canonicalize().unwrap()))
    }

    fn door(&self) -> FileDoor<'_> {
        FileDoor {
            scope: Scope {
                root: &self.0,
                scratch: None,
            },
            home: &self.0,
        }
    }
}
impl Drop for Temp {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

#[derive(Default)]
struct Host {
    locked: Option<Identity>,
    policy: RefCell<Policy>,
}
impl Authority for Host {
    fn policy(&self) -> Arc<Policy> {
        Arc::new(self.policy.borrow().clone())
    }
    fn held(&self, _: &Path, identity: Option<Identity>) -> bool {
        self.locked.is_some() && self.locked == identity
    }
    fn gate(&self, _: Access, _: &Path) -> Result<(), String> {
        Ok(())
    }
}

#[test]
fn file_identity_tracks_hard_links_but_not_replacements() {
    let tmp = Temp::new();
    let file = tmp.0.join("file");
    let alias = tmp.0.join("hard-link");
    fs::write(&file, "old contents").unwrap();
    fs::hard_link(&file, &alias).unwrap();
    let (identity, is_dir) = file_info(&File::open(&file).unwrap()).unwrap();
    assert!(!is_dir);
    assert_eq!(identity, named_identity(&alias).unwrap());

    let host = Host::default();
    let door = tmp.door();
    let held = Host {
        locked: Some(identity),
        ..Host::default()
    };
    assert!(matches!(
        door.open(&held, &alias, Access::Write),
        Err(Error::Permission { .. })
    ));
    let mut opened = door.open(&host, &file, Access::Write).unwrap();
    assert_eq!(opened.identity(), identity);
    host.policy
        .borrow_mut()
        .deny_read
        .push(Rule::literal(file.clone()).unwrap());
    assert!(matches!(
        opened.rewrite(b"denied"),
        Err(Error::Permission { .. })
    ));
    host.policy.borrow_mut().deny_read.clear();

    fs::rename(&file, tmp.0.join("old")).unwrap();
    fs::write(&file, "replacement").unwrap();
    assert_ne!(identity, named_identity(&file).unwrap());
    assert!(matches!(opened.rewrite(b"changed"), Err(Error::Changed(path)) if path == file));
    assert_eq!(fs::read_to_string(file).unwrap(), "replacement");
    assert_eq!(fs::read_to_string(alias).unwrap(), "old contents");
}

#[test]
fn file_door_refuses_junctions_even_for_missing_children() {
    let tmp = Temp::new();
    let source = tmp.0.join("source");
    let alias = tmp.0.join("junction");
    fs::create_dir(&source).unwrap();
    fs::write(source.join("file"), "contents").unwrap();
    // Junctions are reparse points and do not need the symlink privilege.
    let result = Command::new("cmd.exe")
        .args(["/d", "/v:off", "/c"])
        .raw_arg(r#"mklink /J "%VIS_JUNCTION%" "%VIS_JUNCTION_TARGET%""#)
        .env("VIS_JUNCTION", &alias)
        .env("VIS_JUNCTION_TARGET", &source)
        .output()
        .unwrap();
    assert!(result.status.success(), "mklink: {result:?}");
    let host = Host::default();
    let door = tmp.door();
    for path in [
        alias.clone(),
        alias.join("file"),
        alias.join("missing"),
        alias.join(r"..\source\file"),
    ] {
        assert_eq!(
            real_or_missing(&path).unwrap_err().kind(),
            io::ErrorKind::PermissionDenied
        );
        assert!(
            matches!(door.resolve(&host, &path, Access::Read), Err(Error::Io(e)) if e.kind() == io::ErrorKind::PermissionDenied)
        );
    }
    fs::remove_dir(alias).unwrap();
}

#[test]
fn plain_disk_paths_work_for_existing_and_missing_rules() {
    let verbatim = PathBuf::from(r"\\?\C:\Users\abc");
    assert_eq!(plain_disk_path(verbatim), Path::new(r"C:\Users\abc"));
    let unc = PathBuf::from(r"\\?\UNC\server\share\dir");
    assert_eq!(plain_disk_path(unc.clone()), unc);
    let tmp = Temp::new();
    let missing = tmp.0.join(r"future\file.txt");
    assert_eq!(real_or_missing(&tmp.0).unwrap(), tmp.0);
    assert_eq!(real_or_missing(&missing).unwrap(), missing);
    assert_eq!(
        resolve_rule(r"~\future\file.txt", &tmp.0, &tmp.0)
            .unwrap()
            .root(),
        missing
    );
    assert_eq!(
        resolve_rule(r"~\future\*.txt", &tmp.0, &tmp.0)
            .unwrap()
            .root(),
        tmp.0.join("future")
    );
    assert_eq!(
        resolve_rule(missing.to_str().unwrap(), &tmp.0, &tmp.0)
            .unwrap()
            .root(),
        missing
    );
    assert_eq!(
        real_or_missing(&tmp.0.join("file:stream"))
            .unwrap_err()
            .kind(),
        io::ErrorKind::InvalidInput
    );
}
