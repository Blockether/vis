//! A worker thread inside the host reaches files only through its door.

use std::{
    ffi::OsString,
    fs, io,
    path::{Path, PathBuf},
    rc::Rc,
};
use vis_lang::{
    Var, env,
    fs::{self as door_fs, Access, Door},
};

/// Allow only paths under `root`, the way a session policy does.
struct Root {
    root: PathBuf,
    home: OsString,
}

impl Door for Root {
    fn resolve(&self, path: &Path, _: Access) -> io::Result<PathBuf> {
        let real = fs::canonicalize(path).or_else(|_| {
            let parent = fs::canonicalize(path.parent().unwrap_or(path))?;
            Ok::<_, io::Error>(parent.join(path.file_name().unwrap_or_default()))
        })?;
        if real.starts_with(&self.root) {
            Ok(real)
        } else {
            Err(io::Error::new(
                io::ErrorKind::PermissionDenied,
                "outside the session",
            ))
        }
    }

    fn var(&self, var: Var) -> Option<OsString> {
        (var == Var::Home).then(|| self.home.clone())
    }
}

fn place(name: &str) -> PathBuf {
    let dir = std::env::temp_dir().join(format!("vis-lang-door-{name}-{}", std::process::id()));
    fs::remove_dir_all(&dir).ok();
    fs::create_dir_all(&dir).unwrap();
    fs::canonicalize(dir).unwrap()
}

#[test]
fn each_thread_sees_only_its_own_session() {
    let (a, b) = (place("a"), place("b"));
    fs::write(a.join("secret.txt"), "a").unwrap();
    fs::write(b.join("secret.txt"), "b").unwrap();
    let worker = |own: PathBuf, other: PathBuf| {
        std::thread::spawn(move || {
            door_fs::enter(Rc::new(Root {
                root: own.clone(),
                home: own.clone().into_os_string(),
            }));
            let mine = door_fs::read_to_string(own.join("secret.txt")).unwrap();
            let theirs = door_fs::read_to_string(other.join("secret.txt")).unwrap_err();
            door_fs::write(own.join("new.txt"), "x").unwrap();
            let write = door_fs::write(other.join("new.txt"), "x").unwrap_err();
            let removed = door_fs::remove_file(other.join("secret.txt")).unwrap_err();
            (
                mine,
                theirs.kind(),
                write.kind(),
                removed.kind(),
                door_fs::exists(other.join("secret.txt")),
                env::text(Var::Home).unwrap(),
            )
        })
    };
    let from_a = worker(a.clone(), b.clone()).join().unwrap();
    let from_b = worker(b.clone(), a.clone()).join().unwrap();
    let denied = io::ErrorKind::PermissionDenied;
    assert_eq!(
        from_a,
        (
            "a".into(),
            denied,
            denied,
            denied,
            false,
            a.to_string_lossy().into()
        )
    );
    assert_eq!(
        from_b,
        (
            "b".into(),
            denied,
            denied,
            denied,
            false,
            b.to_string_lossy().into()
        )
    );
    assert!(a.join("secret.txt").is_file() && b.join("secret.txt").is_file());
    assert!(!a.join("new.txt").exists() || fs::read_to_string(a.join("new.txt")).unwrap() == "x");

    // Once a worker runs in this process, a thread without a door gets nothing.
    let bare = std::thread::spawn(move || {
        (
            door_fs::read(a.join("secret.txt")).unwrap_err().kind(),
            env::os(Var::Path),
        )
    })
    .join()
    .unwrap();
    assert_eq!(bare, (denied, None));
    fs::remove_dir_all(b).ok();
}

#[cfg(unix)]
#[test]
fn a_link_to_another_session_is_refused_but_can_be_removed() {
    let (own, other) = (place("link-own"), place("link-other"));
    fs::write(other.join("secret.txt"), "theirs").unwrap();
    std::os::unix::fs::symlink(other.join("secret.txt"), own.join("link")).unwrap();
    let result = std::thread::spawn(move || {
        door_fs::enter(Rc::new(Root {
            root: own.clone(),
            home: OsString::new(),
        }));
        let read = door_fs::read(own.join("link")).unwrap_err().kind();
        door_fs::remove_file(own.join("link")).unwrap();
        (read, own.join("link").symlink_metadata().is_err())
    })
    .join()
    .unwrap();
    assert_eq!(result, (io::ErrorKind::PermissionDenied, true));
    assert_eq!(
        fs::read_to_string(other.join("secret.txt")).unwrap(),
        "theirs"
    );
}

/// Count the paths that a walk asks the policy about.
#[cfg(unix)]
struct Counting(Root, Rc<std::cell::Cell<usize>>);

#[cfg(unix)]
impl Door for Counting {
    fn resolve(&self, path: &Path, access: Access) -> io::Result<PathBuf> {
        self.1.set(self.1.get() + 1);
        self.0.resolve(path, access)
    }

    fn var(&self, var: Var) -> Option<OsString> {
        self.0.var(var)
    }
}

/// The policy check of one path costs more than the listing of its folder.
#[cfg(unix)]
#[test]
fn a_walk_checks_only_folders_and_source_files() {
    use std::os::unix::fs::symlink;
    let (own, other) = (place("walk-own"), place("walk-other"));
    fs::create_dir(own.join("lib")).unwrap();
    for n in 0..200 {
        fs::write(own.join(format!("lib/{n}.txt")), "").unwrap();
    }
    fs::write(own.join("lib/a.py"), "").unwrap();
    fs::write(other.join("b.py"), "").unwrap();
    symlink(own.join("lib/a.py"), own.join("same.py")).unwrap();
    symlink(other.join("b.py"), own.join("theirs.py")).unwrap();
    symlink(&own, own.join("loop")).unwrap();
    let (found, asked) = std::thread::spawn({
        let own = own.clone();
        move || {
            let asked = Rc::default();
            let root = Root {
                root: own.clone(),
                home: OsString::new(),
            };
            door_fs::enter(Rc::new(Counting(root, Rc::clone(&asked))));
            let found = vis_lang::source_files(&[&own], &[".py"], usize::MAX).unwrap();
            (found, asked.get())
        }
    })
    .join()
    .unwrap();
    assert_eq!(found, [own.join("lib/a.py"), own.join("same.py")]);
    assert!(asked < 20, "{asked} checks");
    fs::remove_dir_all(own).unwrap();
    fs::remove_dir_all(other).unwrap();
}

#[test]
fn a_walk_leaves_out_what_git_ignores() {
    let root = place("walk-ignored");
    for path in [
        "src/a.py",
        "build-out/b.py",
        "vendor/deep/c.py",
        "vendor/own.py",
    ] {
        let path = root.join(path);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, "").unwrap();
    }
    fs::write(root.join(".gitignore"), "build-out/\n").unwrap();
    fs::write(root.join("vendor/.gitignore"), "*\n!own.py\n").unwrap();
    let found = |path: &Path| vis_lang::source_files(&[path], &[".py"], usize::MAX).unwrap();
    let (found, named, all) = std::thread::spawn({
        let root = root.clone();
        move || {
            door_fs::enter(Rc::new(Root {
                root: root.clone(),
                home: OsString::new(),
            }));
            (
                found(&root),
                found(&root.join("build-out")),
                found(&root.join("vendor/deep")),
            )
        }
    })
    .join()
    .unwrap();
    assert_eq!(found, [root.join("src/a.py"), root.join("vendor/own.py")]);
    // A named folder with only ignored files gives those.
    assert_eq!(named, [root.join("build-out/b.py")]);
    assert_eq!(all, [root.join("vendor/deep/c.py")]);
    fs::remove_dir_all(root).unwrap();
}
