use super::*;
use Custodian::{Gateway, Human};
use std::{
    fs,
    io::{Write, pipe},
    os::unix::fs::DirBuilderExt,
    path::PathBuf,
    process::Command,
};

struct Dirs(PathBuf);
impl Drop for Dirs {
    fn drop(&mut self) {
        fs::remove_dir_all(&self.0).unwrap();
    }
}
impl Dirs {
    fn new(name: &str) -> Self {
        let root = std::env::temp_dir()
            .canonicalize()
            .unwrap()
            .join(format!("vis-headless-{name}-{}", std::process::id()));
        for path in [&root, &root.join("gateway"), &root.join("human")] {
            fs::DirBuilder::new().mode(0o700).create(path).unwrap();
        }
        Self(root)
    }
}

fn channel(bytes: &[u8]) -> OwnedFd {
    let (reader, mut writer) = pipe().unwrap();
    writer.write_all(bytes).unwrap();
    reader.into()
}
fn input(root: &Path, owner: Custodian, seed: u8) -> Input<'_> {
    let slot = match owner {
        Gateway => [10; 32],
        Human => [11; 32],
    };
    Input {
        root,
        slot,
        pin: key_pin(owner, &slot, &[seed; 32]),
        pipe: channel(&[seed; 32]),
    }
}
fn service<'a>(g: &'a Path, h: Option<&'a Path>, first: bool) -> Headless<'a> {
    Headless {
        home: g,
        gateway: input(g, Gateway, 1),
        local: h.map(|dir| input(dir, Human, 2)),
        allow_first_use: first,
    }
}

#[test]
fn exact_closed_pipe_only() {
    let dir = Dirs::new("read");
    let reject = |pipe| {
        let request = Input {
            pipe,
            ..input(&dir.0, Gateway, 1)
        };
        assert!(matches!(request.read(Gateway), Err(Locked)));
    };
    for len in [0, 1, 31, 33, 128] {
        reject(channel(&vec![1; len]));
    }
    reject(channel(&[2; 32]));
    reject(File::open(&dir.0).unwrap().into());
    let (reader, mut writer) = pipe().unwrap();
    writer.write_all(&[1; 32]).unwrap();
    reject(reader.into());
    reject(writer.into());
}

#[test]
fn reject_aliases_missing_keys_and_misdirected_inputs_before_writing() {
    let dir = Dirs::new("reject");
    let (g, h) = (dir.0.join("gateway"), dir.0.join("human"));
    for case in 0..7 {
        let mut host = service(&g, Some(&h), true);
        let mut mode = IdentityMode::Local;
        let mut store = KeyStore::External;
        let human = host.local.as_mut().unwrap();
        match case {
            0 => human.pipe = channel(&[]),
            1 => std::mem::swap(&mut human.pipe, &mut host.gateway.pipe),
            2 => *human = input(&h, Human, 1),
            3 => human.pin = key_pin(Gateway, &human.slot, &[2; 32]),
            4 => host.local = None,
            5 => mode = IdentityMode::Disabled,
            _ => store = KeyStore::Platform,
        }
        assert!(host.open(&g, mode, store).is_err());
        for root in [&g, &h] {
            assert_eq!(fs::read_dir(root).unwrap().count(), 0);
        }
    }
}

const CHILD: &str = "VIS_TEST_HEADLESS_EXEC";

fn child(test: &str, home: &Path, stage: &str) {
    let output = Command::new(std::env::current_exe().unwrap())
        .env_clear()
        .env(CHILD, stage)
        .env("VIS_HOME", home)
        .args([
            "--exact",
            &format!("{}::{test}", module_path!().split_once("::").unwrap().1),
        ])
        .output()
        .unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stdout)
    );
    assert!(String::from_utf8_lossy(&output.stdout).contains("1 passed"));
}

#[test]
fn unattended_reopen_keeps_each_identity_and_rejects_replaced_keys() {
    // Isolate advisory locks from unrelated concurrent fork/exec tests.
    if std::env::var_os(CHILD).is_none() {
        let dir = Dirs::new("isolate");
        child(
            "unattended_reopen_keeps_each_identity_and_rejects_replaced_keys",
            &dir.0,
            "isolated",
        );
        return;
    }
    for local in [false, true] {
        let dir = Dirs::new("restart");
        let (g, h) = (dir.0.join("gateway"), dir.0.join("human"));
        let host = |first| service(&g, local.then_some(h.as_path()), first);
        let open = |start: Headless<'_>| start.open(&g, IdentityMode::Auto, KeyStore::External);
        let held = File::open(if local { &h } else { &g }).unwrap();
        held.lock().unwrap();
        assert_eq!(open(host(true)), Err(StoreError::Conflict));
        drop(held);
        let first = open(host(true)).unwrap();
        assert_eq!(first.owner.is_some(), local);
        let mut wrong = host(false);
        wrong.gateway = input(&g, Gateway, 3);
        assert!(open(wrong).is_err());
        if local {
            let mut wrong = host(false);
            wrong.local = Some(input(&h, Human, 3));
            assert!(open(wrong).is_err());
        }
        assert_eq!(open(host(false)), Ok(first));
        assert_eq!(open(host(true)), Ok(first));
    }
}

#[test]
fn protected_descriptors_are_closed_at_exec() {
    let Some(stage) = std::env::var_os(CHILD) else {
        let dir = Dirs::new("exec");
        let g = dir.0.join("gateway");
        child("protected_descriptors_are_closed_at_exec", &g, "first");
        let pins = fs::read(g.join("installation.pins")).unwrap();
        child("protected_descriptors_are_closed_at_exec", &g, "restart");
        assert_eq!(fs::read(g.join("installation.pins")).unwrap(), pins);
        return;
    };
    let g = PathBuf::from(std::env::var_os("VIS_HOME").unwrap());
    let h = g.with_file_name("human");
    if stage == "first" {
        assert!(service(&g, Some(&h), true).start(|_| Ok(())).is_err());
        for dir in [&g, &h] {
            assert_eq!(fs::read_dir(dir).unwrap().count(), 0);
        }
        service(&g, Some(&h), true).provision().unwrap();
    }
    let host = service(&g, Some(&h), stage == "first");
    let fds = [
        host.gateway.pipe.as_raw_fd(),
        host.local.as_ref().unwrap().pipe.as_raw_fd(),
    ];
    for fd in fds {
        // SAFETY: simulate inherited pipes in this isolated child only.
        assert_eq!(unsafe { libc::fcntl(fd, libc::F_SETFD, 0) }, 0);
    }
    host.start(|expected| {
        assert_eq!(expected, g);
        for fd in fds {
            // SAFETY: F_GETFD accepts a possibly closed descriptor and returns EBADF.
            assert_eq!(unsafe { libc::fcntl(fd, libc::F_GETFD) }, -1);
            assert_eq!(io::Error::last_os_error().raw_os_error(), Some(libc::EBADF));
            let output = Command::new("/bin/sh")
                .env_clear()
                .args(["-c", "test ! -e /dev/fd/$1", "check", &fd.to_string()])
                .output()
                .unwrap();
            assert!(output.status.success());
            assert!(output.stdout.is_empty() && output.stderr.is_empty());
        }
        Ok(())
    })
    .unwrap();
}
