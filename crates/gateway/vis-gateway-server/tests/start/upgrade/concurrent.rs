//! Only one headless gateway may serve the same local database.
use super::super::cli;
use std::{
    fs,
    os::unix::fs::DirBuilderExt,
    path::{Path, PathBuf},
    process::{Child, Stdio},
    sync::Barrier,
    thread,
    time::{Duration, Instant},
};

pub(super) fn slots(home: &Path) -> [PathBuf; 4] {
    [
        "identity.sealed",
        "installation.pins",
        "activation.pending",
        "council-spaces.sqlite",
    ]
    .map(|name| home.join(name))
}

pub(super) fn assert_no_identity(home: &Path) {
    for path in slots(home) {
        assert_eq!(
            fs::symlink_metadata(&path).unwrap_err().kind(),
            std::io::ErrorKind::NotFound,
            "{}",
            path.display()
        );
    }
    assert!(fs::read_dir(home).unwrap().all(|entry| {
        !entry
            .unwrap()
            .file_name()
            .to_string_lossy()
            .starts_with("session-owner-")
    }));
}

#[test]
fn fresh_launches_leave_identity_and_space_slots_absent() {
    let root = std::env::temp_dir()
        .canonicalize()
        .unwrap()
        .join(format!("vis-fresh-launch-{}", std::process::id()));
    fs::DirBuilder::new().mode(0o700).create(&root).unwrap();
    let mut test = super::TestHome { root, daemon: None };
    let home = test.root.join("vis-home");
    fs::create_dir(&home).unwrap();
    fs::create_dir(test.root.join("project")).unwrap();
    super::install_toy(&home);
    let port = start(&mut test);
    super::settings::awake(port, false);
    super::stop(&mut test);

    assert_no_identity(&home);
}

// Keep handles even before registration. A failed assertion must not leave a
// detached process running or require signalling a PID read from disk.
struct Candidate(Option<Child>);

impl Drop for Candidate {
    fn drop(&mut self) {
        if let Some(child) = self.0.as_mut() {
            let _ = child.kill();
            let _ = child.wait();
        }
    }
}

pub(super) fn start(test: &mut super::TestHome) -> u16 {
    assert!(test.daemon.is_none());
    let root = &test.root;
    let barrier = Barrier::new(2);
    // Two spawns at the same time: on macOS each child can inherit the pipes of the other. The
    // pipe of the loser then stays open as long as the winner lives, so its error is in a file.
    let errors = ["launch-0.log", "launch-1.log"].map(|name| root.join(name));
    let launch = |errors: &Path| {
        let mut command = cli(root);
        command
            .current_dir(root.join("project"))
            .env("VIS_GATEWAY_RESOURCES", root)
            .args(["gateway", "start", "--host", "127.0.0.1", "--port", "0"])
            .stdin(Stdio::null())
            .stdout(Stdio::piped())
            .stderr(fs::File::create(errors).unwrap());
        barrier.wait();
        Candidate(Some(command.spawn().unwrap()))
    };
    let mut candidates = thread::scope(|scope| {
        let other = scope.spawn(|| launch(&errors[1]));
        [launch(&errors[0]), other.join().unwrap()]
    });
    let deadline = Instant::now() + Duration::from_secs(15);
    let loser = loop {
        if let Some(index) = candidates
            .iter_mut()
            .position(|c| c.0.as_mut().unwrap().try_wait().unwrap().is_some())
        {
            break index;
        }
        assert!(
            Instant::now() < deadline,
            "expected one gateway to decline the database"
        );
        thread::sleep(Duration::from_millis(20));
    };
    let rejected = candidates[loser].0.take().unwrap().wait().unwrap();
    assert!(!rejected.success());
    let error = fs::read_to_string(&errors[loser]).unwrap();
    assert!(
        error.contains("A gateway already serves this DB"),
        "{error}"
    );
    test.daemon = candidates[1 - loser].0.take();
    super::super::wait_ready(test.daemon.as_mut().unwrap(), root, false)
}
