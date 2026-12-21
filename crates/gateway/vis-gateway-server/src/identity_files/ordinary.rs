//! Process-wide counters include calls on runtime threads. Only the isolated
//! worker reads them; parallel library tests run in a different process.
use super::{
    Custodian::Gateway,
    LocalFiles, WrappingKey,
    protection::{Platform, Policy, Protection, Secrets},
};
use std::{
    fs,
    path::{Path, PathBuf},
    process::{Child, Command, Stdio},
    sync::atomic::{AtomicUsize, Ordering},
    thread,
    time::{Duration, Instant},
};

use vis_store_sqlite::spaces::Spaces;

pub(super) static FILES: AtomicUsize = AtomicUsize::new(0);
pub(super) static PLATFORM: AtomicUsize = AtomicUsize::new(0);
pub(super) static PROVIDER: AtomicUsize = AtomicUsize::new(0);

#[test]
#[ignore = "isolated child of ordinary_start_never_opens_identity_storage"]
fn worker() {
    assert_eq!(std::env::var("VIS_TEST_ORDINARY").as_deref(), Ok("1"));
    assert!(option_env!("VIS_BUILD_IDENTITY_ROOT").is_none());
    crate::main_with(
        [
            "gateway",
            "start",
            "--host",
            "127.0.0.1",
            "--port",
            "0",
            "--require-token",
        ]
        .map(String::from)
        .into(),
    )
    .unwrap();
    for count in [&FILES, &PLATFORM, &PROVIDER] {
        assert_eq!(count.load(Ordering::Relaxed), 0);
    }
    assert_eq!(Spaces::open_attempts(), 0);
    // Count even rejected attempts. Never touch the real platform vault.
    assert!(Spaces::open(Path::new("relative"), "").is_err());
    assert_eq!(Spaces::open_attempts(), 1);
    assert!(LocalFiles::open(Path::new("relative"), Gateway).is_err());
    assert_eq!(FILES.load(Ordering::Relaxed), 1);
    assert!(Platform::private_group("").is_err());
    assert_eq!(PLATFORM.load(Ordering::Relaxed), 1);
    let key = WrappingKey::import(vec![42; 32]).unwrap();
    let policy = Policy {
        ml_dsa65: Protection::Software,
        ed25519: Protection::Software,
    };
    let secrets = Secrets::headless(Gateway, [1; 32], policy, &key).unwrap();
    secrets.probe(false).unwrap();
    assert!(PROVIDER.load(Ordering::Relaxed) > 0);
    fs::write("observed", b"done").unwrap();
}

struct Process(Child);
impl Drop for Process {
    fn drop(&mut self) {
        let _ = self.0.kill();
        let _ = self.0.wait();
    }
}

struct Home(PathBuf);
impl Drop for Home {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

#[test]
fn ordinary_start_never_opens_identity_storage() {
    let home = Home(
        crate::host::runtime::scratch::create("vis-ordinary-")
            .unwrap()
            .1,
    );
    let root = &home.0;
    let tmp = root.join("tmp");
    fs::create_dir(&tmp).unwrap();
    let state = root.join("vis-home");
    fs::create_dir(&state).unwrap();
    for restart in [false, true] {
        if restart {
            for name in ["identity.sealed", "installation.pins", "activation.pending"] {
                fs::create_dir(state.join(name)).unwrap();
            }
        }
        let banner = root.join("banner");
        let mut process = Process(
            Command::new(std::env::current_exe().unwrap())
                .args([
                    "--ignored",
                    "--exact",
                    "identity_files::ordinary::worker",
                    "--nocapture",
                ])
                .current_dir(root)
                .env_clear()
                .env("HOME", root)
                .env("TMPDIR", &tmp)
                .env("VIS_HOME", &state)
                .env("VIS_GATEWAY_RESOURCES", root)
                .env("VIS_LOGIN_ENV", "0")
                .env("VIS_TEST_ORDINARY", "1")
                .stdin(Stdio::null())
                .stdout(fs::File::create(&banner).unwrap())
                .spawn()
                .unwrap(),
        );
        let child = &mut process.0;
        let deadline = Instant::now() + Duration::from_secs(30);
        while !fs::read_to_string(&banner)
            .unwrap()
            .contains("vis-agent gateway listening on http://127.0.0.1:")
        {
            assert!(
                child.try_wait().unwrap().is_none(),
                "gateway exited before listening"
            );
            assert!(Instant::now() < deadline, "gateway startup timed out");
            thread::sleep(Duration::from_millis(25));
        }
        assert!(
            Command::new("kill")
                .args(["-TERM", &child.id().to_string()])
                .status()
                .unwrap()
                .success()
        );
        loop {
            if let Some(status) = child.try_wait().unwrap() {
                assert!(status.success());
                break;
            }
            assert!(Instant::now() < deadline, "gateway shutdown timed out");
            thread::sleep(Duration::from_millis(25));
        }
        fs::remove_file(root.join("observed")).unwrap();
    }
}
