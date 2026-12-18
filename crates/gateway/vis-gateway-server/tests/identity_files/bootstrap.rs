use super::{Gateway, Home, Human, LocalFiles, fs, key};
use vis_gateway_core::ports::identity::StoreError;
use vis_gateway_server::identity_files::{
    bootstrap::{Enrollment, Installation, Slot, Startup, initialize},
    protection::{Policy, Protection, Secrets},
};

#[derive(Default)]
struct Pins {
    current: Option<Installation>,
    fail: bool,
}
impl Enrollment for Pins {
    fn current(&self) -> Result<Option<Installation>, StoreError> {
        Ok(self.current)
    }
    fn publish(&mut self, installation: Installation) -> Result<(), StoreError> {
        if self.fail || self.current.is_some() {
            return Err(StoreError::Conflict);
        }
        self.current = Some(installation);
        Ok(())
    }
}
fn launch(pins: &mut Pins, g: &Home, h: Option<&Home>) -> Result<Installation, StoreError> {
    let (a, b) = (key(1), key(2));
    let policy = Policy {
        ml_dsa65: Protection::Software,
        ed25519: Protection::Software,
    };
    let gateway = LocalFiles::open(&g.0, Gateway)?;
    let gs = Secrets::headless(Gateway, [1; 32], policy, &a)?;
    let gateway = Slot {
        files: &gateway,
        secrets: &gs,
    };
    if let Some(h) = h {
        let human = LocalFiles::open(&h.0, Human)?;
        let hs = Secrets::headless(Human, [2; 32], policy, &b)?;
        initialize(
            pins,
            &gateway,
            Some(Slot {
                files: &human,
                secrets: &hs,
            }),
        )
    } else {
        initialize(pins, &gateway, None)
    }
}
#[test]
fn retry_publication_then_reopen_without_replacing_either_identity() {
    let g = Home::new("boot-g");
    let h = Home::new("boot-h");
    let mut pins = Pins {
        fail: true,
        ..Pins::default()
    };
    let file = |home: &Home| home.0.join("identity.sealed");
    assert!(launch(&mut pins, &g, Some(&h)).is_err());
    assert!(pins.current.is_none());
    let original = || [fs::read(file(&g)).unwrap(), fs::read(file(&h)).unwrap()];
    let before = original();
    pins.fail = false;
    let first = launch(&mut pins, &g, Some(&h)).unwrap();
    assert_ne!(first.gateway, first.owner.unwrap());
    assert_eq!(pins.current, Some(first));
    assert_eq!(launch(&mut pins, &g, Some(&h)).unwrap(), first);
    assert!(launch(&mut pins, &g, None).is_err());
    assert_eq!(original(), before);
    fs::remove_file(file(&h)).unwrap();
    assert!(launch(&mut pins, &g, Some(&h)).is_err());
    assert!(!file(&h).exists());
    assert_eq!(pins.current, Some(first));
}
#[test]
fn remote_installation_never_acquires_local_owner() {
    let g = Home::new("remote-g");
    let h = Home::new("remote-h");
    let mut pins = Pins::default();
    let remote = launch(&mut pins, &g, None).unwrap();
    assert!(remote.owner.is_none());
    assert!(launch(&mut pins, &g, Some(&h)).is_err());
    assert_eq!(fs::read_dir(&h.0).unwrap().count(), 0);
    assert_eq!(launch(&mut pins, &g, None).unwrap(), remote);
}

fn disk(g: &Home, h: Option<&Home>, first: bool) -> Result<Installation, StoreError> {
    with_host(g, h, first, |host| host.open(&g.0))
}

fn with_host<T>(
    g: &Home,
    h: Option<&Home>,
    first: bool,
    action: impl FnOnce(Startup<'_>) -> Result<T, StoreError>,
) -> Result<T, StoreError> {
    let (a, b) = (key(1), key(2));
    let policy = Policy {
        ml_dsa65: Protection::Software,
        ed25519: Protection::Software,
    };
    let gateway = LocalFiles::open(&g.0, Gateway)?;
    let gs = Secrets::headless(Gateway, [1; 32], policy, &a)?;
    let human = h.map(|h| LocalFiles::open(&h.0, Human)).transpose()?;
    let hs = Secrets::headless(Human, [2; 32], policy, &b)?;
    action(Startup {
        home: &g.0,
        gateway: Slot {
            files: &gateway,
            secrets: &gs,
        },
        local: human.as_ref().map(|files| Slot {
            files,
            secrets: &hs,
        }),
        allow_first_use: first,
    })
}

#[test]
fn malformed_flags_never_hide_a_requested_identity() {
    for tail in [
        "--gateway --identity=local",
        "--gateway-token --identity=remote",
        "--runtime --identity disabled",
        "--token-file --identity=local",
        "--host --identity=remote",
        "--identity",
        "--identity local --identity disabled",
    ] {
        let (_, cmd) = vis_cli::parse(
            format!("gateway start {tail}")
                .split_whitespace()
                .map(str::to_owned),
        );
        assert!(
            matches!(cmd, vis_cli::Command::Display(out) if out.code != 0),
            "{tail}"
        );
    }
}

#[test]
fn startup_mode_never_overrides_the_host_or_pins() {
    use vis_gateway_server::IdentityMode::{Auto, Disabled, Local, Remote};
    let g = Home::new("mode-g");
    let h = Home::new("mode-h");
    let run = |local, mode| {
        with_host(&g, if local { Some(&h) } else { None }, true, |host| {
            host.start(&g.0, mode)
        })
    };
    let guard = run(true, Disabled);
    assert!(guard.is_ok());
    let dir = fs::File::open(&g.0).unwrap();
    assert!(matches!(
        dir.try_lock(),
        Err(std::fs::TryLockError::WouldBlock)
    ));
    drop(guard);
    assert!(run(true, Remote).is_err());
    assert!(run(false, Local).is_err());
    assert_eq!(fs::read_dir(&g.0).unwrap().count(), 0);
    assert!(run(true, Auto).unwrap().is_none());
    let first = disk(&g, Some(&h), false).unwrap();
    assert!(run(true, Local).unwrap().is_none());
    assert!(run(false, Remote).is_err());
    assert!(run(true, Disabled).is_err());
    assert_eq!(disk(&g, Some(&h), false).unwrap(), first);
}

#[test]
fn simultaneous_upgrade_publishes_one_pair_and_restart_requires_both() {
    let g = Home::new("upgrade-g");
    let h = Home::new("upgrade-h");
    assert!(disk(&g, Some(&h), false).is_err());
    let barrier = std::sync::Barrier::new(2);
    let start = || {
        barrier.wait();
        disk(&g, Some(&h), true).unwrap()
    };
    let ids = std::thread::scope(|s| {
        let other = s.spawn(start);
        let ids = start();
        assert_eq!(other.join().unwrap(), ids);
        ids
    });
    assert_ne!(ids.owner, Some(ids.gateway));
    assert_eq!(disk(&g, Some(&h), false).unwrap(), ids);
    let path = h.0.join("identity.sealed");
    fs::remove_file(&path).unwrap();
    assert!(disk(&g, Some(&h), true).is_err());
    assert!(!path.exists());
}

#[test]
fn remote_or_unpinned_slot_cannot_be_claimed() {
    let g = Home::new("pin-g");
    let h = Home::new("pin-h");
    assert!(disk(&g, Some(&g), true).is_err());
    let remote = disk(&g, None, true).unwrap();
    assert_eq!(remote.owner, None);
    assert!(disk(&g, Some(&h), true).is_err());
    assert_eq!(disk(&g, None, false).unwrap(), remote);
    let path = g.0.join("installation.pins");
    fs::write(&path, [0; 33]).unwrap();
    assert!(disk(&g, None, true).is_err());
    fs::remove_file(&path).unwrap();
    assert!(disk(&g, Some(&h), true).is_err());
    assert!(!path.exists());
    assert_eq!(fs::read_dir(&h.0).unwrap().count(), 0);
}

#[test]
fn gateway_start_initializes_before_runtime() {
    const CHILD: &str = "VIS_TEST_BOOTSTRAP_START";
    if let Some(root) = std::env::var_os(CHILD) {
        assert_eq!(std::env::var_os("VIS_HOME").as_ref(), Some(&root));
        assert_eq!(std::env::var_os("TMPDIR").as_ref(), Some(&root));
        assert_eq!(std::env::var("VIS_LOGIN_ENV").unwrap(), "0");
        let g = Home::new("cli-gateway");
        let h = Home::new("cli-human");
        // Stop before opening a listener. The parent owns the temporary trees.
        let args = [
            "gateway",
            "start",
            "--host",
            "127.0.0.1",
            "--port",
            "0",
            "--identity=local",
        ];
        vis_gateway_server::main_with_startup(args.map(str::to_owned).into(), |home, mode| {
            assert_eq!(mode, vis_gateway_server::IdentityMode::Local);
            assert_eq!(
                home,
                std::path::Path::new(&std::env::var_os("VIS_HOME").unwrap())
            );
            let first = disk(&g, Some(&h), true).unwrap();
            assert_eq!(disk(&g, Some(&h), false).unwrap(), first);
            fs::write(home.join("ready"), b"ok").unwrap();
            Err(std::io::Error::other("stop after bootstrap"))
        })
        .unwrap();
        panic!("start bypassed the hook");
    }
    let home = Home::new("cli-home");
    let output = std::process::Command::new(std::env::current_exe().unwrap())
        .args([
            "--exact",
            "bootstrap::gateway_start_initializes_before_runtime",
            "--nocapture",
        ])
        .env_clear()
        .env("HOME", &home.0)
        .env("VIS_HOME", &home.0)
        .env("TMPDIR", &home.0)
        .env("VIS_LOGIN_ENV", "0")
        .env(CHILD, &home.0)
        .output()
        .unwrap();
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("stop after bootstrap"), "{stderr}");
    assert_eq!(fs::read(home.0.join("ready")).unwrap(), b"ok");
}
