use super::*;
use crate::jail::Jail;
#[cfg(target_os = "linux")]
use vis_policy::Rule;
use vis_policy::{Profile, WorkerPaths};

#[test]
#[ignore = "needs the pinned jail release and, on Linux, permission to make namespaces"]
fn direct_jail_denies_outside_access_streams_state_and_reaps_tree() {
    let resources = PathBuf::from(
        std::env::var_os("VIS_JAIL_TEST_RESOURCES").expect("pinned jail release resources"),
    );
    let private = PrivateDir::make(Path::new("/tmp")).unwrap();
    let root = private.path().canonicalize().unwrap();
    let allowed = root.join("allowed");
    let outside = root.join("outside");
    fs::create_dir(&allowed).unwrap();
    fs::create_dir(&outside).unwrap();
    let jail = Jail::load(&resources, &root).unwrap();
    #[cfg(target_os = "linux")]
    let profile = Profile {
        // Linux shares /tmp by default. Keep the fixture's outside path read-only.
        deny_write: vec![Rule::literal(outside.clone()).unwrap()],
        ..Profile::default()
    };
    #[cfg(target_os = "macos")]
    let profile = Profile::default();
    let launcher = crate::jail::Launcher::new(
        jail,
        move |purpose: &LaunchPurpose| {
            let LaunchPurpose::Worker {
                control_socket,
                run_dir,
            } = purpose
            else {
                panic!("expected direct worker launch");
            };
            let manifest = WorkerPaths {
                run_directory: run_dir.clone(),
                control_socket: control_socket.clone(),
                boot_read_paths: vec![],
            };
            profile
                .clone()
                .for_worker(&manifest, &manifest, None)
                .map_err(io::Error::other)
        },
        allowed.clone(),
        allowed.clone(),
    );
    let (tx, _) = mpsc::channel();
    let (retired, reaped) = mpsc::channel();
    let codec = Codec {
        id: "fake".into(),
        version: 1,
    };
    let session = Session::launch(
        Launch {
            generation: 71,
            launcher: Arc::new(launcher),
            control_root: None,
            run_dir: &allowed,
            offer: Offer {
                codec: codec.clone(),
                features: vec![],
                required_features: vec![],
                limits: Limits::default(),
            },
            calls: Arc::new(Calls(tx)),
            retired: Arc::new(move |generation| retired.send(generation).unwrap()),
        },
        |socket| {
            let mut command = Command::new("/usr/bin/perl");
            command
                .env_clear()
                .current_dir(&allowed)
                .args(["-e", include_str!("direct-peer.pl"), "--"])
                .arg(socket)
                .arg(&outside);
            Ok(command)
        },
    )
    .unwrap();
    let result = exercise(&session, codec, &allowed, &outside, reaped);
    drop(session);
    fs::remove_dir_all(&root).unwrap();
    result.unwrap();
}

fn exercise(
    session: &Session,
    codec: Codec,
    allowed: &Path,
    outside: &Path,
    reaped: mpsc::Receiver<u64>,
) -> Result<()> {
    session.configure(1, json!({}), json!([]), deadline())?;
    let bytes = b"checkpoint";
    session
        .restore(&bytes[..], &bulk::seal(bytes), codec, deadline())
        .expect("restore state");
    let mut out = Vec::new();
    let capture = session
        .capture(&mut out, 1024, deadline())
        .expect("capture state");
    assert_eq!(capture.seal, bulk::seal(bytes));
    assert_eq!(out, bytes);
    let heartbeat = || fs::metadata(allowed.join("heartbeat")).map_or(0, |m| m.len());
    thread::scope(|scope| {
        let eval = scope.spawn(|| session.eval("", None, FOREGROUND).unwrap());
        let limit = deadline();
        while heartbeat() == 0 {
            assert!(Instant::now() < limit, "direct jailed child never ran");
            thread::sleep(Duration::from_millis(10));
        }
        assert!(!outside.join("blocked").exists());
        assert!(session.interrupt(InterruptReason::User).unwrap());
        assert!(!eval.join().unwrap().reusable);
    });
    assert_eq!(reaped.recv_timeout(Duration::from_secs(2)).unwrap(), 71);
    let count = heartbeat();
    thread::sleep(Duration::from_millis(200));
    assert_eq!(
        heartbeat(),
        count,
        "detached jailed child survived retirement"
    );
    Ok(())
}
