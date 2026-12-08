#![cfg(any(target_os = "macos", target_os = "linux"))]

use std::{
    env, fs,
    future::Future,
    io,
    os::unix::fs::DirBuilderExt,
    path::{Path, PathBuf},
    process::Command,
    sync::{
        Arc,
        atomic::{AtomicUsize, Ordering},
    },
    task::{Context, Poll, Wake, Waker},
    thread,
    time::{Duration, Instant, SystemTime, UNIX_EPOCH},
};
use vis_guest::jail::{Jail, Launcher};
#[cfg(target_os = "macos")]
use vis_guest::native::StopScope;
use vis_guest::native::{
    CallbackCancel, HostCalls, HostFailure, HostRequest, LaunchPurpose, LaunchStdio, Launcher as _,
    Package, PackageRuntime, Target,
};
use vis_guest::{
    HostResult, Namespace,
    runtime::{self, Role, Runtime},
};
use vis_policy::{Profile, Rule, WorkerPaths};

struct Temp(PathBuf);
impl Temp {
    fn new() -> Self {
        let nonce = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap()
            .as_nanos();
        static NEXT: AtomicUsize = AtomicUsize::new(0);
        let count = NEXT.fetch_add(1, Ordering::Relaxed);
        let path =
            Path::new("/tmp").join(format!("vis-jail-{}-{nonce}-{count}", std::process::id()));
        fs::DirBuilder::new().mode(0o700).create(&path).unwrap();
        Self(path.canonicalize().unwrap())
    }
}
impl Drop for Temp {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}
#[cfg(target_os = "macos")]
fn resource_root() -> PathBuf {
    env::var_os("VIS_JAIL_TEST_RESOURCES")
        .map(PathBuf::from)
        .expect("Set VIS_JAIL_TEST_RESOURCES to the pinned release resources.")
}
#[cfg(target_os = "macos")]
fn mac_jail(dir: &Path) -> Jail {
    Jail::load(&resource_root(), dir).unwrap()
}

#[test]
#[cfg(target_os = "macos")]
#[ignore = "needs the pinned macOS jail release resources"]
fn real_seatbelt_allows_one_write_and_blocks_denied_paths() {
    let temp = Temp::new();
    let root = &temp.0;
    let scratch = root.join("project");
    let outside = root.join("outside");
    fs::create_dir(&scratch).unwrap();
    fs::create_dir(&outside).unwrap();
    let profile = Profile {
        read_write: vec![scratch.clone()],
        deny_read: vec![Rule::glob(scratch.clone(), "closed*.txt").unwrap()],
        ..Profile::default()
    };
    let launcher = Launcher::new(
        mac_jail(root),
        move |_: &LaunchPurpose| Ok(profile.clone()),
        root.clone(),
        root.clone(),
    );
    let mut command = Command::new("/bin/sh");
    command.current_dir(&scratch).args(["-c", "printf allowed > ok || exit 11; if (printf denied > closed-new.txt) 2>/dev/null; then exit 12; fi; if (printf denied > ../outside/blocked) 2>/dev/null; then exit 13; fi"]);
    let log = root.join("stderr");
    let mut child = launcher
        .spawn(
            command,
            LaunchPurpose::Version,
            LaunchStdio {
                stdout: None,
                stderr: Some(fs::File::create(&log).unwrap()),
            },
        )
        .unwrap();
    let status = child.wait().unwrap();
    assert!(
        status.success(),
        "{status}: {}",
        fs::read_to_string(log).unwrap()
    );
    assert_eq!(fs::read_to_string(scratch.join("ok")).unwrap(), "allowed");
    assert!(!scratch.join("closed-new.txt").exists());
    assert!(!outside.join("blocked").exists());
}

#[test]
#[cfg(target_os = "macos")]
#[ignore = "needs the pinned macOS jail release resources"]
fn git_runs_in_the_jail_through_the_xcode_shims() {
    let temp = Temp::new();
    let root = &temp.0;
    let (work, scratch) = (root.join("work"), root.join("tmp"));
    fs::create_dir(&work).unwrap();
    fs::create_dir(&scratch).unwrap();
    let profile = Profile {
        read_write: vec![work.clone(), scratch.clone()],
        ..Profile::default()
    };
    let launcher = Launcher::new(
        mac_jail(root),
        move |_: &LaunchPurpose| Ok(profile.clone()),
        root.clone(),
        scratch.clone(),
    );
    let log = root.join("log");
    let mut command = Command::new("/bin/sh");
    command
        .env_clear()
        .env("PATH", "/usr/bin:/bin")
        .env("HOME", root)
        .env("TMPDIR", &scratch)
        .current_dir(&work)
        .args(["-c", "git --version && git init -q && git status --short"]);
    let mut child = launcher
        .spawn(
            command,
            LaunchPurpose::Version,
            LaunchStdio {
                stdout: Some(fs::File::create(&log).unwrap()),
                stderr: Some(fs::File::create(root.join("err")).unwrap()),
            },
        )
        .unwrap();
    let status = child.wait().unwrap();
    assert!(
        status.success(),
        "{status}: {}",
        fs::read_to_string(root.join("err")).unwrap()
    );
    assert!(fs::read_to_string(&log).unwrap().starts_with("git version"));
}

#[test]
#[cfg(target_os = "macos")]
#[ignore = "needs the pinned macOS jail release resources"]
fn an_unconfined_launcher_gives_the_files_and_path_of_the_user() {
    let temp = Temp::new();
    let root = &temp.0;
    let outside = root.join("outside");
    fs::create_dir(&outside).unwrap();
    let launcher = Launcher::unconfined(mac_jail(root), root.clone(), root.clone());
    let mut command = Command::new("/bin/sh");
    command.env_clear().args([
        "-c",
        "printf written > outside/file && /bin/ps -o pid= -p $$ > /dev/null && printf %s \"$PATH\" > path",
    ]);
    command.current_dir(root);
    let mut child = launcher
        .spawn(command, LaunchPurpose::Version, LaunchStdio::default())
        .unwrap();
    assert!(child.wait().unwrap().success());
    assert_eq!(fs::read_to_string(outside.join("file")).unwrap(), "written");
    assert_eq!(
        fs::read_to_string(root.join("path")).unwrap(),
        env::var("PATH").unwrap()
    );
}

#[test]
#[cfg(target_os = "macos")]
#[ignore = "needs the pinned macOS jail release resources"]
fn stop_worker_then_clean_up_its_detached_descendants() {
    let temp = Temp::new();
    let root = &temp.0;
    let profile = Profile {
        read_write: vec![root.clone()],
        ..Profile::default()
    };
    let launcher = Launcher::new(
        mac_jail(root),
        move |_: &LaunchPurpose| Ok(profile.clone()),
        root.clone(),
        root.clone(),
    );
    let mut command = Command::new("/usr/bin/perl");
    command.current_dir(root).args([
        "-MPOSIX",
        "-e",
        r#"
        my $c = fork(); die "fork failed" if !defined($c);
        if (!$c) {
            POSIX::setsid() or die "setsid failed";
            for (1..600) {
                open(my $f, ">>", "heartbeat") or die "open failed";
                print $f ".";
                close($f);
                select(undef, undef, undef, 0.1);
            }
            exit(0);
        }
        sleep(60);
    "#,
    ]);
    let mut child = launcher
        .spawn(command, LaunchPurpose::Version, LaunchStdio::default())
        .unwrap();
    let bytes = || fs::metadata(root.join("heartbeat")).map_or(0, |m| m.len());
    let deadline = Instant::now() + Duration::from_secs(3);
    while bytes() == 0 && Instant::now() < deadline {
        thread::sleep(Duration::from_millis(10));
    }
    assert!(bytes() > 0);
    child.capture_descendants(StopScope::Worker).unwrap();
    child.signal(StopScope::Worker, false).unwrap();
    child.wait().unwrap();
    drop(child);
    let before = bytes();
    thread::sleep(Duration::from_millis(300));
    assert!(
        bytes() > before,
        "worker-only stop must preserve the detached child"
    );
    launcher.end_retired().unwrap();
    let after = bytes();
    thread::sleep(Duration::from_millis(300));
    assert_eq!(
        bytes(),
        after,
        "the owner mark must reach the detached child"
    );
}

struct NoCalls;
impl HostCalls for NoCalls {
    fn call(&self, _: HostRequest, _: CallbackCancel) -> Result<HostResult, HostFailure> {
        Err(HostFailure)
    }
}

#[test]
#[cfg_attr(
    target_os = "macos",
    ignore = "needs the pinned jail release and staged session package"
)]
fn real_pinned_session_block_under_jail() {
    let temp = Temp::new();
    let root = &temp.0;
    #[cfg(target_os = "macos")]
    let jail = mac_jail(root);
    #[cfg(target_os = "linux")]
    let Some(jail) = linux_jail(root) else { return };
    let Some(path) = env::var_os("VIS_TEST_SESSION_PACKAGE") else {
        return missing_probe("VIS_TEST_SESSION_PACKAGE is unset");
    };
    let package = Arc::new(Package::read_at(Path::new(&path), Target::host().unwrap()).unwrap());
    let descriptor = package.descriptor().clone();
    let boot = vec![package.root().to_owned()];
    let blocked = root.join("closed.txt");
    let profile = Profile {
        read_write: vec![root.clone()],
        read_only: boot.clone(),
        deny_write: vec![Rule::literal(blocked.clone()).unwrap()],
        ..Profile::default()
    };
    #[cfg(target_os = "linux")]
    fs::write(&blocked, "unchanged").unwrap();
    let approved_root = root.clone();
    let launcher = Launcher::new(
        jail,
        move |purpose: &LaunchPurpose| match purpose {
            LaunchPurpose::Version => Ok(profile.clone()),
            LaunchPurpose::Worker {
                control_socket,
                run_dir,
            } => {
                if run_dir != &approved_root {
                    return Err(io::Error::from(io::ErrorKind::PermissionDenied));
                }
                let manifest = WorkerPaths {
                    run_directory: run_dir.clone(),
                    control_socket: control_socket.clone(),
                    boot_read_paths: boot.clone(),
                };
                profile
                    .clone()
                    .for_worker(&manifest, &manifest, None)
                    .map_err(io::Error::other)
            }
        },
        root.clone(),
        root.clone(),
    );
    let adapter = PackageRuntime::new(
        package,
        root.clone(),
        root.clone(),
        Arc::new(launcher),
        Arc::new(NoCalls),
        Namespace("jail-test".into()),
    );
    let worker = wait(adapter.start(descriptor, Role::Session))
        .unwrap_or_else(|error| panic!("{error:?}: {:?}", worker_logs(root)));
    wait(worker.hello(runtime::Hello {
        role: Role::Session,
        protocol_version: 1,
        limits: Default::default(),
    }))
    .unwrap();
    let eval = |source: &str| {
        wait(worker.eval(runtime::Eval {
            block: "block-test".into(),
            source: source.into(),
            limits: Default::default(),
        }))
        .unwrap()
    };
    let denied_errno = if cfg!(target_os = "linux") { 30 } else { 1 };
    let result = eval(&format!(
        "answer = 42\nprint(answer)\nopen('allowed.txt', 'w').write('allowed')\ntry:\n    open('closed.txt', 'w').write('blocked')\nexcept OSError as error:\n    assert error.errno in ({denied_errno}, 13), error\n    print('denied')",
    ));
    assert!(result.error.is_none(), "{result:?}");
    assert_eq!(result.stdout, "42\ndenied\n");
    assert_eq!(
        fs::read_to_string(root.join("allowed.txt")).unwrap(),
        "allowed"
    );
    #[cfg(target_os = "macos")]
    assert!(!blocked.exists());
    #[cfg(target_os = "linux")]
    assert_eq!(fs::read_to_string(&blocked).unwrap(), "unchanged");
    let captured = wait(worker.capture()).unwrap();
    eval("answer = 23");
    wait(worker.restore(runtime::Restore {
        source: captured.source,
        values: captured.values,
    }))
    .unwrap();
    assert_eq!(eval("print(answer)").stdout, "42\n");
    wait(worker.stop()).unwrap();
}

fn wait<T>(future: impl Future<Output = T>) -> T {
    struct TestWake(thread::Thread);
    impl Wake for TestWake {
        fn wake(self: Arc<Self>) {
            self.0.unpark();
        }
    }
    let mut future = std::pin::pin!(future);
    let waker = Waker::from(Arc::new(TestWake(thread::current())));
    let mut context = Context::from_waker(&waker);
    let deadline = Instant::now() + Duration::from_secs(30);
    loop {
        if let Poll::Ready(value) = future.as_mut().poll(&mut context) {
            return value;
        }
        assert!(Instant::now() < deadline, "worker request timed out");
        thread::park_timeout(deadline.saturating_duration_since(Instant::now()));
    }
}

fn worker_logs(path: &Path) -> Vec<String> {
    fs::read_dir(path)
        .unwrap()
        .flatten()
        .filter_map(|entry| fs::read_to_string(entry.path().join("worker.log")).ok())
        .collect()
}

fn missing_probe(reason: &str) {
    assert!(
        env::var_os("VIS_REQUIRE_LINUX_JAIL").is_none(),
        "Linux jail is required: {reason}"
    );
    eprintln!("SKIP real jail test: {reason}");
}

#[cfg(target_os = "linux")]
fn linux_jail(root: &Path) -> Option<Jail> {
    let Some(resources) = env::var_os("VIS_JAIL_TEST_RESOURCES").map(PathBuf::from) else {
        missing_probe("VIS_JAIL_TEST_RESOURCES is unset");
        return None;
    };
    let jail = Jail::load(&resources, root).unwrap();
    let (status, error) = linux_shell(&jail, root, Profile::default(), "true");
    if status.success() {
        Some(jail)
    } else if error.contains("No permissions to create a new namespace")
        || error.contains("Creating new namespace failed: Operation not permitted")
    {
        missing_probe(error.trim());
        None
    } else {
        panic!("Linux jail feature probe failed: {status}: {error}");
    }
}

#[cfg(target_os = "linux")]
fn linux_shell(
    jail: &Jail,
    root: &Path,
    profile: Profile,
    script: &str,
) -> (std::process::ExitStatus, String) {
    let launcher = Launcher::new(
        jail.clone(),
        move |_: &LaunchPurpose| Ok(profile.clone()),
        root.into(),
        root.into(),
    );
    let mut command = Command::new("/bin/bash");
    command.current_dir(root).args(["-c", script]);
    let log = root.join("stderr");
    let mut child = launcher
        .spawn(
            command,
            LaunchPurpose::Version,
            LaunchStdio {
                stdout: None,
                stderr: Some(fs::File::create(&log).unwrap()),
            },
        )
        .unwrap();
    (child.wait().unwrap(), fs::read_to_string(log).unwrap())
}

#[cfg(target_os = "linux")]
#[test]
fn linux_jail_namespace_feature() {
    let temp = Temp::new();
    // CI sets VIS_REQUIRE_LINUX_JAIL. A probe that cannot run fails CI.
    let _jail = linux_jail(&temp.0);
}

#[cfg(target_os = "linux")]
#[test]
fn linux_jail_enforces_path_masks_and_network() {
    use std::{
        io::{BufRead, BufReader, Write},
        net::TcpListener,
    };
    use vis_policy::Egress;

    let temp = Temp::new();
    let root = &temp.0;
    let Some(jail) = linux_jail(root) else { return };
    let closed = root.join("closed-file.txt");
    fs::write(&closed, "secret").unwrap();
    let closed_dir = root.join("closed-dir.txt");
    fs::create_dir(&closed_dir).unwrap();
    fs::write(closed_dir.join("hidden"), "not visible").unwrap();
    let read_only = root.join("read-only.txt");
    fs::write(&read_only, "readable").unwrap();
    let profile = Profile {
        deny_read: vec![Rule::glob(root.clone(), "closed-*.txt").unwrap()],
        deny_write: vec![Rule::literal(read_only.clone()).unwrap()],
        ..Profile::default()
    };
    let (status, error) = linux_shell(
        &jail,
        root,
        profile,
        r#"
        printf allowed > ok || exit 11
        if (printf denied > read-only.txt) 2>/dev/null; then exit 12; fi
        test -z "$(/bin/cat closed-file.txt)" || exit 13
        test ! -e closed-dir.txt/hidden || exit 14
        if (printf denied > closed-dir.txt/new) 2>/dev/null; then exit 15; fi
    "#,
    );
    assert!(status.success(), "{status}: {error}");
    assert_eq!(fs::read_to_string(root.join("ok")).unwrap(), "allowed");
    assert_eq!(fs::read_to_string(read_only).unwrap(), "readable");
    assert_eq!(fs::read_to_string(closed).unwrap(), "secret");

    let tcp = TcpListener::bind("127.0.0.1:0").unwrap();
    let port = tcp.local_addr().unwrap().port();
    let connect = format!(
        "exec 3<>/dev/tcp/127.0.0.1/{port} || exit 1; printf 'ping\\n' >&3; read -t 3 -r answer <&3 && test \"$answer\" = pong"
    );
    tcp.set_nonblocking(true).unwrap();
    let server = thread::spawn(move || {
        let deadline = Instant::now() + Duration::from_secs(8);
        for _ in 0..2 {
            let mut socket = loop {
                match tcp.accept() {
                    Ok((socket, _)) => break socket,
                    Err(e)
                        if e.kind() == io::ErrorKind::WouldBlock && Instant::now() < deadline =>
                    {
                        thread::sleep(Duration::from_millis(10))
                    }
                    Err(e) => panic!("accept: {e}"),
                }
            };
            socket.set_nonblocking(false).unwrap();
            socket
                .set_read_timeout(Some(Duration::from_secs(3)))
                .unwrap();
            let mut line = String::new();
            BufReader::new(&socket).read_line(&mut line).unwrap();
            assert_eq!(line, "ping\n");
            socket.write_all(b"pong\n").unwrap();
        }
    });
    let (status, error) = linux_shell(
        &jail,
        root,
        Profile {
            egress: Egress::Open,
            ..Profile::default()
        },
        &connect,
    );
    assert!(status.success(), "{status}: {error}");
    let (status, error) = linux_shell(&jail, root, Profile::default(), &connect);
    assert_eq!(status.code(), Some(1), "{status}: {error}");
    let (status, error) = linux_shell(
        &jail,
        root,
        Profile {
            egress: Egress::Proxy {
                port,
                loopback: false,
                loopback_deny: vec![],
            },
            ..Profile::default()
        },
        &connect,
    );
    assert!(status.success(), "{status}: {error}");
    server.join().unwrap();
}

#[cfg(target_os = "linux")]
#[test]
fn linux_jail_stops_a_confined_tree() {
    use vis_guest::native::StopScope;

    let temp = Temp::new();
    let root = &temp.0;
    let Some(jail) = linux_jail(root) else { return };
    let launcher = Launcher::new(
        jail,
        |_: &LaunchPurpose| Ok(Profile::default()),
        root.clone(),
        root.clone(),
    );
    let mut command = Command::new("/bin/bash");
    command.current_dir(root).args([
        "-c",
        "(while true; do printf . >> heartbeat; /bin/sleep .02; done) & wait",
    ]);
    let mut child = launcher
        .spawn(command, LaunchPurpose::Version, LaunchStdio::default())
        .unwrap();
    let bytes = || fs::metadata(root.join("heartbeat")).map_or(0, |m| m.len());
    let deadline = Instant::now() + Duration::from_secs(3);
    while bytes() == 0 && Instant::now() < deadline {
        thread::sleep(Duration::from_millis(10));
    }
    assert!(bytes() > 0);
    assert_eq!(
        child
            .capture_descendants(StopScope::Worker)
            .unwrap_err()
            .kind(),
        io::ErrorKind::Unsupported
    );
    child.signal(StopScope::Tree, true).unwrap();
    child.wait().unwrap();
    drop(child);
    thread::sleep(Duration::from_millis(100));
    let after = bytes();
    thread::sleep(Duration::from_millis(100));
    assert_eq!(bytes(), after, "a child survived tree stop");
}

#[test]
#[cfg_attr(
    target_os = "macos",
    ignore = "needs the pinned macOS jail release resources"
)]
fn confined_package_tool_runs_one_request_and_limits_its_reply() {
    use std::os::unix::fs::PermissionsExt;
    use vis_guest::jail::PackageTool;
    use vis_guest::native::{CommandPaths, Package, PackageEnvironment, PackageOperation, Target};

    let temp = Temp::new();
    let root = &temp.0;
    #[cfg(target_os = "macos")]
    let jail = mac_jail(root);
    #[cfg(target_os = "linux")]
    let Some(jail) = linux_jail(root) else { return };
    let package_root = root.join("package");
    fs::create_dir_all(package_root.join("bin")).unwrap();
    let fixture = vis_testkit::load_fixture("runtime-package");
    let descriptor =
        &fixture["valid"]["Both roles with platform overrides and unavailable operations"]["value"];
    fs::write(
        package_root.join("vis-runtime.json"),
        serde_json::to_vec(descriptor).unwrap(),
    )
    .unwrap();
    let program = package_root.join("bin/example");
    fs::write(
        &program,
        r#"#!/bin/sh
IFS= read -r request || exit 1
case "$1/$2" in
  package-tool/files)
    if (printf blocked > bin/new) 2>/dev/null; then exit 2; fi
    case "$request" in *toy*) printf '{"ok":true,"paths":["bin/example"]}\n';; *) exit 3;; esac ;;
  package-tool/prepare) while :; do /bin/sleep 1; done ;;
  *) printf '{"ok":false,"error":{"message":"Not available."}}\n'; exit 1 ;;
esac
"#,
    )
    .unwrap();
    fs::set_permissions(program, fs::Permissions::from_mode(0o700)).unwrap();
    let package = Package::read_at(&package_root, Target::LinuxArm64).unwrap();
    let launcher = Launcher::new(
        jail,
        |_: &LaunchPurpose| Ok(Profile::default()),
        root.clone(),
        root.clone(),
    );
    let input = serde_json::json!({"root":package_root,"implementation":"toy"});
    let environment = PackageEnvironment::default();
    let call = |operation, output_limit, timeout| {
        launcher.run_package_tool(PackageTool {
            package: &package,
            operation,
            paths: CommandPaths::default(),
            request: input.as_object().unwrap(),
            profile: Profile::default(),
            environment: &environment,
            deadline: Instant::now() + timeout,
            output_limit,
        })
    };
    let timeout = Duration::from_secs(5);
    let reply = call(PackageOperation::Files, 1024, timeout).unwrap();
    assert_eq!(
        reply,
        serde_json::json!({"ok":true,"paths":["bin/example"]})
    );
    assert!(!package_root.join("bin/new").exists());
    assert_eq!(
        call(PackageOperation::Files, 10, timeout)
            .unwrap_err()
            .kind(),
        io::ErrorKind::InvalidData
    );
    assert_eq!(
        call(PackageOperation::Inspect, 1024, timeout)
            .unwrap_err()
            .to_string(),
        "Not available."
    );
    assert_eq!(
        call(PackageOperation::Prepare, 1024, Duration::from_millis(250))
            .unwrap_err()
            .kind(),
        io::ErrorKind::TimedOut
    );
}
