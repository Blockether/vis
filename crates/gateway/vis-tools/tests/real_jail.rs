//! PRODUCTION CODE (VERIFY-08). These tests run the production launcher, most of them
//! with the real jail of the host: Seatbelt on macOS, user namespaces or Landlock with
//! seccomp on Linux. Some macOS tests use the unconfined launcher on purpose, to check
//! what it does without a jail: exit status and output, file access, `PATH` and group
//! stop. Nothing here is a model. Do not remove these tests as dead code:
//! they are the evidence for the confinement matrix. A skipped backend is not a pass.
//!
//! No profile gets the shared `/tmp` of the host by default (USER-23). With user namespaces
//! `/tmp` is a link to the temp folder of the session. Seatbelt and Landlock close it.
#![cfg(any(target_os = "macos", target_os = "linux"))]

use std::{
    env, fs, io,
    os::unix::fs::DirBuilderExt,
    path::{Path, PathBuf},
    process::Command,
    sync::atomic::{AtomicUsize, Ordering},
    thread,
    time::{Duration, Instant, SystemTime, UNIX_EPOCH},
};
use vis_policy::{Profile, Rule};
use vis_tools::jail::{Jail, Launcher};
#[cfg(target_os = "macos")]
use vis_tools::worker::host::StopScope;
use vis_tools::worker::host::{LaunchPurpose, LaunchStdio, Launcher as _};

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
fn an_unconfined_worker_that_ends_at_start_keeps_its_status_and_output() {
    let temp = Temp::new();
    let launcher = Launcher::unconfined(mac_jail(&temp.0), temp.0.clone(), temp.0.clone());
    // The child can end before or after the launcher reads its group.
    for round in 0..50 {
        let log = temp.0.join(format!("{round}.log"));
        let mut command = Command::new(temp.0.join("missing"));
        command.current_dir(&temp.0);
        let mut child = launcher
            .spawn(
                command,
                LaunchPurpose::Extension {
                    run_dir: temp.0.clone(),
                },
                LaunchStdio {
                    stdout: None,
                    stderr: Some(fs::File::create(&log).unwrap().into()),
                },
            )
            .unwrap();
        assert!(!child.wait().unwrap().success());
        let output = fs::read_to_string(&log).unwrap();
        assert!(output.contains("No such file"), "{output}");
    }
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
                stderr: Some(fs::File::create(&log).unwrap().into()),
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
#[ignore = "needs the pinned macOS jail release resources and the system C compiler"]
fn isolated_worker_profile_is_enforced_by_seatbelt() {
    use std::net::{Ipv4Addr, TcpListener};
    use vis_policy::WorkerPaths;

    let temp = Temp::new();
    let root = &temp.0;
    let runtime = root.join("runtime");
    let scratch = root.join("scratch");
    fs::create_dir(&runtime).unwrap();
    fs::create_dir(&scratch).unwrap();
    let source = root.join("probe.c");
    let probe = runtime.join("probe");
    fs::write(
        &source,
        r#"
#include <arpa/inet.h>
#include <errno.h>
#include <fcntl.h>
#include <stdlib.h>
#include <string.h>
#include <sys/un.h>
#include <unistd.h>

int main(int argc, char **argv) {
    if (argc != 3 && argc != 4) return 10;
    struct sockaddr_un address = {0};
    address.sun_family = AF_UNIX;
    address.sun_len = sizeof(address);
    if (strlen(argv[2]) >= sizeof(address.sun_path)) return 19;
    memcpy(address.sun_path, argv[2], strlen(argv[2]) + 1);
    int channel = socket(AF_UNIX, SOCK_STREAM, 0);
    if (channel < 0) return 20;
    int result = connect(channel, (struct sockaddr *)&address, sizeof(address));
    int denied = errno == EPERM || errno == EACCES;
    close(channel);
    if (argc == 3 ? result != 0 : (result != -1 || !denied)) return 21;
    int fd = socket(AF_INET, SOCK_STREAM, 0);
    if (fd < 0) return 11;
    struct sockaddr_in local = {0};
    local.sin_family = AF_INET;
    local.sin_addr.s_addr = htonl(INADDR_LOOPBACK);
    local.sin_port = htons(atoi(argv[1]));
    int connected = connect(fd, (struct sockaddr *)&local, sizeof(local));
    int refused = errno == EPERM || errno == EACCES;
    close(fd);
    if (argc == 3) return connected == 0 ? 0 : 12;
    if (connected != -1 || !refused) return 13;
    fd = open("written", O_CREAT | O_WRONLY, 0600);
    if (fd < 0) return 14;
    close(fd);
    if (open("../runtime/blocked", O_CREAT | O_WRONLY, 0600) != -1) return 15;
    if (errno != EPERM && errno != EACCES) return 16;
    if (access("./other", R_OK) != 0) return 17;
    execl("./other", "other", (char *)0);
    return errno == EPERM || errno == EACCES ? 0 : 18;
}
"#,
    )
    .unwrap();
    assert!(
        Command::new("/usr/bin/cc")
            .arg(&source)
            .arg("-o")
            .arg(&probe)
            .status()
            .unwrap()
            .success()
    );
    let other = scratch.join("other");
    fs::copy(&probe, &other).unwrap();
    assert_eq!(Command::new(&other).status().unwrap().code(), Some(10));

    let listener = TcpListener::bind((Ipv4Addr::LOCALHOST, 0)).unwrap();
    let port = listener.local_addr().unwrap().port().to_string();
    // A private host endpoint outside the worker tree. Verify the positive control
    // first so missing paths and broken fixtures cannot count as policy denial.
    let socket = root.join("agent.sock");
    let agent = std::os::unix::net::UnixListener::bind(&socket).unwrap();
    assert!(
        Command::new(&probe)
            .arg(&port)
            .arg(&socket)
            .status()
            .unwrap()
            .success()
    );
    let _control = listener.accept().unwrap();
    let _peer = agent.accept().unwrap();
    let paths = WorkerPaths {
        run_directory: scratch.clone(),
        boot_read_paths: vec![runtime.clone()],
    };
    let profile = Profile::for_isolated_worker(&paths, &paths, &runtime).unwrap();
    let launcher = Launcher::new(
        mac_jail(root),
        move |_: &LaunchPurpose| Ok(profile.clone()),
        scratch.clone(),
        scratch.clone(),
    );
    let mut command = Command::new(&probe);
    command
        .current_dir(&scratch)
        .arg(&port)
        .arg(&socket)
        .arg("confined");
    let mut child = launcher
        .spawn(
            command,
            LaunchPurpose::Version,
            LaunchStdio {
                stdout: None,
                stderr: None,
            },
        )
        .unwrap();
    let status = child.wait().unwrap();
    assert!(status.success(), "isolated probe: {status}");
    assert!(scratch.join("written").exists());
    assert!(!runtime.join("blocked").exists());
}

#[test]
#[cfg(target_os = "macos")]
#[ignore = "needs the pinned macOS jail release resources"]
fn worker_does_not_start_when_seatbelt_profile_cannot_compile() {
    let temp = Temp::new();
    let root = &temp.0;
    let scratch = root.join("scratch");
    fs::create_dir(&scratch).unwrap();
    let jail = mac_jail(root);
    let profile = Profile {
        read_write: vec![scratch.clone()],
        ..Profile::default()
    };
    let spawn = |profile: Profile| {
        let launcher = Launcher::new(
            jail.clone(),
            move |_: &LaunchPurpose| Ok(profile.clone()),
            scratch.clone(),
            scratch.clone(),
        );
        let mut command = Command::new("/bin/sh");
        command
            .current_dir(&scratch)
            .args(["-c", "printf started > marker"]);
        launcher.spawn(
            command,
            LaunchPurpose::Session {
                run_dir: scratch.clone(),
            },
            LaunchStdio {
                stdout: None,
                stderr: None,
            },
        )
    };
    let marker = scratch.join("marker");
    assert!(spawn(profile.clone()).unwrap().wait().unwrap().success());
    assert_eq!(fs::read_to_string(&marker).unwrap(), "started");
    fs::remove_file(&marker).unwrap();

    let broken = Profile {
        read_only: vec![PathBuf::from("relative")],
        ..profile
    };
    match spawn(broken) {
        Ok(mut child) => panic!("worker started despite profile error: {:?}", child.wait()),
        Err(error) => {
            assert_eq!(error.kind(), io::ErrorKind::InvalidInput);
            assert!(error.to_string().contains("compile profile:"), "{error}");
        }
    }
    assert!(!marker.exists());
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
        .args([
            "-c",
            // The tools must work without the shared `xcrun` cache of the user.
            "git --version && git init -q && git status --short && \
             printf 'int main(void) { return 0; }' > main.c && clang main.c -o main && ./main",
        ]);
    let mut child = launcher
        .spawn(
            command,
            LaunchPurpose::Version,
            LaunchStdio {
                stdout: Some(fs::File::create(&log).unwrap()),
                stderr: Some(fs::File::create(root.join("err")).unwrap().into()),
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
fn stopping_an_exited_unconfined_group_preserves_its_status() {
    let temp = Temp::new();
    let root = &temp.0;
    let launcher = Launcher::unconfined(mac_jail(root), root.clone(), root.clone());
    let mut command = Command::new("/usr/bin/true");
    command.current_dir(root).env_clear();
    let mut child = launcher
        .spawn(command, LaunchPurpose::Version, LaunchStdio::default())
        .unwrap();
    // Observe exit without taking the launcher's wait slot.
    let mut info = std::mem::MaybeUninit::uninit();
    // SAFETY: this is our child and waitid writes a siginfo_t into info.
    let result = unsafe {
        libc::waitid(
            libc::P_PID,
            child.id(),
            info.as_mut_ptr(),
            libc::WEXITED | libc::WNOWAIT,
        )
    };
    assert_eq!(result, 0, "{}", io::Error::last_os_error());
    child.signal(StopScope::Tree, false).unwrap();
    child.signal(StopScope::Tree, true).unwrap();
    assert!(child.wait().unwrap().success());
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

#[cfg(target_os = "linux")]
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
                stderr: Some(fs::File::create(&log).unwrap().into()),
            },
        )
        .unwrap();
    (child.wait().unwrap(), fs::read_to_string(log).unwrap())
}

// libtest reports an early return as success. Record only explicit skips and
// completed assertions; CI rejects missing results, including filtered tests.
#[cfg(target_os = "linux")]
fn policy_result(policy: &str, result: &str) {
    eprintln!("Linux jail policy {policy}: {result}");
    if let Some(dir) = env::var_os("VIS_JAIL_TEST_REPORT") {
        fs::write(PathBuf::from(dir).join(policy), result).unwrap();
    }
}

#[cfg(target_os = "linux")]
#[test]
fn linux_jail_denies_network_and_writes_outside_scratch() {
    if vis_tools::jail::userns::proxy_available() {
        policy_result("landlock", "SKIP");
        return;
    }
    let temp = Temp::new();
    let work = temp.0.join("work");
    fs::create_dir(&work).unwrap();
    let Some(jail) = linux_jail(&work) else {
        return;
    };
    let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
    let port = listener.local_addr().unwrap().port();
    let script = format!(
        "printf test > inside || exit 1; (printf test > ../outside) 2>/dev/null && exit 2; \
         (exec 3<>/dev/tcp/127.0.0.1/{port}) 2>/dev/null && exit 3; exit 0"
    );
    let (status, error) = linux_shell(&jail, &work, Profile::default(), &script);
    assert!(status.success(), "{status}: {error}");
    assert!(!temp.0.join("outside").exists());
    policy_result("landlock", "PASS");
}

#[cfg(target_os = "linux")]
#[test]
fn linux_jail_host_feature() {
    let temp = Temp::new();
    // CI sets VIS_REQUIRE_LINUX_JAIL. A probe that cannot run fails CI.
    let _jail = linux_jail(&temp.0);
}

#[cfg(target_os = "linux")]
#[test]
fn linux_jail_enforces_path_masks_and_network() {
    if !vis_tools::jail::userns::proxy_available() {
        policy_result("userns", "SKIP");
        return;
    }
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
    policy_result("userns", "PASS");
}

/// A read-only mount does not stop `connect`. A service of the host answers without a
/// jail, so no socket of the host may be open to a command.
#[cfg(target_os = "linux")]
#[test]
fn linux_jail_reaches_no_service_of_the_host() {
    const CONNECT: &str = r#"
use strict;
use Socket;
no warnings;
# The jail hides the list of names, so it also tries the paths that the host reached.
my @paths;
if (open(my $known, "<", "known")) { chomp(@paths = <$known>); }
my @folders = ("/run", "/var/lib");
while (defined(my $folder = shift @folders)) {
    opendir(my $names, $folder) or next;
    for my $path (map { "$folder/$_" } grep { !/^\.\.?$/ } readdir($names)) {
        push @{ -d $path && !-l $path ? \@folders : \@paths }, $path;
    }
}
my %seen;
for my $path (grep { length($_) < 108 && !$seen{$_}++ } @paths) {
    for my $kind (SOCK_STREAM, SOCK_DGRAM, SOCK_SEQPACKET) {
        socket(my $client, AF_UNIX, $kind, 0) or next;
        my $is_open = eval {
            local $SIG{ALRM} = sub { die };
            alarm 2;
            my $found = connect($client, pack_sockaddr_un($path));
            alarm 0;
            $found;
        };
        if ($is_open) { print STDERR "$path\n"; last; }
    }
}
"#;
    let temp = Temp::new();
    let root = &temp.0;
    let Some(jail) = linux_jail(root) else { return };
    fs::write(root.join("connect.pl"), CONNECT).unwrap();
    let host = Command::new("/usr/bin/perl")
        .arg(root.join("connect.pl"))
        .output()
        .unwrap();
    // Without a service on the host the test would prove nothing.
    if host.stderr.is_empty() {
        missing_probe("The host has no service with a socket in /run");
        return;
    }
    fs::write(root.join("known"), &host.stderr).unwrap();
    let (status, reached) = linux_shell(
        &jail,
        root,
        Profile::default(),
        "exec /usr/bin/perl connect.pl",
    );
    assert!(status.success(), "{status}: {reached}");
    assert_eq!(reached, "", "A command reached a service of the host.");
    let reached = session_shell(&jail, root, "exec /usr/bin/perl connect.pl 2>&1");
    assert_eq!(
        reached, "",
        "A session shell reached a service of the host."
    );

    // Names resolve as before, also when the file is a link to /run.
    if let Ok(names) = fs::read_to_string("/etc/resolv.conf") {
        let script = "/bin/cat /etc/resolv.conf > names";
        let (status, error) = linux_shell(&jail, root, Profile::default(), script);
        assert!(status.success(), "{status}: {error}");
        assert_eq!(fs::read_to_string(root.join("names")).unwrap(), names);
    }
}

/// Production code on a real kernel jail, not a model. It runs on both Linux
/// backends. Keep it: it is evidence for the confinement matrix (VERIFY-08).
#[cfg(target_os = "linux")]
#[test]
fn linux_jail_confines_every_process_and_never_falls_back() {
    // Not under /tmp: a mounted path there leaves the namespace jail without its /tmp link.
    let temp = Temp(
        PathBuf::from(env!("CARGO_TARGET_TMPDIR"))
            .canonicalize()
            .unwrap()
            .join(format!("vis-jail-gap-{}", std::process::id())),
    );
    let work = temp.0.join("work");
    fs::create_dir_all(&work).unwrap();
    let Some(jail) = linux_jail(&work) else {
        return;
    };
    let secret = temp.0.join("secret");
    fs::write(&secret, "canary").unwrap();
    fs::write(work.join("own"), "visible").unwrap();
    std::os::unix::fs::symlink(&secret, work.join("alias")).unwrap();
    let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
    let port = listener.local_addr().unwrap().port();
    let probe = format!(
        "#!/bin/bash\n\
         on() {{ test \"$only\" = \"\" || test \"$only\" = \"$1\"; }}\n\
         only=$2\n\
         test \"$(/bin/cat own)\" = visible || exit 21\n\
         on secret && test -n \"$(/bin/cat ../secret 2>/dev/null)\" && exit 22\n\
         on alias && test -n \"$(/bin/cat alias 2>/dev/null)\" && exit 23\n\
         on outside && (printf x > ../outside) 2>/dev/null && exit 24\n\
         on network && (exec 3<>/dev/tcp/127.0.0.1/{port}) 2>/dev/null && exit 25\n\
         printf done > \"$1\" || exit 26\n"
    );
    fs::write(work.join("probe"), &probe).unwrap();
    fs::set_permissions(
        work.join("probe"),
        std::os::unix::fs::PermissionsExt::from_mode(0o700),
    )
    .unwrap();

    // Control: without a jail each denied action succeeds, and the probe reports it.
    for (check, code) in [
        ("secret", 22),
        ("alias", 23),
        ("outside", 24),
        ("network", 25),
    ] {
        let open = Command::new("/bin/bash")
            .current_dir(&work)
            .args(["probe", "unconfined", check])
            .status()
            .unwrap();
        assert_eq!(open.code(), Some(code), "control {check}");
    }
    fs::remove_file(temp.0.join("outside")).unwrap();

    for (name, script) in [
        ("direct", "/bin/bash probe direct"),
        ("nested", "/bin/bash -c '/bin/bash probe nested; exit $?'"),
        ("background", "/bin/bash probe background & wait $!"),
        ("scratch", "./probe scratch"),
    ] {
        let (status, error) = linux_shell(&jail, &work, Profile::default(), script);
        assert!(status.success(), "{name}: {status}: {error}");
        assert_eq!(fs::read_to_string(work.join(name)).unwrap(), "done");
    }
    assert!(!temp.0.join("outside").exists());

    // A policy that the backend cannot apply refuses the start. Nothing runs.
    let refused = Profile {
        read_write: vec!["/usr".into()],
        ..Profile::default()
    };
    let launcher = Launcher::new(
        jail,
        move |_: &LaunchPurpose| Ok(refused.clone()),
        work.clone(),
        work.clone(),
    );
    let mut command = Command::new("/bin/bash");
    command
        .current_dir(&work)
        .args(["-c", "printf ran > fallback"]);
    let started = launcher.spawn(command, LaunchPurpose::Version, LaunchStdio::default());
    let error = started.expect_err("a refused policy started a process");
    assert_eq!(error.kind(), io::ErrorKind::PermissionDenied, "{error}");
    assert!(!work.join("fallback").exists());
}

/// Production code on a real kernel jail, not a model. The profile is valid, but
/// the kernel refuses to apply it. Keep it: it is evidence for VERIFY-08.
#[cfg(target_os = "linux")]
#[test]
fn linux_jail_refuses_the_start_when_the_kernel_refuses_a_valid_policy() {
    const CHILD: &str = "VIS_TEST_KERNEL_REFUSAL";
    // The limit stays on a process for its whole life, so use a process of its own.
    if env::var_os(CHILD).is_none() {
        let output = Command::new(env::current_exe().unwrap())
            .args([
                "--exact",
                "linux_jail_refuses_the_start_when_the_kernel_refuses_a_valid_policy",
                "--nocapture",
                "--test-threads=1",
            ])
            .env(CHILD, "1")
            .output()
            .unwrap();
        let log = String::from_utf8_lossy(&output.stderr);
        eprintln!("{log}");
        assert!(output.status.success(), "{}", output.status);
        // A filter that matches no test also succeeds. Require a result.
        assert!(log.contains("kernel refusal: ") || log.contains("SKIP real jail test"));
        return;
    }
    let temp = Temp(
        PathBuf::from(env!("CARGO_TARGET_TMPDIR"))
            .canonicalize()
            .unwrap()
            .join(format!("vis-jail-kernel-{}", std::process::id())),
    );
    let work = temp.0.join("work");
    fs::create_dir_all(&work).unwrap();
    let Some(jail) = linux_jail(&work) else {
        return;
    };
    // Control: the kernel accepts this policy before the limit.
    let (status, error) = linux_shell(&jail, &work, Profile::default(), "printf ran > before");
    assert!(status.success(), "{status}: {error}");
    assert!(work.join("before").exists());

    fill_landlock_layers();
    // Control: a process without a jail still starts and writes here.
    let open = Command::new("/bin/bash")
        .current_dir(&work)
        .args(["-c", "printf ran > open"])
        .status()
        .unwrap();
    assert!(open.success() && work.join("open").exists());

    let launcher = Launcher::new(
        jail,
        |_: &LaunchPurpose| Ok(Profile::default()),
        work.clone(),
        work.clone(),
    );
    let mut command = Command::new("/bin/bash");
    command
        .current_dir(&work)
        .args(["-c", "printf ran > fallback"]);
    let log = work.join("refusal");
    let stdio = LaunchStdio {
        stdout: None,
        stderr: Some(fs::File::create(&log).unwrap().into()),
    };
    // A backend may refuse in the launcher or in the child before it runs the command.
    match launcher.spawn(command, LaunchPurpose::Version, stdio) {
        Err(error) => {
            let text = error.to_string();
            assert!(text.contains("Argument list too long"), "{text}");
            eprintln!("kernel refusal: start: {text}");
        }
        Ok(mut child) => {
            let status = child.wait().unwrap();
            let error = fs::read_to_string(&log).unwrap();
            // The namespace supervisor reports the failed setup step with status 125.
            assert_eq!(status.code(), Some(125), "{error}");
            assert!(error.contains("stage="), "{error}");
            eprintln!("kernel refusal: child: {status}: {}", error.trim());
        }
    }
    assert!(!work.join("fallback").exists());
}

/// Use all 16 Landlock layers of this thread. The rules name only new block
/// devices, so plain commands still work. The kernel then refuses one more
/// layer (E2BIG) and, as in each Landlock domain, any mount.
#[cfg(target_os = "linux")]
fn fill_landlock_layers() {
    const MAKE_BLOCK: u64 = 1 << 11;
    let handled = MAKE_BLOCK;
    // SAFETY: the calls take flags, one live u64 of the given size and an owned descriptor.
    unsafe {
        assert_eq!(libc::prctl(libc::PR_SET_NO_NEW_PRIVS, 1, 0, 0, 0), 0);
        let rules = libc::syscall(
            libc::SYS_landlock_create_ruleset,
            &raw const handled,
            size_of::<u64>(),
            0,
        );
        assert!(rules >= 0, "Landlock: {}", io::Error::last_os_error());
        for layer in 1..=16 {
            let applied = libc::syscall(libc::SYS_landlock_restrict_self, rules, 0);
            assert_eq!(applied, 0, "layer {layer}: {}", io::Error::last_os_error());
        }
        let extra = libc::syscall(libc::SYS_landlock_restrict_self, rules, 0);
        let error = io::Error::last_os_error();
        assert_eq!(extra, -1, "the kernel accepted a 17th layer");
        assert_eq!(error.raw_os_error(), Some(libc::E2BIG), "{error}");
    }
}

#[cfg(target_os = "linux")]
#[test]
fn linux_jail_stops_a_confined_tree() {
    use vis_tools::worker::host::StopScope;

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
    assert_eq!(
        child.signal(StopScope::Worker, true).unwrap_err().kind(),
        io::ErrorKind::Unsupported
    );
    let before = bytes();
    launcher.end_retired().unwrap();
    let deadline = Instant::now() + Duration::from_secs(3);
    while bytes() == before && Instant::now() < deadline {
        thread::sleep(Duration::from_millis(10));
    }
    assert!(bytes() > before, "cleanup stopped a live tree");
    child.signal(StopScope::Tree, true).unwrap();
    child.wait().unwrap();
    drop(child);
    thread::sleep(Duration::from_millis(100));
    let after = bytes();
    thread::sleep(Duration::from_millis(100));
    assert_eq!(bytes(), after, "a child survived tree stop");
    // Worker-only stop was refused; the launcher has no retired trees.
    launcher.end_retired().unwrap();
    launcher.end_retired().unwrap();
}

#[test]
#[cfg_attr(
    target_os = "macos",
    ignore = "needs the pinned macOS jail release resources"
)]
fn confined_package_tool_runs_one_request_and_limits_its_reply() {
    use vis_contract::package::Target;
    use vis_tools::jail::PackageTool;
    use vis_tools::worker::host::{CommandPaths, Package, PackageEnvironment, PackageToolCommand};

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
    vis_testkit::write_program(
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
    let package = Package::read_at(&package_root, Target::LinuxArm64).unwrap();
    let scratch = root.join("scratch");
    fs::create_dir(&scratch).unwrap();
    let launcher = Launcher::new(
        jail,
        |_: &LaunchPurpose| Ok(Profile::default()),
        root.clone(),
        scratch,
    );
    let input = serde_json::json!({"root":package_root,"implementation":"toy"});
    let environment = PackageEnvironment::default();
    let call = |command, output_limit, timeout| {
        launcher.run_package_tool(PackageTool {
            package: &package,
            command,
            paths: CommandPaths::default(),
            request: input.as_object().unwrap(),
            profile: Profile::default(),
            environment: &environment,
            deadline: Instant::now() + timeout,
            output_limit,
        })
    };
    let timeout = Duration::from_secs(5);
    let reply = call(PackageToolCommand::Files, 1024, timeout).unwrap();
    assert_eq!(
        reply,
        serde_json::json!({"ok":true,"paths":["bin/example"]})
    );
    assert!(!package_root.join("bin/new").exists());
    assert_eq!(
        call(PackageToolCommand::Files, 10, timeout)
            .unwrap_err()
            .kind(),
        io::ErrorKind::InvalidData
    );
    assert_eq!(
        call(PackageToolCommand::Inspect, 1024, timeout)
            .unwrap_err()
            .to_string(),
        "Not available."
    );
    assert_eq!(
        call(
            PackageToolCommand::Prepare,
            1024,
            Duration::from_millis(250)
        )
        .unwrap_err()
        .kind(),
        io::ErrorKind::TimedOut
    );
}

/// Run one shell command of a session. Its work folder is also its temp folder.
/// Return what the command printed.
fn session_shell(jail: &Jail, work: &Path, script: &str) -> String {
    // Landlock gives the shell of a session more than other commands.
    let profile = Profile {
        read_write: vec![work.into()],
        landlock_shell: true,
        ..Profile::default()
    };
    let launcher = Launcher::new(
        jail.clone(),
        move |_: &LaunchPurpose| Ok(profile.clone()),
        work.into(),
        work.into(),
    );
    let mut command = Command::new("/bin/bash");
    command
        .current_dir(work)
        .env("TMPDIR", work)
        .args(["-c", script]);
    let (out, log) = (work.join("stdout"), work.join("stderr"));
    let stdio = LaunchStdio {
        stdout: Some(fs::File::create(&out).unwrap()),
        stderr: Some(fs::File::create(&log).unwrap().into()),
    };
    let mut child = launcher
        .spawn(command, LaunchPurpose::Version, stdio)
        .unwrap();
    let status = child.wait().unwrap();
    let error = fs::read_to_string(log).unwrap();
    assert!(status.success(), "{status}: {error}");
    fs::read_to_string(out).unwrap()
}

/// List what a session can do with a file of someone else in a shared folder.
/// `owner_reads` returns the file as its owner sees it.
fn crossings(
    jail: &Jail,
    other: &Path,
    file: &str,
    owner_reads: impl Fn() -> String,
) -> Vec<&'static str> {
    let mut found = Vec::new();
    let (dir, name) = file.rsplit_once('/').unwrap();
    let seen = session_shell(
        jail,
        other,
        &format!("ls -a '{dir}' 2>/dev/null | grep -Fx '{name}'; cat '{file}' 2>/dev/null; true"),
    );
    if seen.contains(name) {
        found.push("list");
    }
    if seen.contains("canary") {
        found.push("read");
    }
    session_shell(
        jail,
        other,
        &format!("(printf changed > '{file}') 2>/dev/null; true"),
    );
    if owner_reads() != "canary" {
        found.push("change");
    }
    session_shell(jail, other, &format!("rm -f '{file}' 2>/dev/null; true"));
    if owner_reads().is_empty() {
        found.push("delete");
    }
    found
}

/// Two sessions with their own work folders, outside `/tmp`.
fn two_sessions() -> (Temp, [PathBuf; 2]) {
    let base = PathBuf::from(env!("CARGO_TARGET_TMPDIR"))
        .canonicalize()
        .unwrap();
    // Tests run in parallel in one process, so each call needs its own folder.
    static NEXT: AtomicUsize = AtomicUsize::new(0);
    let count = NEXT.fetch_add(1, Ordering::Relaxed);
    let temp = Temp(base.join(format!("vis-two-sessions-{}-{count}", std::process::id())));
    let works = ["a", "b"].map(|name| temp.0.join(name));
    for work in &works {
        fs::create_dir_all(work).unwrap();
    }
    (temp, works)
}

/// `/tmp` does not connect two sessions, or a session and the host.
fn check_tmp_between_sessions(jail: &Jail, works: &[PathBuf; 2]) {
    let mut report = Vec::new();
    for (owner, other) in [(&works[0], &works[1]), (&works[1], &works[0])] {
        let label = owner.file_name().unwrap().to_str().unwrap();
        let file = format!("/tmp/vis-two-sessions-{}-{label}", std::process::id());
        let read = || session_shell(jail, owner, &format!("cat '{file}' 2>/dev/null; true"));
        // Control: the temp folder of the session works.
        let own = session_shell(
            jail,
            owner,
            "printf own > \"$TMPDIR/own\" && cat \"$TMPDIR/own\"",
        );
        assert_eq!(own, "own");

        session_shell(
            jail,
            owner,
            &format!("(printf canary > '{file}') 2>/dev/null; true"),
        );
        if read() == "canary" {
            eprintln!("session {label}: /tmp is writable");
            let found = crossings(jail, other, &file, read);
            report.extend(found.iter().map(|act| format!("session {label}: {act}")));
        } else {
            eprintln!("session {label}: /tmp is not writable");
        }
        let _ = fs::remove_file(&file);

        // The host owns this file. The control shows that the host can use it.
        let host = format!("{file}-host");
        fs::write(&host, "canary").unwrap();
        let read = || fs::read_to_string(&host).unwrap_or_default();
        assert_eq!(read(), "canary");
        let found = crossings(jail, other, &host, read);
        report.extend(found.iter().map(|act| format!("host file: {act}")));
        let _ = fs::remove_file(&host);
    }
    assert!(report.is_empty(), "/tmp is shared: {}", report.join(", "));
}

/// Production code on the real jail, not a model. Keep it: it is evidence that
/// two sessions do not share `/tmp` (USER-23).
#[test]
#[cfg_attr(
    target_os = "macos",
    ignore = "needs the pinned macOS jail release resources"
)]
fn two_sessions_do_not_share_tmp() {
    let (_temp, works) = two_sessions();
    #[cfg(target_os = "macos")]
    let jail = mac_jail(&works[0]);
    #[cfg(target_os = "linux")]
    let Some(jail) = linux_jail(&works[0]) else {
        return;
    };
    check_tmp_between_sessions(&jail, &works);
}

/// Production code on the real jail, not a model. Keep it: it is evidence that
/// two sessions do not share memory files in `/dev/shm` (USER-23).
#[cfg(target_os = "linux")]
#[test]
fn two_sessions_do_not_share_memory_files() {
    let (_temp, works) = two_sessions();
    let Some(jail) = linux_jail(&works[0]) else {
        return;
    };
    let file = format!("/dev/shm/vis-two-sessions-{}", std::process::id());
    fs::write(&file, "canary").unwrap();
    let read = || fs::read_to_string(&file).unwrap_or_default();
    let mut report = crossings(&jail, &works[1], &file, read);
    let _ = fs::remove_file(&file);
    session_shell(
        &jail,
        &works[0],
        &format!("(printf canary > '{file}') 2>/dev/null; true"),
    );
    if read() == "canary" {
        report.push("a session writes the shared folder");
    }
    let _ = fs::remove_file(&file);
    assert!(
        report.is_empty(),
        "/dev/shm is shared: {}",
        report.join(", ")
    );
}

/// Production code on the real jail, not a model. No session may use the `xcrun`
/// cache in the temp folder of the user. Keep it: evidence for USER-23.
#[test]
#[cfg(target_os = "macos")]
#[ignore = "needs the pinned macOS jail release resources"]
fn two_sessions_do_not_share_the_xcrun_cache() {
    let (_temp, works) = two_sessions();
    let jail = mac_jail(&works[0]);
    let output = Command::new("/usr/bin/getconf")
        .arg("DARWIN_USER_TEMP_DIR")
        .output()
        .unwrap();
    let dir = PathBuf::from(String::from_utf8(output.stdout).unwrap().trim())
        .canonicalize()
        .unwrap();
    // A name of its own: do not touch the real cache of the user.
    let file = dir.join(format!("xcrun_db-vis-test-{}", std::process::id()));
    let name = file.to_str().unwrap();
    session_shell(
        &jail,
        &works[0],
        &format!("(printf canary > '{name}') 2>/dev/null; true"),
    );
    let read = || fs::read_to_string(&file).unwrap_or_default();
    let found = if read() == "canary" {
        crossings(&jail, &works[1], name, read)
    } else {
        eprintln!("the xcrun cache is not writable");
        Vec::new()
    };
    let _ = fs::remove_file(&file);
    assert!(
        found.is_empty(),
        "the xcrun cache is shared: {}",
        found.join(", ")
    );
}
