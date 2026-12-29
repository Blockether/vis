use super::*;
use crate::worker::host::{StopScope, WorkerProcess};
use std::{
    io::BufRead,
    thread,
    time::{Duration, Instant},
};

#[test]
fn rejects_ambiguous_copy_and_work_paths() {
    for path in [
        "C:/app",
        "C:app",
        "//host/share",
        "a/../b",
        "a/./b",
        "a//b",
        "NUL.txt",
        "dir/COM¹.txt",
        "LPT9",
        "bad ",
        "bad.",
        "dir/",
        "a:b",
        "a\0b",
    ] {
        assert!(relative_path(path).is_err(), "{path:?}");
    }
    assert!(relative_path("").is_err());
    for path in [
        "dir/name.txt",
        "dir\\name.txt",
        "dir/COM10",
        "dir/résumé.txt",
    ] {
        relative_path(path).unwrap();
    }
}

#[test]
fn sends_work_root_without_a_trailing_separator() {
    let work = PathBuf::from(r"C:\private\work");
    for cwd in [None, Some(Path::new(""))] {
        let path = working_directory(work.clone(), cwd).unwrap();
        assert_eq!(path.as_os_str(), work.as_os_str());
    }
    let cwd = Path::new("approved/nested");
    assert_eq!(
        working_directory(work.clone(), Some(cwd)).unwrap(),
        work.join(cwd)
    );
    assert!(working_directory(work, Some(Path::new("../other"))).is_err());
}

#[test]
fn blobs_preserve_empty_and_unicode_arguments_and_only_explicit_environment() {
    let mut command = Command::new("ignored.exe");
    command
        .env("VAR_B", "two=parts")
        .env("VAR_A", "épée")
        .env_remove("PATH");
    assert_eq!(
        environment(&command).unwrap(),
        "VAR_A=épée\0VAR_B=two=parts\0".as_bytes()
    );
    assert_eq!(environment(&Command::new("ignored.exe")).unwrap(), b"\0");
    assert_eq!(
        blob([OsStr::new("one two"), OsStr::new(""), OsStr::new("é")]).unwrap(),
        "one two\0\0é\0".as_bytes()
    );
    command.env("BAD=NAME", "bad");
    assert!(environment(&command).is_err());
    assert!(blob([OsStr::new("bad\0argument")]).is_err());
}

#[test]
fn refuses_missing_or_modified_release_members_before_creating_a_work_folder() {
    let parent = LibraryDir(private_directory(&std::env::temp_dir(), "visjail-test").unwrap());
    let resources = parent.0.join("resources");
    let folder = resources.join("vis-jail/prebuilds").join(PLATFORM);
    fs::create_dir_all(&folder).unwrap();
    for bad in [None, Some(b"not a DLL".as_slice())] {
        if let Some(bad) = bad {
            fs::write(folder.join(DLL.0), bad).unwrap();
            fs::write(folder.join("visjail.dll.sha256"), DLL.1).unwrap();
        }
        let error = WindowsJail::load(&resources, &parent.0).unwrap_err();
        assert!(error.to_string().starts_with("Windows jail unavailable:"));
        assert_eq!(parent.0.read_dir().unwrap().count(), 1);
    }
}

#[test]
fn finds_release_members_below_a_verbatim_resources_path() {
    let parent = LibraryDir(private_directory(&std::env::temp_dir(), "visjail-test").unwrap());
    let resources = parent.0.join("resources");
    let folder = resources.join("vis-jail").join("prebuilds").join(PLATFORM);
    fs::create_dir_all(&folder).unwrap();
    fs::write(folder.join(DLL.0), b"not a DLL").unwrap();
    fs::write(folder.join("visjail.dll.sha256"), DLL.1).unwrap();
    let verbatim = resources.canonicalize().unwrap();
    assert!(verbatim.to_string_lossy().starts_with(r"\\?\"));
    // The members are found: the bad DLL fails its pin, not the path lookup.
    let error = WindowsJail::load(&verbatim, &parent.0).unwrap_err();
    assert_eq!(error.kind(), io::ErrorKind::InvalidInput, "{error}");
}

fn test_resources() -> PathBuf {
    std::env::var_os("VIS_WINDOWS_JAIL_TEST_RESOURCES")
        .map(PathBuf::from)
        .expect("Set VIS_WINDOWS_JAIL_TEST_RESOURCES to the staged release resources")
}

#[test]
#[ignore = "Wine has no Windows LPAC process boundary"]
fn wine_refuses_to_launch_without_the_lpac_profile() {
    let parent = LibraryDir(private_directory(&std::env::temp_dir(), "visjail-wine-test").unwrap());
    let error = WindowsJail::load(&test_resources(), &parent.0).unwrap_err();
    assert_eq!(error.kind(), io::ErrorKind::Unsupported);
    assert_eq!(
        error.to_string(),
        "Windows jail unavailable: Wine does not enforce AppContainer isolation"
    );
}

/// The libtest name of the probe test. It follows the module, so a moved module keeps it.
fn probe() -> String {
    let module = module_path!();
    let path = module.split_once("::").map_or(module, |(_, path)| path);
    format!("{path}::native_child_probe")
}

#[test]
fn native_child_probe() {
    match std::env::var("VIS_WINDOWS_JAIL_CHILD").as_deref() {
        Ok("pipe") => {
            let cwd = std::env::current_dir().unwrap();
            assert_eq!(cwd.file_name().unwrap(), "work");
            assert_eq!(std::env::var("JAIL_INPUT").unwrap(), "explicit");
            assert!(std::env::var_os("VIS_WINDOWS_JAIL_TEST_RESOURCES").is_none());
            assert_ne!(std::env::var("TEMP").unwrap(), "not-the-private-temp");
            let exe = std::env::current_exe().unwrap();
            assert!(fs::write(exe.with_file_name("guest-write.txt"), b"not allowed").is_err());
            fs::write(cwd.join("guest-write.txt"), b"allowed").unwrap();
            let mut line = String::new();
            io::stdin().lock().read_line(&mut line).unwrap();
            assert_eq!(line.trim_end(), "input proof");
            println!("windows jail pipe proof");
            eprintln!("separate windows jail stderr");
        }
        Ok("terminal") => print!("windows jail terminal proof"),
        Ok("parent") => {
            // The test checks that the Windows Job Object, not this parent,
            // terminates the child when the parent exits.
            #[allow(clippy::zombie_processes)]
            let child = Command::new(std::env::current_exe().unwrap())
                .args(["--exact", &probe()])
                .env("VIS_WINDOWS_JAIL_CHILD", "sleep")
                .spawn()
                .unwrap();
            println!("descendant-id={}", child.id());
        }
        Ok("sleep") => thread::sleep(Duration::from_secs(60)),
        _ => (),
    }
}

#[test]
#[ignore = "Requires Windows 11 / Server 2022 or newer and pinned visjail.dll"]
fn native_windows_copy_in_pipes_conpty_and_job_cleanup() {
    let parent =
        LibraryDir(private_directory(&std::env::temp_dir(), "visjail-native-test").unwrap());
    let mut jail = WindowsJail::load(&test_resources(), &parent.0).unwrap();
    let exe = jail
        .stage(&std::env::current_exe().unwrap(), "probe.exe")
        .unwrap();
    let mut command = Command::new(exe);
    command
        .args(["--exact", &probe(), "--nocapture"])
        .env("VIS_WINDOWS_JAIL_CHILD", "pipe")
        .env("JAIL_INPUT", "explicit")
        .env("TEMP", "not-the-private-temp");
    // A copy after this point does not compile: only a WindowsJail<Preparing> stages.
    let mut jail = jail.seal().unwrap();
    let mut child = jail.spawn(&command, WindowsStdio::Pipes).unwrap();
    assert!(child.id() > 0);
    assert!(child.signal(StopScope::Worker, false).is_err());
    child
        .stdin
        .take()
        .unwrap()
        .write_all(b"input proof\n")
        .unwrap();
    let mut out = String::new();
    child
        .stdout
        .take()
        .unwrap()
        .read_to_string(&mut out)
        .unwrap();
    let mut err = String::new();
    child
        .stderr
        .take()
        .unwrap()
        .read_to_string(&mut err)
        .unwrap();
    assert!(child.wait().unwrap().success(), "{out} {err}");
    assert!(out.contains("windows jail pipe proof"), "{out}");
    assert!(err.contains("separate windows jail stderr"), "{err}");
    assert_eq!(
        fs::read(jail.work_directory().join("guest-write.txt")).unwrap(),
        b"allowed"
    );

    command.env("VIS_WINDOWS_JAIL_CHILD", "terminal");
    let mut child = jail
        .spawn(
            &command,
            WindowsStdio::Terminal {
                rows: 24,
                columns: 80,
            },
        )
        .unwrap();
    assert!(child.stderr.is_none());
    let mut terminal = child.stdout.take().unwrap();
    let reader = thread::spawn(move || {
        let mut bytes = Vec::new();
        terminal.read_to_end(&mut bytes).unwrap();
        bytes
    });
    assert!(child.wait().unwrap().success());
    assert!(
        String::from_utf8_lossy(&reader.join().unwrap()).contains("windows jail terminal proof")
    );

    command.env("VIS_WINDOWS_JAIL_CHILD", "parent");
    let mut child = jail.spawn(&command, WindowsStdio::Merged).unwrap();
    assert!(child.stderr.is_none());
    assert!(child.wait().unwrap().success());
    out.clear();
    child
        .stdout
        .take()
        .unwrap()
        .read_to_string(&mut out)
        .unwrap();
    let descendant: u32 = out
        .lines()
        .find_map(|line| line.strip_prefix("descendant-id="))
        .unwrap()
        .parse()
        .unwrap();
    // The job has no active process now, but the kernel can signal the
    // terminated process object a short time later.
    let until = Instant::now() + Duration::from_secs(10);
    while crate::jail::pid_alive(i64::from(descendant)) {
        assert!(
            Instant::now() < until,
            "The Windows jail job did not stop the descendant"
        );
        thread::sleep(Duration::from_millis(10));
    }

    command.env("VIS_WINDOWS_JAIL_CHILD", "sleep");
    let mut child = jail.spawn(&command, WindowsStdio::Pipes).unwrap();
    assert!(child.try_wait().unwrap().is_none());
    child.signal(StopScope::Tree, true).unwrap();
    let until = Instant::now() + Duration::from_secs(10);
    while child.try_wait().unwrap().is_none() {
        assert!(
            Instant::now() < until,
            "The Windows jail did not stop the job"
        );
        thread::sleep(Duration::from_millis(10));
    }
    assert!(!child.wait().unwrap().success());
    jail.close().unwrap();
    jail.close().unwrap();
    assert!(jail.spawn(&command, WindowsStdio::Pipes).is_err());

    check_project_power_shell(&parent.0);
}

fn check_project_power_shell(parent: &Path) {
    let root = parent.join("project");
    let nested = root.join("nested");
    let second = parent.join("second-project");
    let ungranted = parent.join("ungranted");
    for directory in [&nested, &second, &ungranted] {
        fs::create_dir_all(directory).unwrap();
    }
    let acl = |directory: &Path| {
        let output = Command::new(ffi::system_directory().unwrap().join("icacls.exe"))
            .arg(directory)
            .output()
            .unwrap();
        assert!(output.status.success(), "{output:?}");
        output.stdout
    };
    // A folder below a parent without automatic inheritance has unmarked
    // copies of the parent entries. The grant rewrite gives them the inherited
    // mark again; the rights do not change and no package entry remains.
    let released = |directory: &Path, before: &[u8]| {
        let after = String::from_utf8_lossy(&acl(directory)).into_owned();
        assert!(!after.contains("S-1-15-2-"), "{after}");
        assert_eq!(
            after.replace("(I)", ""),
            String::from_utf8_lossy(before).replace("(I)", "")
        );
    };
    let before = acl(&root);
    let mut jail = WindowsJail::load(&test_resources(), parent).unwrap();
    for directory in [&root, &second] {
        jail.grant_project_root(directory).unwrap();
    }
    assert_ne!(acl(&root), before);
    // A grant after this point does not compile: only a WindowsJail<Preparing> takes grants.
    let mut jail = jail.seal().unwrap();
    assert!(
        jail.spawn_powershell("exit 0", &ungranted, WindowsStdio::Pipes)
            .is_err()
    );
    for directory in [&nested, &second] {
        let mut child = jail
            .spawn_powershell(
                "Set-Content -ErrorAction Stop -LiteralPath 'proof.txt' -Value '42'; Get-Content -LiteralPath 'proof.txt'",
                directory,
                WindowsStdio::Merged,
            )
            .unwrap();
        drop(child.stdin.take());
        let mut out = String::new();
        child
            .stdout
            .take()
            .unwrap()
            .read_to_string(&mut out)
            .unwrap();
        assert!(child.wait().unwrap().success(), "{out}");
        assert_eq!(out.trim(), "42");
        assert_eq!(
            fs::read_to_string(directory.join("proof.txt"))
                .unwrap()
                .trim(),
            "42"
        );
    }
    jail.close().unwrap();
    released(&root, &before);

    let mut jail = WindowsJail::load(&test_resources(), parent).unwrap();
    jail.grant_project_root(&root).unwrap();
    assert!(jail.grant_project_root(&nested).is_err());
    // The failed grant poisons the context: it does not seal, and the drop closes it.
    assert!(jail.seal().is_err());
    released(&root, &before);
}
