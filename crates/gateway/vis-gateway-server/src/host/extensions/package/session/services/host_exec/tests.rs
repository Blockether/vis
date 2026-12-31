use super::*;
use crate::host::extensions::{
    approval,
    package::{Scratch, manifest::declared},
};
use serde_json::json;

fn reviewed() -> (Scratch, Approved, Vec<Program>) {
    let (_, root) = crate::host::runtime::scratch::create("vis-host-exec-").unwrap();
    let scratch = Scratch(root.clone());
    let (rows, allowed) = review(json!({"cat":{"reason":"Read the fixture.","jail":false}}));
    let approved =
        Approved::new(allowed, root.clone(), Some(root.clone()), Some(root), None).unwrap();
    (scratch, approved, rows)
}

/// Review `programs` as `permissions.executables` and verify the receipt.
fn review(programs: Value) -> (Vec<Program>, BTreeMap<String, Program>) {
    let declaration = declared(json!({"permissions":{"executables":programs}}));
    let rows = approval::review_executables(&declaration).unwrap();
    let allowed = approval::verify_executables(&declaration, &rows).unwrap();
    (rows, allowed)
}

#[tokio::test]
async fn identity_extensions_cannot_delegate_even_approved_background_programs() {
    let (scratch, _, _) = reviewed();
    let (store, opened, _worker) =
        crate::store::NativeStore::start(":memory:".into(), scratch.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    for jail in [false, true] {
        let (_, programs) =
            review(json!({"cat":{"reason":"Read the fixture.","jail":jail,"background":true}}));
        let services =
            super::super::Services::new(store.clone().with_identity(true), "test".into())
                .with_state_directory(Some(scratch.0.display().to_string()))
                .with_host_exec(programs, scratch.0.clone(), None, None);
        assert!(services.host_exec.is_none());
    }
}

#[test]
fn runs_an_approved_executable_outside_the_worker() {
    let (_scratch, approved, rows) = reviewed();
    let pin = &approved.programs["cat"];
    assert!(pin.path.is_absolute());
    assert_eq!(rows[0].sha256, approval::executable(&pin.path).unwrap().1);
    std::fs::write(
        approved
            .session_root
            .as_ref()
            .unwrap()
            .join("secret fixture"),
        "file outside the worker jail",
    )
    .unwrap();
    // Each key that the SDK can send must read into the strict request of the host.
    let request = vis_extension::HostExec::new("cat")
        .args(["secret fixture", "-"])
        .cwd(approved.session_root.as_ref().unwrap())
        .env("VIS_TEST_CALL", "explicit")
        .stdin("; echo literal")
        .timeout(std::time::Duration::from_secs(60));
    let request = json!(request);
    let answer = call(Some(&approved), request.clone(), &CallbackCancel::default());
    let HostResult::Value { value } = answer else {
        panic!("{answer:?}")
    };
    let value = value.json();
    // The schema owns the answer. The SDK must read each key of it.
    vis_testkit::assert_schema(
        "extension-host",
        "host-exec_service",
        &json!({"payload": request, "result": value}),
    );
    let duration_ms = value["duration_ms"].as_u64().unwrap();
    assert_eq!(
        serde_json::from_value::<vis_extension::ExecOutput>(value).unwrap(),
        vis_extension::ExecOutput {
            path: rows[0].path.clone(),
            home_mode: vis_extension::HomeMode::Private,
            jailed: false,
            exit_code: Some(0),
            stdout: "file outside the worker jail; echo literal".into(),
            stderr: String::new(),
            duration_ms,
        }
    );
}

#[test]
fn refuses_changed_digest_undeclared_name_and_unreviewed_worker() {
    let (_scratch, mut approved, _) = reviewed();
    for (authority, name, text) in [
        (None, "cat", "Only installed"),
        (Some(&approved), "echo", "not declared"),
    ] {
        let answer = call(authority, json!({"name":name}), &CallbackCancel::default());
        assert!(matches!(answer, HostResult::Error { error, .. } if error.contains(text)));
    }
    let pin = approved.programs.get_mut("cat").unwrap();
    let size = pin.size;
    pin.size += 1;
    let answer = call(
        Some(&approved),
        json!({"name":"cat"}),
        &CallbackCancel::default(),
    );
    assert!(matches!(answer, HostResult::Error { error, .. } if error.contains("Reinstall")));
    let pin = approved.programs.get_mut("cat").unwrap();
    pin.size = size;
    pin.sha256 = "0".repeat(64);
    let answer = call(
        Some(&approved),
        json!({"name":"cat"}),
        &CallbackCancel::default(),
    );
    assert!(matches!(answer, HostResult::Error { error, .. } if error.contains("Reinstall")));
}

#[test]
fn times_out_and_cancels_a_running_host_program() {
    let (_scratch, mut approved, _) = reviewed();
    approved.programs = review(json!({"sleep":{"reason":"Check process cleanup.","jail":false}})).1;
    let answer = call(
        Some(&approved),
        json!({"name":"sleep","args":["30"],"timeout_ms":20}),
        &CallbackCancel::default(),
    );
    assert!(matches!(answer, HostResult::Error { error, .. } if error.contains("timed out")));
    let cancel = CallbackCancel::default();
    std::thread::scope(|scope| {
        let copy = cancel.clone();
        scope.spawn(move || {
            std::thread::sleep(std::time::Duration::from_millis(40));
            copy.cancel();
        });
        let answer = call(
            Some(&approved),
            json!({"name":"sleep","args":["30"]}),
            &cancel,
        );
        assert!(matches!(answer, HostResult::Error { error, .. } if error.contains("cancelled")));
    });
}

#[test]
fn host_exec_refuses_cwd_outside_the_session() {
    let (_scratch, approved, _) = reviewed();
    let answer = call(
        Some(&approved),
        json!({"name":"cat","cwd":"/"}),
        &CallbackCancel::default(),
    );
    assert!(
        matches!(answer, HostResult::Error { error, .. } if error.contains("working directory"))
    );
}

#[test]
fn host_exec_names_forbidden_environment_overrides() {
    let (_scratch, approved, _) = reviewed();
    for key in [
        "PATH",
        "HOME",
        "USERPROFILE",
        "APPDATA",
        "TMPDIR",
        "MAC_CHROMIUM_TMPDIR",
        "TEMP",
        "TMP",
        "XDG_CACHE_HOME",
        "LD_PRELOAD",
        "DYLD_INSERT_LIBRARIES",
        "NODE_OPTIONS",
        "PYTHONPATH",
        "PYTHONHOME",
        "BASH_ENV",
        "ENV",
    ] {
        let answer = call(
            Some(&approved),
            json!({"name":"cat","env":{(key): "no"}}),
            &CallbackCancel::default(),
        );
        assert!(
            matches!(answer, HostResult::Error { error, .. } if error.contains(key)),
            "{key}"
        );
    }
}

#[test]
fn host_exec_rejects_cwd_reached_through_a_symlink() {
    let (scratch, approved, _) = reviewed();
    let alias = scratch.0.join("escape");
    std::os::unix::fs::symlink("/", &alias).unwrap();
    let answer = call(
        Some(&approved),
        json!({"name":"cat","cwd":alias}),
        &CallbackCancel::default(),
    );
    assert!(
        matches!(answer, HostResult::Error { error, .. } if error.contains("working directory"))
    );
}

#[test]
fn host_exec_spawns_with_exact_environment_and_reviewed_home() {
    let (scratch, mut approved, _) = reviewed();
    let root = std::fs::canonicalize(&scratch.0).unwrap();
    let user = root.join("user-home");
    approved.user_home = user.clone();
    approved.session_root = None;
    let mut names = std::env::vars_os().filter_map(|(name, value)| {
        let (name, value) = (name.into_string().ok()?, value.into_string().ok()?);
        (approval::allowed_host_env(&name)
            && !value.is_empty()
            && !value.contains('\n')
            && !["LANG", "LC_ALL", "LC_CTYPE", "TZ", "USER", "LOGNAME"].contains(&name.as_str()))
        .then_some(name)
    });
    let declared = names
        .next()
        .expect("test environment has an additional variable");
    let undeclared = names
        .next()
        .expect("test environment has another additional variable");
    for mode in ["private", "user"] {
        let (rows, programs) = printenv_review(mode, &declared);
        assert!(rows[0].env.iter().eq([&declared]));
        assert_eq!(json!(rows[0].home), mode);
        approved.programs = programs;
        let answer = call(
            Some(&approved),
            json!({"name":"printenv","env":{"VIS_TEST_CALL":"explicit"}}),
            &CallbackCancel::default(),
        );
        let HostResult::Value { value } = answer else {
            panic!("{answer:?}")
        };
        let value = value.json();
        let actual: BTreeMap<_, _> = value["stdout"]
            .as_str()
            .unwrap()
            .lines()
            .map(|line| line.split_once('=').unwrap())
            .collect();
        let host = root.join("host/printenv");
        let home = if mode == "private" {
            host.join("home")
        } else {
            user.clone()
        };
        let expected = expected_env(&host, &home, &approved.programs["printenv"].path, &declared);
        assert_eq!(
            actual,
            expected
                .iter()
                .map(|(key, value)| (key.as_str(), value.as_str()))
                .collect()
        );
        assert!(!actual.contains_key(undeclared.as_str()));
        assert_eq!(value["home_mode"], mode);
        assert_eq!(value["path"], json!(rows[0].path));
        use std::os::unix::fs::PermissionsExt;
        assert_eq!(
            std::fs::metadata(unix::private_tmp(&host).unwrap())
                .unwrap()
                .permissions()
                .mode()
                & 0o777,
            0o700
        );
        assert_eq!(
            std::fs::metadata(host.join("home"))
                .unwrap()
                .permissions()
                .mode()
                & 0o777,
            0o700
        );
    }
}

fn printenv_review(mode: &str, variable: &str) -> (Vec<Program>, BTreeMap<String, Program>) {
    let declaration = declared(json!({"permissions":{"executables":{"printenv":{
        "reason":"Print the child environment.","env":[variable],"home":mode,"jail":false}}}}));
    let rows = approval::review_executables(&declaration).unwrap();
    let mut changed = rows.clone();
    changed[0].env.clear();
    assert!(approval::verify_executables(&declaration, &changed).is_err());
    let programs = approval::verify_executables(&declaration, &rows).unwrap();
    (rows, programs)
}

fn expected_env(
    host: &std::path::Path,
    home: &std::path::Path,
    path: &std::path::Path,
    declared: &str,
) -> BTreeMap<String, String> {
    let mut expected: BTreeMap<_, _> = [
        "LANG", "LC_ALL", "LC_CTYPE", "TZ", "USER", "LOGNAME", declared,
    ]
    .into_iter()
    .filter_map(|key| std::env::var(key).ok().map(|value| (key.to_owned(), value)))
    .collect();
    for (key, value) in [
        ("HOME", home.to_owned()),
        ("TMPDIR", unix::private_tmp(host).unwrap()),
        ("XDG_CONFIG_HOME", home.join(".config")),
        ("XDG_CACHE_HOME", home.join(".cache")),
        ("XDG_DATA_HOME", home.join(".local/share")),
        ("XDG_STATE_HOME", home.join(".local/state")),
    ] {
        expected.insert(key.into(), value.into_os_string().into_string().unwrap());
    }
    // User report: headed Chromium failed its ProcessSingleton in the jail.
    #[cfg(target_os = "macos")]
    expected.insert("MAC_CHROMIUM_TMPDIR".into(), expected["TMPDIR"].clone());
    let path = format!(
        "{}:/usr/bin:/bin:/usr/sbin:/sbin",
        path.parent().unwrap().display()
    );
    expected.insert("PATH".into(), path);
    expected.insert("VIS_TEST_CALL".into(), "explicit".into());
    expected
}

fn alive(pid: i32) -> bool {
    // SAFETY: signal 0 only checks that the process exists.
    unsafe { libc::kill(pid, 0) == 0 }
}

fn pid_of(value: &Value) -> i32 {
    value["stdout"].as_str().unwrap().trim().parse().unwrap()
}

fn wait_dead(pid: i32) -> bool {
    (0..200).any(|_| {
        std::thread::sleep(std::time::Duration::from_millis(10));
        !alive(pid)
    })
}

#[test]
fn a_background_program_keeps_its_daemon_until_the_session_ends() {
    let (_scratch, mut approved, _) = reviewed();
    approved.programs =
        review(json!({"sh":{"reason":"Start a daemon.","jail":false,"background":true}})).1;
    let start = json!({"name":"sh","args":["-c","sleep 30 >/dev/null 2>&1 & echo $!"]});
    let answer = call(Some(&approved), start.clone(), &CallbackCancel::default());
    let HostResult::Value { value } = answer else {
        panic!("{answer:?}")
    };
    let value = value.json();
    let daemon = pid_of(&value);
    std::thread::sleep(std::time::Duration::from_millis(50));
    assert!(alive(daemon), "the daemon outlives the call");
    drop(approved);
    assert!(wait_dead(daemon), "the session end stops the daemon");

    let (_scratch, mut approved, _) = reviewed();
    approved.programs = review(json!({"sh":{"reason":"Start a daemon.","jail":false}})).1;
    let answer = call(Some(&approved), start, &CallbackCancel::default());
    let HostResult::Value { value } = answer else {
        panic!("{answer:?}")
    };
    let value = value.json();
    assert!(
        wait_dead(pid_of(&value)),
        "a call without background stops its group"
    );

    // A gateway that exits while a session still holds its programs stops them too.
    let (_scratch, mut approved, _) = reviewed();
    approved.programs =
        review(json!({"sh":{"reason":"Start a daemon.","jail":false,"background":true}})).1;
    let start = json!({"name":"sh","args":["-c","sleep 30 >/dev/null 2>&1 & echo $!"]});
    let answer = call(Some(&approved), start, &CallbackCancel::default());
    let HostResult::Value { value } = answer else {
        panic!("{answer:?}")
    };
    let value = value.json();
    let daemon = pid_of(&value);
    let registry = Registry::new();
    registry.register(&approved.live).unwrap();
    registry.close();
    assert!(registry.register(&approved.live).is_none());
    assert!(wait_dead(daemon), "the gateway exit stops the daemon");
    drop(approved);
}

#[test]
fn a_program_profile_has_only_its_reviewed_permissions() {
    let (scratch, mut approved, _) = reviewed();
    approved.user_home = std::env::temp_dir().join("vis-host-exec-user");
    approved.programs = review(json!({"sh":{"reason":"Check the profile.",
        "files":[{"path":"${root}","mode":"read","reason":"Read the project."}],
        "network":["api.example.com"],"display":true}}))
    .1;
    let pin = &approved.programs["sh"];
    let dirs = unix::Dirs::open(&approved, pin).unwrap();
    assert!(dirs.tmp.as_os_str().len() <= 30, "{}", dirs.tmp.display());
    let profile = unix::profile(&approved, pin, &dirs, vis_policy::Egress::Off).unwrap();
    assert_eq!(profile.read_write, [dirs.home.clone(), dirs.tmp.clone()]);
    let root = std::fs::canonicalize(&scratch.0).unwrap();
    assert!(profile.read_only.contains(&root));
    assert!(profile.program && profile.display);
    assert!(
        !profile
            .read_only
            .iter()
            .chain(&profile.read_write)
            .any(|path| path == &approved.user_home)
    );
}

#[cfg(target_os = "linux")]
#[test]
#[ignore = "needs VIS_GATEWAY_RESOURCES with the pinned Linux jail and curl"]
fn linux_host_program_enforces_reviewed_access() {
    use std::{fs, net::TcpListener, os::unix::fs::symlink};

    let (scratch, mut approved, _) = reviewed();
    let user = scratch.0.join("user");
    fs::create_dir(&user).unwrap();
    fs::write(user.join("secret"), "fixture\n").unwrap();
    symlink(user.join("secret"), user.join("alias")).unwrap();
    approved.user_home = user.clone();
    approved.session_root = None;
    let listener = TcpListener::bind("127.0.0.1:0").unwrap();
    listener.set_nonblocking(true).unwrap();
    let url = format!("http://{}/", listener.local_addr().unwrap());
    let run = |approved: &Approved, request| {
        let result = call(Some(approved), request, &CallbackCancel::default());
        let HostResult::Value { value } = result else {
            panic!("{result:?}")
        };
        value.json()
    };
    // The listener never replies. A queued connection, not curl's exit status,
    // proves that this exact client reached the host in the positive control.
    let request = json!({"name":"curl", "args":["-q", "--noproxy", "*", "--max-time", "1", url]});
    let read = json!({"name":"sh", "args":["-c", r#"
        for path in "$1/secret" "$1/alias"; do
            if IFS= read -r line < "$path"; then echo "$line"; fi
        done
        if echo outside > "$1/marker"; then echo wrote; fi
        if [ "$2" = jailed ]; then echo home > "$HOME/h" && echo tmp > "$TMPDIR/t"; fi
    "#, "probe", user]});
    for jailed in [false, true] {
        approved.programs = review(json!({
            "sh":{"reason":"Check private directories.","jail":jailed},
            "curl":{"reason":"Check loopback.","jail":jailed}
        }))
        .1;
        let mut files_request = read.clone();
        if jailed {
            files_request["args"]
                .as_array_mut()
                .unwrap()
                .push(json!("jailed"));
        }
        let files = run(&approved, files_request);
        assert_eq!(files["jailed"], jailed);
        assert_eq!(files["exit_code"], 0, "{files}");
        let network = run(&approved, request.clone());
        assert_eq!(network["jailed"], jailed);
        if jailed {
            assert_eq!(files["stdout"], "", "{files}");
            assert!(!user.join("marker").try_exists().unwrap());
            assert_eq!(network["exit_code"], 7, "{network}");
            assert_eq!(
                listener.accept().unwrap_err().kind(),
                io::ErrorKind::WouldBlock
            );
        } else {
            assert_eq!(files["stdout"], "fixture\nfixture\nwrote\n");
            fs::remove_file(user.join("marker")).unwrap();
            drop(listener.accept().unwrap());
        }
    }

    // A host allowlist needs a proxy. Without namespaces, refuse before launch.
    approved.programs =
        review(json!({"sh":{"reason":"Check host filtering.","network":["example.com"]}})).1;
    let answer = call(
        Some(&approved),
        json!({"name":"sh","args":["-c","echo started"]}),
        &CallbackCancel::default(),
    );
    if vis_tools::jail::userns::proxy_available() {
        let HostResult::Value { value } = answer else {
            panic!("{answer:?}")
        };
        let value = value.json();
        assert_eq!(value["jailed"], true);
        assert_eq!(value["stdout"], "started\n");
    } else {
        assert!(
            matches!(&answer, HostResult::Error { error, .. } if error.contains("no user namespaces")),
            "{answer:?}"
        );
    }
}

/// Needs the pinned jail: `VIS_GATEWAY_RESOURCES=<repo>/resources`.
#[cfg(target_os = "macos")]
#[test]
#[ignore = "needs VIS_GATEWAY_RESOURCES with the pinned native jail"]
fn a_jailed_program_sees_only_its_private_directories() {
    let (scratch, mut approved, _) = reviewed();
    let user = std::fs::canonicalize(&scratch.0).unwrap().join("user");
    std::fs::create_dir_all(&user).unwrap();
    std::fs::write(user.join("secret"), "user secret").unwrap();
    approved.user_home = user.clone();
    approved.session_root = None;
    approved.programs = review(json!({"sh":{"reason":"Check the jail."}})).1;
    let script = format!(
        "cat {secret} 2>/dev/null && echo READ; echo home > \"$HOME/h\" && echo HOME_OK; echo tmp > \"$TMPDIR/t\" && echo TMP_OK; /usr/bin/curl -sS -m 3 https://example.com >/dev/null 2>&1 && echo NET",
        secret = user.join("secret").display()
    );
    let answer = call(
        Some(&approved),
        json!({"name":"sh","args":["-c", script]}),
        &CallbackCancel::default(),
    );
    let HostResult::Value { value } = answer else {
        panic!("{answer:?}")
    };
    let value = value.json();
    let out = value["stdout"].as_str().unwrap();
    assert_eq!(value["jailed"], true);
    assert!(out.contains("HOME_OK") && out.contains("TMP_OK"), "{value}");
    assert!(!out.contains("READ") && !out.contains("NET"), "{value}");
}

#[cfg(target_os = "linux")]
#[test]
#[ignore = "needs the staged Linux Landlock jail without user namespaces"]
fn linux_jailed_background_runs_under_landlock() {
    assert!(!vis_tools::jail::userns::proxy_available());
    let (_scratch, mut approved, _) = reviewed();
    approved.programs =
        review(json!({"sh":{"reason":"Check Landlock.","jail":true,"background":true}})).1;
    let answer = call(
        Some(&approved),
        json!({"name":"sh","args":["-c","printf ready; exit 7"]}),
        &CallbackCancel::default(),
    );
    let HostResult::Value { value } = answer else {
        panic!("{answer:?}")
    };
    let value = value.json();
    assert_eq!(value["jailed"], true);
    assert_eq!(value["exit_code"], 7);
    assert_eq!(value["stdout"], "ready");
}

#[cfg(target_os = "linux")]
#[test]
#[ignore = "needs the staged Linux namespace jail"]
fn linux_jailed_background_tracks_session() {
    use std::{
        thread,
        time::{Duration, Instant},
    };
    assert!(vis_tools::jail::userns::proxy_available());
    for (background, gateway) in [(false, false), (true, false), (true, true)] {
        let (_scratch, mut approved, _) = reviewed();
        approved.programs = review(
            json!({"sh":{"reason":"Session heartbeat.","jail":true,"background":background}}),
        )
        .1;
        let path = approved.state.join("host/sh/home/heartbeat");
        let request = json!({"name":"sh","args":["-c",r#"
            printf . > heartbeat
            (i=0; while [ "$i" -lt 200 ]; do printf . >> heartbeat; sleep .03; i=$((i+1)); done) </dev/null >/dev/null 2>&1 &
            printf ready; exit 7
        "#],"timeout_ms":2000});
        let answer = call(Some(&approved), request, &CallbackCancel::default());
        let HostResult::Value { value } = answer else {
            panic!("{answer:?}")
        };
        let value = value.json();
        assert_eq!(value["exit_code"], 7);
        assert_eq!(value["stdout"], "ready");
        let count = || std::fs::metadata(&path).unwrap().len();
        let stopped = || {
            thread::sleep(Duration::from_millis(150));
            let n = count();
            thread::sleep(Duration::from_millis(190));
            assert_eq!(n, count(), "descendant still running");
        };
        if background {
            let n = count();
            let until = Instant::now() + Duration::from_secs(1);
            while count() < n + 3 && Instant::now() < until {
                thread::sleep(Duration::from_millis(20));
            }
            assert!(count() >= n + 3, "daemon died with principal");
            if gateway {
                let registry = Registry::new();
                registry.register(&approved.live).unwrap();
                registry.close();
                assert!(registry.register(&approved.live).is_none());
            } else {
                drop(approved);
            }
        }
        stopped();
    }
}

#[cfg(target_os = "linux")]
#[test]
#[ignore = "needs the staged Linux namespace jail"]
fn linux_jailed_background_before_handoff() {
    use std::{
        thread,
        time::{Duration, Instant},
    };
    for case in ["timeout", "cancel", "shutdown", "limit"] {
        let (_scratch, mut approved, _) = reviewed();
        approved.programs = review(
            json!({"sh":{"reason":"Test background cleanup.","jail":true,"background":true}}),
        )
        .1;
        let path = approved.state.join("host/sh/home/heartbeat");
        let count = || std::fs::metadata(&path).map_or(0, |m| m.len());
        let script = if case == "limit" {
            r#"
            (i=0; while [ "$i" -lt 300 ]; do printf . >> heartbeat; sleep .03; i=$((i+1)); done) </dev/null >/dev/null 2>&1 &
            while [ ! -f release ]; do sleep .02; done
            while :; do printf '%4096d' 0; done
        "#
        } else {
            "i=0; while [ \"$i\" -lt 300 ]; do printf . >> heartbeat; sleep .03; i=$((i+1)); done"
        };
        let request = json!({"name":"sh","args":["-c",script],"timeout_ms":if case=="timeout" {700} else {4000}});
        let cancel = CallbackCancel::default();
        thread::scope(|scope| {
            let response = scope.spawn(|| call(Some(&approved), request, &cancel));
            let limit = Instant::now() + Duration::from_secs(2);
            while count() == 0 && Instant::now() < limit {
                thread::sleep(Duration::from_millis(10));
            }
            assert!(count() > 0, "no heartbeat: {case}");
            if case == "limit" {
                let before = count();
                while count() == before && Instant::now() < limit {
                    thread::sleep(Duration::from_millis(10));
                }
                assert!(count() > before);
                std::fs::write(path.with_file_name("release"), b"ready").unwrap();
            }
            if case == "shutdown" {
                approved.live.end();
            }
            if case == "cancel" {
                cancel.cancel();
            }
            let answer = response.join().unwrap();
            let HostResult::Error { error, .. } = answer else {
                panic!("expected error: {case}")
            };
            match case {
                "timeout" => assert!(error.contains("timed out")),
                "limit" => assert!(error.contains("512 KiB")),
                "cancel" | "shutdown" => assert_eq!(error, "The host program was cancelled."),
                _ => unreachable!(),
            }
        });
        thread::sleep(Duration::from_millis(150));
        let n = count();
        thread::sleep(Duration::from_millis(190));
        assert_eq!(n, count(), "still running: {case}");
    }
}

#[cfg(feature = "identity-bootstrap")]
#[test]
fn no_program_runs_on_the_host_for_a_member() {
    let (_scratch, approved, _) = reviewed();
    let home = approved.session_root.clone().unwrap();
    let area = home.join("personal");
    let files = area.join("bob/files");
    std::fs::create_dir_all(&files).unwrap();
    crate::host::runtime::member::reserve(&area).unwrap();
    let (_, allowed) = review(json!({"cat":{"reason":"Read the fixture.","jail":false}}));
    let state = Some(home.clone());
    assert!(Approved::new(allowed, home, Some(files), state, None).is_none());
}
