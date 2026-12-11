use super::*;
use crate::host::extensions::{approval, package::Scratch};
use serde_json::json;

fn reviewed() -> (Scratch, Approved, Vec<Value>) {
    let (_, root) = crate::host::runtime::scratch::create("vis-host-exec-").unwrap();
    let scratch = Scratch(root.clone());
    let declaration = json!({"unjailed":[{"name":"cat","reason":"Read the fixture."}]});
    let rows = approval::review_unjailed(&declaration).unwrap();
    let allowed = approval::unjailed_receipt(&declaration, &json!({"unjailed":rows})).unwrap();
    let approved = Approved::new(allowed, root.clone(), Some(root.clone()), Some(root)).unwrap();
    (scratch, approved, rows)
}

#[test]
fn runs_an_approved_executable_outside_the_worker() {
    let (_scratch, approved, rows) = reviewed();
    let pin = &approved.programs["cat"];
    assert!(pin.path.is_absolute());
    assert_eq!(
        rows[0]["sha256"],
        approval::executable(&pin.path).unwrap().1
    );
    std::fs::write(
        approved
            .session_root
            .as_ref()
            .unwrap()
            .join("secret fixture"),
        "file outside the worker jail",
    )
    .unwrap();
    let answer = call(
        Some(&approved),
        json!({"name":"cat","args":["secret fixture","-"],"stdin":"; echo literal"}),
        &CallbackCancel::default(),
    );
    let HostResult::Value { value } = answer else {
        panic!("{answer:?}")
    };
    assert_eq!(
        value["stdout"],
        "file outside the worker jail; echo literal"
    );
    assert_eq!(value["exit_code"], 0);
    assert_eq!(value["path"], rows[0]["path"]);
    assert_eq!(value["home_mode"], "private");
}

#[test]
fn refuses_changed_digest_undeclared_name_and_unreviewed_worker() {
    let (_scratch, mut approved, _) = reviewed();
    for (authority, name, text) in [
        (None, "cat", "Only installed"),
        (Some(&approved), "echo", "not declared and approved"),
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
    let declaration = json!({"unjailed":[{"name":"sleep","reason":"Check process cleanup."}]});
    approved.programs = approval::unjailed_receipt(
        &declaration,
        &json!({"unjailed":approval::review_unjailed(&declaration).unwrap()}),
    )
    .unwrap();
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
        assert!(matches!(
            answer,
            HostResult::Error {
                cancelled: Some(true),
                ..
            }
        ));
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
        assert_eq!(rows[0]["env"], json!([declared]));
        assert_eq!(rows[0]["home"], mode);
        approved.programs = programs;
        let answer = call(
            Some(&approved),
            json!({"name":"printenv","env":{"VIS_TEST_CALL":"explicit"}}),
            &CallbackCancel::default(),
        );
        let HostResult::Value { value } = answer else {
            panic!("{answer:?}")
        };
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
        assert_eq!(value["path"], rows[0]["path"]);
        use std::os::unix::fs::PermissionsExt;
        assert_eq!(
            std::fs::metadata(host.join("tmp"))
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

fn printenv_review(mode: &str, declared: &str) -> (Vec<Value>, BTreeMap<String, UnjailedProgram>) {
    let declaration = json!({"unjailed":[{"name":"printenv","reason":"Print the child environment.","env":[declared],"home":mode}]});
    let rows = approval::review_unjailed(&declaration).unwrap();
    let receipt = json!({"unjailed":rows});
    let mut changed = receipt.clone();
    changed["unjailed"][0]["env"] = json!([]);
    assert!(approval::unjailed_receipt(&declaration, &changed).is_err());
    let programs = approval::unjailed_receipt(&declaration, &receipt).unwrap();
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
        ("TMPDIR", host.join("tmp")),
        ("XDG_CONFIG_HOME", home.join(".config")),
        ("XDG_CACHE_HOME", home.join(".cache")),
        ("XDG_DATA_HOME", home.join(".local/share")),
        ("XDG_STATE_HOME", home.join(".local/state")),
    ] {
        expected.insert(key.into(), value.into_os_string().into_string().unwrap());
    }
    let path = format!(
        "{}:/usr/bin:/bin:/usr/sbin:/sbin",
        path.parent().unwrap().display()
    );
    expected.insert("PATH".into(), path);
    expected.insert("VIS_TEST_CALL".into(), "explicit".into());
    expected
}
