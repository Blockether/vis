use serde_json::Value;
use std::{
    fs, io,
    path::{Path, PathBuf},
    sync::atomic::{AtomicU64, Ordering},
};
use vis_guest::native::{
    CommandPaths, Package, PackageToolCommand, PythonInterpreter, SystemInterpreter, Target,
    discover_installed,
};
use vis_guest::runtime::package::PackageOperation;
use vis_testkit::{load_fixture, validate_root_schema};

struct Temp(PathBuf);
impl Temp {
    fn new() -> Self {
        static NEXT: AtomicU64 = AtomicU64::new(0);
        loop {
            let nonce = NEXT.fetch_add(1, Ordering::Relaxed);
            let path =
                std::env::temp_dir().join(format!("vis-installed-{}-{nonce}", std::process::id()));
            match fs::create_dir(&path) {
                Ok(()) => return Self(path.canonicalize().unwrap()),
                Err(error) if error.kind() == io::ErrorKind::AlreadyExists => (),
                Err(error) => panic!("Create fixture directory: {error}"),
            }
        }
    }
}
impl Drop for Temp {
    fn drop(&mut self) {
        fs::remove_dir_all(&self.0).unwrap();
    }
}

fn write_descriptor(root: &Path, value: &Value) {
    fs::create_dir_all(root.join("bin")).unwrap();
    for bin in ["example", "example.exe", "toy"] {
        fs::write(
            root.join("bin").join(bin),
            "fixture executable (never started)",
        )
        .unwrap();
    }
    fs::write(
        root.join("vis-runtime.json"),
        serde_json::to_vec(value).unwrap(),
    )
    .unwrap();
}

#[test]
fn resolves_explicit_and_newest_revisions_and_replaces_only_one_command() {
    let home = Temp::new();
    let f = load_fixture("runtime-package");
    let mut value =
        f["valid"]["Both roles with platform overrides and unavailable operations"]["value"]
            .clone();
    for version in ["1.9.0", "1.10.0", "1.10.0-rc1"] {
        value["version"] = version.into();
        assert_eq!(validate_root_schema("runtime-package", &value), Ok(()));
        write_descriptor(&home.0.join("runtimes/example").join(version), &value);
    }
    let selected = Package::discover_at(&home.0, Target::WindowsX64).unwrap();
    assert_eq!(selected.len(), 1);
    let package = &selected[0];
    assert_eq!(package.descriptor().version, "1.10.0");
    let paths = CommandPaths::default();
    let command = package.command(PackageOperation::Session, paths).unwrap();
    assert_eq!(
        command.get_program(),
        package.root().join("bin/example.exe")
    );
    assert_eq!(command.get_args().count(), 0);
    let command = package.command(PackageOperation::Extension, paths).unwrap();
    assert_eq!(command.get_program(), package.root().join("bin/example"));
    for target in [Target::DarwinArm64, Target::LinuxArm64, Target::LinuxX64] {
        let old = Package::resolve_at(&home.0, "example", "1.9.0", target).unwrap();
        assert_eq!(old.descriptor().version, "1.9.0");
        assert_eq!(
            old.command(PackageOperation::Session, paths)
                .unwrap()
                .get_program(),
            old.root().join("bin/example")
        );
    }
    // The contract fixture gives Windows arm64 its own executable, as Windows x64.
    let arm = Package::resolve_at(&home.0, "example", "1.9.0", Target::WindowsArm64).unwrap();
    assert_eq!(
        arm.command(PackageOperation::Session, paths)
            .unwrap()
            .get_program(),
        arm.root().join("bin/example.exe")
    );
    let disabled = Package::resolve_at(&home.0, "example", "1.9.0", Target::DarwinX64).unwrap();
    assert!(disabled.operation_unavailable(PackageOperation::Session));
    let error = disabled
        .command(PackageOperation::Session, paths)
        .unwrap_err();
    assert_eq!(error.kind(), io::ErrorKind::Unsupported);
    assert_eq!(
        error.to_string(),
        "Runtime example does not support session on darwin-x64."
    );
    let tool = Package::resolve_at(&home.0, "example", "1.9.0", Target::DarwinArm64).unwrap();
    assert_eq!(
        tool.command(PackageOperation::Tool, paths)
            .unwrap_err()
            .kind(),
        io::ErrorKind::Unsupported
    );
    assert!(Package::resolve_at(&home.0, "../example", "1.9.0", Target::DarwinX64).is_err());
    value["version"] = "1.11.0".into();
    write_descriptor(&home.0.join("runtimes/example/2.0.0"), &value);
    assert!(Package::discover_at(&home.0, Target::WindowsX64).is_err());
}

#[test]
fn browser_launch_is_not_a_native_command() {
    let home = Temp::new();
    let mut value = serde_json::json!({
        "descriptor_version":2, "id":"fixture", "version":"1.0", "protocol_version":1,
        "display_name":"Fixture", "language":"fixture", "roles":["session"],
        "session":{"tool":{"name":"fixture","source_parameter":"code","description":"Run the fixture."},
                   "state":{"ephemeral":"No saved state."},"prompts":{"core":"Use the fixture.","capabilities":"Run code."}},
        "browser":{"launch":{"session":{"entry":"worker.mjs","transport":"message-port"}},
                   "assets":{"worker.mjs":"0".repeat(64)},"requires":["sandbox","module-worker"]}
    });
    write_descriptor(&home.0, &value);
    let browser_only = Package::read_at(&home.0, Target::LinuxArm64).unwrap();
    assert!(browser_only.operation_unavailable(PackageOperation::Session));
    assert_eq!(
        browser_only
            .command(PackageOperation::Session, CommandPaths::default())
            .unwrap_err()
            .kind(),
        io::ErrorKind::Unsupported
    );

    value["platforms"] =
        serde_json::json!({"linux-arm64":{"commands":{"session":["bin/example"]}}});
    write_descriptor(&home.0, &value);
    let hybrid = Package::read_at(&home.0, Target::LinuxArm64).unwrap();
    assert!(!hybrid.operation_unavailable(PackageOperation::Session));
    assert_eq!(
        hybrid
            .command(PackageOperation::Session, CommandPaths::default())
            .unwrap()
            .get_program(),
        home.0.join("bin/example")
    );
    let other = Package::read_at(&home.0, Target::LinuxX64).unwrap();
    assert!(other.operation_unavailable(PackageOperation::Session));
}

#[test]
fn windows_arm64_selects_its_override_with_unknown_platforms() {
    let home = Temp::new();
    let mut value = load_fixture("runtime-package")["valid"]
        ["Both roles with platform overrides and unavailable operations"]["value"]
        .clone();
    let platforms = &mut value["platforms"];
    platforms["windows-arm64"] =
        serde_json::json!({"commands": {"session": ["bin/example-arm64.exe"]}});
    platforms["linux-arm64"] = serde_json::json!({"unavailable": ["tool"]});
    platforms["linux-x64"] = serde_json::json!({"unavailable": ["tool"]});
    platforms["freebsd-x64"] = serde_json::json!({"unavailable": ["tool"]});
    assert_eq!(platforms.as_object().map(serde_json::Map::len), Some(7));
    let root = home.0.join("runtimes/example/1.0.0");
    write_descriptor(&root, &value);
    fs::write(
        root.join("bin/example-arm64.exe"),
        "fixture executable (never started)",
    )
    .unwrap();
    let paths = CommandPaths::default();
    for (target, program) in [
        (Target::WindowsArm64, "bin/example-arm64.exe"),
        (Target::WindowsX64, "bin/example.exe"),
    ] {
        let package = &Package::discover_at(&home.0, target).unwrap()[0];
        let command = package.command(PackageOperation::Session, paths).unwrap();
        assert_eq!(command.get_program(), package.root().join(program));
    }
}

#[test]
fn versions_are_single_directory_names() {
    let mut value = load_fixture("runtime-package")["valid"]["Session role only"]["value"].clone();
    for version in ["..", " . ", "a/b", "a:b", "a\u{80}b"] {
        value["version"] = version.into();
        assert!(
            vis_guest::runtime::package::parse_descriptor(&serde_json::to_vec(&value).unwrap())
                .is_err(),
            "{version:?}"
        );
    }
}

#[test]
fn refuses_invalid_descriptors_and_programs_outside_the_package() {
    let home = Temp::new();
    let fixtures = load_fixture("runtime-package");
    for (name, f) in fixtures["invalid"].as_object().unwrap() {
        write_descriptor(&home.0, &f["value"]);
        assert!(
            Package::read_at(&home.0, Target::LinuxArm64).is_err(),
            "accepted {name}"
        );
    }
    let mut fixture = fixtures["valid"]["Session role only"]["value"].clone();
    let other = Temp::new();
    let file = other.0.join("worker");
    fs::write(&file, "outside").unwrap();
    fixture["commands"]["session"][0] = file.to_str().unwrap().into();
    write_descriptor(&home.0, &fixture);
    assert!(Package::read_at(&home.0, Target::LinuxArm64).is_err());
    #[cfg(unix)]
    {
        let link = home.0.join("bin/worker");
        std::os::unix::fs::symlink(&file, link).unwrap();
        fixture["commands"]["session"][0] = "bin/worker".into();
        write_descriptor(&home.0, &fixture);
        assert!(Package::read_at(&home.0, Target::LinuxArm64).is_err());
    }
}

#[test]
fn session_manifest_uses_bounded_inline_utf8() {
    let home = Temp::new();
    let mut value = load_fixture("runtime-package")["valid"]["Session role only"]["value"].clone();
    value["session"]["tool"]["description"] = "Run a block.
Keep this text in the manifest."
        .into();
    let session = value["session"].clone();
    write_descriptor(&home.0, &value);
    let package = Package::read_at(&home.0, Target::LinuxArm64).unwrap();
    assert_eq!(
        serde_json::to_value(&package.descriptor().session).unwrap(),
        session
    );

    value["session"]["tool"]["description"] = "é".repeat(2049).into();
    write_descriptor(&home.0, &value);
    assert!(Package::read_at(&home.0, Target::LinuxArm64).is_err());
}

#[test]
fn review_reads_the_package_once_and_verify_reads_it_again() {
    use std::sync::atomic::{AtomicUsize, Ordering};
    use vis_codec::etag::Sha256Hex;
    use vis_guest::native::PackageDigestInput;

    static HASHES: AtomicUsize = AtomicUsize::new(0);
    fn sha256(input: PackageDigestInput<'_>) -> std::io::Result<String> {
        HASHES.fetch_add(1, Ordering::Relaxed);
        let mut hash = Sha256Hex::default();
        input.feed(&mut |bytes| hash.update(bytes))?;
        Ok(hash.finish())
    }

    let home = Temp::new();
    let store = home.0.join("runtimes");
    let root = store.join("example/1.0.0");
    let value = &load_fixture("runtime-package")["valid"]["Native extension role"]["value"];
    write_descriptor(&root, value);
    let package = Package::read_at(&root, Target::LinuxArm64).unwrap();
    let expected = package.digest().unwrap();
    let package = package.with_sha256(sha256);
    assert_eq!(package.review(&store).unwrap(), expected);
    assert_eq!(HASHES.load(Ordering::Relaxed), 1);
    assert_eq!(
        fs::read_dir(&store)
            .unwrap()
            .filter_map(Result::ok)
            .filter(|entry| entry.path().extension().is_some_and(|ext| ext == "pin"))
            .count(),
        0
    );
    package.verify(&store, &expected).unwrap();
    fs::write(root.join("bin/example"), "changed").unwrap();
    assert!(package.verify(&store, &expected).is_err());
    assert_eq!(HASHES.load(Ordering::Relaxed), 3);
}

#[test]
fn session_presentation_must_have_one_unbroken_fold_scope() {
    let root = Temp::new();
    let mut value = load_fixture("runtime-package")["valid"]["Session role only"]["value"].clone();
    for invalid in [
        "show(fold())",
        "{scope} {scope}",
        "{scope}\n",
        "{scope}\u{2028}",
    ] {
        value["session"]["presentation"]["fold_call"] = invalid.into();
        write_descriptor(&root.0, &value);
        assert!(
            Package::read_at(&root.0, Target::LinuxArm64).is_err(),
            "{invalid:?}"
        );
    }
}

#[test]
fn package_operations_use_only_approved_environment_and_read_only_directories() {
    let home = Temp::new();
    let vis_home = home.0.join("private");
    let runtime = home.0.join("package");
    let directory = home.0.join("read-only directory");
    fs::create_dir(&vis_home).unwrap();
    fs::create_dir(&directory).unwrap();
    let mut value = load_fixture("runtime-package")["valid"]["Both roles with platform overrides and unavailable operations"]
        ["value"]
        .clone();
    value["sandbox"]["environment"] = serde_json::json!([
        {"name":"EXAMPLE_HOME"}, {"name":"EXAMPLE_HOME", "read":true},
        {"name":"EXAMPLE_MODE"}, {"name":"UNAPPROVED"},
        {"name":"LD_PRELOAD"}, {"name":"NODE_OPTIONS"}, {"name":"PRIVATE_KEY"},
        {"name":"VIS_DATA", "read":true}, {"name":"PARENT", "read":true},
        {"name":"RELATIVE", "read":true}
    ]);
    assert_eq!(validate_root_schema("runtime-package", &value), Ok(()));
    write_descriptor(&runtime, &value);
    let package = Package::read_at(&runtime, Target::LinuxArm64).unwrap();
    let grants = package.environment(&home.0, &vis_home, |name| match name {
        "EXAMPLE_HOME" => Some(directory.clone().into_os_string()),
        "EXAMPLE_MODE" => Some("test-mode".into()),
        "UNAPPROVED" => None,
        "VIS_DATA" => Some(vis_home.clone().into_os_string()),
        "PARENT" => Some(home.0.clone().into_os_string()),
        "RELATIVE" => Some("bin".into()),
        _ => panic!("the host must not be asked for {name}"),
    });
    assert_eq!(grants.read_only(), std::slice::from_ref(&directory));
    for (operation, name) in [
        (PackageToolCommand::Inspect, "inspect"),
        (PackageToolCommand::Files, "files"),
        (PackageToolCommand::Prepare, "prepare"),
    ] {
        let mut command = package
            .package_command(operation, CommandPaths::default())
            .unwrap();
        assert_eq!(command.get_current_dir(), Some(package.root()));
        assert_eq!(
            command.get_args().collect::<Vec<_>>(),
            ["package-tool", name]
        );
        grants.apply(&mut command);
        let values = command
            .get_envs()
            .collect::<std::collections::BTreeMap<_, _>>();
        let get = |key| values.get(std::ffi::OsStr::new(key)).copied().flatten();
        assert_eq!(get("EXAMPLE_HOME"), Some(directory.as_os_str()));
        assert_eq!(get("EXAMPLE_MODE"), Some(std::ffi::OsStr::new("test-mode")));
        for name in [
            "LD_PRELOAD",
            "NODE_OPTIONS",
            "PRIVATE_KEY",
            "UNAPPROVED",
            "VIS_DATA",
            "PARENT",
            "RELATIVE",
        ] {
            assert_eq!(get(name), None);
        }
    }
}

#[test]
fn discovers_only_runtime_packages_in_the_vis_home() {
    let home = Temp::new();
    let target = Target::host().unwrap();
    assert!(discover_installed(&home.0).unwrap().is_empty());
    let value =
        load_fixture("runtime-package")["valid"]["Both roles with platform overrides and unavailable operations"]["value"]
            .clone();
    let version = value["version"].as_str().unwrap();
    let dir = home.0.join("runtimes/example").join(version);
    write_descriptor(&dir, &value);
    let found = discover_installed(&home.0).unwrap();
    assert_eq!(found.len(), 1);
    assert_eq!(found[0].root(), &dir);
    assert_eq!(found[0].descriptor().version, version);
    assert_eq!(Package::discover_at(&home.0, target).unwrap().len(), 1);
    fs::remove_dir_all(dir.join("bin")).unwrap();
    assert!(discover_installed(&home.0).is_err());
}

#[test]
fn python_commands_use_only_the_interpreter_bound_by_the_host() {
    let home = Temp::new();
    let mut value = load_fixture("runtime-package")["valid"]
        ["Both roles with platform overrides and unavailable operations"]["value"].clone();
    value["interpreter"] = serde_json::json!({"token":"python", "min_version":"3.12"});
    value["commands"] = serde_json::json!({
        "session":["bin/example", "${python}"],
        "package":["${python}", "-I", "${runtime_dir}/peer.py"],
        "extension":["${python}", "-I", "${runtime_dir}/peer.py", "worker"]
    });
    value.as_object_mut().unwrap().remove("platforms");
    assert_eq!(validate_root_schema("runtime-package", &value), Ok(()));
    write_descriptor(&home.0, &value);
    let package = Package::read_at(&home.0, Target::LinuxArm64).unwrap();
    let paths = CommandPaths::default();
    assert!(package.command(PackageOperation::Session, paths).is_err());
    let executable = home.0.join("absolute python");
    let prefix = home.0.join("venv");
    let base_prefix = home.0.join("base python");
    let probe_json = r#"{"version":[3,12,1]}"#;
    let package = package.with_python(std::sync::Arc::new(PythonInterpreter {
        executable: executable.clone(),
        prefix: prefix.clone(),
        base_prefix: base_prefix.clone(),
        version: [3, 12, 1],
        gil: true,
        probe_json: probe_json.into(),
    }));
    let command = package.command(PackageOperation::Session, paths).unwrap();
    assert_eq!(command.get_program(), package.root().join("bin/example"));
    assert_eq!(command.get_args().next(), Some(executable.as_os_str()));
    let probe_env = |command: &std::process::Command| {
        command
            .get_envs()
            .any(|(key, value)| key == "VIS_PYTHON_INFO" && value == Some(probe_json.as_ref()))
    };
    assert!(probe_env(&command));
    for command in [
        package.command(PackageOperation::Extension, paths),
        package.package_command(PackageToolCommand::Prepare, paths),
    ] {
        let command = command.unwrap();
        assert_eq!(command.get_program(), executable);
        assert!(probe_env(&command));
    }
    assert_eq!(
        package.boot_paths(),
        [home.0.clone(), executable, base_prefix, prefix]
    );

    value.as_object_mut().unwrap().remove("interpreter");
    write_descriptor(&home.0, &value);
    assert!(Package::read_at(&home.0, Target::LinuxArm64).is_err());
}

#[test]
fn toy_descriptor_can_use_a_system_executable_or_keep_its_bundled_one() {
    let home = Temp::new();
    let mut value = load_fixture("runtime-package")["valid"]
        ["Both roles with platform overrides and unavailable operations"]["value"].clone();
    value.as_object_mut().unwrap().remove("platforms");
    value["commands"] = serde_json::json!({"session":["bin/example"], "extension":["bin/example"], "package":["bin/example"]});
    write_descriptor(&home.0, &value);
    let target = Target::LinuxArm64;
    let paths = CommandPaths::default();
    let old = Package::read_at(&home.0, target).unwrap();
    assert_eq!(
        old.command(PackageOperation::Session, paths)
            .unwrap()
            .get_program(),
        home.0.join("bin/example")
    );
    assert_eq!(old.boot_paths(), std::slice::from_ref(&home.0));

    value["interpreter"] =
        serde_json::json!({"token":"toy", "min_version":"1.2.3", "version_prefix":"Toy v"});
    value["commands"] = serde_json::json!({"session":["${toy}", "${runtime_dir}/peer.toy"],
        "extension":["bin/example", "${toy}"], "package":["${toy}", "${runtime_dir}/package.toy"]});
    assert_eq!(validate_root_schema("runtime-package", &value), Ok(()));
    write_descriptor(&home.0, &value);
    let package = Package::read_at(&home.0, target).unwrap();
    assert!(package.command(PackageOperation::Session, paths).is_err());

    let binary = home.0.join("system toy");
    let package = package.with_interpreter(std::sync::Arc::new(SystemInterpreter::External {
        token: "toy".into(),
        executable: binary.clone(),
        version: [1, 2, 3],
    }));
    assert_eq!(package.boot_paths(), [home.0.clone(), binary.clone()]);
    #[cfg(windows)]
    {
        let session = package.command(PackageOperation::Session, paths).unwrap();
        let script = Path::new(session.get_args().next().unwrap());
        assert!(!script.to_string_lossy().starts_with(r"\\?\"));
        assert_eq!(script.parent().unwrap().canonicalize().unwrap(), home.0);
    }
    assert_eq!(
        package.interpreter_paths().collect::<Vec<_>>(),
        [binary.as_path()]
    );
    assert_eq!(
        package
            .command(PackageOperation::Session, paths)
            .unwrap()
            .get_program(),
        &binary
    );
    assert_eq!(
        package
            .package_command(PackageToolCommand::Prepare, paths)
            .unwrap()
            .get_program(),
        &binary
    );
    let extension = package.command(PackageOperation::Extension, paths).unwrap();
    assert_eq!(extension.get_args().next(), Some(binary.as_os_str()));

    #[cfg(unix)]
    {
        vis_testkit::write_program(
            &binary,
            r#"#!/bin/sh
set -eu
read -r action name < "$1"
test "$action" = greet
printf 'hello %s' "$name"
"#,
        )
        .unwrap();
        fs::write(home.0.join("peer.toy"), "greet Vis\n").unwrap();
        let reply = package
            .command(PackageOperation::Session, paths)
            .unwrap()
            .output()
            .unwrap();
        assert!(reply.status.success());
        assert_eq!(reply.stdout, b"hello Vis");
    }

    for invalid in [
        serde_json::json!({"token":"../toy","min_version":"1.2.3","version_prefix":"Toy v"}),
        serde_json::json!({"token":"toy","min_version":"1.2.3"}),
        serde_json::json!({"token":"toy","min_version":"1.2.3","version_prefix":"Toy\n"}),
        serde_json::json!({"token":"toy","min_version":"1.2","version_prefix":"Toy v"}),
    ] {
        value["interpreter"] = invalid;
        assert!(
            vis_guest::runtime::package::parse_descriptor(&serde_json::to_vec(&value).unwrap())
                .is_err()
        );
        assert!(validate_root_schema("runtime-package", &value).is_err());
        write_descriptor(&home.0, &value);
        assert!(Package::read_at(&home.0, target).is_err());
    }
    value.as_object_mut().unwrap().remove("interpreter");
    write_descriptor(&home.0, &value);
    assert!(Package::read_at(&home.0, target).is_err());
}

#[test]
fn managed_releases_use_semver() {
    let mut release = load_fixture("runtime-release");
    for (version, valid) in [
        ("1.0", false),
        ("1.0.0-01", false),
        ("1.0.0", true),
        ("1.0.0-rc.2+build.03", true),
    ] {
        release["version"] = version.into();
        assert_eq!(Package::valid_release(version), valid, "{version}");
        assert_eq!(
            validate_root_schema("runtime-release", &release).is_ok(),
            valid,
            "{version}"
        );
    }
}

#[test]
fn discovery_orders_short_numeric_versions_with_semver() {
    let home = Temp::new();
    let mut value = load_fixture("runtime-package")["valid"]["Both roles with platform overrides and unavailable operations"]["value"].clone();
    for version in ["1.9", "1.10", "1.0.0", "2.0"] {
        value["version"] = version.into();
        write_descriptor(&home.0.join("runtimes/example").join(version), &value);
        let selected = Package::discover_at(&home.0, Target::WindowsX64).unwrap();
        let expected = if version == "1.0.0" { "1.10" } else { version };
        assert_eq!(selected[0].descriptor().version, expected);
    }
}

#[test]
fn a_package_tool_reply_gives_its_answer_or_its_refusal() {
    let read = |reply: &str| {
        vis_guest::jail::package_reply(reply.as_bytes(), std::process::ExitStatus::default())
    };
    assert_eq!(read(r#"{"ok":true,"id":7}"#).unwrap()["id"], 7);
    let refused = "The package tool refused the operation. Check its error reply.";
    for (reply, text) in [
        (
            r#"{"ok":false,"error":{"message":"No network."}}"#,
            "No network.",
        ),
        (r#"{"ok":false,"error":{"message":" "}}"#, refused),
        (r#"{"ok":false,"error":"broken"}"#, refused),
        (r#"{"ok":false}"#, refused),
        (
            r#"{"ok":"yes"}"#,
            "Set ok to true or false in the package tool reply.",
        ),
        ("{}", "Set ok to true or false in the package tool reply."),
        // A derived reader takes a list as the fields in their order.
        (
            "[true,[]]",
            "Set ok to true or false in the package tool reply.",
        ),
        (r#"{"ok":false,"error":["No network."]}"#, refused),
    ] {
        assert_eq!(read(reply).unwrap_err().to_string(), text, "{reply}");
    }
}
