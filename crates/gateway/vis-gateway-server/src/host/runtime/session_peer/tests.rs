use super::*;
use serde_json::{Value, json};

fn valid_frames() -> Value {
    serde_json::from_str(include_str!(
        "../../../../../../../contract/fixtures/runtime-session/valid.json"
    ))
    .unwrap()
}

fn peer_descriptor() -> Value {
    let mut descriptor =
        vis_testkit::load_fixture("runtime-package")["valid"]["Session role only"]["value"].clone();
    descriptor["version"] = json!("0.0.2");
    descriptor["descriptor_version"] = json!(3);
    descriptor
        .as_object_mut()
        .unwrap()
        .remove("protocol_version");
    descriptor["protocols"] = json!({"session": 2});
    descriptor["session"]["state"] = json!({"format_id": "fixture", "format_version": 3});
    descriptor["session"]["required_features"] = json!(["stacks"]);
    descriptor
}

#[test]
fn frame_fixtures_match_the_contract() {
    let invalid: Value = serde_json::from_str(include_str!(
        "../../../../../../../contract/fixtures/runtime-session/invalid.json"
    ))
    .unwrap();
    for (frames, valid) in [(valid_frames(), true), (invalid, false)] {
        for (case, frame) in frames.as_object().unwrap() {
            let value = &frame["frame"];
            let result = validate_frame(frame["definition"].as_str(), value);
            assert_eq!(result.is_ok(), valid, "{case}: {result:?}");
        }
    }
}

#[test]
fn exact_output_byte_limit_is_allowed() {
    let mut output = valid_frames()["standard output"]["frame"].clone();
    output["text"] = json!("é".repeat(8192));
    assert!(validate_frame(None, &output).is_ok());
}

#[test]
fn peer_wire_is_selected_only_from_the_admitted_session_package() {
    struct Scratch(std::path::PathBuf);
    impl Drop for Scratch {
        fn drop(&mut self) {
            let _ = std::fs::remove_dir_all(&self.0);
        }
    }
    let root = Scratch(
        std::env::temp_dir()
            .canonicalize()
            .unwrap()
            .join(format!("vis-peer-package-{}", std::process::id())),
    );
    let store = root.0.as_path();
    let packages = vis_testkit::load_fixture("runtime-package");
    let descriptor = &packages["valid"]["Session role only"]["value"];
    let read = |value: &Value| {
        let dir = store
            .join(value["id"].as_str().unwrap())
            .join(value["version"].as_str().unwrap());
        std::fs::create_dir_all(dir.join("bin")).unwrap();
        std::fs::write(dir.join("bin/toy"), b"not started").unwrap();
        std::fs::write(
            dir.join("vis-runtime.json"),
            serde_json::to_vec(value).unwrap(),
        )
        .unwrap();
        Package::read_at(&dir, super::super::Target::LinuxArm64).unwrap()
    };
    let worker = read(descriptor);
    assert!(review(&worker, store).is_err());
    let peer = read(&peer_descriptor());
    review(&peer, store).unwrap();
    review(&peer, store).unwrap();
    std::fs::write(peer.root().join("bin/toy"), b"changed after review").unwrap();
    assert!(review(&peer, store).is_err());
}

#[test]
fn session_peer_respects_runtime_platform_exclusions() {
    let Some(target) = vis_contract::package::Target::host() else {
        return;
    };
    let mut value = peer_descriptor();
    let parse = |value: &Value| {
        vis_contract::package::parse_descriptor(&serde_json::to_vec(value).unwrap()).unwrap()
    };
    assert!(available(&parse(&value)));
    value["platforms"] = json!({(target.wire()): {"unavailable":["session"]}});
    assert!(!available(&parse(&value)));
}

#[cfg(any(target_os = "macos", target_os = "linux", windows))]
mod jailed;

#[cfg(all(unix, feature = "identity-bootstrap"))]
#[test]
#[ignore = "needs a staged package, its system interpreter and pinned jail"]
fn identity_session_peer_keeps_gateway_state_outside_the_jail() {
    use std::{
        env, fs,
        process::Command,
        time::{Duration, Instant},
    };

    const CHILD: &str = "VIS_TEST_IDENTITY_SESSION_CHILD";
    if env::var_os(CHILD).is_none() {
        let output = Command::new(env::current_exe().unwrap())
            .args([
                std::thread::current().name().unwrap(),
                "--exact",
                "--ignored",
            ])
            .env(CHILD, "1")
            .output()
            .unwrap();
        assert!(
            output.status.success() && String::from_utf8_lossy(&output.stdout).contains("1 passed"),
            "{}\n{}",
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr),
        );
        return;
    }
    let _ = vis_tools::jail::userns::proxy_available();
    vis_gateway_core::host_helpers::disable();
    let (_, directory) =
        crate::host::runtime::scratch::create("vis-test-identity-session-").unwrap();
    let scratch = super::super::ScratchDir(directory);
    let home = scratch.0.join("state");
    fs::create_dir(&home).unwrap();
    let private = home.join("gateway.token");
    fs::write(&private, "test fixture").unwrap();
    // Even when configuration disables the jail, identity forces it on.
    let (peer, _, _guard) = jailed::launch_identity_session(home);
    let path = crate::json_text(&private);
    let source = format!(
        "import os\ntry:\n    fd = os.open({path}, os.O_RDONLY)\nexcept OSError:\n    print('confined')\nelse:\n    os.close(fd)\n    raise AssertionError('gateway state is visible')"
    );
    let report = peer.eval(&source, None, Duration::from_secs(10)).unwrap();
    assert!(
        report
            .output
            .iter()
            .any(|event| event.text.contains("confined")),
        "{report:?}"
    );
    peer.shutdown(Instant::now() + Duration::from_secs(8))
        .unwrap();
}

#[cfg(any(target_os = "macos", target_os = "linux", windows))]
#[test]
#[ignore = "needs a staged interpreter package and home probe"]
fn session_home_matches_native_expansion() {
    jailed::check_home(&std::env::var("VIS_TEST_HOME_PROBE").unwrap());
}
