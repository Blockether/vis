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
    let digest = worker.review(store).unwrap();
    let pin = format!("{}/{digest}", worker.descriptor().version);
    assert_eq!(
        reviewed_wire(&worker, store, Some(&pin), false).unwrap(),
        Wire::Worker
    );
    assert!(reviewed_wire(&worker, store, Some("1/wrong"), false).is_err());
    let peer = read(&peer_descriptor());
    assert!(reviewed_wire(&peer, store, None, false).is_err());
    assert!(reviewed_wire(&peer, store, Some(&pin), false).is_err());
    let digest = peer.digest().unwrap();
    let peer_pin = format!("{}/{digest}", peer.descriptor().version);
    assert!(reviewed_wire(&peer, store, None, false).is_err());
    assert!(reviewed_wire(&peer, store, Some(&peer_pin), false).is_err());
    assert!(reviewed_wire(&peer, store, None, false).is_err());
    assert_eq!(peer.review(store).unwrap(), digest);
    let selected = reviewed_wire(&peer, store, None, false).unwrap();
    assert_eq!(
        reviewed_wire(&peer, store, Some(&peer_pin), false).unwrap(),
        Wire::Peer
    );
    std::fs::write(peer.root().join("bin/toy"), b"changed after review").unwrap();
    assert!(reviewed_wire(&peer, store, None, false).is_err());
    assert_eq!(selected, Wire::Peer);
}

#[test]
fn fake_peer_negotiates_exact_role_version_and_codec() {
    let frames = valid_frames();
    let offer = &frames["hello"]["frame"];
    let good = &frames["hello reply"]["frame"];
    let descriptor = vis_guest::runtime::package::parse_descriptor(
        &serde_json::to_vec(&peer_descriptor()).unwrap(),
    )
    .unwrap();
    let exchange = |response: &Value| {
        negotiate(&descriptor, offer, |sent| {
            assert_eq!(sent, offer);
            response.clone()
        })
    };
    assert_eq!(exchange(good).unwrap(), good["value"]);
    let mut refusal =
        json!({"id": 1, "error": {"code": "unsupported", "message": "No common limits"}});
    assert_eq!(
        exchange(&refusal).unwrap_err(),
        "Session peer hello refused (unsupported): No common limits"
    );
    refusal["id"] = json!(2);
    assert_ne!(
        exchange(&refusal).unwrap_err(),
        "Session peer hello refused (unsupported): No common limits"
    );
    let mut equal = good.clone();
    equal["value"]["limits"] = offer["limits"].clone();
    assert!(exchange(&equal).is_ok());
    for (field, wrong) in [
        ("protocol_version", json!(1)),
        ("role", json!("extension")),
        ("features", json!([])),
        ("features", json!(["stacks", "not-offered"])),
        ("features", json!(["stacks", "stacks"])),
        ("codec", json!({"id":"other", "version":3})),
        ("codec", json!({"id":"fixture", "version":2})),
    ] {
        let mut bad = good.clone();
        bad["value"][field] = wrong;
        assert!(exchange(&bad).is_err(), "{bad}");
    }
    let mut bad = good.clone();
    bad["value"]["limits"]["depth"] = json!(offer["limits"]["depth"].as_u64().unwrap() + 1);
    assert!(exchange(&bad).is_err());
    bad["value"]["limits"]
        .as_object_mut()
        .unwrap()
        .remove("depth");
    assert!(exchange(&bad).is_err());
    let mut lower_offer = offer.clone();
    lower_offer["limits"]["depth"] = json!(40);
    for too_high in [json!(41), json!(41.0)] {
        let mut bad = good.clone();
        bad["value"]["limits"]["depth"] = too_high;
        assert!(negotiate(&descriptor, &lower_offer, |_| bad).is_err());
    }
    bad = good.clone();
    bad["id"] = json!(2);
    assert!(exchange(&bad).is_err());
}

#[cfg(windows)]
#[test]
fn session_peer_is_available_for_windows_x64_system_interpreter() {
    let mut descriptor = vis_guest::runtime::package::parse_descriptor(
        &serde_json::to_vec(&peer_descriptor()).unwrap(),
    )
    .unwrap();
    descriptor.interpreter = Some(vis_guest::runtime::package::Interpreter {
        token: super::super::interpreter::BB_TOKEN.into(),
        min_version: "1.12.214".into(),
    });
    assert_eq!(available(&descriptor), cfg!(target_arch = "x86_64"));
}

#[cfg(any(target_os = "macos", windows))]
mod jailed;
