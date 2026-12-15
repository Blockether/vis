use serde::{Serialize, de::DeserializeOwned};
use serde_json::{Value, json};
use vis_guest::runtime::{self, package_tool};
use vis_testkit::{assert_schema, load_fixture, validate_root_schema, validate_schema};

fn round_trip<T: DeserializeOwned + Serialize>(name: &str, sample: &Value) -> Value {
    let value =
        serde_json::from_value::<T>(sample.clone()).unwrap_or_else(|e| panic!("{name}: {e}"));
    let actual = serde_json::to_value(value).unwrap();
    assert_eq!(&actual, sample, "{name}");
    actual
}

#[test]
fn package_descriptors_match_the_contract_pin() {
    let samples = load_fixture("runtime-package");
    for (name, sample) in samples["valid"].as_object().unwrap() {
        let value = &sample["value"];
        if sample["definition"] == "discovery" {
            let discovery: runtime::package::Discovery =
                serde_json::from_value(value.clone()).unwrap();
            assert!(discovery.valid(), "{name}");
            let actual = serde_json::to_value(discovery).unwrap();
            assert_eq!(&actual, value, "{name}");
            assert_schema("runtime-package", "discovery", &actual);
        } else {
            assert!(sample["definition"].is_null(), "{name}");
            let actual = round_trip::<runtime::Descriptor>(name, value);
            assert_eq!(
                validate_root_schema("runtime-package", &actual),
                Ok(()),
                "{name}"
            );
        }
    }
    for (name, sample) in samples["invalid"].as_object().unwrap() {
        let value = &sample["value"];
        let result = sample["definition"].as_str().map_or_else(
            || validate_root_schema("runtime-package", value),
            |def| validate_schema("runtime-package", def, value),
        );
        assert!(result.is_err(), "{name}");
        if sample["definition"] == "discovery" {
            let discovery: runtime::package::Discovery =
                serde_json::from_value(value.clone()).unwrap();
            assert!(!discovery.valid(), "{name}");
        }
    }
}

#[test]
fn package_and_worker_messages_match_the_contract_pin() {
    let samples = load_fixture("runtime-protocol");
    for (name, sample) in samples["valid"].as_object().unwrap() {
        let value = &sample["value"];
        let Some(def) = sample["definition"].as_str() else {
            let actual = round_trip::<runtime::Frame>(name, value);
            assert_eq!(
                validate_root_schema("runtime-protocol", &actual),
                Ok(()),
                "{name}"
            );
            continue;
        };
        let actual = match def {
            "discover_result" => round_trip::<runtime::Object>(name, value),
            "inspect_request" => round_trip::<package_tool::Inspect>(name, value),
            "inspect_reply" => round_trip::<package_tool::InspectResult>(name, value),
            "files_request" => round_trip::<package_tool::Files>(name, value),
            "files_reply" => round_trip::<package_tool::FilesResult>(name, value),
            "prepare_request" => round_trip::<package_tool::Prepare>(name, value),
            "prepare_reply" => round_trip::<package_tool::PrepareResult>(name, value),
            "prepared_artifact" => round_trip::<package_tool::PreparedArtifact>(name, value),
            "package_error" => round_trip::<package_tool::Error>(name, value),
            "hello_result" => round_trip::<runtime::Capabilities>(name, value),
            "bind_result" => round_trip::<runtime::Bound>(name, value),
            "worker_frame_bytes" => {
                assert_eq!(*value, json!(runtime::FRAME_BYTES));
                value.clone()
            }
            _ if value.get("id").is_some() || value.get("event").is_some() => {
                round_trip::<runtime::Frame>(name, value)
            }
            _ => panic!("Missing wire type: {def}"),
        };
        assert_schema("runtime-protocol", def, &actual);
    }
    for (name, sample) in samples["invalid"].as_object().unwrap() {
        let result = if let Some(def) = sample["definition"].as_str() {
            validate_schema("runtime-protocol", def, &sample["value"])
        } else {
            validate_root_schema("runtime-protocol", &sample["value"])
        };
        assert!(result.is_err(), "{name}");
    }
}

#[test]
fn extension_worker_rejects_the_removed_session_wire() {
    for frame in [
        json!({"id": 1, "op": "hello", "protocol_version": 1, "role": "session", "limits": {}}),
        json!({"id": 2, "op": "eval", "block": "old", "source": "pass", "limits": {}}),
    ] {
        assert!(validate_root_schema("runtime-protocol", &frame).is_err());
        if frame["op"] != "hello" {
            assert!(serde_json::from_value::<runtime::Frame>(frame).is_err());
        }
    }
}

#[test]
fn result_null_is_not_an_absent_value() {
    let sample = json!({"value":null,"stdout":"","settled":true});
    round_trip::<runtime::Evaluation>("null", &sample);
}
