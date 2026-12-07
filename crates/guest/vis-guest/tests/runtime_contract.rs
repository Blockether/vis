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
            "eval_result" => round_trip::<runtime::Evaluation>(name, value),
            "check_source_result" => round_trip::<runtime::SourceCheck>(name, value),
            "source_transfer" => round_trip::<runtime::SourceTransfer>(name, value),
            "migrate_state_result" => round_trip::<runtime::StateSeal>(name, value),
            "state_chunk_result" => round_trip::<runtime::StateChunkResult>(name, value),
            "eval_park_result" => round_trip::<runtime::ParkAck>(name, value),
            "worker_frame_bytes" => {
                assert_eq!(*value, json!(runtime::FRAME_BYTES));
                value.clone()
            }
            "checkpoint_bundle"
            | "checkpoint_value_bytes"
            | "checkpoint_total_bytes"
            | "checkpoint_manifest_bytes"
            | "checkpoint_directory_bytes" => value.clone(),
            "format_source_result" => round_trip::<runtime::Source>(name, value),
            "capture_result" => round_trip::<runtime::Capture>(name, value),
            "prompt_sections_result" => round_trip::<runtime::PromptSections>(name, value),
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
        if matches!(
            sample["definition"].as_str(),
            Some(
                "eval_request"
                    | "park_eval_request"
                    | "resume_eval_request"
                    | "state_chunk_request"
            )
        ) {
            assert!(
                serde_json::from_value::<runtime::Frame>(sample["value"].clone()).is_err(),
                "{name}"
            );
        }
        if sample["definition"] == "check_source_result" {
            assert!(
                serde_json::from_value::<runtime::SourceCheck>(sample["value"].clone()).is_err(),
                "{name}"
            );
        }
    }
}

#[test]
fn session_capabilities_and_call_directions_follow_the_contract() {
    let fixture = load_fixture("runtime-protocol");
    let sample = |name: &str| &fixture["valid"][name]["value"];
    let mut hello: runtime::Capabilities =
        serde_json::from_value(sample("Report worker capabilities").clone()).unwrap();
    assert_eq!(hello.protocol_version, runtime::PROTOCOL_VERSION);
    assert!(hello.supports(runtime::CHECK_SOURCE));
    assert!(!hello.supports(runtime::SESSION_CONTEXT));
    assert!(!hello.supports(runtime::SESSION_SERVICES));
    for name in [
        runtime::SESSION_CONTEXT,
        runtime::SESSION_SERVICES,
        "later_capability",
    ] {
        hello.capabilities.push(name.into());
        assert!(hello.supports(name));
    }
    assert_schema("runtime-protocol", "hello_result", &json!(hello));

    let bind: runtime::Request =
        serde_json::from_value(sample("Bind a session tool").clone()).unwrap();
    assert!(matches!(bind.op, runtime::Operation::BindTools { .. }));
    assert!(bind.op.from_host(runtime::Role::Session));
    assert!(!bind.op.from_host(runtime::Role::Extension));
    let host_call: runtime::Request =
        serde_json::from_value(sample("Request a host service").clone()).unwrap();
    assert!(matches!(host_call.op, runtime::Operation::HostCall { .. }));
    assert!(!host_call.op.from_host(runtime::Role::Session));
    assert!(!host_call.op.from_host(runtime::Role::Extension));
}

#[test]
fn result_null_is_not_an_absent_value() {
    let sample = json!({"value":null,"stdout":"","settled":true});
    assert_schema(
        "runtime-protocol",
        "eval_result",
        &round_trip::<runtime::Evaluation>("null", &sample),
    );
}
