use serde::{Deserialize as _, Serialize, de::DeserializeOwned};
use serde_json::{Value, json};
use vis_contract::{
    open::Object,
    package::{Descriptor, Discovery},
    package_tool,
    worker::{Bound, Capabilities, FRAME_BYTES, Frame, Request},
};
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
            let discovery: Discovery = serde_json::from_value(value.clone()).unwrap();
            assert!(discovery.valid(), "{name}");
            let actual = serde_json::to_value(discovery).unwrap();
            assert_eq!(&actual, value, "{name}");
            assert_schema("runtime-package", "discovery", &actual);
        } else {
            assert!(sample["definition"].is_null(), "{name}");
            let actual = round_trip::<Descriptor>(name, value);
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
            let discovery: Discovery = serde_json::from_value(value.clone()).unwrap();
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
            let actual = round_trip::<Frame>(name, value);
            assert_eq!(
                validate_root_schema("runtime-protocol", &actual),
                Ok(()),
                "{name}"
            );
            continue;
        };
        let actual = match def {
            "discover_result" => round_trip::<Object>(name, value),
            "inspect_request" => round_trip::<package_tool::Inspect>(name, value),
            "inspect_reply" => round_trip::<package_tool::InspectResult>(name, value),
            "files_request" => round_trip::<package_tool::Files>(name, value),
            "files_reply" => round_trip::<package_tool::FilesResult>(name, value),
            "prepare_request" => round_trip::<package_tool::Prepare>(name, value),
            "prepare_reply" => round_trip::<package_tool::PrepareResult>(name, value),
            "prepared_artifact" => round_trip::<package_tool::PreparedArtifact>(name, value),
            // The host reads only the message: `vis_tools::jail::read_reply`.
            "package_error" => value.clone(),
            "hello_result" => round_trip::<Capabilities>(name, value),
            "bind_result" => round_trip::<Bound>(name, value),
            "worker_frame_bytes" => {
                assert_eq!(*value, json!(FRAME_BYTES));
                value.clone()
            }
            _ if value.get("id").is_some() || value.get("event").is_some() => {
                round_trip::<Frame>(name, value)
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
fn a_frame_with_another_key_or_word_is_refused() {
    let bind = json!({"id":1,"op":"bind","package_dir":"/p","declaration":{},
        "implementation":"entry#example","prepared":{}});
    let is_read = |frame: &Value| Request::deserialize(frame).is_ok();
    assert!(is_read(&bind));
    for (key, value) in [
        ("access_requests", json!(false)),
        ("origin", json!("declared")),
        ("source_dir", Value::Null),
        ("extra", json!(1)),
        ("op", json!("unbind")),
        ("id", json!(0)),
    ] {
        let mut other = bind.clone();
        other[key] = value;
        assert!(!is_read(&other), "{other}");
    }
    let stop = json!({"id":1,"op":"stop"});
    assert!(is_read(&stop));
    assert!(!is_read(&json!({"id":1,"op":"stop","extra":1})));
}
