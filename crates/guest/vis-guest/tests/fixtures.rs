use serde::{Serialize, de::DeserializeOwned};
use serde_json::{Value, json};
use vis_guest::*;

fn replay<T: DeserializeOwned + Serialize>(expected: &Value, framing: codec::Framing) {
    let mut bytes = codec::encode(expected, framing).unwrap();
    if matches!(framing, codec::Framing::Lines) {
        bytes.splice(..0, *b"  \r\n");
    }
    let mut decoder = codec::Decoder::new(framing, None);
    let mut frames = Vec::new();
    for chunk in bytes.chunks(3) {
        decoder
            .push(chunk, |frame: T| {
                frames.push(serde_json::to_value(frame).unwrap())
            })
            .unwrap();
    }
    assert!(decoder.finish::<T>().unwrap().is_none());
    assert_eq!(frames, std::slice::from_ref(expected));
}

#[test]
fn replay_guest_contract() {
    let fixture: Value = serde_json::from_str(include_str!(
        "../../../../contract/fixtures/guest-protocol.json"
    ))
    .unwrap();
    let schema: Value =
        serde_json::from_str(include_str!("../../../../contract/schema/runtime.json")).unwrap();
    for case in fixture["valid"].as_array().unwrap() {
        let def = case["definition"].as_str().unwrap();
        let value = &case["value"];
        assert!(schema["$defs"].get(def).is_some(), "{def}");
        let lines = codec::Framing::Lines;
        match def {
            name if name.starts_with("request_") => replay::<babashka::Request>(value, lines),
            "reply_capture" => replay::<Reply<babashka::Capture>>(value, lines),
            "reply_run_block" => replay::<Reply<babashka::BlockReply>>(value, lines),
            "reply_ack" | "reply_error" | "host_call_reply" => replay::<Reply>(value, lines),
            "host_call_request" => replay::<babashka::CallbackV2>(value, lines),
            "host_call_arguments" | "host_invoke_arguments" => {
                replay::<HostArguments>(value, lines)
            }
            "host_call_result" => replay::<HostResult>(value, lines),
            "block_stdout_event" => replay::<babashka::Event>(value, lines),
            "binding_row" => replay::<babashka::BindingRow>(value, lines),
            "binding_delta" => replay::<babashka::BindingDelta>(value, lines),
            _ => replay::<Value>(value, lines),
        }
        replay::<Value>(value, codec::Framing::Length);
    }
    for case in fixture["invalid"].as_array().unwrap() {
        let value = case["value"].clone();
        let rejected = match case["definition"].as_str().unwrap() {
            "host_call_request" => serde_json::from_value::<babashka::CallbackV2>(value).is_err(),
            "host_to_guest_request" => serde_json::from_value::<babashka::Request>(value).is_err(),
            "guest_to_host_reply" => serde_json::from_value::<Reply>(value).is_err(),
            "host_call_result" => serde_json::from_value::<HostResult>(value).is_err(),
            _ => continue,
        };
        assert!(rejected, "{case}");
    }
}

#[test]
fn file_and_shell_fixture_rows_resolve_to_declarations() {
    let files: Value = serde_json::from_str(include_str!(
        "../../../../contract/fixtures/file-verbs.json"
    ))
    .unwrap();
    let primitives: Value = serde_json::from_str(include_str!(
        "../../../../contract/fixtures/file-primitives.json"
    ))
    .unwrap();
    let shell: Value = serde_json::from_str(include_str!(
        "../../../../contract/fixtures/shell-handle.json"
    ))
    .unwrap();
    for (fixture, key) in [(&files, "tool"), (&primitives, "tool"), (&shell, "op")] {
        for case in fixture["cases"].as_array().unwrap() {
            replay::<Value>(case, codec::Framing::Lines);
            if let Some(id) = case[key].as_str().filter(|id| {
                matches!(
                    *id,
                    "show"
                        | "edit"
                        | "ls"
                        | "send"
                        | "logs"
                        | "cancel"
                        | "snapshot"
                        | "wait"
                        | "result"
                )
            }) {
                assert_eq!(verbs::lookup(id).unwrap().dispatch, id);
            }
        }
    }
    assert_eq!(
        verbs::lookup("__vis_ui_events__").unwrap().name,
        "ui.events"
    );
}

#[test]
fn python_block_reply_needs_stdout_and_nullable_error() {
    assert!(serde_json::from_value::<block::PythonCapture>(json!({"stdout":"hello"})).is_err());
    let captured: block::PythonCapture =
        serde_json::from_value(json!({"stdout":" \n", "error":null})).unwrap();
    assert_eq!(captured.into_result(3).stdout, None);
    let captured: block::PythonCapture =
        serde_json::from_value(json!({"stdout":"2\n", "error":"ValueError: bad"})).unwrap();
    let result = captured.into_result(4);
    assert_eq!(result.stdout.as_deref(), Some("2\n"));
    assert_eq!(result.error.unwrap().message, "ValueError: bad");
    assert_eq!(result.duration_ms, 4);
    assert_eq!(result.value, None);
}

#[test]
fn partial_output_keeps_only_the_prefix_unless_the_reply_has_output() {
    let mut part = block::PartialOutput::default();
    part.push_babashka(&vec![b'a'; block::BABASHKA_OUTPUT_LIMIT - 1]);
    part.push_babashka("é tail".as_bytes());
    assert!(part.finish(None).unwrap().ends_with('�'));
    let mut part = block::PartialOutput::default();
    part.push_python("partial");
    assert_eq!(part.finish(Some(String::new())), Some(String::new()));
}

#[test]
fn decoder_reports_end_of_stream_and_length_errors() {
    let mut decoder = codec::Decoder::default();
    decoder.push::<Value>(b"{}", |_| panic!()).unwrap();
    assert_eq!(decoder.finish::<Value>().unwrap(), Some(json!({})));
    let mut decoder = codec::Decoder::new(codec::Framing::Length, Some(1));
    assert!(matches!(
        decoder.push::<Value>(&[0, 0, 0, 2], |_| panic!()),
        Err(codec::Error::TooLong)
    ));
    let mut decoder = codec::Decoder::new(codec::Framing::Length, None);
    decoder
        .push::<Value>(&[0, 0, 0, 2, b'{'], |_| panic!())
        .unwrap();
    assert!(matches!(
        decoder.finish::<Value>(),
        Err(codec::Error::Truncated)
    ));
}
