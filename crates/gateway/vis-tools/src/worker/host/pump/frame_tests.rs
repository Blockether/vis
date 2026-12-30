//! The frames of a worker, as `vis_contract::worker` reads them.

use super::tests::{handshake, pipe_pair_sharing, request, wire_read};
use super::*;
use crate::worker::host::HostFailure;
use serde_json::json;
use std::io::Write;

struct Service;

impl HostCalls for Service {
    fn allows_extension_service(&self, service: HostService) -> bool {
        service == HostService::Setting
    }

    fn call(&self, request: HostRequest, _: CallbackCancel) -> Result<HostResult, HostFailure> {
        Ok(HostResult::value(request.payload))
    }
}

/// The answer of call 2 after the worker sent `line` as its only frame.
fn answer(line: &str) -> Answer {
    let (live, mut worker) = pipe_pair_sharing(Role::Extension, Arc::new(Service), Sharing::None);
    handshake(&live, &mut worker);
    live.state.lock().unwrap().extension = Extension::Bound(BTreeSet::from(["x".into()]));
    let work = request(&live, call());
    assert_eq!(wire_read(&mut worker)["id"], 2);
    writeln!(worker.1, "{line}").unwrap();
    let answer = work.join().unwrap();
    live.close(stopped());
    answer
}

fn call() -> Operation {
    Operation::Call(Call {
        package: None,
        call: CallId("call".into()),
        target: "x".into(),
        kind: CallKind::Tool,
        arguments: Default::default(),
        context: Default::default(),
    })
}

#[test]
fn a_frame_of_another_shape_stops_the_worker() {
    let host_call = json!({"id":1,"op":"host_call","call":"call","service":"setting","payload":0});
    let mut lines: Vec<String> = [
        "5",
        "[]",
        r#"[2,"value"]"#,
        "{}",
        r#"{"id":2}"#,
        r#"{"value":1}"#,
        r#"{"id":null,"value":1}"#,
        r#"{"id":"2","value":1}"#,
        r#"{"id":[2],"value":1}"#,
        r#"{"id":0,"value":1}"#,
        r#"{"id":-2,"value":1}"#,
        r#"{"id":2.0,"value":1}"#,
        r#"{"id":2e0,"value":1}"#,
        r#"{"id":3,"value":1}"#,
        r#"{"id":9007199254740992,"value":1}"#,
        r#"{"id":2,"value":1,"other":1}"#,
        r#"{"id":2,"value":1,"op":null}"#,
        r#"{"id":2,"value":1,"package":"x"}"#,
        r#"{"id":2,"value":1,"error":{"code":"a","message":"b"}}"#,
        r#"{"id":2,"error":null}"#,
        r#"{"id":2,"error":"text"}"#,
        r#"{"id":2,"error":{"code":"a"}}"#,
        r#"{"id":2,"error":{"code":" ","message":"b"}}"#,
        r#"{"id":2,"error":{"code":"a","message":""}}"#,
        r#"{"id":2,"error":{"code":"a","message":"b","other":1}}"#,
    ]
    .map(String::from)
    .into();
    for (code, message) in [(257, 1), (1, 4097)] {
        lines.push(
            json!({"id":2,"error":{"code":"ż".repeat(code),"message":"ż".repeat(message)}})
                .to_string(),
        );
    }
    for key in ["id", "op", "call", "service", "payload"] {
        let mut frame = host_call.clone();
        frame.as_object_mut().unwrap().remove(key);
        lines.push(frame.to_string());
    }
    let long = "x".repeat(257);
    for (key, value) in [
        ("op", json!(null)),
        ("op", json!(0)),
        ("op", json!("call")),
        ("op", json!(["host_call"])),
        ("op", json!({"host_call":null})),
        ("call", json!(null)),
        ("call", json!(5)),
        ("call", json!(" ")),
        ("call", json!(long)),
        ("service", json!(null)),
        ("service", json!(["setting"])),
        ("service", json!("")),
        ("service", json!(long)),
        ("package", json!(null)),
        ("package", json!("x")),
        ("value", json!(null)),
        ("error", json!(null)),
        ("other", json!(null)),
    ] {
        let mut frame = host_call.clone();
        frame[key] = value;
        lines.push(frame.to_string());
    }
    for line in lines {
        let error = answer(&line).unwrap_err();
        assert_eq!(error.code, "runtime-protocol", "{line}");
    }
}

#[test]
fn an_answer_keeps_its_value_and_the_data_of_its_fault() {
    assert_eq!(answer(r#"{"value":null,"id":2}"#).unwrap(), Value::Null);
    let number = answer(r#"{"id":2,"value":[1.50,1e400]}"#).unwrap();
    assert_eq!(number.to_string(), "[1.50,1e+400]");
    for (data, kept) in [("null", None), ("{\"n\":1.50}", Some("{\"n\":1.50}"))] {
        let line = format!(r#"{{"id":2,"error":{{"code":"a","message":"b","data":{data}}}}}"#);
        let error = answer(&line).unwrap_err();
        assert_eq!((error.code.as_str(), error.message.as_str()), ("a", "b"));
        assert_eq!(error.data.map(|data| data.to_string()).as_deref(), kept);
    }
}

#[test]
fn the_value_of_a_tool_moves_out_of_the_frame() {
    let (live, mut worker) = pipe_pair_sharing(Role::Extension, Arc::new(Service), Sharing::None);
    handshake(&live, &mut worker);
    live.state.lock().unwrap().extension = Extension::Bound(BTreeSet::from(["x".into()]));
    let work = request(&live, call());
    wire_read(&mut worker);
    // The strict decoder of a direct worker keeps this key. A second pass over the value loses it.
    let value = json!({"rows":["x".repeat(65536)],"number":{"$serde_json::private::Number":"1"}});
    let frame = json!({"id":2,"value":value});
    let before = frame["value"]["rows"].as_array().unwrap().as_ptr();
    live.frame(frame).unwrap();
    let answer = work.join().unwrap().unwrap();
    assert_eq!(answer["rows"].as_array().unwrap().as_ptr(), before);
    assert!(answer["number"].is_object());
    live.close(stopped());
}

#[test]
fn a_refusal_of_the_host_keeps_only_the_codes_that_a_worker_knows() {
    struct Refuse(Value);
    impl HostCalls for Refuse {
        fn allows_extension_service(&self, _: HostService) -> bool {
            true
        }
        fn call(&self, _: HostRequest, _: CallbackCancel) -> Result<HostResult, HostFailure> {
            Ok(HostResult::Error {
                error: "no".into(),
                error_data: self.0.as_object().cloned(),
            })
        }
    }
    let (tool, stream) = ("tool-call", "gateway-stream-read");
    for (service, data, code) in [
        (tool, json!({"type":"unsupported","other":1}), "unsupported"),
        (tool, json!({"type":"stream-limit"}), "service-error"),
        (tool, json!({"type":["unsupported"]}), "service-error"),
        (tool, json!({}), "service-error"),
        (tool, json!(null), "service-error"),
        (stream, json!({"type":"stream-limit"}), "stream-limit"),
        (
            stream,
            json!({"other":1,"type":"stream-unavailable"}),
            "stream-unavailable",
        ),
        (stream, json!({"type":"unsupported"}), "service-error"),
        (stream, json!({"type":null}), "service-error"),
        (stream, json!(null), "service-error"),
        ("setting", json!({"type":"unsupported"}), "tool_failed"),
        ("setting", json!(null), "tool_failed"),
    ] {
        let host = Arc::new(Refuse(data.clone()));
        let (live, mut worker) = pipe_pair_sharing(Role::Extension, host, Sharing::None);
        handshake(&live, &mut worker);
        live.state.lock().unwrap().extension = Extension::Bound(BTreeSet::from(["x".into()]));
        let work = request(&live, call());
        wire_read(&mut worker);
        let frame = json!({"id":1,"op":"host_call","call":"call","service":service,"payload":0});
        writeln!(worker.1, "{frame}").unwrap();
        let mut error = json!({"code":code,"message":"no"});
        if service == "setting" && !data.is_null() {
            error["data"] = data;
        }
        assert_eq!(wire_read(&mut worker), json!({"id":1,"error":error}));
        live.close(stopped());
        drop(work.join().unwrap());
    }
}

#[test]
fn a_name_that_is_no_service_refuses_only_its_call() {
    let (live, mut worker) = pipe_pair_sharing(Role::Extension, Arc::new(Service), Sharing::None);
    handshake(&live, &mut worker);
    live.state.lock().unwrap().extension = Extension::Bound(BTreeSet::from(["x".into()]));
    let work = request(&live, call());
    wire_read(&mut worker);
    let ask = |id: u64, service: &str| json!({"id":id,"op":"host_call","call":"call","service":service,"payload":id});
    writeln!(worker.1, "{}", ask(1, "no-such-service")).unwrap();
    assert_eq!(wire_read(&mut worker)["error"]["code"], "tool_not_bound");
    writeln!(worker.1, "{}", ask(2, "setting")).unwrap();
    assert_eq!(wire_read(&mut worker)["value"], 2);
    live.close(stopped());
    drop(work.join().unwrap());
}
