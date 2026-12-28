//! The frames that a worker sends: the answer to a request, or a call to a service of the host.

use super::{Fault, MAX_ID, Reply, protocol, valid_text};
use crate::{CallId, FrameId};
use serde::{
    Deserialize, Deserializer,
    de::{Error, IntoDeserializer, value::StrDeserializer},
};
use serde_json::{Map, Value};

pub(super) enum WorkerFrame {
    Reply(Reply),
    HostCall(HostCall),
}

/// A call to a service of the host from a call of the worker.
pub(super) struct HostCall {
    pub(super) id: FrameId,
    /// Only a worker with several packages names one.
    pub(super) package: Option<String>,
    pub(super) call: CallId,
    pub(super) service: String,
    /// The arguments. Their shape belongs to the service.
    pub(super) payload: Value,
}

/// Where a shared worker sends a frame. The package reads the other fields.
#[derive(Deserialize)]
pub(super) struct Route {
    #[serde(deserialize_with = "frame_id")]
    pub(super) id: FrameId,
    pub(super) op: Option<Op>,
    pub(super) package: Option<String>,
}

/// The only request of a worker. An identifier takes only a text, not a map with one key.
#[derive(Deserialize)]
#[serde(variant_identifier, rename_all = "snake_case")]
pub(super) enum Op {
    HostCall,
}

#[derive(Deserialize)]
#[serde(field_identifier, rename_all = "snake_case")]
enum Key {
    Id,
    Op,
    Package,
    Call,
    Service,
    Payload,
    Value,
    Error,
}

/// Each field that a frame can have. The kind of the frame says which ones it needs.
#[derive(Default)]
struct Fields {
    id: Option<FrameId>,
    op: Option<Op>,
    package: Option<String>,
    call: Option<CallId>,
    service: Option<String>,
    payload: Option<Value>,
    value: Option<Value>,
    error: Option<Fault>,
}

impl Route {
    pub(super) fn read(frame: &Value) -> Result<Self, Fault> {
        // Serde takes a list as a struct too.
        let row = frame.as_object().ok_or_else(protocol)?;
        Self::deserialize(row).map_err(|_| protocol())
    }
}

impl WorkerFrame {
    pub(super) fn read(frame: Value) -> Result<Self, Fault> {
        let Value::Object(row) = frame else {
            return Err(protocol());
        };
        let fields = Fields::read(row).map_err(|_| protocol())?;
        fields.frame().ok_or_else(protocol)
    }
}

impl Fields {
    /// A derived reader builds each map and list of `payload` and `value` again. Move them.
    fn read(row: Map<String, Value>) -> serde_json::Result<Self> {
        let mut fields = Self::default();
        for (key, value) in row {
            let key: StrDeserializer<'_, serde_json::Error> = key.as_str().into_deserializer();
            match Key::deserialize(key)? {
                Key::Id => fields.id = Some(frame_id(value)?),
                Key::Op => fields.op = Some(Op::deserialize(value)?),
                Key::Package => fields.package = Some(String::deserialize(value)?),
                Key::Call => fields.call = Some(CallId::deserialize(value)?),
                Key::Service => fields.service = Some(String::deserialize(value)?),
                Key::Payload => fields.payload = Some(value),
                Key::Value => fields.value = Some(value),
                Key::Error => fields.error = Some(Fault::deserialize(value)?),
            }
        }
        Ok(fields)
    }

    fn frame(self) -> Option<WorkerFrame> {
        match self {
            Self {
                id: Some(id),
                op: Some(Op::HostCall),
                package,
                call: Some(call),
                service: Some(service),
                payload: Some(payload),
                value: None,
                error: None,
            } if valid_text(&call.0, 256) && valid_text(&service, 256) => {
                Some(WorkerFrame::HostCall(HostCall {
                    id,
                    package,
                    call,
                    service,
                    payload,
                }))
            }
            Self {
                id: Some(id),
                op: None,
                package: None,
                call: None,
                service: None,
                payload: None,
                value,
                error,
            } => match (value, error) {
                (Some(value), None) => Some(WorkerFrame::Reply(Reply::Value { id, value })),
                (None, Some(error))
                    if valid_text(&error.code, 256) && valid_text(&error.message, 4096) =>
                {
                    Some(WorkerFrame::Reply(Reply::Error { id, error }))
                }
                _ => None,
            },
            _ => None,
        }
    }
}

fn frame_id<'de, D: Deserializer<'de>>(input: D) -> Result<FrameId, D::Error> {
    let id = FrameId::deserialize(input)?;
    (id.get() <= MAX_ID)
        .then_some(id)
        .ok_or_else(|| D::Error::custom("the frame id is too large"))
}

#[cfg(test)]
mod tests {
    use super::super::tests::{handshake, pipe_pair_sharing, request, wire_read};
    use super::super::*;
    use crate::native::HostFailure;
    use serde_json::json;
    use std::io::Write;

    struct Service;

    impl HostCalls for Service {
        fn allows_extension_service(&self, name: &str) -> bool {
            name == "echo"
        }

        fn call(&self, request: HostRequest, _: CallbackCancel) -> Result<HostResult, HostFailure> {
            Ok(HostResult::Value {
                value: request.arguments.args.into(),
            })
        }
    }

    /// The answer of call 2 after the worker sent `line` as its only frame.
    fn answer(line: &str) -> Answer {
        let (live, mut worker) =
            pipe_pair_sharing(Role::Extension, Arc::new(Service), Sharing::None);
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
        let host_call = json!({"id":1,"op":"host_call","call":"call","service":"echo","payload":0});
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
            ("service", json!(["echo"])),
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
        let (live, mut worker) =
            pipe_pair_sharing(Role::Extension, Arc::new(Service), Sharing::None);
        handshake(&live, &mut worker);
        live.state.lock().unwrap().extension = Extension::Bound(BTreeSet::from(["x".into()]));
        let work = request(&live, call());
        wire_read(&mut worker);
        // The strict decoder of a direct worker keeps this key. A second pass over the value loses it.
        let value =
            json!({"rows":["x".repeat(65536)],"number":{"$serde_json::private::Number":"1"}});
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
            fn allows_extension_service(&self, _: &str) -> bool {
                true
            }
            fn call(&self, _: HostRequest, _: CallbackCancel) -> Result<HostResult, HostFailure> {
                Ok(HostResult::Error {
                    error: "no".into(),
                    error_data: self.0.as_object().cloned(),
                    cancelled: None,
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
            ("echo", json!({"type":"unsupported"}), "tool_failed"),
            ("echo", json!(null), "tool_failed"),
        ] {
            let host = Arc::new(Refuse(data.clone()));
            let (live, mut worker) = pipe_pair_sharing(Role::Extension, host, Sharing::None);
            handshake(&live, &mut worker);
            live.state.lock().unwrap().extension = Extension::Bound(BTreeSet::from(["x".into()]));
            let work = request(&live, call());
            wire_read(&mut worker);
            let frame =
                json!({"id":1,"op":"host_call","call":"call","service":service,"payload":0});
            writeln!(worker.1, "{frame}").unwrap();
            let mut error = json!({"code":code,"message":"no"});
            if service == "echo" && !data.is_null() {
                error["data"] = data;
            }
            assert_eq!(wire_read(&mut worker), json!({"id":1,"error":error}));
            live.close(stopped());
            drop(work.join().unwrap());
        }
    }
}
