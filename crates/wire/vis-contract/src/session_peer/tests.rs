//! The types take exactly what `runtime-session.json` allows.

use super::{context::Context, *};
use crate::{package::Role, runtime::ToolParameter, worker::Fault};
use serde_json::{Map, Value, json};
use vis_testkit::{load_fixture, validate_schema};

mod context;

fn allows(definition: &str, frame: &Value) -> bool {
    validate_schema("runtime-session", definition, frame).is_ok()
}

fn fixtures() -> impl Iterator<Item = (String, Value)> {
    let read = |json| serde_json::from_str::<Map<String, Value>>(json).unwrap();
    let valid = include_str!("../../../../../contract/fixtures/runtime-session/valid.json");
    let invalid = include_str!("../../../../../contract/fixtures/runtime-session/invalid.json");
    read(valid).into_iter().chain(read(invalid))
}

/// Whether the types read the value of an answer with this definition.
fn reads(definition: &str, value: Value) -> bool {
    let kind = match definition {
        "ack" => AnswerKind::Done,
        "hello_reply" => AnswerKind::Hello,
        "eval_reply" => AnswerKind::Eval,
        "cancel_reply" => AnswerKind::Cancel,
        "capture_reply" => AnswerKind::Capture,
        "error" => return read_fault(value).is_some(),
        _ => panic!("{definition} is no answer"),
    };
    kind.read(value).is_some()
}

/// The pointer of each value in `value`, its own first.
fn places(value: &Value, at: &str, all: &mut Vec<String>) {
    all.push(at.to_owned());
    match value {
        Value::Object(fields) => {
            for (name, field) in fields {
                places(field, &format!("{at}/{name}"), all);
            }
        }
        Value::Array(rows) => {
            for (index, row) in rows.iter().enumerate() {
                places(row, &format!("{at}/{index}"), all);
            }
        }
        _ => {}
    }
}

/// `value` with one other part each time, and what the change is.
fn mutations(value: &Value) -> Vec<(String, Value)> {
    let mut all = Vec::new();
    places(value, "", &mut all);
    let mut out = Vec::new();
    for at in all {
        for other in [
            json!(null),
            json!(false),
            json!(-1),
            json!(0),
            json!(1),
            json!(1.5),
            json!(2048),
            json!(2049),
            json!(9_007_199_254_740_991_u64),
            json!(9_007_199_254_740_992_u64),
            json!(""),
            json!(" "),
            json!("x"),
            json!("x".repeat(128)),
            json!("x".repeat(129)),
            json!("x".repeat(1025)),
            json!("ł".repeat(4096)),
            json!("x".repeat(65_537)),
            json!([]),
            json!([1]),
            json!({}),
            json!({"unexpected":1}),
        ] {
            let mut changed = value.clone();
            *changed.pointer_mut(&at).unwrap() = other.clone();
            let shown: String = other.to_string().chars().take(40).collect();
            out.push((format!("{at} = {shown}"), changed));
        }
        let Some(fields) = value.pointer(&at).unwrap().as_object() else {
            continue;
        };
        let change = |edit: &dyn Fn(&mut Map<String, Value>)| {
            let mut changed = value.clone();
            edit(changed.pointer_mut(&at).unwrap().as_object_mut().unwrap());
            changed
        };
        for name in fields.keys() {
            let changed = change(&|fields| drop(fields.remove(name)));
            out.push((format!("{at} without {name}"), changed));
        }
        let changed = change(&|fields| drop(fields.insert("unexpected".into(), json!(1))));
        out.push((format!("{at} with another key"), changed));
    }
    out
}

#[test]
fn the_limits_are_the_ones_of_the_contract() {
    let schema: Value = serde_json::from_str(include_str!(
        "../../../../../contract/schema/runtime-session.json"
    ))
    .unwrap();
    let limits = schema["$defs"]["limits"]["properties"].as_object().unwrap();
    let rows = limits.iter();
    let most: Map<_, _> = rows
        .map(|(name, rule)| (name.clone(), rule["maximum"].clone()))
        .collect();
    assert_eq!(json!(Limits::MAX), Value::Object(most));
    let text = &schema["$defs"]["output"]["properties"]["text"];
    assert_eq!(text["x-vis-max-bytes"], Limits::MAX.output_event_bytes);
}

#[test]
fn an_answer_is_read_when_the_contract_allows_it() {
    let mut samples = Vec::new();
    for (name, row) in fixtures() {
        let frame = &row["frame"];
        if let (Some(definition), Some(value)) = (row["definition"].as_str(), frame.get("value"))
            && !matches!(definition, "diagnostics_reply" | "success_reply")
        {
            samples.push((name, definition.to_owned(), value.clone()));
        } else if let (None, Some(error)) = (frame.get("value"), frame.get("error")) {
            samples.push((name, "error".into(), error.clone()));
        }
    }
    samples.push((
        "a full eval answer".into(),
        "eval_reply".into(),
        json!({"status":"error","reusable":false,"last_seq":2048,"truncated":true,
            "value":{"$serde_json::private::Number":"1"},"display":"4",
            "fault":{"code":"a","message":"b","span":{"start":0,"end":1},
                "outside":{"name":"f","path":"p","text":"t","start_line":1,"line":1}},
            "repair":{"start":0,"end":1,"text":"x"}}),
    ));
    assert!(samples.len() > 12, "{}", samples.len());
    let mut accepted = 0;
    for (name, definition, value) in samples {
        for (change, value) in [("as it is".into(), value.clone())]
            .into_iter()
            .chain(mutations(&value))
        {
            let allowed = if definition == "error" {
                allows("error", &value)
            } else {
                allows(&definition, &json!({"id":1,"value":value}))
            };
            accepted += usize::from(allowed);
            assert_eq!(reads(&definition, value), allowed, "{name}: {change}");
        }
    }
    assert!(accepted > 100, "{accepted}");
}

#[test]
fn an_answer_keeps_its_open_parts_as_they_came() {
    let marker = json!({"$serde_json::private::Number":"1"});
    let answer = json!({"status":"ok","reusable":true,"last_seq":0,"truncated":false,
        "value":[marker,1.50]});
    let Some(Answer::Eval(answer)) = AnswerKind::Eval.read(answer) else {
        panic!()
    };
    assert_eq!(answer.value, Some(json!([marker, 1.50])));
    let error = |data: Value| read_fault(json!({"code":"a","message":"b","data":data}));
    assert_eq!(error(marker.clone()).unwrap().data, Some(marker));
    assert_eq!(error(Value::Null).unwrap(), Fault::new("a", "b"));
}

#[test]
fn a_request_is_valid_when_the_contract_allows_it() {
    let features = |names: &[&str]| -> Vec<String> { names.iter().map(|n| (*n).into()).collect() };
    let hello = |features| Request::Hello {
        protocol_version: PROTOCOL,
        role: Role::Session,
        limits: Limits::MAX,
        features,
    };
    let limits = |limits| Request::Hello {
        protocol_version: PROTOCOL,
        role: Role::Session,
        limits,
        features: &[],
    };
    let [none, some, twice, blank] = [&[][..], &["reuse-tools"], &["a", "a"], &["A"]].map(features);
    let many: Vec<_> = (0..33).map(|at| format!("f{at}")).collect();
    let seal = |bytes| Seal {
        bytes,
        sha256: Sha256([10; 32]),
    };
    let codec = |id: &str, version| Codec {
        id: id.into(),
        version,
    };
    let codecs = [
        codec("pickle", 1),
        codec("", 1),
        codec(&"x".repeat(129), 1),
        codec("a", 0),
        codec("a", MAX_ID + 1),
    ];
    let name = |size| "x".repeat(size);
    let (long, longer) = (name(1024), name(1025));
    let (text, more_text) = (name(65_536), name(65_537));
    let named: Context = serde_json::from_value(load_fixture("session-context")).unwrap();
    let nameless = Context::default();
    let tool = |id: &str, path: &[String], param: &str, doc: Option<String>| SessionTool {
        id: id.into(),
        path: path.to_vec(),
        params: vec![ToolParameter::new(param, true)],
        is_built_in: false,
        doc,
    };
    let part = ["a".to_owned()];
    let tools = [
        tool("a", &part, "p", None),
        tool("a", &part, "p", Some(text.clone())),
        tool("", &part, "p", None),
        tool(&name(129), &part, "p", None),
        tool("a", &[], "p", None),
        tool("a", &[String::new()], "p", None),
        tool("a", &part, "", None),
        tool("a", &part, "p", Some(more_text.clone())),
    ];
    let eval = |revision, source, name| Request::Eval {
        revision,
        source,
        name,
    };
    let mut requests = vec![
        hello(&none),
        hello(&some),
        hello(&twice),
        hello(&blank),
        hello(&many),
        limits(Limits {
            depth: 0,
            ..Limits::MAX
        }),
        limits(Limits {
            depth: 65,
            ..Limits::MAX
        }),
        Request::Hello {
            protocol_version: 1,
            role: Role::Session,
            limits: Limits::MAX,
            features: &[],
        },
        Request::Hello {
            protocol_version: PROTOCOL,
            role: Role::Extension,
            limits: Limits::MAX,
            features: &[],
        },
        Request::Configure {
            revision: 1,
            context: &named,
            tools: None,
        },
        Request::Configure {
            revision: 0,
            context: &named,
            tools: None,
        },
        Request::Configure {
            revision: 1,
            context: &nameless,
            tools: Some(&[]),
        },
        eval(1, Source::Text(""), None),
        eval(1, Source::Text(&text), Some(&long)),
        eval(1, Source::Text(&more_text), None),
        eval(1, Source::Text(""), Some(&longer)),
        eval(1, Source::Text(""), Some("")),
        eval(MAX_ID + 1, Source::Text(""), None),
        eval(1, Source::Blob(seal(4_194_304)), None),
        eval(1, Source::Blob(seal(4_194_305)), None),
        Request::Shutdown {},
    ];
    for reason in [
        InterruptReason::User,
        InterruptReason::Deadline,
        InterruptReason::Stop,
    ] {
        requests.push(Request::Interrupt { eval: 5, reason });
        requests.push(Request::Interrupt { eval: 0, reason });
    }
    for max_bytes in [0, 1, 268_435_456, 268_435_457] {
        requests.push(Request::Capture {
            sink: Sink { max_bytes },
        });
        requests.push(Request::Restore {
            source: seal(max_bytes),
            codec: &codecs[0],
        });
    }
    requests.extend(codecs.iter().map(|codec| Request::Restore {
        source: seal(1),
        codec,
    }));
    requests.extend(tools.chunks(1).map(|tools| Request::Configure {
        revision: 1,
        context: &named,
        tools: Some(tools),
    }));
    let mut valid = 0;
    for request in &requests {
        let frame = json!(Numbered {
            id: 7,
            body: request
        });
        let allowed = allows(frame["op"].as_str().unwrap(), &frame);
        valid += usize::from(allowed);
        let shown: String = frame.to_string().chars().take(400).collect();
        assert_eq!(request.is_valid(), allowed, "{shown}");
    }
    assert!(valid > 15 && valid < requests.len(), "{valid}");
}

#[test]
fn a_reply_has_the_frame_of_the_contract() {
    let seal = Seal {
        bytes: 2,
        sha256: Sha256([1; 32]),
    };
    let fault = Fault::new("tool", "no");
    let frame = |body: Reply<'_, Value>| json!(Numbered { id: 7, body: &body });
    for (body, definition, expected) in [
        (
            Reply::Value(&json!([1])),
            "success_reply",
            json!({"id":7,"value":[1]}),
        ),
        (
            Reply::ValueBlob(seal),
            "invoke_blob_reply",
            json!({"id":7,"value_blob":{"bytes":2,"sha256":"01".repeat(32)}}),
        ),
        (
            Reply::Error(&fault),
            "error_reply",
            json!({"id":7,"error":{"code":"tool","message":"no"}}),
        ),
    ] {
        let frame = frame(body);
        assert_eq!(frame, expected);
        assert!(allows(definition, &frame));
    }
}

/// The schema checker counts letters. `x-vis-max-bytes` is for the types alone.
#[test]
fn a_text_has_a_limit_in_bytes() {
    let error = |code: &str| json!({"code":code,"message":"b"});
    for (code, valid) in [("ł".repeat(64), true), ("ł".repeat(65), false)] {
        assert!(allows("error", &error(&code)));
        assert_eq!(read_fault(error(&code)).is_some(), valid);
        let codec = Codec {
            id: code.clone(),
            version: 1,
        };
        assert_eq!(codec.is_valid(), valid);
        let mut invoke = Invoke {
            id: 1,
            eval: 1,
            revision: 1,
            tool: code,
            args: InvokeArgs::Inline(crate::services::Arguments::default()),
            fold_span: None,
        };
        assert_eq!(invoke.is_valid(), valid);
        invoke.tool = "t".into();
        assert!(invoke.is_valid());
    }
    let output = |size| Output {
        eval: 1,
        seq: 1,
        stream: Stream::Stdout,
        text: "é".repeat(size),
    };
    assert!(output(8192).is_valid() && !output(8193).is_valid());
}
