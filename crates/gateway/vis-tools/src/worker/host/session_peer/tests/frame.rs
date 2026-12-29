//! The reader of a frame takes what `runtime-session.json` allows, and says why it refuses.

use super::super::{
    frame::{Body, Frame, read},
    wire::decode,
};
use serde_json::{Map, Value, json};
use vis_contract::session_peer::Limits;
use vis_testkit::validate_schema;

const DEPTH: usize = Limits::MAX.depth;

fn whole(line: &str) -> Result<Frame, String> {
    read(line.as_bytes(), DEPTH, usize::MAX)
        .map(|received| received.frame)
        .map_err(|error| error.to_string())
}

/// The definition of a frame that starts at the peer.
fn definition(frame: &Frame) -> &'static str {
    match frame {
        Frame::Output(_) => "output",
        Frame::Invoke(_) => "invoke",
        Frame::InvokeCancel(_) => "invoke_cancel",
        Frame::Reply(..) => "reply",
    }
}

fn frames() -> Vec<(&'static str, Value)> {
    let blob = json!({"bytes":2,"sha256":"0a".repeat(32)});
    vec![
        (
            "output",
            json!({"event":"output","eval":1,"seq":1,"stream":"stderr","text":"é"}),
        ),
        (
            "invoke",
            json!({"id":1,"op":"invoke","eval":2,"revision":3,"tool":"t","args":[1],
                "kwargs":{"a":1},"fold_span":{"start":0,"end":4}}),
        ),
        (
            "invoke",
            json!({"id":1,"op":"invoke","eval":2,"revision":3,"tool":"t","args":{"a":[1.5]}}),
        ),
        (
            "invoke",
            json!({"id":1,"op":"invoke","eval":2,"revision":3,"tool":"t","args":[]}),
        ),
        (
            "invoke",
            json!({"id":1,"op":"invoke","eval":2,"revision":3,"tool":"t","args_blob":blob,
                "kwargs":{}}),
        ),
        (
            "invoke",
            json!({"id":1,"op":"invoke","eval":2,"revision":3,"tool":"t","args_blob":blob}),
        ),
        (
            "invoke_cancel",
            json!({"id":1,"op":"invoke_cancel","eval":2,"call":3}),
        ),
    ]
}

#[test]
fn a_frame_is_read_when_the_contract_allows_it() {
    let others = [
        json!(null),
        json!(false),
        json!(-1),
        json!(0),
        json!(1),
        json!(1.5),
        json!(9_007_199_254_740_991_u64),
        json!(9_007_199_254_740_992_u64),
        json!(16_777_216),
        json!(16_777_217),
        json!(""),
        json!("x"),
        json!("stdout"),
        json!("output"),
        json!("invoke"),
        json!("invoke_cancel"),
        json!("x".repeat(128)),
        json!("x".repeat(129)),
        json!("0A".repeat(32)),
        json!([]),
        json!(["invoke"]),
        json!({}),
        json!({"invoke":null}),
        json!({"start":4,"end":4}),
        json!({"start":4,"end":3}),
        json!({"bytes":0,"sha256":"00".repeat(32)}),
        json!({"bytes":0,"sha256":"00".repeat(32),"more":1}),
    ];
    let (mut taken, mut refused) = (0, 0);
    let mut check = |name: &str, frame: &Value| {
        let read = whole(&frame.to_string());
        let kind = read.as_ref().ok().map(definition);
        // The schema forgets that a blob replaces the arguments when `kwargs` are there too.
        let has_both = ["args", "args_blob"]
            .iter()
            .all(|key| frame.get(key).is_some());
        for name in ["output", "invoke", "invoke_cancel"] {
            let allowed = !has_both && validate_schema("runtime-session", name, frame).is_ok();
            assert_eq!(kind == Some(name), allowed, "{name}: {frame}");
        }
        if kind == Some(name) {
            taken += 1;
        } else {
            refused += 1;
        }
    };
    for (name, frame) in frames() {
        check(name, &frame);
        let fields = frame.as_object().unwrap();
        for key in fields.keys() {
            let mut less = fields.clone();
            less.remove(key);
            check(name, &less.into());
        }
        let known = [
            "value",
            "error",
            "event",
            "op",
            "call",
            "fold_span",
            "unknown",
        ];
        for key in fields.keys().map(String::as_str).chain(known) {
            for other in &others {
                let mut changed = fields.clone();
                changed.insert(key.into(), other.clone());
                check(name, &changed.into());
            }
        }
    }
    assert!(taken > 60 && refused > 800, "{taken} {refused}");
}

#[test]
fn a_reply_keeps_its_value_until_its_request_is_known() {
    for value in [
        json!(null),
        json!([1.50, {"$serde_json::private::Number":"1"}]),
        json!({"id":1}),
    ] {
        let reply = |body| Ok(Frame::Reply(5, Some(body)));
        let line = json!({"id":5,"value":value}).to_string();
        assert_eq!(whole(&line), reply(Body::Value(value.clone())));
        let line = json!({"error":value,"id":5}).to_string();
        assert_eq!(whole(&line), reply(Body::Error(value)));
    }
    for other in [
        r#"{"id":5}"#,
        r#"{"id":5,"value":1,"error":1}"#,
        r#"{"id":5,"value":1,"more":1}"#,
        r#"{"id":5,"op":null}"#,
    ] {
        assert_eq!(whole(other), Ok(Frame::Reply(5, None)), "{other}");
    }
}

#[test]
fn a_bad_frame_says_why() {
    let contract = "session frame violates the wire contract";
    for (line, reason) in [
        ("5", "missing reply id"),
        ("[1]", "missing reply id"),
        ("{}", "missing reply id"),
        (r#"{"id":1.0,"value":1}"#, "missing reply id"),
        (r#"{"id":"1","value":1}"#, "missing reply id"),
        (r#"{"id":1,"op":"park"}"#, "unexpected peer request"),
        (r#"{"id":1,"op":"invoke"}"#, contract),
        (r#"{"id":1,"event":null}"#, contract),
        (r#"{"id":1,"args_blob":null}"#, contract),
    ] {
        assert_eq!(whole(line).unwrap_err(), reason, "{line}");
    }
    for line in [
        r#"{"id":1,"id":1,"value":1}"#,
        r#"{"id":1,"\u0069d":1,"value":1}"#,
        r#"{"id":1,"value":{"a":1,"a":1}}"#,
    ] {
        assert!(whole(line).unwrap_err().contains("duplicate session key"));
    }
}

/// Both readers keep the heap of a frame below the same budget.
#[test]
fn a_frame_has_a_budget_and_a_depth() {
    let rows: Vec<_> = (0..500).map(|at| json!([at, "text"])).collect();
    let mut all = frames();
    all.push(("reply", json!({"id":1,"value":rows})));
    for (_, frame) in all {
        let line = frame.to_string();
        let received = read(line.as_bytes(), DEPTH, usize::MAX).unwrap();
        let (_, tree) = decode(line.as_bytes(), DEPTH, usize::MAX).unwrap();
        assert!(received.charge <= tree, "{} {tree}", received.charge);
        assert!(read(line.as_bytes(), DEPTH, received.charge).is_ok());
        let error = read(line.as_bytes(), DEPTH, received.charge - 1).unwrap_err();
        assert!(
            error.to_string().contains("session decode budget exceeded"),
            "{error}"
        );
    }
    let nested = |levels: usize| {
        let mut value = Value::Object(Map::new());
        for _ in 1..levels {
            value = json!([value]);
        }
        read(
            json!({"id":1,"value":value}).to_string().as_bytes(),
            8,
            usize::MAX,
        )
    };
    assert!(nested(7).is_ok());
    assert!(nested(8).unwrap_err().to_string().contains("depth"));
}
