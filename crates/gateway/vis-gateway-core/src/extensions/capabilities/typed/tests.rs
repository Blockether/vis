use super::*;
use crate::extensions::capabilities::arguments::Argument;
use serde_json::json;
use std::num::NonZeroU64;

fn limits() -> Limits {
    let one = NonZeroU64::MIN;
    Limits {
        input_bytes: 128.try_into().unwrap(),
        output_bytes: 64.try_into().unwrap(),
        timeout_ms: one,
        calls: one,
        concurrent_calls: one,
    }
}

#[test]
fn closed_types_after_binding_and_strict_frames() {
    let schema = json!({"type":"object","additionalProperties":false,"required":["mode","rows"],"properties":{
        "mode":{"type":"string","enum":["read"]},
        "rows":{"type":"array","maxItems":1,"items":{"type":"integer"}}
    }});
    let s = schema.as_object().unwrap();
    let fields = Fields::from([
        ("mode".into(), Argument::Fixed(json!("read"))),
        (
            "rows".into(),
            Argument::Array(Box::new(Argument::CallerScalar)),
        ),
    ]);
    let mut reviewed = s.clone();
    reviewed.insert("enum".into(), json!([{"mode":"read","rows":[42]}]));
    let bind = |raw: &str| input(&fields, s, &reviewed, limits(), raw.as_bytes(), None);
    let args = Value::Object(bind(r#"{"rows":[42]}"#).unwrap());
    assert_eq!(args, json!({"mode":"read","rows":[42]}));
    assert!(output(&reviewed, limits(), &args, None).is_some());
    assert!(
        output(
            &reviewed,
            limits(),
            &json!({"mode":"read","rows":[43]}),
            None
        )
        .is_none()
    );
    for raw in [
        "{}",
        r#"{"rows":[true]}"#,
        r#"{"rows":[1.2]}"#,
        r#"{"rows":[1,2]}"#,
        r#"{"rows":[1],"mode":"read"}"#,
        r#"{"rows":[],"r\u006fws":[]}"#,
        r#"{"rows":[],"url":"file:///secret"}"#,
    ] {
        assert!(bind(raw).is_none());
    }
    assert!(frame(br#"{"id":1,"value":[{"k":1,"\u006b":2}]}"#).is_none());
    assert!(frame(br#"{"id":1,"value":true}"#).is_some());
    assert!(
        output(
            &reviewed,
            limits(),
            &json!({"mode":"read","rows":[],"extra":1}),
            None
        )
        .is_none()
    );
}

#[test]
fn inaccessible_or_swapped_handles_never_cross_either_boundary() {
    let schema = json!({"type":"object","additionalProperties":false,"required":["ref"],"properties":{"ref":{"type":"string","format":"artifact"}}});
    let s = schema.as_object().unwrap();
    let fields = Fields::from([("ref".into(), Argument::CallerScalar)]);
    let handle = s["properties"]["ref"].as_object().unwrap();
    let token = "12345678-1234-4234-8123-123456789012";
    for (value, access, ok) in [
        (token, None, false),
        (token, Some("other"), false),
        ("../private", Some(token), false),
        ("../private", Some("../private"), false),
        (token, Some(token), true),
    ] {
        let data = json!({"ref":value});
        assert_eq!(
            input(
                &fields,
                s,
                handle,
                limits(),
                data.to_string().as_bytes(),
                access
            )
            .is_some(),
            ok
        );
        assert_eq!(
            output(handle, limits(), &json!(value), access).is_some(),
            ok
        );
    }
}

#[test]
fn a_type_and_byte_limit_do_not_authorize_a_private_id() {
    let private = json!(91347);
    let s = json!({"type":"integer"});
    assert!(output(s.as_object().unwrap(), limits(), &private, None).is_none());
    let reviewed = json!({"type":"integer","enum":[1,2]});
    let s = reviewed.as_object().unwrap();
    assert!(output(s, limits(), &private, None).is_none());
    assert!(output(s, limits(), &json!(2), None).is_some());
}

#[test]
fn reject_free_text_paths_and_unknown_constraints_even_when_reviewed() {
    for value in [
        "/private/x",
        r"C:\private",
        "../x",
        "file:///x",
        "vis-ref://x",
        ".env",
        "secret.txt",
        "a\nb",
    ] {
        let s = json!({"type":"string","enum":[value]});
        assert!(output(s.as_object().unwrap(), limits(), &json!(value), None).is_none());
    }
    for s in [
        json!({"type":"string"}),
        json!({"type":"string","enum":["ok"],"pattern":"no"}),
        json!({"$ref":"file:///secret"}),
    ] {
        assert!(output(s.as_object().unwrap(), limits(), &json!("ok"), None).is_none());
    }
    let s = json!({"type":"string","enum":["ok"]});
    let mut budget = limits();
    for n in [3, 4] {
        budget.output_bytes = NonZeroU64::new(n).unwrap();
        assert_eq!(
            output(s.as_object().unwrap(), budget, &json!("ok"), None).is_some(),
            n == 4
        );
    }
}
