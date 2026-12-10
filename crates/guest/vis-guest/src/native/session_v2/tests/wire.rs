use super::super::wire::{Limits, read};
use std::io::Cursor;

#[test]
fn rejects_ambiguous_frames_and_unterminated_eof() {
    for input in [
        &b"{\"id\":1,\"id\":2}\n"[..],
        b"{\"a\":[{\"x\":1,\"\\u0078\":2}]}\n",
        b"{}",
        b"{\"a\":\"\xff\"}\n",
        b"{} {}\n",
    ] {
        assert!(read(&mut Cursor::new(input), Limits::default()).is_err());
    }
}

#[test]
fn encoded_lf_and_decoded_depth_have_independent_limits() {
    let limits = Limits {
        frame_bytes: 9,
        depth: 2,
        ..Limits::default()
    };
    assert!(read(&mut Cursor::new(b"{\"a\":[]}\n"), limits).is_ok());
    assert!(read(&mut Cursor::new(b"{\"a\": []}\n"), limits).is_err());
    assert!(read(&mut Cursor::new(b"[[[]]]\n"), limits).is_err());
}

#[test]
fn contract_fixture_shapes_agree_with_native_admission() {
    use super::super::wire::validate;
    use serde_json::Value;
    let fixtures = [
        (
            true,
            include_str!("../../../../../../../contract/fixtures/runtime-session-v2/valid.json"),
        ),
        (
            false,
            include_str!("../../../../../../../contract/fixtures/runtime-session-v2/invalid.json"),
        ),
    ];
    for (valid, json) in fixtures {
        let cases: serde_json::Map<String, Value> = serde_json::from_str(json).unwrap();
        for (name, case) in cases {
            let frame = &case["frame"];
            let definition = case["definition"]
                .as_str()
                .or(frame["op"].as_str())
                .or(frame["event"].as_str())
                .unwrap_or(if frame.get("error").is_some() {
                    "error_reply"
                } else {
                    "success_reply"
                });
            if name == "v1 output frame" {
                assert!(validate("output", frame).is_err());
            } else {
                assert_eq!(validate(definition, frame).is_ok(), valid, "{name}");
            }
        }
    }
}
