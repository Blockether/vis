//! Public, synthetic regression cases. Run with `cargo test -p vis-codec --test codec_replay`.
//! These are fixed examples, not evidence of coverage or a limit on process RSS.
use vis_codec::{
    base64::{base64_decode, base64_encode},
    wire::{canonical_json_len, canonical_json_str, parse_json},
};

#[test]
fn standard_base64_examples() {
    for (text, expected) in [
        ("", Some(&b""[..])),
        ("Zg==", Some(&b"f"[..])),
        ("Zm8", Some(&b"fo"[..])),
        ("Zm9v", Some(&b"foo"[..])),
        ("+/8=", Some(&[251, 255][..])),
        ("Z", None),
        ("Zm!v", None),
    ] {
        assert_eq!(base64_decode(text).as_deref(), expected);
        if let Some(bytes) = expected {
            assert_eq!(
                base64_encode(bytes).trim_end_matches('='),
                text.trim_end_matches('=')
            );
        }
    }
}

#[test]
fn json_examples_have_stable_canonical_lengths() {
    for text in [
        r#"null"#,
        r#""a\nb""#,
        r#"[false,0,"ż"]"#,
        r#"{"b":1,"a":[]}"#,
    ] {
        let value = parse_json(text).unwrap();
        let canonical = canonical_json_str(&value);
        assert_eq!(canonical_json_len(&value), canonical.len());
        assert_eq!(parse_json(&canonical).unwrap(), value);
    }
    for text in ["", "[1,]", "true false"] {
        assert!(parse_json(text).is_none());
    }
}
