//! Public, synthetic regression cases. Run with `cargo test -p vis-codec --test codec_replay`.
//! These are fixed examples, not evidence of coverage or a limit on process RSS.
use vis_codec::wire::{canonical_json_len, canonical_json_str, parse_json};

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
