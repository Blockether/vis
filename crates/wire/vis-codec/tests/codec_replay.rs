//! Public, synthetic regression cases. Run with `cargo test -p vis-codec --test codec_replay`.
//! These are fixed examples, not evidence of coverage or a limit on process RSS.
use vis_codec::{
    base64::{base64_decode, base64_encode},
    wire::{canonical_json_len, canonical_json_str, parse_json},
};

const MAX_INPUT: usize = 4096;
const MAX_DECODED: usize = 3072;
const MAX_DEPTH: usize = 16;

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
fn base64_at_the_replay_budget() {
    // Each four digits represent three bytes. Cover all three padding lengths.
    for size in MAX_DECODED - 2..=MAX_DECODED {
        let bytes = vec![0x5a; size];
        let text = base64_encode(&bytes);
        assert_eq!(text.len(), MAX_INPUT);
        let decoded = base64_decode(&text).unwrap();
        assert!(decoded.capacity() <= MAX_DECODED);
        assert_eq!(decoded, bytes);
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

#[test]
fn nested_singleton_arrays_at_the_replay_budget() {
    // One array per level, one ASCII string leaf. No branching or escaped bytes.
    for depth in [0, 1, MAX_DEPTH] {
        let leaf = MAX_INPUT - 2 * depth - 2;
        let mut text = String::with_capacity(MAX_INPUT);
        text.extend(std::iter::repeat_n('[', depth));
        text.push('"');
        text.extend(std::iter::repeat_n('x', leaf));
        text.push('"');
        text.extend(std::iter::repeat_n(']', depth));
        assert_eq!(text.len(), MAX_INPUT);
        let value = parse_json(&text).unwrap();
        assert_eq!(canonical_json_len(&value), MAX_INPUT);
        assert_eq!(canonical_json_str(&value), text);
    }
}
