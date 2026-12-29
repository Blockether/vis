//! Standard base64 with padding: how the wire carries bytes in JSON.

use base64::{
    Engine as _,
    alphabet::STANDARD,
    engine::{DecodePaddingMode, GeneralPurpose, GeneralPurposeConfig},
};

const ENGINE: GeneralPurpose = GeneralPurpose::new(
    &STANDARD,
    GeneralPurposeConfig::new()
        .with_decode_padding_mode(DecodePaddingMode::Indifferent)
        .with_decode_allow_trailing_bits(true),
);

/// Encode bytes as padded standard base64.
#[must_use]
pub fn base64_encode(bytes: &[u8]) -> String {
    ENGINE.encode(bytes)
}

/// Decode standard base64, with or without padding.
#[must_use]
pub fn base64_decode(text: &str) -> Option<Vec<u8>> {
    ENGINE.decode(text).ok()
}

#[cfg(test)]
#[test]
fn standard_base64_examples() {
    for (text, expected) in [
        ("", Some(&b""[..])),
        ("Zg==", Some(&b"f"[..])),
        ("Zm8", Some(&b"fo"[..])),
        ("Zm9v", Some(&b"foo"[..])),
        ("+/8=", Some(&[251, 255][..])),
        ("Z", None),
        ("Zg===", None),
        ("Zm!v", None),
        ("Zm9v\n", None),
    ] {
        assert_eq!(base64_decode(text).as_deref(), expected, "{text:?}");
        if let Some(bytes) = expected {
            assert_eq!(
                base64_encode(bytes).trim_end_matches('='),
                text.trim_end_matches('=')
            );
        }
    }
}
