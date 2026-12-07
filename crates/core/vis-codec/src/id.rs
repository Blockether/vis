//! Identifier shapes on the wire.

/// True when `text` has the 8-4-4-4-12 shape of a UUID. Hex digits can be upper or lower case.
pub fn is_uuid(text: &str) -> bool {
    text.len() == 36
        && text.bytes().enumerate().all(|(i, b)| match i {
            8 | 13 | 18 | 23 => b == b'-',
            _ => b.is_ascii_hexdigit(),
        })
}

#[cfg(test)]
mod tests {
    use super::is_uuid;

    #[test]
    fn accepts_only_the_uuid_shape() {
        assert!(is_uuid("0b9c2f4e-3d1a-4c8e-9f7b-1a2b3c4d5e6f"));
        assert!(is_uuid("0B9C2F4E-3D1A-4C8E-9F7B-1A2B3C4D5E6F"));
        assert!(!is_uuid("0b9c2f4e-3d1a-4c8e-9f7b-1a2b3c4d5e6"));
        assert!(!is_uuid("0b9c2f4e33d1a-4c8e-9f7b-1a2b3c4d5e6f"));
        assert!(!is_uuid("0b9c2f4e-3d1a-4c8e-9f7b-1a2b3c4d5e6g"));
        assert!(!is_uuid("../../etc/passwd-0000-0000-000000000"));
    }
}
