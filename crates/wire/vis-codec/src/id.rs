//! Identifier shapes on the wire.

/// True when `text` has the 8-4-4-4-12 shape of a UUID. Hex digits can be upper or lower case.
pub fn is_uuid(text: &str) -> bool {
    text.len() == 36
        && text.bytes().enumerate().all(|(i, b)| match i {
            8 | 13 | 18 | 23 => b == b'-',
            _ => b.is_ascii_hexdigit(),
        })
}

/// A Council address, never evidence of membership. Keep its namespace out of
/// local group resolution, even if a stored project has the same spelling.
#[derive(Clone, Debug, Eq, Ord, PartialEq, PartialOrd)]
pub struct SharedSpaceId(String);

impl SharedSpaceId {
    const PREFIX: &'static str = "space:";

    pub fn from_bytes(bytes: [u8; 16]) -> Self {
        Self(format!(
            "{}{:032x}",
            Self::PREFIX,
            u128::from_be_bytes(bytes)
        ))
    }

    pub fn parse(text: &str) -> Option<Self> {
        let hex = text.strip_prefix(Self::PREFIX)?;
        (hex.len() == 32 && hex.bytes().all(|b| matches!(b, b'0'..=b'9' | b'a'..=b'f')))
            .then(|| Self(text.to_owned()))
    }

    pub fn to_bytes(&self) -> [u8; 16] {
        // `parse` and `from_bytes` let in only hex digits after the prefix.
        self.0
            .chars()
            .skip(Self::PREFIX.len())
            .filter_map(|c| c.to_digit(16))
            .fold(0u128, |n, digit| n << 4 | u128::from(digit))
            .to_be_bytes()
    }

    pub fn as_str(&self) -> &str {
        &self.0
    }
}

#[cfg(test)]
mod tests {
    use super::{SharedSpaceId, is_uuid};

    #[test]
    fn spaces_have_one_spelling() {
        let id = "space:0123456789abcdef0123456789abcdef";
        assert_eq!(SharedSpaceId::parse(id).unwrap().as_str(), id);
        for bad in [
            &id[6..],
            &id[..37],
            &format!("{id}0"),
            &id.replace('a', "A"),
            "space:../project",
        ] {
            assert!(SharedSpaceId::parse(bad).is_none());
        }
    }

    #[test]
    fn accepts_only_the_uuid_shape() {
        for (input, expected) in [
            ("0b9c2f4e-3d1a-4c8e-9f7b-1a2b3c4d5e6f", true),
            ("0B9C2F4E-3D1A-4C8E-9F7B-1A2B3C4D5E6F", true),
            ("0b9c2f4e-3d1a-4c8e-9f7b-1a2b3c4d5e6", false),
            ("0b9c2f4e33d1a-4c8e-9f7b-1a2b3c4d5e6f", false),
            ("0b9c2f4e-3d1a-4c8e-9f7b-1a2b3c4d5e6g", false),
            ("../../etc/passwd-0000-0000-000000000", false),
        ] {
            assert_eq!(is_uuid(input), expected, "{input}");
        }
    }
}
