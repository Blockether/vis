//! Standard base64 with padding, so a wire reply stays the same in every SDK check.

const ALPHABET: &[u8; 64] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";

/// Encode bytes as padded standard base64.
// Six-bit groups of a three-byte word: the shifts and the alphabet index stay inside the word.
#[expect(
    clippy::arithmetic_side_effects,
    clippy::as_conversions,
    clippy::indexing_slicing,
    reason = "Each sextet is masked to six bits, so the index stays inside the 64-letter alphabet."
)]
pub(crate) fn encode(bytes: &[u8]) -> String {
    let mut out = String::with_capacity(bytes.len().div_ceil(3) * 4);
    for chunk in bytes.chunks(3) {
        let word = chunk
            .iter()
            .chain(std::iter::repeat(&0))
            .take(3)
            .fold(0u32, |acc, &byte| (acc << 8) | u32::from(byte));
        let keep = chunk.len() + 1;
        for index in 0..4 {
            if index < keep {
                let sextet = (word >> (18 - 6 * index)) & 0x3f;
                out.push(char::from(ALPHABET[sextet as usize]));
            } else {
                out.push('=');
            }
        }
    }
    out
}

/// Decode standard base64 with optional padding.
pub(crate) fn decode(text: &str) -> Option<Vec<u8>> {
    let mut sextets = Vec::new();
    for byte in text.bytes().filter(|byte| !byte.is_ascii_whitespace()) {
        if byte == b'=' {
            break;
        }
        let value = ALPHABET.iter().position(|&c| c == byte)?;
        sextets.push(u32::try_from(value).ok()?);
    }
    let mut out = Vec::new();
    for quad in sextets.chunks(4) {
        let keep = match quad.len() {
            4 => 3,
            3 => 2,
            2 => 1,
            _ => return None,
        };
        let word = quad
            .iter()
            .chain(std::iter::repeat(&0))
            .take(4)
            .fold(0u32, |acc, &sextet| acc.wrapping_shl(6) | sextet);
        let [_, first, second, third] = word.to_be_bytes();
        out.extend([first, second, third].into_iter().take(keep));
    }
    Some(out)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn decodes_padded_and_bare_base64() {
        assert_eq!(decode("eyJpZCI6MX0=").unwrap(), br#"{"id":1}"#);
        assert_eq!(decode("aGk").unwrap(), b"hi");
        assert_eq!(decode("").unwrap(), b"");
        assert!(decode("a$b").is_none());
    }

    #[test]
    fn encodes_every_remainder() {
        for bytes in [
            b"".as_slice(),
            b"a",
            b"hi",
            b"hey",
            b"RIFF",
            &[0, 255, 1, 2],
        ] {
            assert_eq!(decode(&encode(bytes)).unwrap(), bytes);
        }
        assert_eq!(encode(b"hi"), "aGk=");
    }
}
