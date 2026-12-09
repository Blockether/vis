//! Standard base64 with padding.

const BASE64: &[u8; 64] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";

/// Encode bytes as padded standard base64.
pub fn base64_encode(bytes: &[u8]) -> String {
    let mut out = String::with_capacity(bytes.len().div_ceil(3) * 4);
    for part in bytes.chunks(3) {
        let [a, b, c] = [
            part[0],
            *part.get(1).unwrap_or(&0),
            *part.get(2).unwrap_or(&0),
        ];
        out.push(BASE64[(a >> 2) as usize] as char);
        out.push(BASE64[((a & 3) << 4 | b >> 4) as usize] as char);
        out.push(if part.len() >= 2 {
            BASE64[((b & 15) << 2 | c >> 6) as usize] as char
        } else {
            '='
        });
        out.push(if part.len() == 3 {
            BASE64[(c & 63) as usize] as char
        } else {
            '='
        });
    }
    out
}

/// Decode standard base64, with or without padding.
pub fn base64_decode(s: &str) -> Option<Vec<u8>> {
    let digits = |byte: u8| {
        Some(match byte {
            b'A'..=b'Z' => byte - b'A',
            b'a'..=b'z' => byte - b'a' + 26,
            b'0'..=b'9' => byte - b'0' + 52,
            b'+' => 62,
            b'/' => 63,
            _ => return None,
        })
    };
    let raw = s.trim_end_matches('=');
    let remainder = raw.len() % 4;
    if remainder == 1
        || (s.len() != raw.len() && (remainder < 2 || s.len() - raw.len() != 4 - remainder))
    {
        return None;
    }
    let mut out = Vec::with_capacity(raw.len() / 4 * 3 + remainder.saturating_sub(1));
    for part in raw.as_bytes().chunks(4) {
        let a = digits(part[0])?;
        let b = digits(part[1])?;
        out.push(a << 2 | b >> 4);
        if let Some(&c) = part.get(2) {
            let c = digits(c)?;
            out.push(b << 4 | c >> 2);
            if let Some(&d) = part.get(3) {
                out.push(c << 6 | digits(d)?);
            }
        }
    }
    Some(out)
}
