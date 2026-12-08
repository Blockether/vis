//! HPACK for one request. The client sets the receive table size to zero.

use std::borrow::Cow;

mod huffman;

pub(super) const LIMIT: usize = 16_384;

// RFC 7541 Appendix A. Row zero is not a valid index.
const NAMES: [&str; 62] = [
    "",
    ":authority",
    ":method",
    ":method",
    ":path",
    ":path",
    ":scheme",
    ":scheme",
    ":status",
    ":status",
    ":status",
    ":status",
    ":status",
    ":status",
    ":status",
    "accept-charset",
    "accept-encoding",
    "accept-language",
    "accept-ranges",
    "accept",
    "access-control-allow-origin",
    "age",
    "allow",
    "authorization",
    "cache-control",
    "content-disposition",
    "content-encoding",
    "content-language",
    "content-length",
    "content-location",
    "content-range",
    "content-type",
    "cookie",
    "date",
    "etag",
    "expect",
    "expires",
    "from",
    "host",
    "if-match",
    "if-modified-since",
    "if-none-match",
    "if-range",
    "if-unmodified-since",
    "last-modified",
    "link",
    "location",
    "max-forwards",
    "proxy-authenticate",
    "proxy-authorization",
    "range",
    "referer",
    "refresh",
    "retry-after",
    "server",
    "set-cookie",
    "strict-transport-security",
    "transfer-encoding",
    "user-agent",
    "vary",
    "via",
    "www-authenticate",
];

fn static_value(index: usize) -> &'static [u8] {
    const VALUES: [&[u8]; 17] = [
        b"",
        b"",
        b"GET",
        b"POST",
        b"/",
        b"/index.html",
        b"http",
        b"https",
        b"200",
        b"204",
        b"206",
        b"304",
        b"400",
        b"404",
        b"500",
        b"",
        b"gzip, deflate",
    ];
    VALUES.get(index).copied().unwrap_or_default()
}

fn put_int(out: &mut Vec<u8>, first: u8, mask: u8, mut value: usize) {
    if value < usize::from(mask) {
        out.push(first | value as u8);
        return;
    }
    out.push(first | mask);
    value -= usize::from(mask);
    while value >= 128 {
        out.push(value as u8 | 128);
        value >>= 7;
    }
    out.push(value as u8);
}

fn put_str(out: &mut Vec<u8>, s: &[u8]) {
    put_int(out, 0, 127, s.len());
    out.extend_from_slice(s);
}

pub(super) fn put_field(out: &mut Vec<u8>, name: &str, value: &str) {
    let index = NAMES.iter().position(|n| *n == name).unwrap_or(0);
    // Never index credentials or other request fields. Do not send Huffman strings.
    put_int(out, 16, 15, index);
    if index == 0 {
        put_str(out, name.as_bytes());
    }
    put_str(out, value.as_bytes());
}

fn int(src: &mut &[u8], mask: u8) -> Option<usize> {
    let (&first, tail) = src.split_first()?;
    *src = tail;
    let mut value = usize::from(first & mask);
    if value < usize::from(mask) {
        return Some(value);
    }
    for shift in [0, 7, 14] {
        let (&part, tail) = src.split_first()?;
        *src = tail;
        value += usize::from(part & 127) << shift;
        if value > LIMIT {
            return None;
        }
        if part < 128 {
            return Some(value);
        }
    }
    None
}

fn string<'a>(src: &mut &'a [u8]) -> Option<Cow<'a, [u8]>> {
    let coded = src.first()? & 128 != 0;
    let length = int(src, 127)?;
    let (value, tail) = src.split_at_checked(length)?;
    *src = tail;
    if coded {
        Some(Cow::Owned(huffman::decode(value)?))
    } else {
        Some(Cow::Borrowed(value))
    }
}

pub(super) fn connection_field(name: &[u8]) -> bool {
    matches!(
        name,
        b"connection"
            | b"keep-alive"
            | b"proxy-connection"
            | b"transfer-encoding"
            | b"upgrade"
            | b"te"
    )
}

pub(super) struct Head {
    pub status: Option<u16>,
    pub length: Option<u64>,
}

// The status must be the first field. Trailers cannot have pseudo-headers.
// Track the decoded list size even for fields we do not keep.
pub(super) fn response(mut src: &[u8], trailers: bool) -> Option<Head> {
    let mut head = Head {
        status: None,
        length: None,
    };
    let mut total = 0;
    while let Some(&first) = src.first() {
        if first & 0xe0 == 0x20 {
            if total != 0 || int(&mut src, 31)? != 0 {
                return None;
            }
            continue;
        }
        let indexed = first & 128 != 0;
        let mask = if indexed {
            127
        } else if first & 64 != 0 {
            63
        } else {
            15
        };
        let index = int(&mut src, mask)?;
        let name = match (indexed, index) {
            (true, 0) => return None,
            (false, 0) => string(&mut src)?,
            _ => Cow::Borrowed(NAMES.get(index)?.as_bytes()),
        };
        let value = if indexed {
            Cow::Borrowed(static_value(index))
        } else {
            string(&mut src)?
        };
        let pseudo = name.starts_with(b":");
        if pseudo {
            if trailers || total != 0 || name.as_ref() != b":status" {
                return None;
            }
            let &[a @ b'1'..=b'5', b @ b'0'..=b'9', c @ b'0'..=b'9'] = value.as_ref() else {
                return None;
            };
            let digit = |d: u8| u16::from(d - b'0');
            head.status = Some(digit(a) * 100 + digit(b) * 10 + digit(c));
        } else {
            if name.is_empty()
                || name.iter().any(u8::is_ascii_uppercase)
                || http::HeaderName::from_bytes(&name).is_err()
                || connection_field(&name)
                || matches!(value.first(), Some(b' ' | b'\t'))
                || matches!(value.last(), Some(b' ' | b'\t'))
                || value.iter().any(|b| matches!(b, b'\r' | b'\n' | 0))
            {
                return None;
            }
            if name.as_ref() == b"content-length" {
                if trailers || value.is_empty() || !value.iter().all(u8::is_ascii_digit) {
                    return None;
                }
                let size = std::str::from_utf8(&value).ok()?.parse().ok()?;
                if head.length.replace(size).is_some_and(|prior| prior != size) {
                    return None;
                }
            }
        }
        total += 32 + name.len() + value.len();
        if total > LIMIT {
            return None;
        }
    }
    (trailers || head.status.is_some()).then_some(head)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn decode_static_and_huffman_fields() {
        // RFC 7541 Appendix C.4: Huffman encoding of www.example.com.
        let huffman_name = b"\xf1\xe3\xc2\xe5\xf2\x3a\x6b\xa0\xab\x90\xf4\xff";
        assert_eq!(
            huffman::decode(huffman_name).as_deref(),
            Some(&b"www.example.com"[..])
        );
        let mut block = vec![0x20, 0x88, 0x01, 0x8c];
        // Use the Huffman value as an ordinary header value.
        block[2] = 0x0f;
        block[3] = 39; // server: index 54 with a four-bit prefix.
        block.push(0x8c);
        block.extend_from_slice(huffman_name);
        assert_eq!(response(&block, false).unwrap().status, Some(200));
        for invalid in [b"\xff".as_slice(), b"\xff\xff\xff\xff", &huffman_name[..11]] {
            assert!(huffman::decode(invalid).is_none(), "{invalid:?}");
        }
    }

    #[test]
    fn reject_invalid_status_size_or_dynamic_reference() {
        for (block, trailers) in [
            ([0x88, 0x89].as_slice(), false),
            (&[0x21, 0x88], false),
            (&[0x88, 0xbe], false),
            (&[0x88], true),
        ] {
            assert!(response(block, trailers).is_none(), "{block:?}");
        }
        let mut bytes = vec![0x88];
        put_field(&mut bytes, "content-length", "7");
        assert_eq!(response(&bytes, false).unwrap().length, Some(7));
        put_field(&mut bytes, "content-length", "8");
        assert!(response(&bytes, false).is_none());
    }
}
