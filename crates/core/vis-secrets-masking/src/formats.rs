//! Fixed formats that need no model: S3 bucket names, HTTP Basic credentials and
//! TOTP seeds. Each pass is linear in the text.

#![expect(
    clippy::arithmetic_side_effects,
    reason = "offsets and counts are bounded by the text length, which fits in isize, so their sums and differences cannot overflow"
)]
#![expect(
    clippy::indexing_slicing,
    reason = "byte offsets come from loops bounded by the slice length or from searches inside that slice, so each index is below its length"
)]

use crate::Finding;

/// Add the fixed-format findings of `b` to `out`.
pub(crate) fn scan(b: &[u8], out: &mut Vec<Finding>) {
    s3(b, out);
    basic(b, out);
    totp(b, out);
}

fn push(out: &mut Vec<Finding>, start: usize, end: usize, kind: &'static str) {
    if end > start {
        out.push(Finding {
            start,
            end,
            kind,
            score: 1.0,
        });
    }
}

/// Starts of `needle` in `b`, in order.
fn find_all<'a>(b: &'a [u8], needle: &'a [u8]) -> impl Iterator<Item = usize> + 'a {
    let first = needle[0];
    let mut i = 0;
    std::iter::from_fn(move || {
        while i + needle.len() <= b.len() {
            let at = i + b[i..=b.len() - needle.len()]
                .iter()
                .position(|&c| c == first)?;
            i = at + 1;
            if b[at..].starts_with(needle) {
                return Some(at);
            }
        }
        None
    })
}

fn bucket_byte(c: u8) -> bool {
    c.is_ascii_lowercase() || c.is_ascii_digit() || c == b'-' || c == b'.'
}

/// Placeholders in documentation, not bucket names.
fn is_example_bucket(v: &[u8]) -> bool {
    const WORDS: &[&[u8]] = &[
        b"example",
        b"my-bucket",
        b"mybucket",
        b"your-",
        b"bucket-name",
    ];
    v == b"bucket" || WORDS.iter().any(|w| v.windows(w.len()).any(|x| x == *w))
}

fn push_bucket(out: &mut Vec<Finding>, b: &[u8], s: usize, e: usize) {
    let v = &b[s..e];
    let mut e = e;
    while e > s && b[e - 1] == b'.' {
        e -= 1;
    }
    if (3..=63).contains(&(e - s))
        && v[0].is_ascii_alphanumeric()
        && v.iter().any(u8::is_ascii_lowercase)
        && !is_example_bucket(&b[s..e])
    {
        push(out, s, e, "s3-bucket");
    }
}

/// `bucket.s3.amazonaws.com`, `bucket.s3.eu-west-1.amazonaws.com`, `s3://bucket`,
/// `s3.amazonaws.com/bucket`: the bucket name.
fn s3(b: &[u8], out: &mut Vec<Finding>) {
    for p in find_all(b, b".s3") {
        let Some(&next) = b.get(p + 3) else { continue };
        if next != b'.' && next != b'-' {
            continue;
        }
        let tail = &b[p..b.len().min(p + 48)];
        let host = tail.iter().take_while(|&&c| bucket_byte(c)).count();
        if !tail[..host].windows(13).any(|w| w == b"amazonaws.com") {
            continue;
        }
        let mut s = p;
        while s > 0 && p - s < 64 && bucket_byte(b[s - 1]) {
            s -= 1;
        }
        push_bucket(out, b, s, p);
    }
    for p in find_all(b, b"s3://") {
        if p > 0 && b[p - 1].is_ascii_alphanumeric() {
            continue;
        }
        let s = p + 5;
        let e = s + b[s..]
            .iter()
            .take(64)
            .take_while(|&&c| bucket_byte(c))
            .count();
        push_bucket(out, b, s, e);
    }
    for p in find_all(b, b"amazonaws.com/") {
        // Path style: the host starts with an `s3` label.
        let mut h = p;
        while h > 0 && p - h < 40 && bucket_byte(b[h - 1]) {
            h -= 1;
        }
        let host = &b[h..p];
        if !(host.starts_with(b"s3.") || host.starts_with(b"s3-")) {
            continue;
        }
        let s = p + 14;
        let e = s + b[s..]
            .iter()
            .take(64)
            .take_while(|&&c| bucket_byte(c))
            .count();
        push_bucket(out, b, s, e);
    }
}

fn b64_value(c: u8) -> Option<u8> {
    match c {
        b'A'..=b'Z' => Some(c - b'A'),
        b'a'..=b'z' => Some(c - b'a' + 26),
        b'0'..=b'9' => Some(c - b'0' + 52),
        b'+' | b'-' => Some(62),
        b'/' | b'_' => Some(63),
        _ => None,
    }
}

/// Whether standard base64 `v` decodes to `user:password` in printable ASCII.
fn is_basic_credential(v: &[u8]) -> bool {
    let body = v.iter().take_while(|&&c| c != b'=').count();
    let (mut acc, mut bits, mut colon, mut first) = (0u32, 0u32, false, true);
    for &c in &v[..body] {
        let Some(x) = b64_value(c) else { return false };
        acc = (acc << 6) | u32::from(x);
        bits += 6;
        if bits >= 8 {
            bits -= 8;
            let byte = u8::try_from((acc >> bits) & 0xff).unwrap_or(0);
            if !(0x20..0x7f).contains(&byte) || (first && byte == b':') {
                return false;
            }
            colon |= byte == b':';
            first = false;
        }
    }
    colon
}

/// Doc examples: `Aladdin:open sesame`, `user:pass`, `username:password`.
const BASIC_EXAMPLES: &[&[u8]] = &[
    b"QWxhZGRpbjpvcGVuIHNlc2FtZQ",
    b"dXNlcjpwYXNz",
    b"dXNlcm5hbWU6cGFzc3dvcmQ",
];

/// `Basic <base64 of user:password>`, also outside an `Authorization` header.
fn basic(b: &[u8], out: &mut Vec<Finding>) {
    for p in find_all(b, b"asic ") {
        if p == 0 || !matches!(b[p - 1], b'B' | b'b') || (p > 1 && b[p - 2].is_ascii_alphanumeric())
        {
            continue;
        }
        let s = p + 5;
        let e = s + b[s..]
            .iter()
            .take(512)
            .take_while(|&&c| c.is_ascii_alphanumeric() || matches!(c, b'+' | b'/' | b'='))
            .count();
        let v = &b[s..e];
        if v.len() >= 8
            && is_basic_credential(v)
            && !BASIC_EXAMPLES.iter().any(|x| v.starts_with(x))
        {
            push(out, s, e, "basic-auth");
        }
    }
}

/// The line around `at`.
fn line_at(b: &[u8], at: usize) -> &[u8] {
    let s = b[..at]
        .iter()
        .rposition(|&c| c == b'\n')
        .map_or(0, |i| i + 1);
    let e = b[at..]
        .iter()
        .position(|&c| c == b'\n')
        .map_or(b.len(), |i| at + i);
    &b[s.max(at.saturating_sub(200))..e.min(at + 200)]
}

fn mentions_otp(line: &[u8]) -> bool {
    const WORDS: &[&[u8]] = &[b"otp", b"2fa", b"mfa", b"authenticator", b"secret="];
    let mut low = [0u8; 400];
    let n = line.len().min(400);
    for (d, s) in low.iter_mut().zip(line) {
        *d = s.to_ascii_lowercase();
    }
    let low = &low[..n];
    WORDS.iter().any(|w| low.windows(w.len()).any(|x| x == *w))
}

/// A base32 TOTP seed of 16, 26 or 32 characters on a line that names OTP or 2FA.
fn totp(b: &[u8], out: &mut Vec<Finding>) {
    let base32 = |c: u8| c.is_ascii_uppercase() || (b'2'..=b'7').contains(&c);
    let mut i = 0;
    while i < b.len() {
        if !base32(b[i]) || (i > 0 && (b[i - 1].is_ascii_alphanumeric() || b[i - 1] == b'_')) {
            i += 1;
            continue;
        }
        let e = i + b[i..].iter().take(65).take_while(|&&c| base32(c)).count();
        let after = b.get(e).copied().unwrap_or(b' ');
        let v = &b[i..e];
        if matches!(v.len(), 16 | 26 | 32)
            && !after.is_ascii_alphanumeric()
            && after != b'_'
            && v.iter().any(u8::is_ascii_digit)
            && v.iter().filter(|c| c.is_ascii_uppercase()).count() * 2 >= v.len()
            && mentions_otp(line_at(b, i))
        {
            push(out, i, e, "totp-seed");
        }
        i = e.max(i + 1);
    }
}

/// Ids that some data sets label as secrets but agents usually need: UUIDs, AWS unique
/// ids (`AROA…`, `ANPA…`) and hex salts or nonces after such a name. Only for
/// [`crate::Policy::strict`].
pub(crate) fn identifiers(b: &[u8], out: &mut Vec<Finding>) {
    let mut i = 0;
    while i < b.len() {
        let c = b[i];
        if (i > 0 && (b[i - 1].is_ascii_alphanumeric() || b[i - 1] == b'_'))
            || !c.is_ascii_alphanumeric()
        {
            i += 1;
            continue;
        }
        let e = i + b[i..]
            .iter()
            .take(130)
            .take_while(|&&c| c.is_ascii_alphanumeric() || c == b'-')
            .count();
        let v = &b[i..e];
        if let Some(kind) = identifier_kind(b, i, v) {
            push(out, i, e, kind);
        }
        i = e.max(i + 1);
    }
}

fn identifier_kind(b: &[u8], at: usize, v: &[u8]) -> Option<&'static str> {
    const AWS: &[&[u8]] = &[
        b"AROA", b"AIDA", b"ANPA", b"ANVA", b"AGPA", b"AIPA", b"APKA", b"ASCA",
    ];
    let groups: Vec<usize> = v.split(|&c| c == b'-').map(<[u8]>::len).collect();
    let hex = v.iter().all(|&c| c.is_ascii_hexdigit() || c == b'-');
    if hex && groups == [8, 4, 4, 4, 12] {
        return Some("uuid");
    }
    if groups.len() == 1
        && (20..=21).contains(&v.len())
        && AWS.iter().any(|p| v.starts_with(p))
        && v.iter()
            .all(|&c| c.is_ascii_uppercase() || c.is_ascii_digit())
    {
        return Some("aws-unique-id");
    }
    if groups.len() == 1 && hex && v.len() >= 16 && salt_name_before(b, at) {
        return Some("salt");
    }
    None
}

/// Whether a `salt`, `nonce` or `iv` name ends at most a few bytes before `at`.
fn salt_name_before(b: &[u8], at: usize) -> bool {
    let from = at.saturating_sub(24);
    let mut low = [0u8; 24];
    let w = &b[from..at];
    for (d, s) in low.iter_mut().zip(w) {
        *d = s.to_ascii_lowercase();
    }
    let low = &low[..w.len()];
    let Some(end) = low.iter().rposition(u8::is_ascii_alphabetic) else {
        return false;
    };
    let gap = &low[end + 1..];
    gap.len() <= 4
        && gap
            .iter()
            .all(|c| matches!(c, b' ' | b'=' | b':' | b'"' | b'\''))
        && [&b"salt"[..], b"nonce", b"iv"].iter().any(|n| {
            low[..=end].ends_with(n)
                && (low.len() == n.len() + gap.len()
                    || !low[end - n.len()].is_ascii_alphabetic()
                    || low[..=end].ends_with(b"_salt"))
        })
}
