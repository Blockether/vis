//! Match the closed set of patterns used by the configuration validator.

fn alpha(b: u8) -> bool {
    b.is_ascii_alphabetic() || b == b'_'
}

pub(crate) fn identifier_prefix(s: &str) -> usize {
    if !s.as_bytes().first().is_some_and(|&b| alpha(b)) {
        return 0;
    }
    s.bytes()
        .take_while(|&b| alpha(b) || b.is_ascii_digit())
        .count()
}

fn ascii(s: &str, first: impl Fn(u8) -> bool, rest: impl Fn(u8) -> bool) -> bool {
    let mut bytes = s.bytes();
    bytes.next().is_some_and(first) && bytes.all(rest)
}

fn plain(c: char) -> bool {
    c > '\u{001f}' && c != '\u{007f}'
}

fn word(s: &str) -> bool {
    s.chars().all(|c| !c.is_whitespace())
}

fn http(s: &str) -> Option<&str> {
    s.strip_prefix("https://")
        .or_else(|| s.strip_prefix("http://"))
}

fn secret_name(s: &str) -> bool {
    let (base, suffix) = s.rsplit_once('_').unwrap_or(("", s));
    !base.contains('\n')
        && [
            "key",
            "token",
            "secret",
            "password",
            "passphrase",
            "credential",
            "credentials",
        ]
        .iter()
        .any(|name| suffix.eq_ignore_ascii_case(name))
}

#[expect(
    clippy::panic,
    reason = "each pattern comes from the embedded schema, and a test checks each one"
)]
pub(crate) fn matches(re: &str, s: &str) -> bool {
    let slug = |b: u8| b.is_ascii_lowercase() || b.is_ascii_digit();
    let portable = |b: u8| b.is_ascii_alphanumeric() || b"_-".contains(&b);
    let identifier = |s: &str| !s.is_empty() && identifier_prefix(s) == s.len();
    match re {
        r"^[a-f0-9]{64}$" => {
            s.len() == 64
                && s.bytes()
                    .all(|b| b.is_ascii_digit() || matches!(b, b'a'..=b'f'))
        }
        r".*\S.*" => !s.trim().is_empty(),
        r"^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$" => {
            s.len() == 36
                && s.bytes().enumerate().all(|(i, b)| {
                    if matches!(i, 8 | 13 | 18 | 23) {
                        b == b'-'
                    } else {
                        b.is_ascii_digit() || matches!(b, b'a'..=b'f')
                    }
                })
        }
        r"^(?:.*_)?(?:[Kk][Ee][Yy]|[Tt][Oo][Kk][Ee][Nn]|[Ss][Ee][Cc][Rr][Ee][Tt]|[Pp][Aa][Ss][Ss][Ww][Oo][Rr][Dd]|[Pp][Aa][Ss][Ss][Pp][Hh][Rr][Aa][Ss][Ee]|[Cc][Rr][Ee][Dd][Ee][Nn][Tt][Ii][Aa][Ll]|[Cc][Rr][Ee][Dd][Ee][Nn][Tt][Ii][Aa][Ll][Ss])$" => {
            secret_name(s)
        }
        r"^(?:/|~(?:/|$))" => s.starts_with('/') || s == "~" || s.starts_with("~/"),
        r"^(?:[A-Za-z0-9_-][A-Za-z0-9_.-]*(?:/[A-Za-z0-9_-][A-Za-z0-9_.-]*)*)?$" => {
            s.is_empty()
                || s.split('/')
                    .all(|segment| ascii(segment, portable, |b| portable(b) || b == b'.'))
        }
        r"^(?=.*\S)[^\u0000-\u001f\u007f-\u009f]+$" => {
            !s.trim().is_empty() && s.chars().all(|c| !c.is_control())
        }
        r"^[0-9a-f]{40}$" => {
            s.len() == 40
                && s.bytes()
                    .all(|b| b.is_ascii_digit() || (b'a'..=b'f').contains(&b))
        }
        r"^[A-Za-z0-9_-]+$" => !s.is_empty() && s.bytes().all(portable),
        r"^[A-Za-z_*][A-Za-z0-9_.*]*$" => ascii(
            s,
            |b| alpha(b) || b == b'*',
            |b| alpha(b) || b.is_ascii_digit() || b".*".contains(&b),
        ),
        r"^[A-Za-z_][A-Za-z0-9_]*$" => identifier(s),
        r"^[^\u0000-\u001f\u007f]*$" => s.chars().all(plain),
        r"^[^\u0000-\u001f\u007f]*\S[^\u0000-\u001f\u007f]*$" => {
            s.chars().all(plain) && !s.trim().is_empty()
        }
        r"^[^\u0000-\u001f\u007f]+$" => !s.is_empty() && s.chars().all(plain),
        r"^[a-z0-9]+(?:-[a-z0-9]+)*$" => s
            .split('-')
            .all(|part| !part.is_empty() && part.bytes().all(slug)),
        r"^[a-z][a-z0-9-]{0,39}$" => {
            s.len() <= 40 && ascii(s, |b| b.is_ascii_lowercase(), |b| slug(b) || b == b'-')
        }
        r"[\r\n\u2028\u2029]" => s.contains(['\r', '\n', '\u{2028}', '\u{2029}']),
        r"^[a-z][a-z0-9_]*_path$" => s
            .strip_suffix("_path")
            .is_some_and(|p| ascii(p, |b| b.is_ascii_lowercase(), |b| slug(b) || b == b'_')),
        r"^\$\{[A-Za-z_][A-Za-z0-9_]*\}$" => s
            .strip_prefix("${")
            .and_then(|p| p.strip_suffix('}'))
            .is_some_and(identifier),
        r"^\s*(\*\.)?[A-Za-z0-9_\[\]:.-]+\s*$" => {
            let s = s.trim();
            let s = s.strip_prefix("*.").unwrap_or(s);
            !s.is_empty()
                && s.bytes()
                    .all(|b| b.is_ascii_alphanumeric() || b"_[]:.-".contains(&b))
        }
        r"^https://[^\s/]+/\S+$" => s
            .strip_prefix("https://")
            .and_then(|p| p.split_once('/'))
            .is_some_and(|(host, path)| {
                !host.is_empty() && !path.is_empty() && word(host) && word(path)
            }),
        r"^https?://[^\s/?#@]+(?:/[^\s?#@]*)?$" => http(s).is_some_and(|p| {
            let host = p.split('/').next().unwrap_or_default();
            !host.is_empty() && word(p) && !p.contains(['?', '#', '@'])
        }),
        r"^https?://\S+$" => http(s).is_some_and(|p| !p.is_empty() && word(p)),
        _ => panic!("No config matcher for {re}"),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn matching_keeps_unicode_whitespace_and_separator_rules() {
        let origin = r"^https?://[^\s/?#@]+(?:/[^\s?#@]*)?$";
        let uuid = r"^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$";
        for (pattern, text, expected) in [
            (r".*\S.*", "\u{00a0}\u{2003}", false),
            (r".*\S.*", "\u{00a0}λ", true),
            (r"^[^\u0000-\u001f\u007f]+$", "\u{0085}", true),
            (
                r"^(?=.*\S)[^\u0000-\u001f\u007f-\u009f]+$",
                "a\u{0085}",
                false,
            ),
            (origin, "https://[::1]:8080/v1/path", true),
            (origin, "https://user@example.com/v1", false),
            (origin, "https://example.com/v1\u{2003}path", false),
            (uuid, "5f1c2a3e-8d4b-4c6a-9e1f-0a2b3c4d5e6f", true),
            (uuid, "5F1C2A3E-8D4B-4C6A-9E1F-0A2B3C4D5E6F", false),
            (uuid, "5f1c2a3e8d4b-4c6a-9e1f-0a2b3c4d5e6f-", false),
        ] {
            assert_eq!(matches(pattern, text), expected, "{pattern} {text:?}");
        }
        for (text, expected) in [("_A12é", 4), ("1A", 0)] {
            assert_eq!(identifier_prefix(text), expected, "{text}");
        }
    }
}
