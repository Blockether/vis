//! A Markdown link to a file shows a short label, `name · L12`, like a file chip.
//!
//! The rule and its cases live in `contract/fixtures/file-links.json`; the Companion
//! follows the same cases.

type Lines = (u64, Option<u64>);

fn digits(s: &str) -> Option<u64> {
    (!s.is_empty() && s.bytes().all(|b| b.is_ascii_digit()))
        .then(|| s.parse().ok())
        .flatten()
}

/// `L12`, `L12-L30` or `L12-30` after a `#`.
fn anchor_lines(fragment: &str) -> Option<Lines> {
    let rest = fragment.strip_prefix('L')?;
    match rest.split_once('-') {
        Some((a, b)) => Some((digits(a)?, Some(digits(b.strip_prefix('L').unwrap_or(b))?))),
        None => Some((digits(rest)?, None)),
    }
}

/// `path:12`, `path:12:5` or `path:12-30`.
fn colon_lines(s: &str) -> Option<(&str, Lines)> {
    let (head, tail) = s.rsplit_once(':')?;
    if let Some((a, b)) = tail.split_once('-') {
        return Some((head, (digits(a)?, Some(digits(b)?))));
    }
    let last = digits(tail)?;
    match head.rsplit_once(':') {
        Some((path, line)) if digits(line).is_some() => Some((path, (digits(line)?, None))),
        _ => Some((head, (last, None))),
    }
}

fn split_lines(s: &str) -> (&str, Option<Lines>) {
    if let Some((path, fragment)) = s.rsplit_once('#') {
        return (path, anchor_lines(fragment));
    }
    colon_lines(s).map_or((s, None), |(path, lines)| (path, Some(lines)))
}

/// A URL scheme such as `https:`; `a.rs:12` is a path with a line.
fn has_scheme(s: &str) -> bool {
    let Some((prefix, rest)) = s.split_once(':') else {
        return false;
    };
    prefix
        .bytes()
        .next()
        .is_some_and(|b| b.is_ascii_alphabetic())
        && prefix
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'+' | b'-' | b'.'))
        && !rest.bytes().next().is_some_and(|b| b.is_ascii_digit())
}

fn decode(s: &str) -> String {
    let bytes = s.as_bytes();
    let mut out = Vec::with_capacity(bytes.len());
    let mut i = 0;
    while i < bytes.len() {
        if bytes[i] == b'%'
            && let Some(byte) = s
                .get(i + 1..i + 3)
                .and_then(|h| u8::from_str_radix(h, 16).ok())
        {
            out.push(byte);
            i += 3;
            continue;
        }
        out.push(bytes[i]);
        i += 1;
    }
    String::from_utf8(out).unwrap_or_else(|_| s.to_owned())
}

/// The file path and the lines that a link target or a label names.
fn file_target(text: &str) -> Option<(String, Option<Lines>)> {
    let text = text.trim();
    let (path, lines) = if text.len() > 8 && text[..8].eq_ignore_ascii_case("file:///") {
        let (path, lines) = split_lines(&text[7..]);
        (decode(path), lines)
    } else if text.is_empty()
        || text.starts_with(['#', '?'])
        || text.starts_with("//")
        || has_scheme(text)
    {
        return None;
    } else {
        let (path, lines) = split_lines(text);
        (path.to_owned(), lines)
    };
    let path = path.strip_prefix("./").unwrap_or(&path).to_owned();
    (!path.is_empty() && !path.ends_with('/')).then_some((path, lines))
}

/// The short label of a link to `href` whose label reads `label`, or `None` to keep it.
pub fn label(href: &str, label: &str) -> Option<String> {
    let (path, lines) = file_target(href)?;
    let (named, label_lines) = file_target(label.trim().trim_matches('`'))?;
    if path != named && !path.ends_with(&format!("/{named}")) {
        return None;
    }
    let name = path.rsplit('/').next().unwrap_or(&path);
    Some(match lines.or(label_lines) {
        Some((start, Some(end))) if end > start => format!("{name} · L{start}-{end}"),
        Some((start, _)) => format!("{name} · L{start}"),
        None => name.to_owned(),
    })
}
