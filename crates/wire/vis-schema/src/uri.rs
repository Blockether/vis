use std::borrow::Cow;

pub(crate) fn fragment(uri: &str) -> (&str, &str) {
    uri.split_once('#').unwrap_or((uri, ""))
}

pub(crate) fn scheme(uri: &str) -> Option<(&str, &str)> {
    uri.split_once(':').filter(|(s, _)| {
        s.starts_with(|c: char| c.is_ascii_alphabetic())
            && s.bytes()
                .all(|c| c.is_ascii_alphanumeric() || b"+.-".contains(&c))
    })
}

pub(crate) fn resolve(base: &str, reference: &str) -> String {
    if reference.is_empty() {
        return base.to_owned();
    }
    let (base, _) = fragment(base);
    if reference.starts_with('#') {
        return [base, reference].concat();
    }
    let Some((protocol, tail)) = scheme(base) else {
        return reference.to_owned();
    };
    if scheme(reference).is_some() || !tail.starts_with('/') {
        return reference.to_owned();
    }
    if reference.starts_with("//") {
        return [protocol, ":", reference].concat();
    }
    let (authority, path) = if let Some(after) = tail.strip_prefix("//") {
        let n = 2 + after.find(['/', '?']).unwrap_or(after.len());
        tail.split_at(n)
    } else {
        ("", tail)
    };
    if reference.starts_with('/') {
        return [protocol, ":", authority, reference].concat();
    }
    let path = path.split('?').next().unwrap_or_default();
    let (parent, _) = path.split_at(path.rfind('/').map_or(0, |i| i + 1));
    let end = reference.find(['?', '#']).unwrap_or(reference.len());
    let (relative, suffix) = reference.split_at(end);
    let joined = [
        if parent.is_empty() && !authority.is_empty() {
            "/"
        } else {
            parent
        },
        relative,
    ]
    .concat();
    let mut parts = Vec::new();
    for component in joined.split('/') {
        match component {
            "" | "." => (),
            ".." if parts.last().is_some_and(|p| *p != "..") => {
                parts.pop();
            }
            _ => parts.push(component),
        }
    }
    let trailing = !parts.is_empty() && ["/", "/.", "/.."].iter().any(|e| joined.ends_with(e));
    [
        protocol,
        ":",
        authority,
        if joined.starts_with('/') { "/" } else { "" },
        &parts.join("/"),
        if trailing { "/" } else { "" },
        suffix,
    ]
    .concat()
}

pub(crate) fn token(part: &str) -> Cow<'_, str> {
    let mut part = Cow::Borrowed(part);
    if part.contains('%') {
        let mut bytes = Vec::new();
        let mut data = part.as_bytes();
        while let Some((&c, rest)) = data.split_first() {
            if c == b'%'
                && let Some(hex) = rest.get(..2)
                && let Ok(hex) = std::str::from_utf8(hex)
                && let Ok(byte) = u8::from_str_radix(hex, 16)
            {
                bytes.push(byte);
                data = &rest[2..];
            } else {
                bytes.push(c);
                data = rest;
            }
        }
        part = Cow::Owned(String::from_utf8_lossy(&bytes).into_owned());
    }
    if part.contains('~') {
        part = Cow::Owned(part.replace("~1", "/").replace("~0", "~"));
    }
    part
}

pub(crate) fn push(path: &mut String, token: &str) {
    path.push('/');
    for c in token.chars() {
        match c {
            '~' => path.push_str("~0"),
            '/' => path.push_str("~1"),
            _ => path.push(c),
        }
    }
}
