use std::{collections::BTreeMap, ops::Range};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Kind {
    Paste,
    LegacyImage,
    Image,
}

#[derive(Debug)]
pub struct Token<'a> {
    pub range: Range<usize>,
    pub text: &'a str,
    pub id: u64,
    pub kind: Kind,
}

pub fn tokens(text: &str) -> impl Iterator<Item = Token<'_>> {
    text.match_indices('[').filter_map(move |(start, _)| {
        let tail = &text[start + 1..];
        let (kind, tail) = if let Some(t) = tail.strip_prefix("Pasted #") {
            (Kind::Paste, t)
        } else if let Some(t) = tail.strip_prefix("Image #") {
            (Kind::LegacyImage, t)
        } else {
            (Kind::Image, tail.strip_prefix("IMAGE #")?)
        };
        let n = tail.bytes().take_while(u8::is_ascii_digit).count();
        let id = tail[..n].parse().ok()?;
        let after = &tail[n..];
        let len = if after.starts_with(']') {
            1
        } else {
            after.strip_prefix(": ")?.find(']')? + 3
        };
        let end = text.len() - tail.len() + n + len;
        Some(Token {
            range: start..end,
            text: &text[start..end],
            id,
            kind,
        })
    })
}

pub fn image_reference(n: u64) -> String {
    format!("[IMAGE #{n}]")
}
pub fn image_number(text: &str) -> Option<u64> {
    text.strip_prefix("[IMAGE #")?
        .strip_suffix(']')?
        .parse()
        .ok()
}

pub const INLINE_LIMIT: usize = 80;
pub fn use_placeholder(text: &str) -> bool {
    text.contains('\n') || text.encode_utf16().count() > INLINE_LIMIT
}

pub fn label(id: u64, text: &str) -> String {
    let lines = text.bytes().filter(|&b| b == b'\n').count() + 1;
    let unit = if lines == 1 { "line" } else { "lines" };
    format!(
        "[Pasted #{id}: {lines} {unit}, {}]",
        super::attachments::byte_label(text.encode_utf16().count() as u64, "")
    )
}

pub fn preview(text: &str) -> String {
    let lines: Vec<_> = text.split('\n').collect();
    let clip = |s: &str| {
        let chars: Vec<_> = s.chars().collect();
        if chars.len() <= 200 {
            return s.to_owned();
        }
        format!(
            "{} … {}",
            chars[..130].iter().collect::<String>(),
            chars[chars.len() - 60..].iter().collect::<String>()
        )
    };
    if lines.len() <= 10 {
        return lines.iter().map(|s| clip(s)).collect::<Vec<_>>().join("\n");
    }
    let mut result: Vec<_> = lines[..6].iter().map(|s| clip(s)).collect();
    result.push(format!("⋯ {} more lines ⋯", lines.len() - 9));
    result.extend(lines[lines.len() - 3..].iter().map(|s| clip(s)));
    result.join("\n")
}

fn path_like(s: &str) -> bool {
    let t = s.trim();
    !s.contains('\n')
        && !t.contains(char::is_whitespace)
        && t.rsplit_once('.').is_some_and(|(_, ext)| {
            matches!(
                ext.to_ascii_lowercase().as_str(),
                "png"
                    | "jpg"
                    | "jpeg"
                    | "gif"
                    | "webp"
                    | "bmp"
                    | "mp4"
                    | "m4v"
                    | "mov"
                    | "mp3"
                    | "m4a"
                    | "m4b"
                    | "wav"
                    | "ogg"
                    | "oga"
                    | "opus"
                    | "flac"
                    | "aac"
                    | "aif"
                    | "aiff"
                    | "aifc"
                    | "caf"
                    | "amr"
            )
        })
}

pub fn expand(text: &str, pastes: &BTreeMap<u64, String>) -> String {
    replace(text, |token| {
        if token.kind == Kind::Image || !token.text.contains(": ") {
            return None;
        }
        let body = pastes.get(&token.id)?;
        Some(if token.kind == Kind::LegacyImage || path_like(body) {
            format!("\n{body}\n")
        } else {
            body.clone()
        })
    })
}

/// Build the agent text and the collapsed display text from the same draft.
pub(crate) fn for_submission(text: &str, pastes: &BTreeMap<String, String>) -> (String, String) {
    let body = |token: &Token<'_>| pastes.get(token.text);
    let agent = replace(text, |token| {
        let payload = body(token)?;
        Some(if token.kind == Kind::LegacyImage || path_like(payload) {
            format!("\n{payload}\n")
        } else {
            payload.clone()
        })
    });
    let display = replace(text, |token| {
        let payload = body(token)?;
        (token.kind == Kind::Paste)
            .then(|| format!("\n````vis-paste\n{}\n{payload}\n````\n", token.text))
    });
    (agent, display)
}

pub(super) fn replace(
    text: &str,
    mut substitution: impl FnMut(&Token<'_>) -> Option<String>,
) -> String {
    let mut out = String::new();
    let mut offset = 0;
    for token in tokens(text) {
        if token.range.start >= offset
            && let Some(s) = substitution(&token)
        {
            out.push_str(&text[offset..token.range.start]);
            out.push_str(&s);
            offset = token.range.end;
        }
    }
    out.push_str(&text[offset..]);
    out
}

pub fn expand_file_mentions(text: &str, workspace: &std::path::Path) -> String {
    let Ok(root) = workspace.canonicalize() else {
        return text.to_owned();
    };
    let mut out = String::new();
    let mut offset = 0;
    for (i, _) in text.match_indices('@') {
        if i < offset || (i > 0 && !text[..i].ends_with(char::is_whitespace)) {
            continue;
        }
        let rest = &text[i + 1..];
        let (path, consumed) = if let Some(quoted) = rest.strip_prefix('"') {
            let Some((path, _)) = quoted.split_once('"') else {
                continue;
            };
            if path.is_empty() {
                continue;
            }
            (path, path.len() + 2)
        } else {
            if !rest.starts_with(|c: char| c.is_ascii_alphanumeric()) {
                continue;
            }
            let len = rest
                .bytes()
                .take_while(|b| b.is_ascii_alphanumeric() || b"._/-".contains(b))
                .count();
            (&rest[..len], len)
        };
        if root
            .join(path)
            .canonicalize()
            .is_ok_and(|f| f.is_file() && f.starts_with(&root))
        {
            out.push_str(&text[offset..i]);
            out.push_str(&format!("[Attached File: {path}]\nThe user attached this file. Read it (via the file tools) before answering."));
            offset = i + 1 + consumed;
        }
    }
    out.push_str(&text[offset..]);
    out
}
