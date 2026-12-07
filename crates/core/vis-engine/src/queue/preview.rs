use super::Previews;

const MEDIA: &[&str] = &[
    "png", "jpg", "jpeg", "gif", "webp", "bmp", "heic", "heif", "hif", "avif", "svg", "mp4", "m4v",
    "mov", "mp3", "m4a", "m4b", "wav", "ogg", "oga", "opus", "flac", "aac", "aif", "aiff", "aifc",
    "caf", "amr",
];

/// Build the text preview for a turn without resolving any attachments.
pub fn request_previews(request: &str) -> Previews {
    let mut display = String::new();
    let mut rest = request.trim_ascii_start();
    while !rest.is_empty() {
        let end = rest
            .find(|c: char| c.is_ascii_whitespace())
            .unwrap_or(rest.len());
        // The quote is ASCII, so the text after it starts at byte 1.
        let quoted = rest
            .chars()
            .next()
            .filter(|&c| c == '\'' || c == '"')
            .and_then(|quote| rest.get(1..)?.split_once(quote))
            .filter(|(inner, _)| media(inner));
        if !display.is_empty() {
            display.push(' ');
        }
        if let Some((inner, after)) = quoted {
            chip(&mut display, inner);
            rest = after;
            if !rest.is_empty() && !rest.starts_with(|c: char| c.is_ascii_whitespace()) {
                let punct = rest
                    .find(|c: char| c.is_ascii_whitespace())
                    .unwrap_or(rest.len());
                let (head, tail) = rest.split_at_checked(punct).unwrap_or((rest, ""));
                display.push_str(head);
                rest = tail;
            }
        } else {
            let (token, after) = rest.split_at_checked(end).unwrap_or((rest, ""));
            let bare = token
                .trim_end_matches(['.', ',', ';', ':', '!', '?', ')', ']', '}', '>', '\'', '"']);
            if media(bare) {
                chip(
                    &mut display,
                    bare.trim_start_matches(['(', '[', '{', '<', '\'', '"']),
                );
                display.push_str(token.get(bare.len()..).unwrap_or_default());
            } else {
                display.push_str(token);
            }
            rest = after;
        }
        rest = rest.trim_ascii_start();
    }
    Previews {
        request: (!display.is_empty()).then_some(display),
        attachments: Vec::new(),
    }
}

fn chip(display: &mut String, path: &str) {
    let name = path.rsplit(['/', '\\']).next().unwrap_or(path);
    if path.starts_with("file://") && name.contains('%') {
        let mut bytes = Vec::new();
        let mut rest = name.as_bytes();
        while let Some((&first, tail)) = rest.split_first() {
            if first == b'%'
                && let [hi, lo, suffix @ ..] = tail
                && let (Some(a), Some(b)) =
                    (char::from(*hi).to_digit(16), char::from(*lo).to_digit(16))
            {
                bytes.push((a * 16 + b) as u8);
                rest = suffix;
                continue;
            }
            bytes.push(first);
            rest = tail;
        }
        display.push_str(&String::from_utf8_lossy(&bytes));
    } else {
        display.push_str(name);
    }
}

fn media(path: &str) -> bool {
    path.rsplit_once('.')
        .is_some_and(|(_, ext)| MEDIA.iter().any(|e| ext.eq_ignore_ascii_case(e)))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn keeps_prose_and_shortens_media_paths() {
        for (text, want) in [
            ("  First\r\n\t second  ", "First second"),
            ("Inspect (/tmp/Image.PNG).", "Inspect Image.PNG)."),
            (
                "Check \"/tmp/My Shot.png\", then reports/summary.txt.",
                "Check My Shot.png, then reports/summary.txt.",
            ),
            ("Open file:///tmp/My%20Shot.png.", "Open My Shot.png."),
        ] {
            assert_eq!(request_previews(text).request.as_deref(), Some(want));
        }
        assert_eq!(request_previews("\n \t").request, None);
    }
}
