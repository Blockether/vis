use super::Previews;
use serde_json::{Map, Value, json};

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

/// The byte-free chips of the inline uploads of one turn, built at
/// submit time: file name, media type, size and size label. The chips do not
/// decode the bytes. It takes the size from the base64 length. A repeated file
/// name is one chip, unless each row names a different image reference.
///
/// `from_text` holds the chips of the media paths in the request text, which
/// a host with files finds. They follow the uploads.
pub fn attachment_previews(rows: &[Map<String, Value>], from_text: Vec<Value>) -> Vec<Value> {
    let mut previews: Vec<Value> = Vec::new();
    for preview in rows.iter().filter_map(inline_preview).chain(from_text) {
        let reference = preview.get("reference");
        let repeated = previews.iter().any(|kept| {
            kept.get("filename") == preview.get("filename")
                && (reference.is_none() || kept.get("reference") == reference)
        });
        if !repeated {
            previews.push(preview);
        }
    }
    previews
}

fn inline_preview(row: &Map<String, Value>) -> Option<Value> {
    let filename = row
        .get("filename")
        .and_then(Value::as_str)
        .filter(|name| !super::blank(name))?;
    let media = row
        .get("media_type")
        .and_then(Value::as_str)
        .filter(|media| !super::blank(media))
        .unwrap_or("image");
    // Each base64 digit contributes six bits. Padding contributes none.
    let digits = row
        .get("base64")
        .and_then(Value::as_str)
        .map_or(0, |data| data.trim_end_matches('=').len());
    let size = u64::try_from(digits).unwrap_or(u64::MAX).saturating_mul(3) >> 2;
    let mut preview = Map::new();
    preview.insert("filename".into(), json!(filename));
    preview.insert("media_type".into(), json!(media));
    preview.insert("size".into(), json!(size));
    preview.insert("size_label".into(), json!(format_bytes(size)));
    if let Some(reference) = row
        .get("reference")
        .and_then(Value::as_str)
        .filter(|r| image_reference(r))
    {
        preview.insert("reference".into(), json!(reference));
    }
    Some(Value::Object(preview))
}

/// A composer image token: `[IMAGE #n]`, with `n` from 1.
fn image_reference(text: &str) -> bool {
    text.strip_prefix("[IMAGE #")
        .and_then(|rest| rest.strip_suffix(']'))
        .is_some_and(|n| {
            n.bytes().next().is_some_and(|b| (b'1'..=b'9').contains(&b))
                && n.bytes().all(|b| b.is_ascii_digit())
        })
}

/// A byte count with no separator: `441B`, `1.2KB`, `150KB`, `1.5MB`.
/// Steps of 1024. One decimal under ten units. A half rounds up.
pub fn format_bytes(n: u64) -> String {
    const KB: u128 = 1 << 10;
    const MB: u128 = 1 << 20;
    const GB: u128 = 1 << 30;
    let n = u128::from(n);
    let (step, unit) = match n {
        x if x >= GB => (GB, "GB"),
        x if x >= MB => (MB, "MB"),
        x if x >= KB => (KB, "KB"),
        _ => return format!("{n}B"),
    };
    let half = step >> 1;
    let div = |x: u128| x.checked_div(step).unwrap_or_default();
    if n < step.saturating_mul(10) {
        let tenths = div(n.saturating_mul(10).saturating_add(half));
        let whole = tenths.checked_div(10).unwrap_or_default();
        let tenth = tenths.checked_rem(10).unwrap_or_default();
        format!("{whole}.{tenth}{unit}")
    } else {
        format!("{}{unit}", div(n.saturating_add(half)))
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

    #[test]
    fn byte_labels_round_half_up_like_vis() {
        for (n, want) in [
            (441, "441B"),
            (1024, "1.0KB"),
            (1229, "1.2KB"),
            (1280, "1.3KB"),
            (10239, "10.0KB"),
            (150 * 1024, "150KB"),
            (3 * 1024 * 1024 / 2, "1.5MB"),
            (5 * 1024 * 1024 * 1024 / 2, "2.5GB"),
        ] {
            assert_eq!(format_bytes(n), want);
        }
    }

    #[test]
    fn inline_sizes_count_bytes_with_or_without_padding() {
        for (data, size) in [
            ("", 0),
            ("YQ==", 1),
            ("YQ", 1),
            ("YWI=", 2),
            ("YWI", 2),
            ("YWJj", 3),
        ] {
            let row = json!({"filename":"shot.png","base64":data});
            let preview = inline_preview(row.as_object().unwrap()).unwrap();
            assert_eq!(preview["size"], size, "{data}");
            assert_eq!(preview["size_label"], format!("{size}B"));
        }
    }

    #[test]
    fn inline_uploads_become_byte_free_chips() {
        let row = |value: Value| value.as_object().cloned().unwrap();
        let rows = [
            row(
                json!({"filename":"shot.png","media_type":"image/png","base64":"iVBORw0KGgo=","reference":"[IMAGE #1]"}),
            ),
            row(
                json!({"filename":"shot.png","media_type":"image/png","base64":"AAAA","reference":"[IMAGE #2]"}),
            ),
            row(json!({"filename":"shot.png","base64":"AAAA"})),
            row(
                json!({"filename":"notes.txt","media_type":" ","base64":"AAAAAAA","reference":"[IMAGE #0]"}),
            ),
            row(json!({"filename":" ","media_type":"image/png","base64":"AAAA"})),
        ];
        assert_eq!(
            attachment_previews(
                &rows,
                vec![
                    json!({"filename":"notes.txt","path":"/tmp/notes.txt"}),
                    json!({"filename":"shot.png","path":"/tmp/shot.png"}),
                    json!({"filename":"cat.png","path":"/tmp/cat.png"}),
                ]
            ),
            vec![
                json!({"filename":"shot.png","media_type":"image/png","size":8,"size_label":"8B","reference":"[IMAGE #1]"}),
                json!({"filename":"shot.png","media_type":"image/png","size":3,"size_label":"3B","reference":"[IMAGE #2]"}),
                json!({"filename":"notes.txt","media_type":"image","size":5,"size_label":"5B"}),
                json!({"filename":"cat.png","path":"/tmp/cat.png"}),
            ]
        );
    }
}
