//! A small text result; longer execution output belongs in its log.
use std::borrow::Cow;

pub const MAX_INLINE_BYTES: usize = 64 * 1024;

/// Keep the head and tail, including an omission marker, within the UTF-8 byte limit.
pub fn inline(text: &str) -> (Cow<'_, str>, usize) {
    const MARKER: &str = "\n… stdout clipped …\n";
    if text.len() <= MAX_INLINE_BYTES {
        return (Cow::Borrowed(text), 0);
    }
    let room = MAX_INLINE_BYTES.saturating_sub(MARKER.len());
    let head = text.floor_char_boundary(room / 4);
    let tail = text.ceil_char_boundary(text.len().saturating_sub(room.saturating_sub(room / 4)));
    let omitted = text
        .get(head..tail)
        .unwrap_or_default()
        .encode_utf16()
        .count();
    (
        Cow::Owned(format!(
            "{}{MARKER}{}",
            text.get(..head).unwrap_or_default(),
            text.get(tail..).unwrap_or_default()
        )),
        omitted,
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn bounds_utf8_including_marker_and_keeps_both_ends() {
        let raw = format!("head {} tail", "🪵".repeat(MAX_INLINE_BYTES));
        let (text, omitted) = inline(&raw);
        assert!(text.len() <= MAX_INLINE_BYTES && omitted > 0);
        assert!(text.starts_with("head ") && text.ends_with(" tail"));
        let exact = "x".repeat(MAX_INLINE_BYTES);
        assert_eq!(inline(&exact), (Cow::Borrowed(exact.as_str()), 0));
    }
}
