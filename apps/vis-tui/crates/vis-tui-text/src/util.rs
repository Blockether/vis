//! String helpers that do not depend on the terminal.

/// Clip a UTF-16 string length without splitting a surrogate pair.
pub fn truncate_utf16(text: &str, units: usize) -> &str {
    if text.is_ascii() {
        return &text[..text.len().min(units)];
    }
    let mut remaining = units;
    for (i, ch) in text.char_indices() {
        if let Some(next) = remaining.checked_sub(ch.len_utf16()) {
            remaining = next;
        } else {
            return &text[..i];
        }
    }
    text
}

/// A backtick fence one character longer than any run in the body.
pub fn fence_delimiter(body: &str) -> String {
    let mut longest = 2;
    let mut run = 0;
    for b in body.bytes() {
        run = if b == b'`' { run + 1 } else { 0 };
        longest = longest.max(run);
    }
    "`".repeat(longest + 1)
}

pub fn fenced(body: &str, language: &str) -> String {
    let fence = fence_delimiter(body);
    format!("{fence}{language}\n{body}\n{fence}")
}
