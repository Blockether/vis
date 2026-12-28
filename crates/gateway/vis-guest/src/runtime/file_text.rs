//! Text operations shared by the file services.

use serde_json::Value;
use vis_contract::runtime::FileErrorKind;

#[derive(Debug)]
pub struct FileFault {
    pub kind: FileErrorKind,
    pub message: String,
}

impl FileFault {
    fn new(kind: FileErrorKind, message: impl Into<String>) -> Self {
        Self {
            kind,
            message: message.into(),
        }
    }
}

/// Keep the original line endings for unified diffs, including standalone CR.
fn lines_inclusive(mut text: &str) -> impl Iterator<Item = &str> {
    // A single delimiter lets str search by byte on the common LF-only path.
    let mixed = text.contains('\r');
    std::iter::from_fn(move || {
        if text.is_empty() {
            return None;
        }
        let stop = if mixed {
            memchr::memchr2(b'\n', b'\r', text.as_bytes())
        } else {
            text.find('\n')
        };
        let end = match stop {
            Some(i) if mixed && text.get(i..)?.starts_with("\r\n") => i.checked_add(2)?,
            Some(i) => i.checked_add(1)?,
            None => text.len(),
        };
        let (row, rest) = text.split_at_checked(end)?;
        text = rest;
        Some(row)
    })
}

/// Count display lines without splitting an LF-only tail into slices.
pub fn line_count(text: &str) -> usize {
    if text.contains('\r') {
        return lines_inclusive(text).count();
    }
    memchr::memchr_iter(b'\n', text.as_bytes()).count()
        + usize::from(!text.is_empty() && !text.ends_with('\n'))
}

/// Keep the line endings for both sides of an edit.
pub fn diff_lines(text: &str) -> Vec<&str> {
    lines_inclusive(text).collect()
}

/// Iterate over display lines and their first byte offsets.
pub fn lines(text: &str) -> impl Iterator<Item = (usize, &str)> {
    let mut at = 0;
    lines_inclusive(text).map(move |line| {
        let start = at;
        at += line.len();
        let row = line.strip_suffix('\n').unwrap_or(line);
        (start, row.strip_suffix('\r').unwrap_or(row))
    })
}

fn invalid_span() -> FileFault {
    FileFault::new(FileErrorKind::ValueError, "edit: invalid text range")
}

struct Span<'a> {
    start: usize,
    end: usize,
    new: &'a str,
    index: usize,
}

#[derive(Debug)]
pub struct EditedText {
    pub text: String,
    /// Everything before this byte is identical in both strings.
    pub first_change: usize,
}

pub fn edit_text(before: &str, changes: &[Value]) -> Result<EditedText, FileFault> {
    let mut spans = Vec::new();
    for (i, change) in changes.iter().enumerate() {
        let index = i.saturating_add(1);
        let pair = change.as_array().and_then(|row| match row.as_slice() {
            [old, new] => Some((old.as_str()?, new.as_str()?)),
            _ => None,
        });
        let (old, new) = pair.ok_or_else(|| {
            FileFault::new(
                FileErrorKind::TypeError,
                format!("edit: change #{index} must be an (old, new) pair of strings"),
            )
        })?;
        let Some(first) = old.chars().next() else {
            return Err(FileFault::new(
                FileErrorKind::ValueError,
                format!("edit: old #{index} is empty (no match checked)"),
            ));
        };
        let mut start = 0;
        let mut at = 0;
        let mut count = 0_usize;
        // A nonempty UTF-8 needle can only match at a character boundary.
        let finder = memchr::memmem::Finder::new(old);
        while let Some(found) = before
            .as_bytes()
            .get(at..)
            .and_then(|rest| finder.find(rest))
        {
            let found = at.checked_add(found).ok_or_else(invalid_span)?;
            if count == 0 {
                start = found;
            }
            count = count.saturating_add(1);
            // `old` is not empty, so the search always moves forward.
            at = found
                .checked_add(first.len_utf8())
                .ok_or_else(invalid_span)?;
        }
        if count != 1 {
            return Err(FileFault::new(
                FileErrorKind::ValueError,
                format!("edit: old #{index}: expected one match, found {count}"),
            ));
        }
        spans.push(Span {
            start,
            end: start.checked_add(old.len()).ok_or_else(invalid_span)?,
            new,
            index,
        });
    }
    spans.sort_by_key(|s| (s.start, s.end));
    for pair in spans.windows(2) {
        if let [first, second] = pair
            && second.start < first.end
        {
            return Err(FileFault::new(
                FileErrorKind::ValueError,
                format!(
                    "edit: old #{} overlaps old #{}; one match each",
                    second.index, first.index
                ),
            ));
        }
    }
    let first_change = spans.first().map_or(0, |span| span.start);
    let mut after = String::with_capacity(before.len());
    let mut at = 0;
    for span in spans {
        after.push_str(before.get(at..span.start).ok_or_else(invalid_span)?);
        after.push_str(span.new);
        at = span.end;
    }
    after.push_str(before.get(at..).ok_or_else(invalid_span)?);
    Ok(EditedText {
        text: after,
        first_change,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn lines_keep_utf8_offsets_and_mixed_endings() {
        assert_eq!(
            lines("é\r\n\rβ\n終\r").collect::<Vec<_>>(),
            [(0, "é"), (4, ""), (5, "β"), (8, "終")]
        );
    }

    #[test]
    fn diff_lines_keep_endings_without_a_phantom_last_row() {
        assert_eq!(lines_inclusive("").next(), None);
        assert_eq!(
            lines_inclusive("a\n\nb").collect::<Vec<_>>(),
            ["a\n", "\n", "b"]
        );
        assert_eq!(
            lines_inclusive("é\r\n\rβ\n終\r").collect::<Vec<_>>(),
            ["é\r\n", "\r", "β\n", "終\r"]
        );
    }

    #[test]
    fn line_count_matches_display_rows() {
        for tail in [
            "",
            "\n",
            "\r",
            "\r\n",
            "a",
            "é\n\n終",
            "\r\n\r\n\r",
            "a\rb\nc",
        ] {
            for n in [0, 1, 15, 16, 31, 32, 63, 64, 4096] {
                let text = format!("{}{tail}", "β\n".repeat(n));
                assert_eq!(line_count(&text), lines(&text).count());
            }
        }
    }

    #[test]
    fn edit_counts_overlaps() {
        let error = edit_text("ééé", &[json!(["éé", "x"])]).unwrap_err();
        assert!(error.message.ends_with("expected one match, found 2"));
        let error = edit_text("aaaa", &[json!(["aa", ""])]).unwrap_err();
        assert!(error.message.ends_with("expected one match, found 3"));
        let edited = edit_text("é🙃a終", &[json!(["終", "!"]), json!(["🙃", "x"])]).unwrap();
        assert_eq!(edited.first_change, "é".len());
        assert_eq!(edited.text, "éxa!");
    }
}
