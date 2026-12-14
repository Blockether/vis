//! Text operations shared by the file services.

use serde_json::Value;
use std::fmt::Write;

#[derive(Debug)]
pub struct FileFault {
    pub kind: &'static str,
    pub message: String,
}

impl FileFault {
    fn new(kind: &'static str, message: impl Into<String>) -> Self {
        Self {
            kind,
            message: message.into(),
        }
    }
}

/// Iterate over display lines and their first byte offsets.
pub fn lines(mut text: &str) -> impl Iterator<Item = (usize, &str)> {
    let mut at = 0_usize;
    std::iter::from_fn(move || {
        if text.is_empty() {
            return None;
        }
        let stop = text.find(['\n', '\r']).unwrap_or(text.len());
        let end = if stop == text.len() {
            stop
        } else if text
            .get(stop..)
            .is_some_and(|rest| rest.starts_with("\r\n"))
        {
            stop.checked_add(2)?
        } else {
            stop.checked_add(1)?
        };
        let row = (at, text.get(..stop)?);
        text = text.get(end..)?;
        at = at.saturating_add(end);
        Some(row)
    })
}

fn invalid_span() -> FileFault {
    FileFault::new("ValueError", "edit: invalid text range")
}

struct Span<'a> {
    start: usize,
    end: usize,
    old: &'a str,
    new: &'a str,
    index: usize,
}

pub fn edit_text(
    before: &str,
    changes: &[Value],
    verbose: bool,
) -> Result<(String, String), FileFault> {
    let mut spans = Vec::new();
    for (i, change) in changes.iter().enumerate() {
        let index = i.saturating_add(1);
        let pair = change.as_array().and_then(|row| match row.as_slice() {
            [old, new] => Some((old.as_str()?, new.as_str()?)),
            _ => None,
        });
        let (old, new) = pair.ok_or_else(|| {
            FileFault::new(
                "TypeError",
                format!("edit: change #{index} must be an (old, new) pair of strings"),
            )
        })?;
        let Some(first) = old.chars().next() else {
            return Err(FileFault::new(
                "ValueError",
                format!("edit: old #{index} is empty (no match checked)"),
            ));
        };
        let mut start = 0;
        let mut at = 0;
        let mut count = 0_usize;
        while let Some(found) = before.get(at..).and_then(|rest| rest.find(old)) {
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
                "ValueError",
                format!("edit: old #{index}: expected one match, found {count}"),
            ));
        }
        spans.push(Span {
            start,
            end: start.checked_add(old.len()).ok_or_else(invalid_span)?,
            old,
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
                "ValueError",
                format!(
                    "edit: old #{} overlaps old #{}; one match each",
                    second.index, first.index
                ),
            ));
        }
    }
    let mut after = String::new();
    let mut ranges = Vec::new();
    let mut at = 0;
    for span in spans {
        after.push_str(before.get(at..span.start).ok_or_else(invalid_span)?);
        let start = after.len();
        after.push_str(span.new);
        if span.old != span.new {
            ranges.push((start, after.len()));
        }
        at = span.end;
    }
    after.push_str(before.get(at..).ok_or_else(invalid_span)?);
    let rows: Vec<_> = lines(&after).collect();
    let line_at = |at| {
        if after.len() == at && after.ends_with(['\r', '\n']) {
            rows.len().saturating_add(1)
        } else {
            rows.partition_point(|(start, _)| *start <= at)
        }
    };
    if !verbose {
        let summary = changed_lines(ranges, line_at);
        return Ok((after, summary));
    }
    let mut preview = String::new();
    let mut last = 0_usize;
    let mut shown = 0_usize;
    'ranges: for (start, end) in ranges {
        for n in line_at(start).max(last.saturating_add(1))
            ..=line_at(start.max(end.saturating_sub(1))).min(rows.len())
        {
            if shown == 50 {
                preview.push_str("\n… more changed lines.");
                break 'ranges;
            }
            if shown != 0 {
                preview.push('\n');
            }
            let &(_, row) = rows.get(n.saturating_sub(1)).ok_or_else(invalid_span)?;
            let stop = row.char_indices().nth(400).map_or(row.len(), |(i, _)| i);
            let _ = write!(
                preview,
                "{n}│ {}",
                row.get(..stop).ok_or_else(invalid_span)?
            );
            if stop < row.len() {
                preview.push('…');
            }
            shown = shown.saturating_add(1);
            last = n;
        }
    }
    if preview.is_empty() {
        preview = "No changed lines to show.".into();
    }
    Ok((after, preview))
}

fn changed_lines(ranges: Vec<(usize, usize)>, line_at: impl Fn(usize) -> usize) -> String {
    let mut preview = String::new();
    let mut spans: Vec<(usize, usize)> = Vec::new();
    for (start, end) in ranges {
        let first = line_at(start).max(1);
        let finish = line_at(start.max(end.saturating_sub(1))).max(first);
        if let Some((_, last)) = spans.last_mut()
            && first <= last.saturating_add(1)
        {
            *last = finish.max(*last);
        } else {
            spans.push((first, finish));
        }
    }
    for (first, last) in spans {
        if !preview.is_empty() {
            preview.push_str(", ");
        }
        preview.push_str(&first.to_string());
        if last > first {
            preview.push('-');
            preview.push_str(&last.to_string());
        }
    }
    if preview.is_empty() {
        "No changes.".into()
    } else {
        format!("Lines {preview}")
    }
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
    fn edit_counts_overlaps_and_clips_at_a_character_boundary() {
        let error = edit_text("ééé", &[json!(["éé", "x"])], false).unwrap_err();
        assert!(error.message.ends_with("expected one match, found 2"));
        let wide = "é".repeat(401);
        let (after, preview) = edit_text("lead\r\nx\n", &[json!(["x", wide])], true).unwrap();
        assert_eq!(after, format!("lead\r\n{wide}\n"));
        assert_eq!(preview, format!("2│ {}…", "é".repeat(400)));
    }
}
