//! Keep the stored stdout separate from its bounded display and model text.
use std::{borrow::Cow, fmt::Write};

pub(crate) const TOKENS: usize = 8192;
const PREVIEW_CHARS: usize = 65_536;
const WINDOW_BYTES: usize = 50 * 1024;

pub(crate) fn preview<'a>(raw: &'a str, count: impl Fn(&str) -> Option<u64>) -> Cow<'a, str> {
    let text = raw.trim_end_matches(crate::queue::whitespace);
    if text.len() <= TOKENS || crate::queue::blank(text) {
        return Cow::Borrowed(text);
    }
    let (skeleton, windows) = windows(text);
    let text = skeleton.as_ref();
    let priced = |s: &str| s.len() <= TOKENS || count(s).unwrap_or(s.len() as u64) <= TOKENS as u64;
    let chars = text.encode_utf16().count();
    if chars <= PREVIEW_CHARS && priced(text) {
        return if windows.is_empty() {
            Cow::Borrowed(raw.trim_end_matches(crate::queue::whitespace))
        } else {
            Cow::Owned(restore(text, &windows))
        };
    }
    let make = |kept| excerpt(text, &windows, chars, kept);
    let mut low = 0;
    let mut high = chars.min(PREVIEW_CHARS);
    while low < high {
        let mid = low + (high - low).div_ceil(2);
        if priced(&make(mid)) {
            low = mid;
        } else {
            high = mid - 1;
        }
    }
    let excerpt = make(low);
    Cow::Owned(if windows.is_empty() {
        excerpt
    } else {
        restore(&excerpt, &windows)
    })
}

/// The head and the tail of a text around a notice, with the file windows between them.
fn excerpt(text: &str, windows: &[Window<'_>], chars: usize, kept: usize) -> String {
    let head_chars = kept / 4;
    let (head_end, head_len) = boundary(text.char_indices(), head_chars, 0);
    let (tail_start, tail_len) = boundary(
        text.char_indices()
            .rev()
            .map(|(i, c)| (i + c.len_utf8(), c)),
        kept - head_chars,
        text.len(),
    );
    let mut out = String::new();
    out.push_str(text.get(..head_end).unwrap_or_default());
    let _ = write!(
        out,
        "\n# ⋯ stdout clipped: kept {}/{chars} chars ({TOKENS} estimated-token ceiling).\n# {}\n",
        head_len + tail_len,
        if windows.is_empty() {
            next_part(text, head_end, tail_start)
        } else {
            "To see more, slice or filter the result in the sandbox and print less.".into()
        }
    );
    for window in windows {
        if (head_end..tail_start).contains(&window.offset) {
            out.push(window.mark);
            out.push('\n');
        }
    }
    out.push_str(text.get(tail_start..).unwrap_or_default());
    out
}

/// Where the cut text is, and a slice for the next part. The runtime counts code points.
fn next_part(text: &str, head_end: usize, tail_start: usize) -> String {
    let count = |part: Option<&str>| part.unwrap_or_default().chars().count();
    let from = count(text.get(..head_end));
    let to = from.saturating_add(count(text.get(head_end..tail_start)));
    let kept = from.saturating_add(count(text.get(tail_start..)));
    let next = from.saturating_add(kept).min(to);
    format!(
        "Cut: characters {from} to {to}. Print the next part as a slice, `text[{from}:{next}]`, or filter the lines you need."
    )
}

fn boundary(
    indices: impl Iterator<Item = (usize, char)>,
    limit: usize,
    end: usize,
) -> (usize, usize) {
    let mut count = 0;
    for (offset, ch) in indices {
        let next = count + ch.len_utf16();
        if next > limit {
            return (offset, count);
        }
        count = next;
    }
    (end, count)
}

struct Window<'a> {
    offset: usize,
    mark: char,
    text: &'a str,
}

fn windows(text: &str) -> (Cow<'_, str>, Vec<Window<'_>>) {
    if !text.contains('│') {
        return (Cow::Borrowed(text), Vec::new());
    }
    let mut used = [false; 6400];
    for ch in text.chars() {
        if let Some(slot) = used.get_mut((ch as usize).wrapping_sub(0xe000)) {
            *slot = true;
        }
    }
    let mut marks = used
        .into_iter()
        .enumerate()
        .filter(|(_, used)| !used)
        .filter_map(|(i, _)| char::from_u32(0xe000 + i as u32));
    let mut lines = text.split_inclusive('\n').peekable();
    let mut start = 0;
    let mut copied = 0;
    let mut skeleton = String::new();
    let mut windows = Vec::new();
    let mut budget = WINDOW_BYTES;
    while let Some(header) = lines.next() {
        let mut end = start + header.len();
        let version = header.trim_end_matches('\n').rsplit_once(" @");
        if version.is_some_and(|(path, hash)| {
            !path.is_empty()
                && hash.len() == 8
                && hash
                    .bytes()
                    .all(|c| c.is_ascii_hexdigit() && !c.is_ascii_uppercase())
        }) {
            let mut last = None;
            while let Some(line) = lines.peek() {
                let Some(number) = row_number(line) else {
                    break;
                };
                if last.is_some_and(|n| number != n + 1) {
                    break;
                }
                last = Some(number);
                end += lines.next().map_or(0, str::len);
            }
            if last.is_some() {
                if lines.peek().is_some_and(|line| {
                    line.starts_with("… clipped at ") && line.contains("; continue with cat(")
                }) {
                    end += lines.next().map_or(0, str::len);
                }
                let window = text.get(start..end).unwrap_or_default();
                let window = window.strip_suffix('\n').unwrap_or(window);
                if window.len() <= budget
                    && let Some(mark) = marks.next()
                {
                    skeleton.push_str(text.get(copied..start).unwrap_or_default());
                    windows.push(Window {
                        offset: skeleton.len(),
                        mark,
                        text: window,
                    });
                    skeleton.push(mark);
                    budget -= window.len();
                    copied = start + window.len();
                }
            }
        }
        start = end;
    }
    if windows.is_empty() {
        (Cow::Borrowed(text), windows)
    } else {
        skeleton.push_str(text.get(copied..).unwrap_or_default());
        (Cow::Owned(skeleton), windows)
    }
}

fn row_number(line: &str) -> Option<u32> {
    let (n, rest) = line.split_once('│')?;
    (!n.is_empty()
        && n.len() <= 9
        && n.bytes().all(|c| c.is_ascii_digit())
        && (rest.starts_with(' ') || rest == "\n" || rest.is_empty()))
    .then(|| n.parse().ok())
    .flatten()
}

fn restore(text: &str, windows: &[Window<'_>]) -> String {
    let mut out = String::new();
    for ch in text.chars() {
        if let Some(window) = windows
            .binary_search_by_key(&ch, |w| w.mark)
            .ok()
            .and_then(|index| windows.get(index))
        {
            out.push_str(window.text);
        } else {
            out.push(ch);
        }
    }
    out
}

pub(crate) fn without_tables(text: &str) -> Option<String> {
    const FENCE: &str = "````vis-table";
    if !text.contains(FENCE) {
        return None;
    }
    let mut lines = text.lines();
    let mut out = String::new();
    while let Some(line) = lines.next() {
        if line.trim() == FENCE {
            let summary = lines
                .next()
                .map(str::trim)
                .filter(|s| !s.is_empty())
                .unwrap_or("[Table]");
            out.push_str(summary);
            out.push_str(" — rows are NOT in this context: the grid is rendered in the transcript and the bytes are a stored attachment (list_attachments() lists it, read_attachment(id) opens it).\n");
            for row in lines.by_ref() {
                if row.trim() == "````" {
                    break;
                }
            }
        } else {
            out.push_str(line);
            out.push('\n');
        }
    }
    Some(out)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn keeps_an_entire_file_window_between_the_head_and_tail() {
        let window = format!(
            "/project/file @abcd0123\n1│ {}\n2│ {}",
            "a".repeat(8000),
            "b".repeat(8000)
        );
        let text = format!(
            "head {}\n{window}\n{} tail\n",
            "😀".repeat(12_000),
            "追".repeat(12_000)
        );
        let clipped = preview(&text, |_| None);
        assert!(clipped.starts_with("head ") && clipped.ends_with(" tail"));
        assert!(clipped.contains(&window));
        assert!(clipped.contains("stdout clipped: kept"));
        assert!(clipped.len() <= TOKENS + window.len());
    }

    #[test]
    fn the_notice_names_the_position_of_the_next_part() {
        let text = format!("{}{}", "ż😀".repeat(20_000), "e".repeat(20_000));
        let clipped = preview(&text, |_| None);
        let (head, rest) = clipped.split_once("\n# ⋯ stdout clipped").unwrap();
        let tail = rest.rsplit_once('\n').unwrap().1;
        // The runtime counts code points, so a slice of the text continues where the head ends.
        let from = head.chars().count();
        let to = text.chars().count() - tail.chars().count();
        assert!(from > 0 && to > from);
        let next = (from + head.chars().count() + tail.chars().count()).min(to);
        assert!(
            rest.contains(&format!("characters {from} to {to}")),
            "{rest:.300}"
        );
        assert!(
            rest.contains(&format!("text[{from}:{next}]")),
            "{rest:.300}"
        );
    }

    #[test]
    fn counts_excerpt_and_marker_with_the_token_estimate() {
        let text = "sample".repeat((4 * TOKENS) / "sample".len() + 1);
        let count = |s: &str| Some(s.len().div_ceil(4) as u64);
        let clipped = preview(&text, count);
        assert!(clipped.len() > TOKENS);
        assert_eq!(count(&clipped), Some(TOKENS as u64));
    }

    #[test]
    fn table_rows_stay_out_of_model_text() {
        let text = "start\n````vis-table\nexample.csv\nsecret cell\n````\nend";
        let model = without_tables(text).unwrap();
        assert!(model.contains("example.csv — rows are NOT in this context"));
        assert!(!model.contains("secret cell"));
        assert!(model.starts_with("start\n") && model.ends_with("\nend\n"));
    }
}
