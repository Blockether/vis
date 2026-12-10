//! Terminal column measures for the Vis cell model.

use std::{
    borrow::Cow,
    sync::atomic::{AtomicU8, Ordering},
};
use unicode_segmentation::UnicodeSegmentation;
mod codepoint;

pub const TAB_WIDTH: usize = 4;

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
#[repr(u8)]
pub enum WidthMode {
    #[default]
    Unicode,
    Wcwidth,
    Wide,
}

static MODE: AtomicU8 = AtomicU8::new(0);

/// The TUI sets this once after it probes the terminal, before it draws a frame.
pub fn set_width_mode(mode: WidthMode) {
    MODE.store(mode as u8, Ordering::Relaxed);
}

fn width_mode() -> WidthMode {
    match MODE.load(Ordering::Relaxed) {
        1 => WidthMode::Wcwidth,
        2 => WidthMode::Wide,
        _ => WidthMode::Unicode,
    }
}

/// A painted grapheme takes one or two terminal cells.
pub fn cell_width(symbol: &str) -> usize {
    if symbol.is_ascii() {
        symbol.len().clamp(1, 2)
    } else {
        cluster_width(symbol, width_mode()).clamp(1, 2)
    }
}

pub fn is_inline_sentinel(ch: char) -> bool {
    matches!(ch, '\u{e110}'..='\u{e11b}')
}

/// Iterate through cell strings and column widths. Each non-directive cell is one or two columns.
pub fn graphemes(text: &str) -> impl Iterator<Item = (&str, usize)> {
    measured(text).map(|(_, text, cols)| (text, cols.min(2)))
}

fn cells(text: &str) -> impl DoubleEndedIterator<Item = (usize, &str, usize)> {
    let separate_crlf = text.is_ascii();
    let mode = width_mode();
    text.grapheme_indices(true).flat_map(move |(offset, g)| {
        if g == "\r\n" && separate_crlf {
            [(offset, "\r", 1), (offset + 1, "\n", 1)]
                .into_iter()
                .take(2)
        } else {
            [(offset, cluster_width(g, mode)), (0, 0)]
                .map(|(i, w)| (i, g, w))
                .into_iter()
                .take(1)
        }
    })
}

type MeasuredCell<'a> = (usize, &'a str, usize);

enum Measured<'a> {
    Ascii { text: &'a str, offset: usize },
    Unicode(unicode_segmentation::GraphemeIndices<'a>, WidthMode),
    Sanitized(std::vec::IntoIter<MeasuredCell<'a>>),
}

impl<'a> Iterator for Measured<'a> {
    type Item = MeasuredCell<'a>;

    fn next(&mut self) -> Option<Self::Item> {
        match self {
            Self::Ascii { text, offset } => {
                // The paint measure counts ASCII controls as single cells, including CRLF.
                let text = text.get(*offset..*offset + 1)?;
                let index = *offset;
                *offset += 1;
                Some((index, text, 1))
            }
            Self::Unicode(iter, mode) => {
                let (index, g) = iter.next()?;
                Some((index, g, cluster_width(g, *mode)))
            }
            Self::Sanitized(iter) => iter.next(),
        }
    }
}

fn cluster_width(g: &str, mode: WidthMode) -> usize {
    if g.len() == 1 {
        return 1;
    }
    let mut chars = g.chars();
    let first = chars.next().expect("Nonempty cluster");
    let second = chars.next();
    if is_inline_sentinel(first) && second.is_none() {
        return 0;
    }
    if first.is_control() {
        return 1;
    }
    let mut cols = codepoint::width(first);
    if mode == WidthMode::Wcwidth {
        // Take the initial character's width, then add the East Asian
        // widths of the rest. Variation selectors and combining marks add zero.
        cols += second
            .into_iter()
            .chain(chars)
            .map(codepoint::width)
            .sum::<usize>();
        return cols.max(1);
    }
    let mut mark = false;
    let regional = matches!(first, '\u{1f1e6}'..='\u{1f1ff}');
    for ch in second.into_iter().chain(chars) {
        if ch == '\u{fe0f}' && cols == 1 {
            return 2;
        }
        let w = codepoint::width(ch);
        if regional && matches!(ch, '\u{1f1e6}'..='\u{1f1ff}') {
            return 2;
        }
        if cols == 0 {
            cols = w;
        } else if (mode == WidthMode::Wide && !codepoint::zero_in_grapheme(ch))
            || matches!(ch, '\u{0e33}' | '\u{0eb3}')
        {
            return 2;
        } else if mark && matches!(ch, '\u{0915}'..='\u{0939}' | '\u{0958}'..='\u{095f}') {
            if ch != '\u{0930}' {
                return 2;
            }
            mark = false;
        } else if w == 0 {
            mark = true;
        }
    }
    cols.clamp(1, 2)
}

/// `TerminalTextUtils.displayColumns`, not its older UTF-16 `getColumnWidth`.
#[must_use]
pub fn width(text: &str) -> usize {
    if text.is_ascii() {
        text.len()
    } else {
        measured(text).map(|(_, _, cols)| cols).sum()
    }
}

fn measured(text: &str) -> Measured<'_> {
    if text.is_ascii() {
        return Measured::Ascii { text, offset: 0 };
    }
    let mode = width_mode();
    if !text.bytes().any(|b| b < 0x20) {
        return Measured::Unicode(text.grapheme_indices(true), mode);
    }
    // Replacing a C0 byte with a slash can join a following combining mark.
    let safe: String = text
        .chars()
        .map(|c| if c < '\u{20}' { '/' } else { c })
        .collect();
    Measured::Sanitized(
        safe.grapheme_indices(true)
            .map(|(i, g)| (i, &text[i..i + g.len()], cluster_width(g, mode)))
            .collect::<Vec<_>>()
            .into_iter(),
    )
}

/// Byte offset of the longest fitting prefix. A wide cell is not split.
#[must_use]
pub fn text_index(text: &str, columns: usize) -> usize {
    if columns == 0 {
        0
    } else if text.is_ascii() {
        text.len().min(columns)
    } else {
        fit(measured(text), columns, text.len()).0
    }
}

fn fit<'a>(
    cells: impl Iterator<Item = (usize, &'a str, usize)>,
    columns: usize,
    len: usize,
) -> (usize, usize) {
    let mut used = 0;
    for (offset, _, w) in cells {
        if w > columns - used {
            return (offset, used);
        }
        used += w;
    }
    (len, used)
}

/// Borrow the fitting prefix without adding a space for a straddling wide cell.
#[must_use]
pub fn truncate(text: &str, columns: usize) -> &str {
    &text[..text_index(text, columns)]
}

fn append_cell(out: &mut String, cell: &str) {
    if cell.starts_with(|c: char| c != '\t' && c.is_control()) {
        out.push(' ');
    } else {
        out.push_str(cell);
    }
}

/// Clip a painted line and leave a space in place of a straddling wide cell.
#[must_use]
pub fn truncate_columns(text: &str, columns: usize) -> Cow<'_, str> {
    if columns == 0 {
        return Cow::Borrowed("");
    }
    // A grapheme occupies at most as many columns as its UTF-8 bytes.
    if text.len() <= columns {
        return Cow::Borrowed(text);
    }
    if text.bytes().all(|b| (0x20..=0x7e).contains(&b)) {
        return Cow::Borrowed(&text[..columns]);
    }
    let (end, used) = fit(cells(text), columns, text.len());
    if end == text.len() {
        return Cow::Borrowed(text);
    }
    let mut out = String::with_capacity(end + 1);
    for (_, cell, _) in cells(text).take_while(|(offset, _, _)| *offset < end) {
        append_cell(&mut out, cell);
    }
    if used < columns {
        out.push(' ');
    }
    Cow::Owned(out)
}

#[must_use]
pub fn ellipsize(text: &str, columns: usize) -> Cow<'_, str> {
    ellipsize_with(text, columns, "…")
}

#[must_use]
pub fn ellipsize_with<'a>(text: &'a str, columns: usize, marker: &'a str) -> Cow<'a, str> {
    if columns == 0 {
        Cow::Borrowed("")
    } else if width(text) <= columns {
        Cow::Borrowed(text)
    } else if columns <= width(marker) {
        truncate_columns(marker, columns)
    } else {
        let mut out = truncate_columns(text, columns - width(marker)).into_owned();
        out.push_str(marker);
        Cow::Owned(out)
    }
}

#[must_use]
pub fn truncate_middle(text: &str, columns: usize) -> Cow<'_, str> {
    if columns == 0 {
        return Cow::Borrowed("");
    }
    if plain_width(text) <= columns {
        return Cow::Borrowed(text);
    }
    if columns <= 2 {
        return truncate_columns(text, columns);
    }
    let tail_budget = (columns - 1) / 2;
    let mut out = truncate_columns(text, columns - 1 - tail_budget).into_owned();
    out.push('…');
    let mut remaining = tail_budget;
    let from = cells(text)
        .rev()
        .take_while(|&(_, _, w)| {
            let w = w.max(1);
            if w > remaining {
                false
            } else {
                remaining -= w;
                true
            }
        })
        .last()
        .map_or(text.len(), |(offset, _, _)| offset);
    for (_, cell, _) in cells(&text[from..]) {
        append_cell(&mut out, cell);
    }
    Cow::Owned(out)
}

fn plain_width(text: &str) -> usize {
    if text.chars().all(|c| c < '\u{0300}') {
        text.chars().count()
    } else {
        cells(text).map(|(_, _, w)| w.max(1)).sum()
    }
}

/// Expand tabs at the UTF-16 tab stops used before wrapping tool output.
#[must_use]
pub fn expand_tabs(text: &str) -> Cow<'_, str> {
    if !text.contains('\t') {
        return Cow::Borrowed(text);
    }
    let mut out = String::with_capacity(text.len());
    let mut pos = 0;
    for ch in text.chars() {
        if ch == '\t' {
            let n = TAB_WIDTH - pos % TAB_WIDTH;
            out.extend(std::iter::repeat_n(' ', n));
            pos += n;
        } else {
            out.push(ch);
            pos += ch.len_utf16();
        }
    }
    Cow::Owned(out)
}

fn hard_split(line: &str, columns: usize) -> Vec<Cow<'_, str>> {
    if line.bytes().all(|b| (0x20..=0x7e).contains(&b)) {
        return (0..line.len())
            .step_by(columns)
            .map(|i| Cow::Borrowed(&line[i..line.len().min(i + columns)]))
            .collect();
    }
    let mut out = Vec::new();
    let mut row = String::new();
    let mut used = 0;
    for (_, cell, w) in cells(line) {
        let w = w.max(1);
        if used > 0 && used + w > columns {
            out.push(Cow::Owned(std::mem::take(&mut row)));
            used = 0;
        }
        append_cell(&mut row, cell);
        used += w;
    }
    out.push(Cow::Owned(row));
    out
}

/// Fold a plain line without reflowing spaces. A line with ESC stays whole.
#[must_use]
pub fn fold_columns(text: &str, columns: usize) -> Vec<Cow<'_, str>> {
    if text.contains('\u{1b}') {
        return vec![Cow::Borrowed(text)];
    }
    text.split('\n')
        .flat_map(|line| {
            if columns == 0 || plain_width(line) <= columns {
                vec![Cow::Borrowed(line)]
            } else {
                hard_split(line, columns)
            }
        })
        .collect()
}

/// Reflow whitespace and fold overwide words. Preserve explicit line breaks.
#[must_use]
pub fn word_wrap(text: &str, columns: usize) -> Vec<String> {
    if columns == 0 {
        return vec![String::new()];
    }
    let mut out = Vec::new();
    for paragraph in text.split('\n') {
        let mut row = String::new();
        let mut used = 0;
        for word in paragraph
            .trim_matches(|c| c <= '\u{20}')
            .split([' ', '\t', '\r', '\n', '\u{b}', '\u{c}'])
            .filter(|w| !w.is_empty())
        {
            let w = plain_width(word);
            if w > columns {
                if used > 0 {
                    out.push(std::mem::take(&mut row));
                }
                let mut pieces = hard_split(word, columns);
                row = pieces.pop().expect("At least one part").into_owned();
                used = plain_width(&row);
                out.extend(pieces.into_iter().map(Cow::into_owned));
            } else {
                if used > 0 && used + 1 + w > columns {
                    out.push(std::mem::take(&mut row));
                    used = 0;
                }
                if used > 0 {
                    row.push(' ');
                    used += 1;
                }
                row.push_str(word);
                used += w;
            }
        }
        out.push(row);
    }
    out
}

#[must_use]
pub fn pad_left(text: &str, columns: usize) -> String {
    if width(text) > columns {
        return truncate_columns(text, columns).into_owned();
    }
    format!("{}{text}", " ".repeat(columns.saturating_sub(width(text))))
}

#[must_use]
pub fn pad_right(text: &str, columns: usize) -> String {
    if width(text) > columns {
        return truncate_columns(text, columns).into_owned();
    }
    format!("{text}{}", " ".repeat(columns.saturating_sub(width(text))))
}

#[must_use]
pub fn center(text: &str, columns: usize) -> String {
    let used = width(text);
    if used > columns {
        return truncate_columns(text, columns).into_owned();
    }
    let free = columns - used;
    format!(
        "{}{text}{}",
        " ".repeat(free / 2),
        " ".repeat(free - free / 2)
    )
}

/// Stretch whitespace between words. A single word is padded on the right.
#[must_use]
pub fn justify_line(text: &str, columns: usize) -> String {
    const SPACE: [char; 6] = [' ', '\t', '\r', '\n', '\u{b}', '\u{c}'];
    let words: Vec<_> = text
        .trim_matches(|c| c <= '\u{20}')
        .split(SPACE)
        .filter(|s| !s.is_empty())
        .collect();
    if words.len() < 2 {
        return pad_right(words.first().copied().unwrap_or(""), columns);
    }
    let gaps = words.len() - 1;
    let space = columns.saturating_sub(words.iter().map(|w| width(w)).sum::<usize>());
    if space < gaps {
        return pad_right(&words.join(" "), columns);
    }
    let mut out = String::new();
    for (i, word) in words.iter().enumerate() {
        if i > 0 {
            out.extend(std::iter::repeat_n(
                ' ',
                space / gaps + usize::from(i - 1 < space % gaps),
            ));
        }
        out.push_str(word);
    }
    out
}
