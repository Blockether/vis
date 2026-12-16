use std::ops::Range;

use vis_tui_width::{graphemes, width};

/// The cursor and selection use byte offsets on UTF-8 boundaries. The viewport
/// is a projection; soft wraps never enter the stored prompt.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Editor {
    text: String,
    caret: usize,
    anchor: Option<usize>,
    pub(super) all_selected: bool,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Edit {
    Start,
    End,
    Left,
    Right,
    PreviousLine,
    NextLine,
    WordLeft,
    WordRight,
    Backspace,
    ForwardDelete,
    WordDelete,
    ForwardWordDelete,
    KillEnd,
    KillStart,
    Transpose,
}

impl Editor {
    pub fn from_text(text: impl Into<String>) -> Self {
        let text = text.into();
        Self {
            caret: text.len(),
            text,
            ..Self::default()
        }
    }

    pub fn text(&self) -> &str {
        &self.text
    }
    pub fn caret(&self) -> usize {
        self.caret
    }
    pub fn is_empty(&self) -> bool {
        self.text.is_empty()
    }

    pub(super) fn select_all(&mut self) {
        self.anchor = Some(self.text.len());
        self.caret = 0;
        // Unlike a text range, Ctrl+A includes files even when the editor is empty.
        self.all_selected = true;
    }

    pub fn set_caret(&mut self, offset: usize, extend: bool) {
        self.all_selected = false;
        if extend {
            self.anchor.get_or_insert(self.caret);
        } else {
            self.anchor = None;
        }
        self.caret = offset.min(self.text.len());
        while !self.text.is_char_boundary(self.caret) {
            self.caret -= 1;
        }
    }

    pub fn selection(&self) -> Option<Range<usize>> {
        self.anchor
            .filter(|&o| o != self.caret)
            .map(|o| o.min(self.caret)..o.max(self.caret))
    }

    pub fn selected_text(&self) -> Option<&str> {
        self.selection().map(|range| &self.text[range])
    }

    pub fn insert(&mut self, text: &str) {
        let range = self.selection().unwrap_or(self.caret..self.caret);
        self.replace(range, text);
    }

    pub(super) fn replace(&mut self, range: Range<usize>, text: &str) {
        let start = range.start;
        self.text.replace_range(range, text);
        self.set_caret(start + text.len(), false);
    }

    pub(super) fn remove_token(&mut self, token: &str) {
        let mut caret = self.caret;
        let offsets: Vec<_> = self.text.match_indices(token).map(|(idx, _)| idx).collect();
        for start in offsets.into_iter().rev() {
            let end = start + token.len();
            caret -= caret.saturating_sub(start).min(token.len());
            self.text.replace_range(start..end, "");
        }
        self.set_caret(caret, false);
    }

    fn start(&self) -> usize {
        self.text[..self.caret].rfind('\n').map_or(0, |i| i + 1)
    }
    fn end(&self) -> usize {
        self.text[self.caret..]
            .find('\n')
            .map_or(self.text.len(), |i| self.caret + i)
    }

    fn adjacent(&self, next: bool) -> usize {
        let here = self.start();
        let target = if next {
            let end = self.end();
            if end == self.text.len() {
                return self.caret;
            }
            &self.text[end + 1..]
        } else {
            if here == 0 {
                return self.caret;
            }
            let end = here - 1;
            let start = self.text[..end].rfind('\n').map_or(0, |i| i + 1);
            &self.text[start..end]
        };
        let target = target.split('\n').next().unwrap_or("");
        let start = if next {
            self.end() + 1
        } else {
            here - 1 - target.len()
        };
        let units = self.text[here..self.caret].encode_utf16().count();
        let mut remaining = units;
        for (offset, ch) in target.char_indices() {
            if remaining < ch.len_utf16() {
                return start + offset;
            }
            remaining -= ch.len_utf16();
        }
        start + target.len()
    }

    /// Return deleted text for callers that need it. The editor
    /// does not keep a kill ring or implement editor undo.
    pub fn edit(&mut self, edit: Edit, extend: bool) -> Option<String> {
        use Edit::*;
        let at = self.caret;
        let start = self.start();
        let end = self.end();
        let motion = match edit {
            Start => Some(start),
            End => Some(end),
            Left => Some(previous(&self.text, at)),
            Right => Some(next(&self.text, at)),
            PreviousLine => Some(self.adjacent(false)),
            NextLine => Some(self.adjacent(true)),
            WordLeft => Some(word_left(&self.text, at)),
            WordRight => Some(word_right(&self.text, at)),
            _ => None,
        };
        if let Some(target) = motion {
            self.set_caret(target, extend);
            return None;
        }
        if edit == Transpose {
            let range = self.range(edit);
            if !range.is_empty() {
                let mid = next(&self.text, range.start);
                let swap = format!(
                    "{}{}",
                    &self.text[mid..range.end],
                    &self.text[range.start..mid]
                );
                self.replace(range, &swap);
            }
            return None;
        }
        let range = self.range(edit);
        if range.is_empty() {
            return None;
        }
        let deleted = self.text[range.clone()].to_owned();
        self.replace(range, "");
        Some(deleted)
    }

    /// The range an edit changes, so the composer can keep a pill whole.
    pub fn range(&self, edit: Edit) -> Range<usize> {
        use Edit::*;
        let at = self.caret;
        let start = self.start();
        let end = self.end();
        if edit == Transpose {
            let mid = if at == end {
                previous(&self.text, at)
            } else {
                at
            };
            return if mid > start && mid < end {
                previous(&self.text, mid)..next(&self.text, mid)
            } else {
                at..at
            };
        }
        self.selection().unwrap_or_else(|| match edit {
            Backspace => previous(&self.text, at)..at,
            ForwardDelete => at..next(&self.text, at),
            WordDelete if at > start => word_left(&self.text[start..at], at - start) + start..at,
            WordDelete => previous(&self.text, at)..at,
            ForwardWordDelete if at < end => at..word_right(&self.text[..end], at),
            ForwardWordDelete => at..next(&self.text, at),
            KillEnd if at == end => at..next(&self.text, at),
            KillEnd => at..end,
            KillStart => start..at,
            _ => at..at,
        })
    }

    pub fn layout(&self, cols: usize) -> Layout<'_> {
        let cols = cols.max(1);
        let mut rows = Vec::new();
        let mut start = 0;
        for line in self.text.split('\n') {
            let mut segment = start;
            let mut used = 0;
            let mut offset = start;
            for (g, n) in graphemes(line) {
                if used > 0 && used + n > cols {
                    rows.push(Row {
                        start: segment,
                        text: &self.text[segment..offset],
                    });
                    segment = offset;
                    used = 0;
                }
                used += n;
                offset += g.len();
            }
            let end = start + line.len();
            rows.push(Row {
                start: segment,
                text: &self.text[segment..end],
            });
            start = end + 1;
        }
        let row = rows
            .partition_point(|r| r.start <= self.caret)
            .saturating_sub(1);
        let col = width(&self.text[rows[row].start..self.caret]).min(cols);
        Layout { rows, row, col }
    }
}

#[derive(Debug)]
pub struct Layout<'a> {
    pub rows: Vec<Row<'a>>,
    pub row: usize,
    pub col: usize,
}

#[derive(Debug)]
pub struct Row<'a> {
    pub start: usize,
    pub text: &'a str,
}

fn previous(text: &str, at: usize) -> usize {
    text[..at]
        .char_indices()
        .next_back()
        .map_or(at, |(idx, _)| idx)
}

fn next(text: &str, at: usize) -> usize {
    text[at..]
        .chars()
        .next()
        .map_or(at, |ch| at + ch.len_utf8())
}

fn whitespace(c: char) -> bool {
    c.is_whitespace() && !matches!(c, '\u{00a0}' | '\u{2007}' | '\u{202f}')
}

fn word_left(text: &str, at: usize) -> usize {
    let mut at = at;
    while at > 0 && text[..at].ends_with('\n') {
        at -= 1;
    }
    let start = text[..at].rfind('\n').map_or(0, |i| i + 1);
    // A pill is a word even when it touches the next one.
    let word = text[start..at].trim_end_matches(whitespace);
    let mut bound = 0;
    if let Some(pill) = super::paste::tokens(word).last() {
        if pill.range.end == word.len() {
            return start + pill.range.start;
        }
        bound = pill.range.end;
    }
    start
        + bound
        + word[bound..]
            .rfind(whitespace)
            .map_or(0, |i| next(&word[bound..], i))
}

fn word_right(text: &str, at: usize) -> usize {
    let mut at = at;
    while text[at..].starts_with('\n') {
        at += 1;
    }
    let line = text[at..].split('\n').next().unwrap_or_default();
    let word = line.trim_start_matches(whitespace);
    let start = at + line.len() - word.len();
    let mut end = word.len();
    if let Some(pill) = super::paste::tokens(word).next() {
        if pill.range.start == 0 {
            return start + pill.range.end;
        }
        end = pill.range.start;
    }
    start + word[..end].find(whitespace).unwrap_or(end)
}
