//! A selection uses document rows so it does not move with the viewport.

use vis_tui_text::{graphemes, is_inline_sentinel};

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, PartialOrd, Ord)]
pub struct Point {
    pub row: usize,
    pub col: usize,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Selection {
    pub anchor: Point,
    pub focus: Point,
}

impl Selection {
    pub fn ordered(self) -> (Point, Point) {
        (self.anchor.min(self.focus), self.anchor.max(self.focus))
    }

    pub fn range(self, row: usize, columns: usize) -> Option<std::ops::Range<usize>> {
        let (lo, hi) = self.ordered();
        if columns == 0 || !(lo.row..=hi.row).contains(&row) {
            return None;
        }
        let from = if row == lo.row {
            lo.col.min(columns - 1)
        } else {
            0
        };
        let to = if row == hi.row {
            hi.col.min(columns - 1) + 1
        } else {
            columns
        };
        (from < to).then_some(from..to)
    }
}

pub(super) fn take_columns(s: &str, from: usize, to: usize) -> String {
    let mut at = 0;
    graphemes(s)
        .take_while(|(_, _)| from < to)
        .filter_map(|(g, w)| {
            let start = at;
            at += w;
            (w > 0 && start >= from && start < to).then_some(g)
        })
        .collect()
}

/// Strip terminal escapes and translate rendered table borders to copyable text.
pub fn clean_copied_text(text: &str) -> String {
    fn clean(line: &str) -> String {
        let mut out = String::new();
        let mut chars = line.chars().peekable();
        while let Some(c) = chars.next() {
            match c {
                '\x1b' | '\u{241b}' => match chars.peek().copied() {
                    Some('[') => {
                        chars.next();
                        while chars.peek().is_some_and(|c| (' '..='?').contains(c)) {
                            chars.next();
                        }
                        if chars.peek().is_some_and(|c| ('@'..='~').contains(c)) {
                            chars.next();
                        }
                    }
                    Some(']') => {
                        chars.next();
                        while let Some(c) = chars.next() {
                            if c == '\x07' {
                                break;
                            }
                            if matches!(c, '\x1b' | '\u{241b}') && chars.next_if_eq(&'\\').is_some()
                            {
                                break;
                            }
                        }
                    }
                    _ => (),
                },
                '[' => {
                    let mut look = chars.clone();
                    while look
                        .peek()
                        .is_some_and(|c| c.is_ascii_digit() || matches!(c, ';' | ':'))
                    {
                        look.next();
                    }
                    if look.next_if_eq(&'m').is_some() {
                        chars = look;
                    } else {
                        out.push(c);
                    }
                }
                '─' | '━' | '═' | '╌' | '╍' | '┄' | '┅' | '┈' | '┉' => {
                    out.push('-')
                }
                '│' | '┃' | '║' | '╎' | '╏' | '┆' | '┇' | '┊' | '┋' => {
                    out.push('|')
                }
                '\u{2500}'..='\u{257f}' => out.push('+'),
                c if (c.is_control() && c != '\t')
                    || is_inline_sentinel(c)
                    || matches!(c, '\u{e000}'..='\u{e10f}') => {}
                _ => out.push(c),
            }
        }
        let out = out.trim_end_matches([' ', '\t']);
        if out.contains('-') && out.chars().all(|c| matches!(c, '-' | '+' | ' ')) {
            String::new()
        } else {
            out.to_owned()
        }
    }
    text.replace("\r\n", "\n")
        .replace('\r', "\n")
        .split('\n')
        .map(clean)
        .collect::<Vec<_>>()
        .join("\n")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn reverse_drag_normalizes_to_inclusive_cell_ranges() {
        let s = Selection {
            anchor: Point { row: 4, col: 3 },
            focus: Point { row: 1, col: 5 },
        };
        assert_eq!(s.range(1, 8), Some(5..8));
        assert_eq!(s.range(2, 8), Some(0..8));
        assert_eq!(s.range(4, 8), Some(0..4));
        assert_eq!(s.range(5, 8), None);
        assert_eq!(take_columns("é中🙂", 0, 3), "é中");
    }

    #[test]
    fn copied_rows_strip_escapes_and_preserve_table_cells() {
        assert_eq!(
            clean_copied_text(
                "┌──┬──┐\r\n│ a│ b│  \r\n␛[1mHi[m \x1b]8;;url\x1b\\there\x1b]8;;\x07 "
            ),
            "\n| a| b|\nHi there"
        );
    }
}
