//! A long, uniform band needs text and a style, not one retained paint row per line.

use std::ops::Range;

use vis_tui_text::Style;

use super::{Row, SearchRows};

#[derive(Clone, Copy, PartialEq, Eq)]
struct Paint {
    cols: usize,
    fill: Style,
    col: usize,
    style: Style,
}

impl Paint {
    fn of(row: &Row) -> Option<Self> {
        let (0, cols, fill) = row.fill? else {
            return None;
        };
        let [(col, run)] = row.runs.as_slice() else {
            return None;
        };
        // Search text must contain the entire run, including any leading spaces.
        if !run.text.is_ascii()
            || run.text.trim_end() != run.text
            || run.text.is_empty()
            || !row.hits.is_empty()
            || row.selection != (0, 0)
            || row.image.is_some()
            || row.component.is_some()
            || row.spinner.is_some()
            || row.source_width.is_some()
            || row.activity_ink_carry.is_some()
        {
            return None;
        }
        Some(Self {
            cols,
            fill,
            col: *col,
            style: run.style,
        })
    }

    fn row(self, text: &str) -> Row {
        let mut row = Row::band(self.cols, self.fill);
        row.push(self.col, &text[self.col..], self.style);
        row
    }
}

pub(super) struct Band {
    range: Range<usize>,
    paint: Paint,
}

impl Band {
    pub fn collect(rows: &[Row]) -> Vec<Self> {
        let mut bands = Vec::new();
        let mut at = 0;
        while at < rows.len() && bands.len() < 16 {
            let start = at;
            at += 1;
            if let Some(paint) = Paint::of(&rows[start]) {
                while rows.get(at).and_then(Paint::of) == Some(paint) {
                    at += 1;
                }
                if at - start >= 256 {
                    bands.push(Self {
                        range: start..at,
                        paint,
                    });
                }
            }
        }
        bands
    }

    pub fn paint(
        &self,
        range: Range<usize>,
        margin: usize,
        search: &SearchRows,
    ) -> Option<(usize, Vec<Row>)> {
        if range.start < self.range.start || range.end > self.range.end {
            return None;
        }
        let start = range.start.saturating_sub(margin).max(self.range.start);
        let end = range.end.saturating_add(margin).min(self.range.end);
        let rows = (start..end)
            .map(|row| self.paint.row(search.row(row).expect("packed band row")))
            .collect();
        Some((start, rows))
    }
}
