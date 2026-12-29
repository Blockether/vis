//! Sort keys of table columns. The gateway reads each cell once, so clients
//! compare numbers and never parse cells.

use std::{collections::HashMap, iter};
use vis_contract::{
    open::Number,
    view::{ComponentTable, Row},
};

/// What the cells of a column are.
#[derive(Clone, Copy, Default)]
struct Column {
    has_number: bool,
    has_text: bool,
}

impl Column {
    const fn is_numeric(self) -> bool {
        self.has_number && !self.has_text
    }

    /// Read a cell like JavaScript `Number()`, but an empty one is no number.
    fn read(&mut self, cell: &str) -> Option<Number> {
        let text = cell.trim_matches(is_js_space);
        if text.is_empty() {
            return None;
        }
        let value = number(text);
        self.has_number |= value.is_some();
        self.has_text |= value.is_none();
        value.map(Number::Real)
    }
}

/// Mark the numeric columns of `table` and give each row its `numbers`. True when other columns
/// than before are numeric.
pub(super) fn numbers(table: &mut ComponentTable) -> bool {
    let width = table.columns.len();
    let mut columns = vec![Column::default(); width];
    let mut read = Vec::with_capacity(width.saturating_mul(table.rows.len()));
    for row in &table.rows {
        let cells = row.cells.iter().map(String::as_str).chain(iter::repeat(""));
        let cells = columns.iter_mut().zip(cells);
        read.extend(cells.map(|(column, cell)| column.read(cell)));
    }
    let mut is_changed = false;
    for (column, read) in table.columns.iter_mut().zip(&columns) {
        let is_numeric = read.is_numeric().then_some(true);
        is_changed |= column.is_numeric != is_numeric;
        column.is_numeric = is_numeric;
    }
    let has_numbers = columns.iter().any(|column| column.is_numeric());
    for (row, read) in table.rows.iter_mut().zip(read.chunks(width.max(1))) {
        if !has_numbers {
            row.numbers = None;
            continue;
        }
        let numbers = row.numbers.get_or_insert_default();
        let read = read.iter().zip(&columns);
        numbers.clear();
        numbers.extend(read.map(|(number, column)| number.filter(|_| column.is_numeric())));
    }
    is_changed
}

/// Give the rows of an operation the numbers that `table` has for them.
pub(super) fn copy_numbers(table: &ComponentTable, rows: &mut [Row]) {
    // New rows are most often the last ones of the table, in the same order.
    let first = table.rows.len().saturating_sub(rows.len());
    let last = table.rows.get(first..).unwrap_or_default();
    let is_last = last.len() == rows.len() && last.iter().zip(&*rows).all(|(a, b)| a.id == b.id);
    if is_last {
        for (row, held) in rows.iter_mut().zip(last) {
            row.numbers.clone_from(&held.numbers);
        }
        return;
    }
    let held: HashMap<&str, &Row> = table
        .rows
        .iter()
        .map(|row| (row.id.as_str(), row))
        .collect();
    for row in rows {
        let held = held.get(row.id.as_str());
        row.numbers = held.and_then(|held| held.numbers.clone());
    }
}

/// JavaScript white space and line ends: Unicode `White_Space` without U+0085, plus U+FEFF.
fn is_js_space(c: char) -> bool {
    (c.is_whitespace() && c != '\u{85}') || c == '\u{feff}'
}

/// A finite number: decimal, or an unsigned 0x, 0o or 0b integer.
pub(super) fn number(text: &str) -> Option<f64> {
    let radix = match text.get(..2) {
        Some("0x" | "0X") => 16,
        Some("0o" | "0O") => 8,
        Some("0b" | "0B") => 2,
        _ => return decimal(text),
    };
    integer(text.get(2..)?, radix)
}

fn decimal(text: &str) -> Option<f64> {
    // Rust also reads `inf` and `nan`; JavaScript does not, and neither is finite.
    let digits = text.trim_start_matches(['+', '-']);
    if digits.starts_with(|c: char| c.is_ascii_alphabetic()) {
        return None;
    }
    text.parse::<f64>().ok().filter(|n| n.is_finite())
}

/// Round the whole integer once, with ties to even, like JavaScript.
fn integer(digits: &str, radix: u32) -> Option<f64> {
    if digits.is_empty() {
        return None;
    }
    let width = radix.trailing_zeros();
    // The first 64 significant bits, and whether a later bit is set.
    let (mut top, mut kept, mut extra, mut sticky) = (0_u128, 0_u32, 0_i32, false);
    let digits: Option<Vec<u32>> = digits.chars().map(|c| c.to_digit(radix)).collect();
    let bits = digits?
        .into_iter()
        .flat_map(|digit| (0..width).rev().map(move |at| digit >> at & 1));
    for bit in bits {
        if kept < 64 {
            top = top << 1 | u128::from(bit);
            kept = kept.saturating_add(u32::from(top != 0));
        } else {
            sticky |= bit == 1;
            extra = extra.saturating_add(1);
        }
    }
    #[expect(
        clippy::cast_precision_loss,
        clippy::as_conversions,
        reason = "the single rounding to f64 is the JavaScript Number() result"
    )]
    let value = (top << 1 | u128::from(sticky)) as f64;
    Some(value * 2_f64.powi(extra.saturating_sub(1))).filter(|n| n.is_finite())
}

#[cfg(test)]
#[path = "table_tests.rs"]
mod tests;
