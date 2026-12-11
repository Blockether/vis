//! Sort keys of table columns. The gateway reads each cell once, so clients
//! compare numbers and never parse cells.

use serde_json::{Value, json};

/// Mark the numeric columns of `table` and give each row its `numbers`.
pub(super) fn numbers(table: &mut Value) {
    let width = table
        .get("columns")
        .and_then(Value::as_array)
        .map_or(0, Vec::len);
    let cells: Vec<Vec<Cell>> = table
        .get("rows")
        .and_then(Value::as_array)
        .map_or(&[][..], Vec::as_slice)
        .iter()
        .map(|row| (0..width).map(|at| Cell::read(row, at)).collect())
        .collect();
    let numeric: Vec<bool> = (0..width)
        .map(|at| {
            let mut column = cells.iter().filter_map(|row| row.get(at));
            let mut filled = false;
            column.all(|cell| {
                filled |= !matches!(cell, Cell::Empty);
                !matches!(cell, Cell::Text)
            }) && filled
        })
        .collect();
    let columns = table.get_mut("columns").and_then(Value::as_array_mut);
    let columns = columns
        .into_iter()
        .flatten()
        .filter_map(Value::as_object_mut);
    for (column, is_numeric) in columns.zip(&numeric) {
        column.shift_remove("is_numeric");
        if *is_numeric {
            column.insert("is_numeric".into(), json!(true));
        }
    }
    let any = numeric.contains(&true);
    let Some(rows) = table.get_mut("rows").and_then(Value::as_array_mut) else {
        return;
    };
    for (row, cells) in rows.iter_mut().zip(&cells) {
        let Some(row) = row.as_object_mut() else {
            continue;
        };
        row.shift_remove("numbers");
        if any {
            let values = cells
                .iter()
                .zip(&numeric)
                .map(|(cell, is_numeric)| match cell {
                    Cell::Number(n) if *is_numeric => json!(n),
                    Cell::Number(_) | Cell::Empty | Cell::Text => Value::Null,
                });
            row.insert("numbers".into(), Value::Array(values.collect()));
        }
    }
}

/// Set the keys of a table that an op changed, and the same keys in `op`, so a client
/// that applies `op` gets them. When the numeric columns change, every row changes:
/// the result is then one `set` op with all columns and rows, to send after `op`.
pub(super) fn derive(table: &mut Value, op: &mut Value) -> Option<Value> {
    let flags = |table: &Value| -> Vec<bool> {
        table
            .get("columns")
            .and_then(Value::as_array)
            .map_or(&[][..], Vec::as_slice)
            .iter()
            .map(|column| column.get("is_numeric") == Some(&Value::Bool(true)))
            .collect()
    };
    let before = flags(table);
    numbers(table);
    if flags(table) != before {
        return Some(json!({
            "op": "set",
            "node_id": table.get("id").cloned().unwrap_or_default(),
            "columns": table.get("columns").cloned().unwrap_or_default(),
            "rows": table.get("rows").cloned().unwrap_or_default(),
        }));
    }
    if let Some(columns) = op.get_mut("columns") {
        *columns = table.get("columns").cloned().unwrap_or_default();
    }
    let rows = op.get_mut("rows").and_then(Value::as_array_mut)?;
    let by_id: std::collections::HashMap<&Value, Option<&Value>> = table
        .get("rows")
        .and_then(Value::as_array)
        .map_or(&[][..], Vec::as_slice)
        .iter()
        .map(|row| (row.get("id").unwrap_or(&Value::Null), row.get("numbers")))
        .collect();
    for row in rows.iter_mut().filter_map(Value::as_object_mut) {
        let numbers = row
            .get("id")
            .and_then(|id| by_id.get(id).copied().flatten())
            .cloned();
        row.shift_remove("numbers");
        if let Some(numbers) = numbers {
            row.insert("numbers".into(), numbers);
        }
    }
    None
}

/// One cell, read like JavaScript `Number()` without its empty-string zero.
enum Cell {
    Empty,
    Number(f64),
    Text,
}

impl Cell {
    fn read(row: &Value, at: usize) -> Self {
        let text = row
            .get("cells")
            .and_then(|cells| cells.get(at))
            .and_then(Value::as_str)
            .unwrap_or_default()
            .trim_matches(is_js_space);
        if text.is_empty() {
            Self::Empty
        } else {
            number(text).map_or(Self::Text, Self::Number)
        }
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
