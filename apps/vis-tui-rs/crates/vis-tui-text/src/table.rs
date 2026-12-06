//! Fixed-width cells and box rules shared by tables and dialogs.

use crate::{ellipsize, pad_left, pad_right, width};

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Align {
    #[default]
    Left,
    Center,
    Right,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Border {
    Top,
    Middle,
    Bottom,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Column {
    pub fixed: Option<usize>,
    pub flex: usize,
    pub align: Align,
}

impl Default for Column {
    fn default() -> Self {
        Self {
            fixed: None,
            flex: 1,
            align: Align::Left,
        }
    }
}

/// Return content widths inside a row with one outer space and ` │ ` dividers.
pub fn column_widths(columns: &[Column], table_width: usize) -> Vec<usize> {
    let n = columns.len();
    let available = table_width.saturating_sub((3 * n).saturating_sub(1)).max(n);
    let mut remaining = available.saturating_sub(columns.iter().filter_map(|c| c.fixed).sum());
    let mut weight = columns
        .iter()
        .filter(|c| c.fixed.is_none())
        .map(|c| c.flex)
        .sum::<usize>();
    let mut flex_count = columns.iter().filter(|c| c.fixed.is_none()).count();
    let distribute = weight > 0;
    columns
        .iter()
        .map(|col| {
            if let Some(w) = col.fixed {
                return w.max(1);
            }
            if !distribute {
                return 1;
            }
            flex_count -= 1;
            let w = if flex_count == 0 {
                remaining
            } else if weight > 0 {
                (remaining as f64 * (col.flex as f64 / weight as f64)).floor() as usize
            } else {
                0
            }
            .max(1);
            remaining = remaining.saturating_sub(w);
            weight -= col.flex;
            w
        })
        .collect()
}

pub fn fit_cell(text: &str, cols: usize, align: Align) -> String {
    let text = ellipsize(text, cols);
    match align {
        Align::Left => pad_right(&text, cols),
        Align::Right => pad_left(&text, cols),
        Align::Center => {
            let left = cols.saturating_sub(width(&text)) / 2;
            pad_right(&format!("{}{text}", " ".repeat(left)), cols)
        }
    }
}

pub fn boxed_row(widths: &[usize], cells: &[&str], aligns: &[Align]) -> String {
    let row = row(widths, cells, aligns, " │ ");
    format!("│{row}│")
}

pub fn row(widths: &[usize], cells: &[&str], aligns: &[Align], separator: &str) -> String {
    let body = widths
        .iter()
        .zip(cells)
        .enumerate()
        .map(|(i, (&w, text))| fit_cell(text, w, aligns.get(i).copied().unwrap_or_default()))
        .collect::<Vec<_>>()
        .join(separator);
    format!(" {body} ")
}

pub fn border(widths: &[usize], kind: Border, boxed: bool) -> String {
    let (left, joint, right) = match kind {
        Border::Top => ('┌', '┬', '┐'),
        Border::Middle => ('├', '┼', '┤'),
        Border::Bottom => ('└', '┴', '┘'),
    };
    let mut out = String::new();
    if boxed {
        out.push(left);
    }
    for (i, w) in widths.iter().enumerate() {
        if i != 0 {
            out.push(joint);
        }
        out.extend(std::iter::repeat_n('─', w + 2));
    }
    if boxed {
        out.push(right);
    }
    out
}
