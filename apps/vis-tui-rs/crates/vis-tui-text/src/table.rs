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

pub const CSV_MAX_COL_WIDTH: usize = 32;

fn csv_natural_widths<T: AsRef<str>>(rows: &[Vec<T>]) -> Vec<usize> {
    let n = rows.iter().map(Vec::len).max().unwrap_or(0);
    (0..n)
        .map(|i| {
            rows.iter()
                .filter_map(|row| row.get(i))
                .map(|cell| width(cell.as_ref()))
                .max()
                .unwrap_or(0)
                .clamp(1, CSV_MAX_COL_WIDTH)
        })
        .collect()
}

pub fn csv_natural_width<T: AsRef<str>>(rows: &[Vec<T>]) -> usize {
    let widths = csv_natural_widths(rows);
    if widths.is_empty() {
        0
    } else {
        widths.iter().sum::<usize>() + 3 * widths.len() + 1
    }
}

pub fn csv_widths<T: AsRef<str>>(rows: &[Vec<T>], table_width: usize) -> Vec<usize> {
    let widths = csv_natural_widths(rows);
    let n = widths.len();
    let inner = table_width.saturating_sub(2).max(n);
    if n == 0 || widths.iter().sum::<usize>() + 3 * n - 1 <= inner {
        return widths;
    }
    let specs: Vec<_> = widths
        .iter()
        .map(|&flex| Column {
            flex,
            ..Column::default()
        })
        .collect();
    column_widths(&specs, inner)
}

pub fn csv_stretch_widths(widths: &[usize], table_width: usize) -> Vec<usize> {
    if widths.is_empty() {
        return vec![];
    }
    let n = widths.len();
    let extra = table_width.saturating_sub(widths.iter().sum::<usize>() + 3 * n + 1);
    widths
        .iter()
        .enumerate()
        .map(|(i, w)| w + extra / n + usize::from(i < extra % n))
        .collect()
}

fn java_space(c: char) -> bool {
    matches!(c, ' ' | '\t' | '\n' | '\r' | '\x0b' | '\x0c')
}

pub fn csv_number(cell: &str) -> Option<f64> {
    let text: String = cell
        .chars()
        .filter(|&c| !java_space(c) && !matches!(c, ',' | '_' | '%' | '$' | '€' | '£'))
        .collect();
    let body = text.strip_prefix(['+', '-']).unwrap_or(&text);
    if body.eq_ignore_ascii_case("inf")
        || (body.eq_ignore_ascii_case("nan") && body != "NaN")
        || (body.eq_ignore_ascii_case("infinity") && body != "Infinity")
    {
        return None;
    }
    text.trim_end_matches(['f', 'F', 'd', 'D']).parse().ok()
}

pub fn numeric_column<T: AsRef<str>>(rows: &[Vec<T>], index: usize) -> bool {
    let mut values = rows
        .iter()
        .filter_map(|row| row.get(index))
        .map(AsRef::as_ref)
        .filter(|s| !s.trim().is_empty())
        .peekable();
    values.peek().is_some() && values.all(|s| csv_number(s).is_some())
}

pub fn csv_aligns<T: AsRef<str>>(rows: &[Vec<T>]) -> Vec<Align> {
    let n = rows.iter().map(Vec::len).max().unwrap_or(0);
    let data = rows.get(1..).unwrap_or_default();
    (0..n)
        .map(|i| {
            if numeric_column(data, i) {
                Align::Right
            } else {
                Align::Left
            }
        })
        .collect()
}

pub fn page_count(total: usize, page_size: usize) -> usize {
    total.div_ceil(page_size.max(1)).max(1)
}
pub fn page_index(index: usize, page_size: usize) -> usize {
    index / page_size.max(1)
}
pub fn page_start(index: usize, page_size: usize) -> usize {
    page_index(index, page_size) * page_size.max(1)
}

/// The descending reference reverses the ascending order, including blanks and ties.
pub fn sort_csv_rows<T: AsRef<str> + Clone>(
    rows: &[Vec<T>],
    index: usize,
    descending: bool,
) -> Vec<Vec<T>> {
    let mut out = rows.to_vec();
    let cell = |row: &[T]| {
        row.get(index)
            .map(AsRef::as_ref)
            .unwrap_or("")
            .trim()
            .to_owned()
    };
    if numeric_column(rows, index) {
        out.sort_by(|a, b| {
            let a = csv_number(&cell(a)).unwrap_or(f64::MAX);
            let b = csv_number(&cell(b)).unwrap_or(f64::MAX);
            a.partial_cmp(&b).unwrap_or(std::cmp::Ordering::Equal)
        });
    } else {
        out.sort_by_cached_key(|row| {
            let cell = cell(row);
            (cell.is_empty(), cell.to_lowercase())
        });
    }
    if descending {
        out.reverse();
    }
    out
}

#[derive(Default)]
pub struct CsvOptions<'a> {
    pub widths: Option<&'a [usize]>,
    pub aligns: Option<&'a [Align]>,
    pub header: Option<&'a [&'a str]>,
}

pub fn csv_grid_lines<T: AsRef<str>>(
    rows: &[Vec<T>],
    table_width: usize,
    options: CsvOptions<'_>,
) -> Vec<String> {
    let Some((head, body)) = rows.split_first() else {
        return vec![];
    };
    let widths = options
        .widths
        .map_or_else(|| csv_widths(rows, table_width), <[usize]>::to_vec);
    let aligns = options
        .aligns
        .map_or_else(|| csv_aligns(rows), <[Align]>::to_vec);
    let head: Vec<_> = options.header.map_or_else(
        || head.iter().map(AsRef::as_ref).collect(),
        <[&str]>::to_vec,
    );
    let mut out = vec![
        border(&widths, Border::Top, true),
        boxed_row(&widths, &head, &aligns),
        border(&widths, Border::Middle, true),
    ];
    out.extend(body.iter().map(|row| {
        boxed_row(
            &widths,
            &row.iter().map(AsRef::as_ref).collect::<Vec<_>>(),
            &aligns,
        )
    }));
    out.push(border(&widths, Border::Bottom, true));
    out
}

/// Parse a CSV sheet. Normalize CRLF, and fill ragged rows with empty cells.
pub fn parse_csv(text: &str) -> Vec<Vec<String>> {
    let mut rows = Vec::new();
    let mut row = Vec::new();
    let mut field = String::new();
    let mut quoted = false;
    let text = text.replace("\r\n", "\n");
    let mut chars = text.chars().peekable();
    while let Some(ch) = chars.next() {
        match (quoted, ch) {
            (true, '"') if chars.peek() == Some(&'"') => {
                chars.next();
                field.push('"');
            }
            (_, '"') => quoted = !quoted,
            (false, ',') => row.push(std::mem::take(&mut field)),
            (false, '\n') => {
                row.push(std::mem::take(&mut field));
                rows.push(std::mem::take(&mut row));
            }
            _ => field.push(ch),
        }
    }
    if !field.is_empty() || !row.is_empty() {
        row.push(field);
        rows.push(row);
    }
    let width = rows.iter().map(Vec::len).max().unwrap_or(0);
    for row in &mut rows {
        row.resize_with(width, String::new);
    }
    rows
}
