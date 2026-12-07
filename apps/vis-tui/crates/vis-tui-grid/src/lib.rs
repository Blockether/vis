//! Golden terminal grids and cell-level checks.

mod png;
mod width;

pub use png::write_capture_png;

use std::collections::{BTreeMap, HashMap};
use std::fmt::{self, Write as _};
use std::path::{Path, PathBuf};
use std::str::FromStr;

use ratatui::buffer::{Buffer, Cell as BufferCell, CellWidth};
use ratatui::style::{Color as TerminalColor, Modifier};
use serde::{Deserialize, Serialize};

pub const FORMAT: &str = "vis-tui-grid/1";

/// The color stored in a cell, before terminal defaults and reverse video are resolved.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Hash, Serialize, Deserialize)]
#[serde(try_from = "String", into = "String")]
pub enum Color {
    #[default]
    Default,
    Ansi(u8),
    Rgb(u8, u8, u8),
}

impl From<TerminalColor> for Color {
    fn from(color: TerminalColor) -> Self {
        use TerminalColor as T;
        match color {
            T::Reset => Self::Default,
            T::Rgb(r, g, b) => Self::Rgb(r, g, b),
            T::Indexed(n) => Self::Ansi(n),
            T::Black => Self::Ansi(0),
            T::Red => Self::Ansi(1),
            T::Green => Self::Ansi(2),
            T::Yellow => Self::Ansi(3),
            T::Blue => Self::Ansi(4),
            T::Magenta => Self::Ansi(5),
            T::Cyan => Self::Ansi(6),
            T::Gray => Self::Ansi(7),
            T::DarkGray => Self::Ansi(8),
            T::LightRed => Self::Ansi(9),
            T::LightGreen => Self::Ansi(10),
            T::LightYellow => Self::Ansi(11),
            T::LightBlue => Self::Ansi(12),
            T::LightMagenta => Self::Ansi(13),
            T::LightCyan => Self::Ansi(14),
            T::White => Self::Ansi(15),
        }
    }
}

impl fmt::Display for Color {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Default => out.write_str("default"),
            Self::Ansi(index) => write!(out, "ansi:{index}"),
            Self::Rgb(r, g, b) => write!(out, "#{r:02x}{g:02x}{b:02x}"),
        }
    }
}

impl From<Color> for String {
    fn from(c: Color) -> Self {
        c.to_string()
    }
}

impl FromStr for Color {
    type Err = &'static str;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        if s == "default" {
            return Ok(Self::Default);
        }
        if let Some(n) = s.strip_prefix("ansi:")
            && let Ok(n) = n.parse::<u8>()
            && s == format!("ansi:{n}")
        {
            return Ok(Self::Ansi(n));
        }
        if let Some(hex) = s.strip_prefix('#')
            && hex.len() == 6
            && hex.bytes().all(|b| matches!(b, b'0'..=b'9' | b'a'..=b'f'))
        {
            // Every pair is two base-16 digits, so it fits in a u8.
            let byte = |i| u8::from_str_radix(&hex[i..i + 2], 16).expect("two hex digits");
            return Ok(Self::Rgb(byte(0), byte(2), byte(4)));
        }
        Err("expected #rrggbb, default, or ansi:0 through ansi:255")
    }
}

impl TryFrom<String> for Color {
    type Error = &'static str;

    fn try_from(s: String) -> Result<Self, Self::Error> {
        s.parse()
    }
}

fn is_false(value: &bool) -> bool {
    !value
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct Style {
    pub fg: Color,
    pub bg: Color,
    #[serde(default, skip_serializing_if = "is_false")]
    pub bold: bool,
    #[serde(default, skip_serializing_if = "is_false")]
    pub italic: bool,
    #[serde(default, skip_serializing_if = "is_false")]
    pub underline: bool,
    #[serde(default, skip_serializing_if = "is_false")]
    pub reverse: bool,
    #[serde(default, skip_serializing_if = "is_false")]
    pub dim: bool,
    #[serde(default, skip_serializing_if = "is_false")]
    pub strike: bool,
    #[serde(default, skip_serializing_if = "is_false")]
    pub blink: bool,
}

impl From<&BufferCell> for Style {
    fn from(cell: &BufferCell) -> Self {
        let has = |modifier| cell.modifier.contains(modifier);
        Self {
            fg: cell.fg.into(),
            bg: cell.bg.into(),
            bold: has(Modifier::BOLD),
            italic: has(Modifier::ITALIC),
            underline: has(Modifier::UNDERLINED),
            reverse: has(Modifier::REVERSED),
            dim: has(Modifier::DIM),
            strike: has(Modifier::CROSSED_OUT),
            blink: cell
                .modifier
                .intersects(Modifier::SLOW_BLINK | Modifier::RAPID_BLINK),
        }
    }
}

#[derive(Clone, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
pub struct Source {
    pub renderer: String,
    pub input: String,
}

/// A string of cells with the same style, encoded as `[text, style-index]`.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct Run(pub String, pub usize);

#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Grid {
    pub format: String,
    pub id: String,
    pub cols: usize,
    pub rows: usize,
    pub theme: String,
    pub source: Source,
    #[serde(skip_serializing_if = "Option::is_none", default)]
    pub palette: Option<BTreeMap<String, Color>>,
    pub styles: Vec<Style>,
    pub lines: Vec<Vec<Run>>,
    /// Slice-specific data that does not change the cells (for example a fallback reason).
    #[serde(flatten)]
    pub metadata: BTreeMap<String, serde_json::Value>,
    // A Ratatui symbol can occupy a different number of cells than the same
    // text under the golden width rules. Record the width of those single-cell runs.
    #[serde(skip)]
    run_widths: BTreeMap<(usize, usize), usize>,
}

impl Grid {
    /// Capture the symbols and colors at the buffer's physical positions.
    /// A width override affects comparison, but is not part of the JSON format.
    pub fn from_buffer(buffer: &Buffer, theme_id: impl Into<String>) -> Self {
        let rect = buffer.area;
        let mut styles = Vec::new();
        let mut indices = HashMap::new();
        let mut lines = Vec::new();
        let mut run_widths = BTreeMap::new();
        for y in rect.top()..rect.bottom() {
            let mut runs: Vec<Run> = Vec::new();
            let mut merge_ascii = false;
            let mut x = rect.left();
            while x < rect.right() {
                let c = &buffer[(x, y)];
                let style = Style::from(c);
                let index = *indices.entry(style).or_insert_with(|| {
                    styles.push(style);
                    styles.len() - 1
                });
                let width = c.cell_width().max(1).min(rect.right() - x);
                let columns = usize::from(width);
                let symbol = c.symbol();
                // Do not join cells across a grapheme boundary that could disappear
                // (for example a base letter followed by a lone combining mark).
                let ascii = symbol.len() == 1 && symbol.is_ascii() && columns == 1;
                if let Some(Run(text, prev)) = runs.last_mut()
                    && *prev == index
                    && ascii
                    && merge_ascii
                {
                    text.push_str(symbol);
                } else {
                    if !ascii {
                        run_widths.insert((lines.len(), runs.len()), columns);
                    }
                    runs.push(Run(symbol.to_owned(), index));
                }
                merge_ascii = ascii;
                x += width;
            }
            lines.push(runs);
        }
        Self {
            format: FORMAT.to_owned(),
            id: String::new(),
            cols: rect.width.into(),
            rows: rect.height.into(),
            theme: theme_id.into(),
            source: Source::default(),
            palette: None,
            styles,
            lines,
            metadata: BTreeMap::new(),
            run_widths,
        }
    }

    /// Check the format, references to the style table, and the number of cells.
    pub fn validate(&self) -> Result<(), String> {
        self.expand(false).map(|_| ())
    }

    fn expand(&self, physical: bool) -> Result<Vec<Vec<Cell>>, String> {
        if self.format != FORMAT {
            return Err(format!("unsupported grid format {:?}", self.format));
        }
        if self.lines.len() != self.rows {
            return Err(format!(
                "expected {} rows, found {}",
                self.rows,
                self.lines.len()
            ));
        }
        self.lines
            .iter()
            .enumerate()
            .map(|(row, runs)| {
                let mut cells = Vec::new();
                for (run, Run(text, index)) in runs.iter().enumerate() {
                    let style = *self.styles.get(*index).ok_or_else(|| {
                        format!("row {row}: style {index} is not in the style table")
                    })?;
                    if let Some(columns) =
                        physical.then(|| self.run_widths.get(&(row, run))).flatten()
                    {
                        append_cells(&mut cells, text, *columns, style);
                    } else {
                        for (symbol, columns) in width::graphemes(text) {
                            append_cells(&mut cells, symbol, columns, style);
                        }
                    }
                }
                if cells.len() != self.cols {
                    return Err(format!(
                        "row {row}: expected {} cols, found {}",
                        self.cols,
                        cells.len()
                    ));
                }
                Ok(cells)
            })
            .collect()
    }

    fn cells(&self) -> Result<Vec<Vec<Cell>>, String> {
        self.expand(true)
    }
}

fn append_cells(cells: &mut Vec<Cell>, symbol: &str, columns: usize, style: Style) {
    if columns > 0 {
        cells.push(Cell::glyph(symbol, style));
        for _ in 1..columns {
            cells.push(Cell::continuation(style));
        }
    }
}

/// A physical cell. A wide glyph has one cell with text and one continuation.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Cell {
    pub text: String,
    pub style: Style,
    pub continuation: bool,
}

impl Cell {
    fn glyph(text: &str, style: Style) -> Self {
        Self {
            text: text.to_owned(),
            style,
            continuation: false,
        }
    }

    fn continuation(style: Style) -> Self {
        Self {
            text: String::new(),
            style,
            continuation: true,
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CellDiff {
    /// Row and column are zero-based, relative to the grid origin.
    pub row: usize,
    pub col: usize,
    pub expected: Option<Cell>,
    pub actual: Option<Cell>,
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Diff {
    pub cells: Vec<CellDiff>,
    pub errors: Vec<String>,
}

impl Diff {
    pub fn is_empty(&self) -> bool {
        self.cells.is_empty() && self.errors.is_empty()
    }
}

/// Compare each display cell, not the run grouping or style indices.
pub fn compare(expected: &Grid, actual: &Grid) -> Diff {
    let mut diff = Diff::default();
    if (expected.cols, expected.rows) != (actual.cols, actual.rows) {
        diff.errors.push(format!(
            "size: expected {}x{}, actual {}x{}",
            expected.cols, expected.rows, actual.cols, actual.rows
        ));
    }
    let expected = expected
        .cells()
        .inspect_err(|err| diff.errors.push(format!("expected: {err}")));
    let actual = actual
        .cells()
        .inspect_err(|err| diff.errors.push(format!("actual: {err}")));
    if let (Ok(expected), Ok(actual)) = (expected, actual) {
        for row in 0..expected.len().max(actual.len()) {
            let exp = expected.get(row).map(Vec::as_slice).unwrap_or_default();
            let act = actual.get(row).map(Vec::as_slice).unwrap_or_default();
            for col in 0..exp.len().max(act.len()) {
                if exp.get(col) != act.get(col) {
                    diff.cells.push(CellDiff {
                        row,
                        col,
                        expected: exp.get(col).cloned(),
                        actual: act.get(col).cloned(),
                    });
                }
            }
        }
    }
    diff
}

fn diff_text(expected: &Grid, actual: &Grid, diff: &Diff) -> String {
    let count = diff.cells.len();
    let unit = if count == 1 { "cell" } else { "cells" };
    let mut out = format!("{}: {count} different {unit}\n", expected.id);
    for err in &diff.errors {
        let _ = writeln!(out, "{err}");
    }
    let mut rows = BTreeMap::<_, Vec<_>>::new();
    for cell in &diff.cells {
        rows.entry(cell.row).or_default().push(cell);
    }
    for (row, cells) in rows {
        let text = |grid: &Grid| match grid.lines.get(row) {
            Some(runs) => runs.iter().map(|run| run.0.as_str()).collect(),
            None => "<missing>".to_owned(),
        };
        let mut marks = String::new();
        for col in 0..=cells.last().expect("row with differences").col {
            marks.push(if cells.iter().any(|cell| cell.col == col) {
                '^'
            } else {
                ' '
            });
        }
        let _ = writeln!(
            out,
            "{row:>4} expected |{}|\n     actual   |{}|\n              |{}",
            text(expected),
            text(actual),
            marks
        );
        for cell in cells.into_iter().take(6) {
            let _ = writeln!(
                out,
                "  col {}: {:?} -> {:?}",
                cell.col, cell.expected, cell.actual
            );
        }
    }
    out
}

fn artifact_path(id: &str) -> PathBuf {
    let root = std::env::var_os("CARGO_TARGET_DIR").map_or_else(
        || Path::new(env!("CARGO_MANIFEST_DIR")).join("../../../../target"),
        PathBuf::from,
    );
    let mut path = root.join("grid-diff");
    for part in id.split('/') {
        let name: String = part
            .chars()
            .map(|c| {
                if c.is_ascii_alphanumeric() || matches!(c, '-' | '_' | '.') {
                    c
                } else {
                    '_'
                }
            })
            .collect();
        path.push(if matches!(name.as_str(), "" | "." | "..") {
            "_"
        } else {
            &name
        });
    }
    let filename = format!(
        "{}.png",
        path.file_name().unwrap_or_default().to_string_lossy()
    );
    path.set_file_name(filename);
    path
}

/// `VIS_TUI_GRID_UPDATE=1` tells a golden test to write the actual paint over a
/// golden grid that differs. Review the changed grids and their PNGs before a commit.
pub fn update_requested() -> bool {
    std::env::var("VIS_TUI_GRID_UPDATE").as_deref() == Ok("1")
}

/// Write `actual` to `path` in the golden file layout. The identity, source and
/// palette come from `expected`, so only the cells change.
pub fn write_golden(expected: &Grid, actual: &Grid, path: impl AsRef<Path>) -> std::io::Result<()> {
    let mut grid = actual.clone();
    grid.format.clone_from(&expected.format);
    grid.id.clone_from(&expected.id);
    grid.theme.clone_from(&expected.theme);
    grid.source.clone_from(&expected.source);
    grid.palette.clone_from(&expected.palette);
    grid.metadata.clone_from(&expected.metadata);
    std::fs::write(path, grid.golden_text()?)
}

/// Escape each character outside ASCII, as the golden files do.
fn ascii_json(value: &impl Serialize) -> std::io::Result<String> {
    let text = serde_json::to_string(value)?;
    let mut out = String::with_capacity(text.len());
    for c in text.chars() {
        if c.is_ascii() {
            out.push(c);
        } else {
            let mut units = [0u16; 2];
            for unit in c.encode_utf16(&mut units) {
                let _ = write!(out, "\\u{unit:04x}");
            }
        }
    }
    Ok(out)
}

impl Grid {
    /// One key on each line and one grid row on each line, as in `golden/`.
    fn golden_text(&self) -> std::io::Result<String> {
        let mut out = String::from("{\n");
        let mut field = |key: &str, value: String| {
            let _ = writeln!(out, "  \"{key}\": {value},");
        };
        field("format", ascii_json(&self.format)?);
        field("id", ascii_json(&self.id)?);
        field("cols", self.cols.to_string());
        field("rows", self.rows.to_string());
        field("theme", ascii_json(&self.theme)?);
        field("source", ascii_json(&self.source)?);
        if let Some(palette) = &self.palette {
            field("palette", ascii_json(palette)?);
        }
        let styles: Vec<serde_json::Value> = self
            .styles
            .iter()
            .map(serde_json::to_value)
            .collect::<Result<_, _>>()?;
        field("styles", ascii_json(&styles)?);
        for (key, value) in &self.metadata {
            field(key, ascii_json(value)?);
        }
        out.push_str("  \"lines\": [\n");
        // Join neighbouring runs of one style, as a reviewed golden file does.
        let merged = self.lines.iter().map(|line| {
            let mut runs: Vec<Run> = Vec::with_capacity(line.len());
            for Run(text, style) in line {
                match runs.last_mut() {
                    Some(Run(last, previous)) if previous == style => last.push_str(text),
                    _ => runs.push(Run(text.clone(), *style)),
                }
            }
            runs
        });
        let rows = merged
            .map(|line| ascii_json(&line).map(|row| format!("    {row}")))
            .collect::<std::io::Result<Vec<_>>>()?;
        out.push_str(&rows.join(",\n"));
        out.push_str("\n  ]\n}\n");
        Ok(out)
    }
}

/// Compare a paint to a golden grid file. Write a three-panel PNG on failure,
/// or on every comparison when `VIS_TUI_GRID_PNG=1`.
#[track_caller]
pub fn assert_grid(buffer: &Buffer, golden_path: impl AsRef<Path>) {
    let path = golden_path.as_ref();
    let file = std::fs::File::open(path).unwrap_or_else(|err| panic!("{}: {err}", path.display()));
    let expected: Grid = serde_json::from_reader(std::io::BufReader::new(file))
        .unwrap_or_else(|err| panic!("{}: {err}", path.display()));
    let mut actual = Grid::from_buffer(buffer, &expected.theme);
    actual.palette.clone_from(&expected.palette);
    let diff = compare(&expected, &actual);
    let artifact = artifact_path(&expected.id);
    let png = if !diff.is_empty() || std::env::var("VIS_TUI_GRID_PNG").as_deref() == Ok("1") {
        match write_diff_png(&expected, &actual, &artifact) {
            Ok(()) => format!("PNG: {}", artifact.display()),
            Err(err) => format!("could not write {}: {err}", artifact.display()),
        }
    } else {
        String::new()
    };
    if !diff.is_empty() && update_requested() {
        match write_golden(&expected, &actual, path) {
            Ok(()) => eprintln!("updated {}\n{png}", path.display()),
            Err(err) => panic!("could not write {}: {err}", path.display()),
        }
        return;
    }
    if !diff.is_empty() {
        panic!("{}\n{png}", diff_text(&expected, &actual, &diff));
    }
    if !png.is_empty() {
        eprintln!("{png}");
    }
}

/// Draw the expected grid, actual grid and changed-cell mask, left to right.
pub fn write_diff_png(
    expected: &Grid,
    actual: &Grid,
    path: impl AsRef<Path>,
) -> image::ImageResult<()> {
    png::write(expected, actual, path.as_ref())
}
