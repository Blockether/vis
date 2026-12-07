use crate::terminal::Terminal;
use alacritty_terminal::term::cell::Flags;
use alacritty_terminal::vte::ansi::{Color, NamedColor};
use anyhow::{Context, Result, ensure};
use serde::{Deserialize, Serialize};
use std::{
    collections::{BTreeMap, BTreeSet, HashMap},
    fs,
    path::{Path, PathBuf},
};
use unicode_width::UnicodeWidthChar;

const FORMAT: &str = "vis-tui-grid/1";

#[derive(Clone, Debug, Default, PartialEq, Eq, Hash, Serialize, Deserialize)]
struct Style {
    fg: String,
    bg: String,
    #[serde(default, skip_serializing_if = "is_false")]
    bold: bool,
    #[serde(default, skip_serializing_if = "is_false")]
    italic: bool,
    #[serde(default, skip_serializing_if = "is_false")]
    underline: bool,
    #[serde(default, skip_serializing_if = "is_false")]
    reverse: bool,
    #[serde(default, skip_serializing_if = "is_false")]
    dim: bool,
    #[serde(default, skip_serializing_if = "is_false")]
    strike: bool,
    #[serde(default, skip_serializing_if = "is_false")]
    blink: bool,
}

fn is_false(flag: &bool) -> bool {
    !flag
}

#[derive(Debug, Serialize, Deserialize)]
struct Source {
    renderer: String,
    input: String,
}

/// The terminal cursor at the snapshot. Only PTY captures have it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
struct Cursor {
    row: u16,
    col: u16,
    visible: bool,
}

#[derive(Debug, Serialize, Deserialize)]
struct Grid {
    format: String,
    id: String,
    cols: u16,
    rows: u16,
    theme: String,
    source: Source,
    styles: Vec<Style>,
    lines: Vec<Vec<(String, usize)>>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    cursor: Option<Cursor>,
}

fn color(value: Color) -> String {
    match value {
        Color::Spec(rgb) => format!("#{:02x}{:02x}{:02x}", rgb.r, rgb.g, rgb.b),
        Color::Indexed(index) => format!("ansi:{index}"),
        Color::Named(named) if (named as usize) < 16 => format!("ansi:{}", named as usize),
        Color::Named(NamedColor::Foreground | NamedColor::Background) => "default".into(),
        Color::Named(_) => "default".into(),
    }
}

pub fn snapshot(terminal: &Terminal, script: &Path, name: &str, out: &Path) -> Result<()> {
    let mut styles = Vec::new();
    let mut known = HashMap::new();
    let mut lines = Vec::new();
    for row in 0..terminal.rows() {
        let mut line: Vec<(String, usize)> = Vec::new();
        for col in 0..terminal.cols() {
            let cell = terminal.cell(row, col);
            let flags = cell.flags;
            if flags.contains(Flags::WIDE_CHAR_SPACER)
                && !terminal
                    .cell(row, col.saturating_sub(1))
                    .flags
                    .contains(Flags::HIDDEN)
            {
                continue;
            }
            let style = Style {
                fg: color(cell.fg),
                bg: color(cell.bg),
                bold: flags.contains(Flags::BOLD),
                italic: flags.contains(Flags::ITALIC),
                underline: flags.intersects(Flags::ALL_UNDERLINES),
                reverse: flags.contains(Flags::INVERSE),
                dim: flags.contains(Flags::DIM),
                strike: flags.contains(Flags::STRIKEOUT),
                blink: false,
            };
            let index = *known.entry(style.clone()).or_insert_with(|| {
                styles.push(style);
                styles.len() - 1
            });
            if line.last().is_none_or(|run| run.1 != index) {
                line.push((String::new(), index));
            }
            let text = &mut line.last_mut().expect("there is a run").0;
            if flags.contains(Flags::HIDDEN) {
                text.push(' ');
            } else {
                text.push(cell.c);
                if let Some(extra) = cell.zerowidth() {
                    text.extend(extra);
                }
            }
        }
        lines.push(line);
    }
    let grid = Grid {
        format: FORMAT.into(),
        id: name.into(),
        cols: terminal.cols(),
        rows: terminal.rows(),
        theme: terminal.theme().name().into(),
        source: Source {
            renderer: "tuidiff/pty".into(),
            input: script.display().to_string(),
        },
        styles,
        lines,
        cursor: Some({
            let (row, col, visible) = terminal.cursor();
            Cursor { row, col, visible }
        }),
    };
    grid.cells().context("encode snapshot")?;
    let mut json = serde_json::to_string(&grid)?;
    json.push('\n');
    fs::write(out.join(format!("{name}.json")), json)?;
    let plain = terminal.plain();
    let plain: String = plain
        .lines()
        .map(|line| format!("{}\n", line.trim_end()))
        .collect();
    fs::write(out.join(format!("{name}.txt")), plain)?;
    Ok(())
}

#[derive(Debug, PartialEq, Eq)]
struct Cell<'a> {
    text: String,
    style: &'a Style,
}

impl Grid {
    fn cells(&self) -> Result<Vec<Vec<Cell<'_>>>> {
        ensure!(
            self.format == FORMAT,
            "unsupported grid format {}",
            self.format
        );
        ensure!(
            self.lines.len() == usize::from(self.rows),
            "row count does not match header"
        );
        self.lines
            .iter()
            .enumerate()
            .map(|(row, runs)| {
                let mut cells: Vec<Cell<'_>> = Vec::new();
                for (text, index) in runs {
                    let style = self.styles.get(*index).context("invalid style index")?;
                    let mut last_text = None;
                    for ch in text.chars() {
                        // A PTY grid uses the emulator's width, not the reference layout engine's
                        // width. A width error in the layout must remain visible in the capture.
                        let width = ch.width().context("control character in grid")?;
                        if width == 0 {
                            let i: usize =
                                last_text.context("zero-width character without a base in run")?;
                            cells[i].text.push(ch);
                        } else {
                            last_text = Some(cells.len());
                            cells.push(Cell {
                                text: ch.to_string(),
                                style,
                            });
                            if width == 2 {
                                cells.push(Cell {
                                    text: String::new(),
                                    style,
                                });
                            }
                        }
                    }
                }
                ensure!(
                    cells.len() == usize::from(self.cols),
                    "row {} has {} cells, expected {}",
                    row + 1,
                    cells.len(),
                    self.cols
                );
                Ok(cells)
            })
            .collect()
    }
}

fn snaps(dir: &Path) -> Result<BTreeMap<String, PathBuf>> {
    let mut files = BTreeMap::new();
    for file in fs::read_dir(dir).with_context(|| format!("read {}", dir.display()))? {
        let path = file?.path();
        if path.extension().is_some_and(|ext| ext == "json") {
            let name = path
                .file_stem()
                .and_then(|stem| stem.to_str())
                .context("non-UTF-8 snap name")?;
            files.insert(name.to_owned(), path);
        }
    }
    Ok(files)
}

fn read(path: &Path) -> Result<Grid> {
    let context = || format!("read {}", path.display());
    let data = fs::read(path).with_context(context)?;
    serde_json::from_slice(&data).with_context(context)
}

pub fn compare(a: &Path, b: &Path) -> Result<()> {
    let a = snaps(a)?;
    let b = snaps(b)?;
    let names = a.keys().chain(b.keys()).collect::<BTreeSet<_>>();
    ensure!(!names.is_empty(), "no snapshots to compare");
    let mut equal = 0;
    for name in &names {
        if let (Some(a), Some(b)) = (a.get(*name), b.get(*name)) {
            if compare_snap(name, &read(a)?, &read(b)?)? {
                equal += 1;
            }
        } else {
            println!(
                "{name}: missing from {}",
                if a.contains_key(*name) {
                    "second directory"
                } else {
                    "first directory"
                }
            );
        }
    }
    println!("{equal}/{} snapshots equal", names.len());
    ensure!(equal == names.len(), "snapshots differ");
    Ok(())
}

fn compare_snap(name: &str, a: &Grid, b: &Grid) -> Result<bool> {
    let lhs = a.cells().with_context(|| format!("{name} first grid"))?;
    let rhs = b.cells().with_context(|| format!("{name} second grid"))?;
    let mut equal = true;
    if (a.cols, a.rows, &a.theme) != (b.cols, b.rows, &b.theme) {
        println!(
            "{name}: expected {}x{} {}, got {}x{} {}",
            a.cols, a.rows, a.theme, b.cols, b.rows, b.theme
        );
        equal = false;
    }
    if let (Some(left), Some(right)) = (a.cursor, b.cursor) {
        // A hidden cursor has no visible position.
        if left.visible != right.visible || (left.visible && left != right) {
            println!("{name}: cursor {left:?} != {right:?}");
            equal = false;
        }
    }
    for (row, (a, b)) in lhs.iter().zip(&rhs).enumerate() {
        for (col, (a, b)) in a.iter().zip(b).enumerate() {
            if a != b {
                println!("{name}: row {} col {}: {a:?} != {b:?}", row + 1, col + 1);
                equal = false;
            }
        }
    }
    if equal {
        println!("{name}: equal");
    }
    Ok(equal)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn runs_compare_by_column_and_style_not_style_index_or_run_boundary() {
        let mut grid = Grid {
            format: FORMAT.into(),
            id: "sample".into(),
            cols: 7,
            rows: 1,
            theme: "dark".into(),
            source: Source {
                renderer: String::new(),
                input: String::new(),
            },
            styles: vec![
                Style {
                    bold: true,
                    ..Style::default()
                },
                Style::default(),
            ],
            lines: vec![vec![("界e\u{301}🙂─ ".into(), 1)]],
            cursor: None,
        };
        let [row] = &grid.cells().unwrap()[..] else {
            panic!("one row")
        };
        assert_eq!(
            row.iter()
                .map(|cell| cell.text.as_str())
                .collect::<Vec<_>>(),
            ["界", "", "e\u{301}", "🙂", "", "─", " "]
        );
        let mut other: Grid = serde_json::from_value(serde_json::to_value(&grid).unwrap()).unwrap();
        other.styles.swap(0, 1);
        other.lines[0] = vec![("界".into(), 0), ("e\u{301}🙂─ ".into(), 0)];
        assert!(compare_snap("sample", &grid, &other).unwrap());
        grid.styles[1].reverse = true;
        assert!(!compare_snap("sample", &grid, &other).unwrap());
    }

    #[test]
    fn compares_the_cursor_only_when_both_grids_have_a_visible_cursor() {
        let grid = |cursor| Grid {
            format: FORMAT.into(),
            id: "cursor".into(),
            cols: 1,
            rows: 1,
            theme: "dark".into(),
            source: Source {
                renderer: String::new(),
                input: String::new(),
            },
            styles: vec![Style::default()],
            lines: vec![vec![(" ".into(), 0)]],
            cursor,
        };
        let at = |col, visible| {
            Some(Cursor {
                row: 1,
                col,
                visible,
            })
        };
        assert!(!compare_snap("c", &grid(at(1, true)), &grid(at(2, true))).unwrap());
        assert!(!compare_snap("c", &grid(at(1, true)), &grid(at(1, false))).unwrap());
        assert!(compare_snap("c", &grid(at(1, false)), &grid(at(2, false))).unwrap());
        assert!(compare_snap("c", &grid(None), &grid(at(2, true))).unwrap());
    }
}
