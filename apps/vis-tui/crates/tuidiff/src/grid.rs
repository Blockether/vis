use crate::terminal::Terminal;
use alacritty_terminal::term::cell::Flags;
use alacritty_terminal::vte::ansi::{Color, NamedColor};
use anyhow::{Context, Result, ensure};
use serde::Serialize;
use std::{collections::HashMap, fs, path::Path};
use unicode_width::UnicodeWidthChar;

const FORMAT: &str = "vis-tui-grid/1";

#[derive(Clone, Debug, Default, PartialEq, Eq, Hash, Serialize)]
struct Style {
    fg: String,
    bg: String,
    #[serde(skip_serializing_if = "is_false")]
    bold: bool,
    #[serde(skip_serializing_if = "is_false")]
    italic: bool,
    #[serde(skip_serializing_if = "is_false")]
    underline: bool,
    #[serde(skip_serializing_if = "is_false")]
    reverse: bool,
    #[serde(skip_serializing_if = "is_false")]
    dim: bool,
    #[serde(skip_serializing_if = "is_false")]
    strike: bool,
    #[serde(skip_serializing_if = "is_false")]
    blink: bool,
}

fn is_false(flag: &bool) -> bool {
    !flag
}

#[derive(Debug, Serialize)]
struct Source {
    renderer: String,
    input: String,
}

/// The terminal cursor at the snapshot. Only PTY captures have it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
struct Cursor {
    row: u16,
    col: u16,
    visible: bool,
}

#[derive(Debug, Serialize)]
struct Grid {
    format: String,
    id: String,
    cols: u16,
    rows: u16,
    theme: String,
    source: Source,
    styles: Vec<Style>,
    lines: Vec<Vec<(String, usize)>>,
    #[serde(skip_serializing_if = "Option::is_none")]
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
    grid.validate().context("encode snapshot")?;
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

impl Grid {
    fn validate(&self) -> Result<()> {
        ensure!(
            self.lines.len() == usize::from(self.rows),
            "invalid row count"
        );
        for (row, runs) in self.lines.iter().enumerate() {
            let mut cells = 0;
            for (text, _) in runs {
                let mut run_width = 0;
                for ch in text.chars() {
                    let width = ch.width().context("control character in grid")?;
                    ensure!(
                        width > 0 || run_width > 0,
                        "zero-width character without a base in run"
                    );
                    run_width += width;
                }
                cells += run_width;
            }
            ensure!(
                cells == usize::from(self.cols),
                "row {} has {} cells, expected {}",
                row + 1,
                cells,
                self.cols
            );
        }
        Ok(())
    }
}
