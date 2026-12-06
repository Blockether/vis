use std::{
    fs,
    path::{Path, PathBuf},
};

use ratatui::{
    buffer::Buffer,
    layout::{Position, Rect},
    style::{Color, Style},
    text::Line,
};
use vis_tui_grid::Grid;

pub fn golden_root() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../golden/mermaid")
}

pub fn read_grid(path: &Path) -> Result<Grid, Box<dyn std::error::Error>> {
    Ok(serde_json::from_slice(&fs::read(path)?)?)
}

pub fn input_path(root: &Path, grid: &Grid) -> PathBuf {
    root.join("inputs").join(
        Path::new(&grid.source.input)
            .file_name()
            .expect("golden input file"),
    )
}

fn color_value(color: vis_tui_grid::Color) -> Color {
    match color {
        vis_tui_grid::Color::Default => Color::Reset,
        vis_tui_grid::Color::Ansi(n) => Color::Indexed(n),
        vis_tui_grid::Color::Rgb(r, g, b) => Color::Rgb(r, g, b),
    }
}

pub fn color(grid: &Grid, role: &str) -> Option<Color> {
    grid.palette.as_ref()?.get(role).copied().map(color_value)
}

pub fn check(grid: &Grid, actual: Result<Vec<Line<'static>>, String>) -> Result<(), String> {
    if grid.format != vis_tui_grid::FORMAT || grid.lines.len() != grid.rows {
        return Err("invalid reference grid format or height".into());
    }
    let expected_reason = grid
        .metadata
        .get("reason")
        .and_then(serde_json::Value::as_str);
    let lines = match (actual, expected_reason) {
        (Ok(lines), None) => lines,
        (Err(reason), Some(expected)) if reason == expected && grid.rows == 0 => return Ok(()),
        (Err(reason), Some(expected)) => {
            return Err(format!("fallback: {reason:?} != {expected:?}"));
        }
        (Err(reason), None) => return Err(format!("unexpected fallback: {reason}")),
        (Ok(_), Some(expected)) => return Err(format!("expected fallback: {expected}")),
    };
    if lines.len() != grid.rows {
        return Err(format!("row count: {} != {}", lines.len(), grid.rows));
    }
    let rect = Rect::new(
        0,
        0,
        u16::try_from(grid.cols).map_err(|_| "width out of range")?,
        u16::try_from(grid.rows).map_err(|_| "height out of range")?,
    );
    let mut buffer = Buffer::empty(rect);
    buffer.set_style(
        rect,
        Style::default()
            .fg(color(grid, "code-block-fg").ok_or("no code foreground")?)
            .bg(color(grid, "code-block-bg").ok_or("no code background")?),
    );
    vis_tui_mermaid::paint_lines(&mut buffer, Position::ORIGIN, &lines);
    let actual = Grid::from_buffer(&buffer, &grid.theme);
    let diff = vis_tui_grid::compare(grid, &actual);
    if diff.is_empty() {
        Ok(())
    } else if let Some(err) = diff.errors.first() {
        Err(err.clone())
    } else {
        let at = &diff.cells[0];
        Err(format!(
            "{} cell differences; row {}, column {}: {:?} != {:?}",
            diff.cells.len(),
            at.row,
            at.col,
            at.actual,
            at.expected
        ))
    }
}
