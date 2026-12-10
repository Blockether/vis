#[path = "../../../../../../tools/testenv/workspace.rs"]
mod workspace;

use std::{fs, path::PathBuf};

use ratatui::{
    buffer::{Buffer, CellWidth},
    layout::{Position, Rect},
};
use vis_tui_theme::{Palette, Theme};

pub fn fixture_root() -> PathBuf {
    workspace::current_workspace()
        .unwrap()
        .join("apps/vis-tui/fixtures/mermaid")
}

pub fn check(id: &str, source: &str, cols: usize, theme: &Theme) {
    let drawn = vis_tui_mermaid::draw(source, cols, |role| Palette::color(theme, role));
    let reason = match id {
        "edge-empty" => Some("empty diagram"),
        "edge-invalid" => Some("cannot read: A[One] -->"),
        "edge-unknown" => Some("unknown diagram type: made-up"),
        "test-27" => Some("unknown diagram type: notadiagram"),
        _ => None,
    };
    if let Some(reason) = reason {
        assert_eq!(drawn.unwrap_err(), reason);
        return;
    }
    let lines = drawn.unwrap_or_else(|err| panic!("{id} at {cols}: {err}"));
    assert!(!lines.is_empty(), "{id} at {cols}");
    let area = Rect::new(
        0,
        0,
        cols.try_into().unwrap(),
        lines.len().try_into().unwrap(),
    );
    let mut buffer = Buffer::empty(area);
    vis_tui_mermaid::paint_lines(&mut buffer, Position::ORIGIN, &lines);
    let mut text = String::new();
    for (y, line) in lines.iter().enumerate() {
        let width: usize = line
            .spans
            .iter()
            .map(|span| vis_tui_width::width(&span.content))
            .sum();
        assert!(width <= cols, "{id} at {cols}: row {y} has {width} columns");
        let mut x = 0;
        while x < area.width {
            let cell = &buffer[(x, y as u16)];
            text.push_str(cell.symbol());
            x += cell.cell_width().max(1);
            assert!(
                x <= area.width,
                "{id} at {cols}: text crosses the edge at row {y}"
            );
        }
        text.push('\n');
    }
    assert!(text.chars().any(|c| !c.is_whitespace()), "{id} at {cols}");
    if id == "edge-cjk" {
        assert!(text.contains("東京") && text.contains("火山"), "{text}");
    }
}

pub fn corpus() -> impl ExactSizeIterator<Item = (String, String)> {
    let root = fixture_root();
    fs::read_to_string(root.join("smoke.txt"))
        .unwrap()
        .lines()
        .map(|id| {
            let source = fs::read_to_string(root.join("inputs").join(format!("{id}.mmd"))).unwrap();
            (id.to_owned(), source)
        })
        .collect::<Vec<_>>()
        .into_iter()
}
