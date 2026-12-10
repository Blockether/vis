#[path = "../../../../../tools/testenv/workspace.rs"]
mod workspace;

#[path = "../../vis-tui/tests/support/render.rs"]
mod render_check;

use serde_json::Value;
use std::{fs, path::PathBuf};
use vis_tui_text::{
    CODE, DIALOG, Style, StyledRun, ansi,
    markdown::{self, Options, PaintRow},
    table::{self, Align, Border, Column},
};

fn root() -> PathBuf {
    workspace::current_workspace()
        .unwrap()
        .join("apps/vis-tui/fixtures/text")
}

fn row_runs(runs: Vec<StyledRun>, base: Style) -> PaintRow {
    let mut offset = 0;
    PaintRow {
        base,
        overlays: vec![],
        runs: runs
            .into_iter()
            .map(|run| {
                let col = offset;
                offset += vis_tui_text::width(&run.text);
                (col, run)
            })
            .collect(),
    }
}

struct Syntax;
impl markdown::Highlighter for Syntax {
    fn highlight<'a>(&self, source: &'a str, language: &str) -> std::borrow::Cow<'a, str> {
        vis_tui_syntax::highlight(source, language)
    }
}

fn render(case: &Value, cols: usize) -> Vec<PaintRow> {
    let input = case["input"].as_str().unwrap();
    match case["family"].as_str().unwrap() {
        "markdown" => markdown::layout(
            input,
            cols,
            Options {
                highlighter: &Syntax,
                justify: case["justify"].is_string(),
                full_justify: case["justify"] == "full",
                ..Options::default()
            },
        )
        .iter()
        .map(markdown::paint_answer)
        .collect(),
        "ansi" => input
            .lines()
            .map(|line| {
                row_runs(
                    ansi::styled_runs(&ansi::truncate(line, cols), CODE, CODE),
                    CODE,
                )
            })
            .collect(),
        "table" => {
            let rows = table_lines(case, cols);
            rows.into_iter()
                .enumerate()
                .map(|(i, row)| {
                    let style = Style {
                        bold: i == 4,
                        reverse: i == 4,
                        ..DIALOG
                    };
                    row_runs(
                        vec![StyledRun::new(vis_tui_text::ellipsize(&row, cols), style)],
                        style,
                    )
                })
                .collect()
        }
        other => panic!("Unknown fixture family {other}"),
    }
}

fn table_lines(case: &Value, cols: usize) -> Vec<String> {
    let input = case["input"].as_str().unwrap();
    let input: Value = serde_json::from_str(input).unwrap();
    let specs = input["columns"].as_array().unwrap();
    let columns: Vec<_> = specs
        .iter()
        .map(|col| Column {
            fixed: col["width"].as_u64().map(|n| n as usize),
            flex: col["flex"].as_u64().unwrap_or(1) as usize,
            align: match col["align"].as_str() {
                Some("right") => Align::Right,
                Some("center") => Align::Center,
                _ => Align::Left,
            },
        })
        .collect();
    let widths = table::column_widths(&columns, cols - 2);
    let aligns: Vec<_> = columns.iter().map(|c| c.align).collect();
    let headers = specs
        .iter()
        .map(|col| col["label"].as_str().unwrap())
        .collect::<Vec<_>>();
    let mut rows = vec![
        table::border(&widths, Border::Top, true),
        table::boxed_row(&widths, &headers, &aligns),
        table::border(&widths, Border::Middle, true),
    ];
    for row in input["rows"].as_array().unwrap() {
        let values = row
            .as_array()
            .unwrap()
            .iter()
            .map(|c| c.as_str().unwrap())
            .collect::<Vec<_>>();
        rows.push(table::boxed_row(&widths, &values, &aligns));
    }
    rows.push(table::border(&widths, Border::Bottom, true));
    rows
}

fn cases() -> Vec<Value> {
    let dir = root();
    let mut cases: Vec<Value> =
        serde_json::from_slice(&fs::read(dir.join("cases.json")).unwrap()).unwrap();
    for case in &mut cases {
        if let Some(path) = case["source"]
            .as_str()
            .and_then(|path| path.strip_prefix("inputs/"))
        {
            case["input"] =
                Value::String(fs::read_to_string(dir.join("inputs").join(path)).unwrap());
        }
    }
    cases
}

#[test]
fn text_layout_keeps_content_and_styles_within_the_width() {
    use ratatui::{
        buffer::{Buffer, CellDiffOption},
        layout::Rect,
        style::Style as Ink,
    };
    use std::num::NonZeroU16;
    use vis_tui_theme::{Palette, Theme};
    for case in cases() {
        let id = case["id"].as_str().unwrap();
        let marker = case["marker"].as_str().unwrap();
        for cols in [30, 60, 100] {
            let layout = render(&case, cols);
            assert!(!layout.is_empty(), "{id}");
            for theme in Theme::all() {
                let area = Rect::new(0, 0, cols as u16, layout.len().try_into().unwrap());
                let mut buffer = Buffer::empty(area);
                let ink = |style: Style| {
                    let color = |role| {
                        Palette::color(theme, role)
                            .unwrap_or_else(|| panic!("{id}: unknown role {role}"))
                    };
                    Ink::default().fg(color(style.fg)).bg(color(style.bg))
                };
                for (y, row) in layout.iter().enumerate() {
                    let y = y as u16;
                    buffer.set_style(Rect::new(0, y, area.width, 1), ink(row.base));
                    for (from, style) in &row.overlays {
                        assert!(
                            *from <= cols,
                            "{id}: overlay at {from} outside width {cols}"
                        );
                        buffer.set_style(
                            Rect::new(*from as u16, y, (cols - from) as u16, 1),
                            ink(*style),
                        );
                    }
                    for (from, run) in &row.runs {
                        let mut x = *from;
                        for (glyph, width) in vis_tui_text::graphemes(&run.text) {
                            if width == 0 {
                                continue;
                            }
                            if x + width > cols {
                                break;
                            }
                            let cell = &mut buffer[(x as u16, y)];
                            cell.set_symbol(glyph).set_style(ink(run.style));
                            cell.diff_option =
                                CellDiffOption::ForcedWidth(NonZeroU16::new(width as u16).unwrap());
                            x += width;
                        }
                    }
                }
                render_check::assert_text(&buffer, id, &[marker]);
            }
        }
    }
}

#[test]
#[ignore = "manual benchmark"]
fn time_text_corpus() {
    use std::{hint::black_box, time::Instant};
    let cases = cases();
    let run = || {
        let mut rows = 0;
        for case in &cases {
            for cols in [30, 60, 100] {
                let case = black_box(case);
                let input = case["input"].as_str().unwrap();
                rows += match case["family"].as_str().unwrap() {
                    "markdown" => black_box(markdown::layout(
                        input,
                        cols,
                        Options {
                            highlighter: &Syntax,
                            justify: case["justify"].is_string(),
                            full_justify: case["justify"] == "full",
                            ..Options::default()
                        },
                    ))
                    .len(),
                    "ansi" => black_box(
                        input
                            .lines()
                            .map(|line| ansi::truncate(line, cols))
                            .collect::<Vec<_>>(),
                    )
                    .len(),
                    _ => black_box(table_lines(case, cols)).len(),
                };
            }
        }
        rows
    };
    for _ in 0..15 {
        black_box(run());
    }
    let start = Instant::now();
    let rows: usize = (0..30).map(|_| black_box(run())).sum();
    eprintln!(
        "iterations=30 layouts={} rows={rows} elapsed-ms={:.3}",
        30 * cases.len() * 3,
        start.elapsed().as_secs_f64() * 1000.0
    );
}
