use serde_json::Value;
use std::{
    collections::BTreeMap,
    fs,
    path::{Path, PathBuf},
};
use vis_tui_text::{
    CODE, DIALOG, Style, StyledRun, ansi, graphemes,
    markdown::{self, Options, PaintRow},
    table::{self, Align, Border, Column},
};

fn root() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("../../golden/text")
}

#[derive(Clone, Debug, PartialEq, Eq)]
struct Cell {
    glyph: Option<String>,
    style: Value,
}

fn style_json(style: Style, palette: &Value) -> Value {
    let mut out = serde_json::json!({"fg": palette[style.fg], "bg": palette[style.bg]});
    assert!(
        out["fg"].is_string(),
        "Unknown foreground role {}",
        style.fg
    );
    assert!(
        out["bg"].is_string(),
        "Unknown background role {}",
        style.bg
    );
    for (flag, name) in [
        (style.bold, "bold"),
        (style.italic, "italic"),
        (style.underline, "underline"),
        (style.strike, "strike"),
        (style.reverse, "reverse"),
    ] {
        if flag {
            out[name] = Value::Bool(true);
        }
    }
    out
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

fn cells(s: &str, style: &Value, cols: usize) -> impl Iterator<Item = Cell> {
    let mut remaining = cols;
    graphemes(s)
        .scan((), move |_, (glyph, w)| {
            if w > remaining || remaining == 0 {
                return None;
            }
            remaining -= w;
            let glyph = if glyph.starts_with(char::is_control) {
                " "
            } else {
                glyph
            };
            Some((glyph, w))
        })
        .filter(|&(_, w)| w != 0)
        .flat_map(move |(glyph, w)| {
            [
                Cell {
                    glyph: Some(glyph.to_owned()),
                    style: style.clone(),
                },
                Cell {
                    glyph: None,
                    style: style.clone(),
                },
            ]
            .into_iter()
            .take(w)
        })
}

fn paint(rows: Vec<PaintRow>, palette: &Value, cols: usize) -> Vec<Vec<Cell>> {
    rows.into_iter()
        .map(|row| {
            let mut line = vec![
                Cell {
                    glyph: Some(" ".into()),
                    style: style_json(row.base, palette)
                };
                cols
            ];
            for (from, style) in row.overlays {
                line[from.min(cols)..].fill(Cell {
                    glyph: Some(" ".into()),
                    style: style_json(style, palette),
                });
            }
            for (from, run) in row.runs {
                let style = style_json(run.style, palette);
                for (dst, cell) in line[from.min(cols)..].iter_mut().zip(cells(
                    &run.text,
                    &style,
                    cols.saturating_sub(from),
                )) {
                    *dst = cell;
                }
            }
            line
        })
        .collect()
}

fn golden_cells(grid: &Value, cols: usize) -> Vec<Vec<Cell>> {
    grid["lines"]
        .as_array()
        .unwrap()
        .iter()
        .map(|r| {
            let row: Vec<_> = r
                .as_array()
                .unwrap()
                .iter()
                .flat_map(|run| {
                    cells(
                        run[0].as_str().unwrap(),
                        &grid["styles"][run[1].as_u64().unwrap() as usize],
                        cols,
                    )
                })
                .collect();
            assert_eq!(row.len(), cols, "Malformed row in {}: {r}", grid["id"]);
            row
        })
        .collect()
}

fn row_text(line: &[Cell]) -> String {
    line.iter().filter_map(|c| c.glyph.as_deref()).collect()
}

#[test]
fn text_grids_match_golden_cells() {
    let root = root();
    let cases: Vec<Value> =
        serde_json::from_slice(&fs::read(root.join("cases.json")).unwrap()).unwrap();
    let mut count = BTreeMap::<String, (usize, usize)>::new();
    let mut failed = 0;
    let mut diagnostics = BTreeMap::new();
    for case in &cases {
        let family = case["family"].as_str().unwrap();
        let id = case["id"].as_str().unwrap();
        for cols in [30, 60, 100] {
            let variants = fs::read_dir(&root)
                .unwrap()
                .filter_map(Result::ok)
                .filter(|f| {
                    f.file_name()
                        .to_string_lossy()
                        .starts_with(&format!("{family}-{id}-{cols}-"))
                })
                .collect::<Vec<_>>();
            assert_eq!(
                variants.len(),
                10,
                "Expected every built-in theme for {id} at {cols} columns"
            );
            let rendered = render(case, cols);
            for grid in variants {
                let grid: Value = serde_json::from_slice(&fs::read(grid.path()).unwrap()).unwrap();
                let expected = golden_cells(&grid, cols);
                let actual = paint(rendered.clone(), &grid["palette"], cols);
                let name = if case["needs-syntax"] == true {
                    "markdown-syntax"
                } else {
                    family
                };
                let counts = count.entry(name.into()).or_default();
                counts.1 += 1;
                if actual == expected {
                    counts.0 += 1;
                    continue;
                }
                failed += 1;
                let diag = diagnostics
                    .entry((family, id, cols))
                    .or_insert_with(Vec::new);
                if !diag.is_empty() {
                    continue;
                }
                diag.push(format!(
                    "{}: rows {} vs {}",
                    grid["id"],
                    actual.len(),
                    expected.len()
                ));
                for (y, (a, e)) in actual.iter().zip(&expected).enumerate() {
                    if let Some((x, (a_cell, e_cell))) =
                        a.iter().zip(e).enumerate().find(|(_, (a, e))| a != e)
                    {
                        diag.push(format!(
                            "{y}:{x} actual {:?}, expected {:?}\n  {:?}\n  {:?}",
                            a_cell,
                            e_cell,
                            row_text(a),
                            row_text(e)
                        ));
                    }
                    if diag.len() >= 5 {
                        break;
                    }
                }
            }
        }
    }
    for (family, (pass, total)) in count {
        eprintln!("{family}: {pass}/{total} grids");
    }
    assert_eq!(failed, 0, "{:#?}", diagnostics);
}

#[test]
#[ignore = "manual benchmark"]
fn time_text_corpus() {
    use std::{hint::black_box, time::Instant};
    let cases: Vec<Value> =
        serde_json::from_slice(&fs::read(root().join("cases.json")).unwrap()).unwrap();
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
