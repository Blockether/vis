use std::collections::BTreeMap;
use std::num::NonZeroU16;
use std::path::{Path, PathBuf};

use ratatui::buffer::{Buffer, CellDiffOption};
use ratatui::layout::Rect;
use ratatui::style::{Color as TerminalColor, Modifier, Style as TerminalStyle};
use serde::Deserialize;
use serde_json::Value;
use vis_tui_grid::{Color, FORMAT, Grid, Style, assert_grid, compare, write_diff_png};

fn fixture_root() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("../../golden")
}

fn walk(dir: &Path, mut visit: impl FnMut(&Path)) {
    fn recurse(dir: &Path, visit: &mut impl FnMut(&Path)) {
        for entry in dir.read_dir().unwrap() {
            let entry = entry.unwrap();
            if entry.file_type().unwrap().is_dir() {
                recurse(&entry.path(), visit);
            } else if entry.path().extension().is_some_and(|ext| ext == "json") {
                visit(&entry.path());
            }
        }
    }
    recurse(dir, &mut visit);
}

#[test]
fn all_grid_files_round_trip_and_fit() {
    let mut themes = BTreeMap::<String, usize>::new();
    walk(&fixture_root(), |path| {
        let file = std::fs::read(path).unwrap();
        let original: Value =
            serde_json::from_slice(&file).unwrap_or_else(|err| panic!("{}: {err}", path.display()));
        if original.get("format").and_then(Value::as_str) != Some(FORMAT) {
            return;
        }
        let grid: Grid =
            serde_json::from_slice(&file).unwrap_or_else(|err| panic!("{}: {err}", path.display()));
        grid.validate()
            .unwrap_or_else(|err| panic!("{}: {err}", path.display()));
        assert_eq!(
            serde_json::to_value(&grid).unwrap(),
            original,
            "{}",
            path.display()
        );
        *themes.entry(grid.theme).or_default() += 1;
    });
    let total: usize = themes.values().sum();
    assert!(total >= 211, "missing Clojure grids: {total}");
    println!("{total} grid JSON values round-tripped: {themes:?}");
}

#[test]
fn colors_keep_ansi_indices_and_defaults() {
    use TerminalColor as T;
    let names = [
        T::Black,
        T::Red,
        T::Green,
        T::Yellow,
        T::Blue,
        T::Magenta,
        T::Cyan,
        T::Gray,
        T::DarkGray,
        T::LightRed,
        T::LightGreen,
        T::LightYellow,
        T::LightBlue,
        T::LightMagenta,
        T::LightCyan,
        T::White,
    ];
    for (index, color) in names.into_iter().enumerate() {
        assert_eq!(Color::from(color).to_string(), format!("ansi:{index}"));
    }
    assert_eq!(Color::from(T::Indexed(255)).to_string(), "ansi:255");
    assert_eq!(Color::from(T::Reset).to_string(), "default");
    assert_eq!(Color::from(T::Rgb(7, 8, 255)).to_string(), "#0708ff");
    for malformed in ["ansi:256", "ansi:01", "#e2Ａ123", "#F02042", "reset"] {
        assert!(malformed.parse::<Color>().is_err(), "{malformed}");
    }
}

#[test]
fn compare_tracks_foreground_char_and_wide_cells() {
    let mut expected = Buffer::empty(Rect::new(4, 6, 6, 1));
    expected.set_string(4, 6, "ab中xy", TerminalStyle::default());
    let mut actual = expected.clone();
    actual[(4, 6)].set_fg(TerminalColor::Yellow);
    actual[(5, 6)].set_char('q');
    actual[(7, 6)].set_fg(TerminalColor::Green); // Second cell of 中 is not painted.
    let e = Grid::from_buffer(&expected, "test");
    assert_eq!(
        e.lines[0].iter().map(|r| r.0.as_str()).collect::<String>(),
        "ab中xy"
    );
    let diff = compare(&e, &Grid::from_buffer(&actual, "test"));
    let columns = |diff: &vis_tui_grid::Diff| {
        diff.cells
            .iter()
            .map(|c| (c.row, c.col))
            .collect::<Vec<_>>()
    };
    assert_eq!(columns(&diff), [(0, 0), (0, 1)]);
    assert_eq!(
        diff.cells[0].actual.as_ref().unwrap().style.fg,
        Color::Ansi(3)
    );
    assert_eq!(diff.cells[1].actual.as_ref().unwrap().text, "q");
    actual[(6, 6)].set_symbol("a");
    let diff = compare(&e, &Grid::from_buffer(&actual, "test"));
    assert_eq!(columns(&diff), [(0, 0), (0, 1), (0, 2), (0, 3)]);
    assert!(diff.cells[3].expected.as_ref().unwrap().continuation);
}

#[test]
fn compare_uses_ratatui_physical_width() {
    let mut wide = Buffer::empty(Rect::new(0, 0, 3, 1));
    wide.set_string(0, 0, "中x", TerminalStyle::default());
    let mut narrow = wide.clone();
    narrow[(0, 0)].set_diff_option(CellDiffOption::ForcedWidth(NonZeroU16::new(1).unwrap()));
    let diff = compare(
        &Grid::from_buffer(&wide, "test"),
        &Grid::from_buffer(&narrow, "test"),
    );
    assert_eq!(diff.cells.len(), 1);
    assert_eq!(diff.cells[0].col, 1);
    assert!(diff.cells[0].expected.as_ref().unwrap().continuation);
}

#[derive(Deserialize)]
struct CellsInput {
    text: String,
    cols: u16,
    rows: u16,
    style: Style,
}

#[test]
fn assert_grid_matches_real_lanterna_cells_and_reports_diff() {
    let root = fixture_root().join("grid");
    let input: CellsInput =
        serde_json::from_slice(&std::fs::read(root.join("inputs/terminal-cells.json")).unwrap())
            .unwrap();
    let mut buffer = Buffer::empty(Rect::new(0, 0, input.cols, input.rows));
    let Style {
        fg: Color::Rgb(r, g, b),
        bg: Color::Ansi(n),
        bold,
        italic,
        underline,
        reverse,
        strike,
        blink,
        ..
    } = input.style
    else {
        panic!("unexpected fixture style: {:?}", input.style);
    };
    let modifiers = [
        (bold, Modifier::BOLD),
        (italic, Modifier::ITALIC),
        (underline, Modifier::UNDERLINED),
        (reverse, Modifier::REVERSED),
        (strike, Modifier::CROSSED_OUT),
        (blink, Modifier::SLOW_BLINK),
    ]
    .into_iter()
    .filter_map(|(on, m)| on.then_some(m))
    .fold(Modifier::empty(), |a, b| a | b);
    buffer.set_string(
        0,
        0,
        input.text,
        TerminalStyle::default()
            .fg(TerminalColor::Rgb(r, g, b))
            .bg(TerminalColor::Indexed(n))
            .add_modifier(modifiers),
    );
    buffer[(0, 1)].set_char('z').set_fg(TerminalColor::White);
    let golden = root.join("terminal-cells.json");
    assert_grid(&buffer, &golden);
    buffer[(0, 1)].set_char('y');
    let err = std::panic::catch_unwind(|| assert_grid(&buffer, &golden)).unwrap_err();
    let text = err.downcast_ref::<String>().unwrap();
    assert!(text.contains("1 different cell\n"), "{text}");
    assert!(text.contains("expected |z"), "{text}");
    assert!(text.contains("actual   |y"), "{text}");
    assert!(text.contains("|^"), "{text}");
    let path = text
        .lines()
        .find_map(|line| line.strip_prefix("PNG: "))
        .unwrap();
    assert!(image::open(path).unwrap().width() > 0);
}

#[test]
fn png_separates_expected_actual_and_mask() {
    let mut expected = Buffer::empty(Rect::new(0, 0, 2, 1));
    expected.set_string(
        0,
        0,
        "AB",
        TerminalStyle::default().bg(TerminalColor::Rgb(1, 2, 3)),
    );
    let mut actual = expected.clone();
    actual[(1, 0)].set_bg(TerminalColor::Rgb(10, 20, 30));
    let a = Grid::from_buffer(&expected, "test");
    let b = Grid::from_buffer(&actual, "test");
    let path = std::env::temp_dir().join(format!("vis-tui-grid-test-{}.png", std::process::id()));
    write_diff_png(&a, &b, &path).unwrap();
    let png = image::open(&path).unwrap().to_rgb8();
    std::fs::remove_file(path).unwrap();
    assert_eq!(png.dimensions(), (66, 19));
    assert_eq!(png.get_pixel(10, 0).0, [1, 2, 3]);
    assert_eq!(png.get_pixel(33, 0).0, [10, 20, 30]);
    assert_eq!(png.get_pixel(46, 0).0, [32, 35, 40]);
    assert_eq!(png.get_pixel(56, 0).0, [233, 76, 80]);
    let max_ink = (0..19)
        .flat_map(|y| (0..20).map(move |x| (x, y)))
        .map(|(x, y)| png.get_pixel(x, y).0[0])
        .max()
        .unwrap();
    assert!(
        max_ink > 20,
        "Expected visible ink in the first panel; high pixel: {max_ink}"
    );
}

#[test]
fn compare_ignores_run_boundaries_and_style_table_order() {
    let mut buffer = Buffer::empty(Rect::new(0, 0, 4, 1));
    buffer.set_string(0, 0, "A中B", TerminalStyle::default());
    buffer[(3, 0)].set_fg(TerminalColor::Yellow);
    let actual = Grid::from_buffer(&buffer, "test");
    // The same layout, but in the reference run format with reordered styles.
    let mut value = serde_json::to_value(&actual).unwrap();
    value["styles"].as_array_mut().unwrap().reverse();
    value["lines"] = serde_json::json!([[["A中", 1], ["B", 0]]]);
    let expected = serde_json::from_value(value).unwrap();
    assert!(compare(&expected, &actual).is_empty());
}
