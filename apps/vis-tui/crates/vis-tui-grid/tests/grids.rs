use std::num::NonZeroU16;

use ratatui::buffer::{Buffer, CellDiffOption};
use ratatui::layout::Rect;
use ratatui::style::{Color as TerminalColor, Style as TerminalStyle};
use vis_tui_grid::{Color, Grid, compare, write_diff_png};

#[test]
fn captured_grid_round_trips() {
    let mut buffer = Buffer::empty(Rect::new(0, 0, 8, 2));
    buffer.set_string(
        0,
        0,
        "A中",
        TerminalStyle::default().fg(TerminalColor::Yellow),
    );
    let grid = Grid::from_buffer(&buffer, "test");
    grid.validate().unwrap();
    let encoded = serde_json::to_string(&grid).unwrap();
    let decoded: Grid = serde_json::from_str(&encoded).unwrap();
    decoded.validate().unwrap();
    assert!(compare(&grid, &decoded).is_empty());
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
    for (color, expected) in [
        (T::Indexed(255), "ansi:255"),
        (T::Reset, "default"),
        (T::Rgb(7, 8, 255), "#0708ff"),
    ] {
        assert_eq!(Color::from(color).to_string(), expected, "{color:?}");
    }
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
    // The same layout, but with different runs with reordered styles.
    let mut value = serde_json::to_value(&actual).unwrap();
    value["styles"].as_array_mut().unwrap().reverse();
    value["lines"] = serde_json::json!([[["A中", 1], ["B", 0]]]);
    let expected = serde_json::from_value(value).unwrap();
    assert!(compare(&expected, &actual).is_empty());
}
