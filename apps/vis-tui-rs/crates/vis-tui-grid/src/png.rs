use std::io;
use std::path::Path;

use ab_glyph::{Font, FontRef, PxScale, ScaleFont, point};
use image::{Rgb, RgbImage};

use crate::{Cell, Color, Grid, compare};

mod capture;
pub use capture::write_capture_png;

const MONO: &[u8] = include_bytes!("../assets/NotoSansMono-Regular.ttf");
const COL_W: u32 = 10;
const ROW_H: u32 = 19;
const GAP: u32 = 3;
const DIFF: Rgb<u8> = Rgb([233, 76, 80]);
const EQUAL: Rgb<u8> = Rgb([32, 35, 40]);
const GUTTER: Rgb<u8> = Rgb([66, 70, 76]);

const ANSI: [[u8; 3]; 16] = [
    [0, 0, 0],
    [128, 0, 0],
    [0, 128, 0],
    [128, 128, 0],
    [0, 0, 128],
    [128, 0, 128],
    [0, 128, 128],
    [192, 192, 192],
    [128, 128, 128],
    [255, 0, 0],
    [0, 255, 0],
    [255, 255, 0],
    [0, 0, 255],
    [255, 0, 255],
    [0, 255, 255],
    [255, 255, 255],
];

fn rgb(color: Color, default: Rgb<u8>) -> Rgb<u8> {
    match color {
        Color::Default => default,
        Color::Rgb(r, g, b) => Rgb([r, g, b]),
        Color::Ansi(n @ 0..=15) => Rgb(ANSI[n as usize]),
        Color::Ansi(n @ 16..=231) => {
            let n = n - 16;
            let level = |i| if i == 0 { 0 } else { 55 + i * 40 };
            Rgb([level(n / 36), level(n / 6 % 6), level(n % 6)])
        }
        Color::Ansi(n) => Rgb([8 + (n - 232) * 10; 3]),
    }
}

fn fill(img: &mut RgbImage, x: u32, y: u32, w: u32, h: u32, color: Rgb<u8>) {
    for cy in y..y + h {
        for cx in x..x + w {
            img.put_pixel(cx, cy, color);
        }
    }
}

fn blend(paper: Rgb<u8>, ink: Rgb<u8>, alpha: f32) -> Rgb<u8> {
    Rgb(std::array::from_fn(|i| {
        (f32::from(paper.0[i]) * (1.0 - alpha) + f32::from(ink.0[i]) * alpha).round() as u8
    }))
}

struct Panel<'a> {
    font: FontRef<'a>,
    fg: Rgb<u8>,
    bg: Rgb<u8>,
}

impl Panel<'_> {
    fn colors(&self, cell: &Cell) -> (Rgb<u8>, Rgb<u8>) {
        let mut fg = rgb(cell.style.fg, self.fg);
        let mut bg = rgb(cell.style.bg, self.bg);
        if cell.style.reverse {
            std::mem::swap(&mut fg, &mut bg);
        }
        if cell.style.dim {
            fg = blend(bg, fg, 0.6);
        }
        (fg, bg)
    }

    fn cell(&self, img: &mut RgbImage, cell: &Cell, x: u32, y: u32, span: u32) {
        let (fg, _) = self.colors(cell);
        let w = COL_W * span;
        let font = self.font.as_scaled(PxScale::from(16.0));
        let mut pen = x as f32 + 1.0;
        let base = y as f32 + 14.0;
        for ch in cell.text.chars() {
            let mut id = font.glyph_id(ch);
            if id.0 == 0 {
                id = font.glyph_id('�');
            }
            let mut glyph = id.with_scale_and_position(font.scale(), point(pen, base));
            if font.h_advance(id) == 0.0 {
                glyph.position.x = x as f32 + 1.0;
            }
            if let Some(outline) = font.outline_glyph(glyph) {
                let bounds = outline.px_bounds();
                outline.draw(|gx, gy, coverage| {
                    let py = bounds.min.y as i32 + gy as i32;
                    let italic = if cell.style.italic {
                        (base as i32 - py).max(0) / 5
                    } else {
                        0
                    };
                    let px = bounds.min.x as i32 + gx as i32 + italic;
                    for dx in 0..=i32::from(cell.style.bold) {
                        if let (Ok(px), Ok(py)) = (u32::try_from(px + dx), u32::try_from(py))
                            && (x..x + w).contains(&px)
                            && (y..y + ROW_H).contains(&py)
                        {
                            let mixed = blend(*img.get_pixel(px, py), fg, coverage);
                            img.put_pixel(px, py, mixed);
                        }
                    }
                });
            }
            pen += font.h_advance(id);
        }
        if cell.style.underline {
            fill(img, x, y + 16, w, 1, fg);
        }
        if cell.style.strike {
            fill(img, x, y + 8, w, 1, fg);
        }
    }

    fn draw(&self, img: &mut RgbImage, cells: &[Vec<Cell>], panel_x: u32) {
        for (row, line) in cells.iter().enumerate() {
            let y = row as u32 * ROW_H;
            for (col, cell) in line.iter().enumerate() {
                let x = panel_x + col as u32 * COL_W;
                fill(img, x, y, COL_W, ROW_H, self.colors(cell).1);
            }
            let mut col = 0;
            while let Some(cell) = line.get(col) {
                let span = 1 + line[col + 1..]
                    .iter()
                    .take_while(|c| c.continuation)
                    .count();
                self.cell(img, cell, panel_x + col as u32 * COL_W, y, span as u32);
                col += span;
            }
        }
    }
}

fn make_panel(grid: &Grid, font: FontRef<'static>) -> Panel<'static> {
    let color = |key, fallback| {
        let default = Rgb(fallback);
        grid.palette
            .as_ref()
            .and_then(|p| p.get(key))
            .map_or(default, |c| rgb(*c, default))
    };
    Panel {
        font,
        fg: color("text-fg", [224, 224, 224]),
        bg: color("terminal-bg", [20, 20, 20]),
    }
}

pub(crate) fn write(expected: &Grid, actual: &Grid, path: &Path) -> image::ImageResult<()> {
    let cols = expected.cols.max(actual.cols).max(1);
    let rows = expected.rows.max(actual.rows).max(1);
    let too_large = || io::Error::other("grid is too large for a PNG");
    let panel_w = u32::try_from(cols)
        .ok()
        .and_then(|c| c.checked_mul(COL_W))
        .ok_or_else(too_large)?;
    let w = panel_w
        .checked_mul(3)
        .and_then(|w| w.checked_add(2 * GAP))
        .ok_or_else(too_large)?;
    let h = u32::try_from(rows)
        .ok()
        .and_then(|r| r.checked_mul(ROW_H))
        .ok_or_else(too_large)?;
    if u64::from(w) * u64::from(h) > 40_000_000 {
        return Err(too_large().into());
    }
    let font = FontRef::try_from_slice(MONO).map_err(io::Error::other)?;
    let mut image = RgbImage::from_pixel(w, h, GUTTER);
    let expected_panel = make_panel(expected, font.clone());
    let actual_panel = make_panel(actual, font);
    fill(&mut image, 0, 0, panel_w, h, expected_panel.bg);
    fill(&mut image, panel_w + GAP, 0, panel_w, h, actual_panel.bg);
    let mask_x = 2 * (panel_w + GAP);
    fill(&mut image, mask_x, 0, panel_w, h, EQUAL);
    if let Ok(cells) = expected.cells() {
        expected_panel.draw(&mut image, &cells, 0);
    }
    if let Ok(cells) = actual.cells() {
        actual_panel.draw(&mut image, &cells, panel_w + GAP);
    }
    for delta in compare(expected, actual).cells {
        let x = mask_x + delta.col as u32 * COL_W;
        let y = delta.row as u32 * ROW_H;
        fill(&mut image, x, y, COL_W, ROW_H, DIFF);
    }
    if let Some(parent) = path.parent().filter(|p| !p.as_os_str().is_empty()) {
        std::fs::create_dir_all(parent)?;
    }
    image.save_with_format(path, image::ImageFormat::Png)
}
