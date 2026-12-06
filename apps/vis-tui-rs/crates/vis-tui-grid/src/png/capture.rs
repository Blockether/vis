use super::{MONO, blend, fill, make_panel};
use crate::{Cell, Grid};
use ab_glyph::{Font, FontRef, PxScale, ScaleFont, point};
use image::{Rgb, RgbImage};
use std::{io, path::Path};

// The documentation raster uses an 18 px Noto Sans Mono em. Keep these
// metrics independent of the smaller grid-difference panels.
const WIDTH: u32 = 11;
const HEIGHT: u32 = 25;
const BASELINE: u32 = 19;
const SIZE: f32 = 18.0;

fn bounds(
    cells: &[Vec<Cell>],
    panel: &super::Panel<'_>,
    trim: bool,
) -> (usize, usize, usize, usize) {
    let (cols, rows) = (cells[0].len(), cells.len());
    if !trim {
        return (0, 0, cols, rows);
    }
    let (mut left, mut top, mut right, mut bottom) = (cols, rows, 0, 0);
    for (y, row) in cells.iter().enumerate() {
        for (x, cell) in row.iter().enumerate() {
            if cell.continuation || !cell.text.trim().is_empty() || panel.colors(cell).1 != panel.bg
            {
                left = left.min(x);
                top = top.min(y);
                right = right.max(x + 1);
                bottom = bottom.max(y + 1);
            }
        }
    }
    if right == 0 {
        return (0, 0, cols, rows);
    }
    (
        left.saturating_sub(1),
        top.saturating_sub(1),
        (right + 1).min(cols),
        (bottom + 1).min(rows),
    )
}

// Draw bars to their cell edges so border and scrollbar cells have no seams.
fn bars(img: &mut RgbImage, symbol: &str, x: u32, y: u32, fg: Rgb<u8>) -> bool {
    let (l, r, u, d) = match symbol {
        "─" | "━" | "═" => (true, true, false, false),
        "╴" => (true, false, false, false),
        "╶" => (false, true, false, false),
        "│" | "┃" | "║" => (false, false, true, true),
        "┌" | "┏" | "╭" | "╔" => (false, true, false, true),
        "┐" | "┓" | "╮" | "╗" => (true, false, false, true),
        "└" | "┗" | "╰" | "╚" => (false, true, true, false),
        "┘" | "┛" | "╯" | "╝" => (true, false, true, false),
        "├" | "┣" | "╠" => (false, true, true, true),
        "┤" | "┫" | "╣" => (true, false, true, true),
        "┬" | "┳" | "╦" => (true, true, false, true),
        "┴" | "┻" | "╩" => (true, true, true, false),
        "┼" | "╋" | "╬" => (true, true, true, true),
        "▁" => {
            fill(img, x, y + HEIGHT - 3, WIDTH, 3, fg);
            return true;
        }
        "▔" => {
            fill(img, x, y, WIDTH, 3, fg);
            return true;
        }
        "▀" => {
            fill(img, x, y, WIDTH, HEIGHT / 2, fg);
            return true;
        }
        "▏" => {
            fill(img, x, y, 1, HEIGHT, fg);
            return true;
        }
        "▕" => {
            fill(img, x + WIDTH - 1, y, 1, HEIGHT, fg);
            return true;
        }
        _ => return false,
    };
    if l {
        fill(img, x, y + HEIGHT / 2, WIDTH / 2 + 2, 2, fg);
    }
    if r {
        fill(img, x + WIDTH / 2, y + HEIGHT / 2, WIDTH - WIDTH / 2, 2, fg);
    }
    if u {
        fill(img, x + WIDTH / 2, y, 2, HEIGHT / 2 + 2, fg);
    }
    if d {
        fill(
            img,
            x + WIDTH / 2,
            y + HEIGHT / 2,
            2,
            HEIGHT - HEIGHT / 2,
            fg,
        );
    }
    true
}

fn glyphs<F: Font>(
    img: &mut RgbImage,
    font: &impl ScaleFont<F>,
    cell: &Cell,
    origin: (u32, u32),
    w: u32,
    fg: Rgb<u8>,
) {
    let (x, y) = origin;
    let base = y + BASELINE;
    let mut pen = x as f32;
    for ch in cell.text.chars() {
        let id = font.glyph_id(ch);
        let id = if id.0 == 0 { font.glyph_id('�') } else { id };
        let adv = font.h_advance(id);
        let start = if adv == 0.0 { x as f32 } else { pen };
        let glyph = id.with_scale_and_position(font.scale(), point(start, base as f32));
        if let Some(outline) = font.outline_glyph(glyph) {
            let bbox = outline.px_bounds();
            outline.draw(|gx, gy, coverage| {
                let py = bbox.min.y as i32 + gy as i32;
                let shear = if cell.style.italic {
                    ((base as i32 - py) as f32 * 0.2).round() as i32
                } else {
                    0
                };
                let px = bbox.min.x as i32 + gx as i32 + shear;
                for dx in 0..=i32::from(cell.style.bold) {
                    if let (Ok(px), Ok(py)) = (u32::try_from(px + dx), u32::try_from(py))
                        && (x..x + w).contains(&px)
                        && (y..y + HEIGHT).contains(&py)
                    {
                        let alpha = if dx == 0 { coverage } else { coverage * 0.375 };
                        let rgb = blend(*img.get_pixel(px, py), fg, alpha);
                        img.put_pixel(px, py, rgb);
                    }
                }
            });
        }
        pen += adv;
    }
}

/// Save one production buffer or terminal grid as a PNG, without diff panels.
/// Cropping keeps one existing cell of paper between the content and each edge.
pub fn write_capture_png(
    grid: &Grid,
    path: impl AsRef<Path>,
    trim: bool,
) -> image::ImageResult<()> {
    let invalid = |msg| io::Error::new(io::ErrorKind::InvalidInput, msg);
    if grid.cols == 0
        || grid.rows == 0
        || grid.cols.saturating_mul(grid.rows) > 40_000_000 / (WIDTH * HEIGHT) as usize
    {
        return Err(invalid("invalid PNG grid size".into()).into());
    }
    let cells = grid.cells().map_err(invalid)?;
    let font = FontRef::try_from_slice(MONO).map_err(io::Error::other)?;
    let panel = make_panel(grid, font.clone());
    let font = font.as_scaled(PxScale::from(
        SIZE * font.height_unscaled() / font.units_per_em().expect("Noto Sans Mono em"),
    ));
    let (left, top, right, bottom) = bounds(&cells, &panel, trim);
    let mut img = RgbImage::from_pixel(
        (right - left) as u32 * WIDTH,
        (bottom - top) as u32 * HEIGHT,
        panel.bg,
    );
    for (row, cells) in cells[top..bottom].iter().enumerate() {
        let y = row as u32 * HEIGHT;
        let line = &cells[left..right];
        for (col, cell) in line.iter().enumerate() {
            fill(
                &mut img,
                col as u32 * WIDTH,
                y,
                WIDTH,
                HEIGHT,
                panel.colors(cell).1,
            );
        }
        for (col, cell) in line.iter().enumerate().filter(|(_, c)| !c.continuation) {
            let x = col as u32 * WIDTH;
            let span = 1 + line[col + 1..]
                .iter()
                .take_while(|c| c.continuation)
                .count() as u32;
            let fg = panel.colors(cell).0;
            let w = WIDTH * span;
            if !bars(&mut img, &cell.text, x, y, fg) {
                glyphs(&mut img, &font, cell, (x, y), w, fg);
            }
            if cell.style.underline {
                fill(&mut img, x, y + BASELINE + 2, w, 2, fg);
            }
            if cell.style.strike {
                fill(&mut img, x, y + HEIGHT / 2, w, 1, fg);
            }
        }
    }
    img.save_with_format(path, image::ImageFormat::Png)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{Color, Style};
    use ratatui::{buffer::Buffer, layout::Rect};

    #[test]
    fn crop_keeps_a_cell_of_padding_and_the_wide_tail() {
        let mut buffer = Buffer::empty(Rect::new(0, 0, 12, 8));
        buffer[(4, 3)].set_symbol("界");
        let grid = Grid::from_buffer(&buffer, "dark");
        let font = FontRef::try_from_slice(MONO).unwrap();
        let panel = make_panel(&grid, font);
        assert_eq!(bounds(&grid.cells().unwrap(), &panel, true), (3, 2, 7, 5));
        assert_eq!(bounds(&grid.cells().unwrap(), &panel, false), (0, 0, 12, 8));
    }

    #[test]
    fn trim_treats_reversed_blank_cells_as_paint() {
        let mut grid = Grid::from_buffer(&Buffer::empty(Rect::new(0, 0, 6, 6)), "dark");
        grid.styles.push(Style {
            fg: Color::Rgb(255, 255, 255),
            reverse: true,
            ..Style::default()
        });
        grid.lines[4] = vec![
            crate::Run("   ".into(), 0),
            crate::Run(" ".into(), 1),
            crate::Run("  ".into(), 0),
        ];
        let panel = make_panel(&grid, FontRef::try_from_slice(MONO).unwrap());
        assert_eq!(bounds(&grid.cells().unwrap(), &panel, true), (2, 3, 5, 6));
    }
}
