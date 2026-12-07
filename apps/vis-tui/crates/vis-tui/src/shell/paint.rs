//! Draw cells with the same width rules as the layout.

use super::hit::HitMap;
use crate::composer::keymap::Keymap;
use ratatui::{
    buffer::Buffer,
    layout::{Position, Rect},
    style::{Color, Modifier, Style},
};
use vis_tui_theme::Palette;
use vis_tui_width::{TAB_WIDTH, graphemes};

pub fn colors(palette: &dyn Palette, fg: &str, bg: &str) -> Style {
    Style::new()
        .fg(palette.color(fg).unwrap_or(Color::Reset))
        .bg(palette.color(bg).unwrap_or(Color::Reset))
}

pub fn ink(palette: &dyn Palette, fg: &str) -> Style {
    colors(palette, fg, "terminal-bg")
}

pub fn fill(buf: &mut Buffer, area: Rect, symbol: &str, style: Style) {
    for pos in buf.area.intersection(area).positions() {
        let cell = &mut buf[pos];
        cell.reset();
        cell.set_symbol(symbol).set_style(style);
    }
}

pub fn row(area: Rect, n: u16) -> Rect {
    Rect::new(
        area.x,
        area.y.saturating_add(n),
        area.width,
        u16::from(n < area.height),
    )
}

pub fn text(buf: &mut Buffer, area: Rect, x: usize, value: &str, style: Style) {
    let mut col = x;
    if area.height == 0 || area.y < buf.area.y || area.y >= buf.area.bottom() {
        return;
    }
    let clip = area.intersection(buf.area);
    let safe = value.chars().any(|c| c != '\t' && c.is_control()).then(|| {
        value
            .chars()
            .map(|c| if c.is_control() && c != '\t' { '/' } else { c })
            .collect::<String>()
    });
    for (glyph, w) in graphemes(safe.as_deref().unwrap_or(value)) {
        let w = if glyph == "\t" {
            TAB_WIDTH - col % TAB_WIDTH
        } else {
            w
        };
        let screen_x = usize::from(area.x).saturating_add(col);
        if screen_x.saturating_add(w) > usize::from(clip.right()) {
            break;
        }
        if w != 0 && screen_x >= usize::from(clip.x) {
            // Ratatui does not use the same width table as the golden grids.
            let x = screen_x as u16;
            if glyph == "\t" {
                fill(buf, Rect::new(x, area.y, w as u16, 1), " ", style);
            } else {
                let c = &mut buf[(x, area.y)];
                c.reset();
                c.set_symbol(glyph).set_style(style);
                if w == 2 {
                    buf[(x + 1, area.y)].reset();
                }
            }
        }
        col = col.saturating_add(w);
    }
}

pub fn bold(style: Style) -> Style {
    style.add_modifier(Modifier::BOLD)
}

pub struct Chrome<'a> {
    pub hits: &'a mut HitMap,
    pub pointer: Option<Position>,
    pub palette: &'a dyn Palette,
    pub keymap: &'a Keymap,
}
