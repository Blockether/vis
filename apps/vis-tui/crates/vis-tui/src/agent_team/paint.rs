use ratatui::{
    buffer::Buffer,
    layout::Rect,
    style::{Color, Modifier, Style},
};
use vis_tui_theme::Palette;
use vis_tui_width::{graphemes, width};

pub(super) fn color(p: &dyn Palette, role: &str) -> Color {
    p.color(role).unwrap_or(Color::Reset)
}

pub(super) fn legible(p: &dyn Palette, ink: Color, bg: Color) -> Color {
    p.legible_ink(ink, bg)
}

pub(super) fn ink(fg: Color, bg: Color) -> Style {
    Style::new().fg(fg).bg(bg)
}
pub(super) const BOLD: Modifier = Modifier::BOLD;
pub(super) const LINK: Modifier = Modifier::UNDERLINED;

pub(super) struct Paint<'a> {
    pub buffer: &'a mut Buffer,
    pub area: Rect,
    pub palette: &'a dyn Palette,
}

impl Paint<'_> {
    pub fn color(&self, role: &str) -> Color {
        color(self.palette, role)
    }
    pub fn style(&self, fg: &str, bg: &str) -> Style {
        ink(self.color(fg), self.color(bg))
    }

    pub fn text(&mut self, mut x: i32, y: i32, text: &str, style: Style) {
        let Ok(y) = u16::try_from(y) else { return };
        if y >= self.area.height {
            return;
        }
        let y = self.area.y.saturating_add(y);
        for (glyph, cols) in graphemes(text) {
            if cols == 0 {
                continue;
            }
            if x + cols as i32 > i32::from(self.area.width) {
                break;
            }
            if let Ok(local_x) = u16::try_from(x) {
                let xx = self.area.x.saturating_add(local_x);
                if let Some(cell) = self.buffer.cell_mut((xx, y)) {
                    cell.reset();
                    cell.set_symbol(glyph).set_style(style);
                }
                if cols == 2
                    && let Some(cell) = self.buffer.cell_mut((xx + 1, y))
                {
                    cell.reset();
                }
            }
            x += cols as i32;
        }
    }

    /// Paint text with inline Markdown sentinels over `base`; inline code takes `code`.
    pub fn marked(&mut self, mut x: i32, y: i32, text: &str, base: Style, code: Style) {
        let mark = vis_tui_text::Style::new("", "");
        let code_mark = vis_tui_text::Style::new("code", "");
        for run in vis_tui_text::ansi::inline_runs(text, mark, code_mark) {
            let mut style = if run.style.fg == "code" { code } else { base };
            for (on, m) in [
                (run.style.bold, Modifier::BOLD),
                (run.style.italic, Modifier::ITALIC),
                (run.style.strike, Modifier::CROSSED_OUT),
                (run.style.underline, Modifier::UNDERLINED),
            ] {
                if on {
                    style = style.add_modifier(m);
                }
            }
            self.text(x, y, &run.text, style);
            x += width(&run.text) as i32;
        }
    }

    pub fn fill(&mut self, x: i32, y: i32, cols: i32, rows: i32, style: Style) {
        let begin = x.max(0);
        let end = (x + cols).min(i32::from(self.area.width));
        if end <= begin {
            return;
        }
        let spaces = " ".repeat((end - begin) as usize);
        for row in y.max(0)..(y + rows).min(i32::from(self.area.height)) {
            self.text(begin, row, &spaces, style);
        }
    }
}
