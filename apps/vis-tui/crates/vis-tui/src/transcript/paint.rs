use ratatui::{
    buffer::{Buffer, CellDiffOption},
    layout::Rect,
    style::{Color, Modifier},
};
use vis_tui_text::{Style, StyledRun, graphemes, width};
use vis_tui_theme::{Palette, mix_color};

use super::Target;

pub(super) const PAPER: Style = Style::new("text-fg", "terminal-bg");
pub(super) const CODE: Style = vis_tui_text::CODE;
pub(super) const BUTTON: Style = Style::new("button-fg", "button-bg");

pub(super) const fn bold(base: Style) -> Style {
    Style { bold: true, ..base }
}

pub(super) const fn ink(base: Style, fg: &'static str) -> Style {
    Style { fg, ..base }
}

#[derive(Clone, Debug)]
pub(super) struct Row {
    pub fill: Option<(usize, usize, Style)>,
    pub activity_ink_carry: Option<&'static str>,
    pub source_width: Option<std::num::NonZeroU16>,
    pub runs: Vec<(usize, StyledRun)>,
    pub hits: Vec<(usize, usize, Target)>,
    /// Left column and width of the copyable content lane. Zero width excludes chrome.
    pub selection: (u16, u16),
    pub image: Option<super::images::ImageRow>,
    pub component: Option<(usize, super::rich::ComponentRow)>,
    pub spinner: Option<(usize, std::sync::Arc<super::status::LiveProgress>)>,
}

impl Row {
    pub fn new() -> Self {
        Self {
            fill: None,
            activity_ink_carry: None,
            source_width: None,
            runs: Vec::new(),
            hits: Vec::new(),
            selection: (0, 0),
            image: None,
            component: None,
            spinner: None,
        }
    }

    pub fn is_padding(&self) -> bool {
        self.runs.is_empty()
            && self.hits.is_empty()
            && self.image.is_none()
            && self.component.is_none()
            && self.spinner.is_none()
    }

    pub fn band(cols: usize, style: Style) -> Self {
        let mut row = Self::new();
        row.fill = Some((0, cols, style));
        row
    }

    pub fn push(&mut self, col: usize, text: impl Into<String>, style: Style) -> usize {
        let run = StyledRun::new(text, style);
        let end = col + width(&run.text);
        self.runs.push((col, run));
        end
    }

    pub fn hit(&mut self, col: usize, width: usize, target: Target) {
        if width != 0 {
            self.hits.push((col, width, target));
        }
    }

    /// Most runs are adjacent. Overlaid headline and button runs replace earlier cells.
    pub fn text(&self) -> String {
        let mut text = String::new();
        self.append_text(&mut text);
        text
    }

    pub fn append_text(&self, text: &mut String) {
        let start = text.len();
        if let Some((cols, spinner)) = &self.spinner {
            text.extend(spinner.runs(0, *cols).map(|(s, _)| s));
            return;
        }
        if let Some((col, component)) = &self.component {
            text.extend(std::iter::repeat_n(' ', *col));
            text.push_str(component.text().trim_end());
            return;
        }
        let mut cells = Vec::new();
        for (start, run) in &self.runs {
            let mut col = *start;
            for (g, w) in graphemes(&run.text) {
                if w == 0 {
                    continue;
                }
                if cells.len() < col + w {
                    cells.resize(col + w, " ");
                }
                cells[col..col + w].fill("");
                cells[col] = g;
                col += w;
            }
        }
        text.extend(cells);
        text.truncate(start + text[start..].trim_end().len());
    }
}

pub(super) struct Painter<'a> {
    area: Rect,
    buffer: &'a mut Buffer,
    palette: &'a dyn Palette,
}

impl<'a> Painter<'a> {
    pub fn new(area: Rect, buffer: &'a mut Buffer, palette: &'a dyn Palette) -> Self {
        Self {
            area: area.intersection(buffer.area),
            buffer,
            palette,
        }
    }

    pub fn put(&mut self, col: usize, row: usize, text: &str, style: Style) {
        let color = |role| self.palette.color(role).unwrap_or(Color::Reset);
        let (fg, bg) = match style.bg {
            "table-head-band" => {
                let bg = self.palette.table_head_bg(color(CODE.bg));
                let ink = self.palette.contrast_ink(bg);
                let fg = if style.fg == "table-head-rule" {
                    mix_color(bg, ink, 0.55)
                } else {
                    ink
                };
                (fg, bg)
            }
            "table-zebra-band" => (color(style.fg), self.palette.zebra_bg(color(CODE.bg))),
            _ => (color(style.fg), color(style.bg)),
        };
        self.put_colors(col, row, text, fg, bg, style);
    }

    pub fn put_colors(
        &mut self,
        col: usize,
        row: usize,
        text: &str,
        fg: Color,
        bg: Color,
        style: Style,
    ) {
        let Some(y) = u16::try_from(row)
            .ok()
            .filter(|y| (self.area.top()..self.area.bottom()).contains(y))
        else {
            return;
        };
        let mut mods = Modifier::empty();
        mods.set(Modifier::BOLD, style.bold);
        mods.set(Modifier::ITALIC, style.italic);
        mods.set(Modifier::UNDERLINED, style.underline);
        mods.set(Modifier::CROSSED_OUT, style.strike);
        mods.set(Modifier::REVERSED, style.reverse);
        let mut at = col;
        for (symbol, w) in graphemes(text) {
            if w == 0 {
                continue;
            }
            if at + w > usize::from(self.area.right()) {
                break;
            }
            if at >= usize::from(self.area.left()) {
                let c = &mut self.buffer[(at as u16, y)];
                c.set_symbol(if symbol.chars().any(char::is_control) {
                    " "
                } else {
                    symbol
                });
                c.diff_option = CellDiffOption::ForcedWidth(
                    std::num::NonZeroU16::new(w as u16).expect("nonzero width"),
                );
                c.fg = fg;
                c.bg = bg;
                c.modifier = mods;
                for i in 1..w {
                    self.buffer[((at + i) as u16, y)].reset();
                }
            }
            at += w;
        }
    }

    pub fn fill(&mut self, col: usize, row: usize, cols: usize, style: Style) {
        self.put(
            col,
            row,
            &" ".repeat(cols.min(usize::from(self.area.width))),
            style,
        );
    }

    #[cfg(test)]
    pub fn row_at_time(&mut self, x: usize, y: usize, row: &Row, now: u64) {
        self.visible_row(x, y, row, now, false);
    }

    pub fn visible_row(&mut self, x: usize, y: usize, row: &Row, now: u64, clipped: bool) {
        if let Some((col, cols, style)) = row.fill {
            // A clipped Activity band inherits the bubble header ink, not the hidden heading.
            let style = match (clipped, row.activity_ink_carry) {
                (true, Some(fg)) => ink(style, fg),
                _ => style,
            };
            self.fill(x + col, y, cols, style);
        }
        for (col, run) in &row.runs {
            self.put(x + col, y, &run.text, run.style);
        }
        if let Some((cols, spinner)) = &row.spinner {
            let mut start = x;
            for (s, role) in spinner.runs(now, *cols) {
                self.put(start, y, &s, ink(PAPER, role));
                start += width(&s);
            }
        }
        if let Some((col, component)) = &row.component {
            component.paint(self, x + col, y, self.palette);
        }
    }
}
