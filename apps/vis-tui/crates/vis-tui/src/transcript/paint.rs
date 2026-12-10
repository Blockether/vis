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
        let mut end = 0;
        let contiguous_ascii = self.runs.iter().all(|(col, run)| {
            let fits = *col >= end && run.text.is_ascii();
            end = col + run.text.len();
            fits
        });
        if contiguous_ascii {
            for (col, run) in &self.runs {
                // An empty run never extends the old cell array.
                if !run.text.is_empty() {
                    text.extend(std::iter::repeat_n(
                        ' ',
                        col.saturating_sub(text.len() - start),
                    ));
                    text.push_str(&run.text);
                }
            }
            text.truncate(start + text[start..].trim_end().len());
            return;
        }
        // Wide text can also be streamed as long as no run replaces cells.
        let mut used = 0;
        if self.runs.iter().all(|(col, run)| {
            if *col < used {
                return false;
            }
            for (g, w) in graphemes(&run.text) {
                if w == 0 {
                    continue;
                }
                text.extend(std::iter::repeat_n(' ', col.saturating_sub(used)));
                text.push_str(g);
                used = (*col).max(used) + w;
            }
            true
        }) {
            text.truncate(start + text[start..].trim_end().len());
            return;
        }
        text.truncate(start);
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

fn modifiers(style: Style) -> Modifier {
    let mut mods = Modifier::empty();
    mods.set(Modifier::BOLD, style.bold);
    mods.set(Modifier::ITALIC, style.italic);
    mods.set(Modifier::UNDERLINED, style.underline);
    mods.set(Modifier::CROSSED_OUT, style.strike);
    mods.set(Modifier::REVERSED, style.reverse);
    mods
}

fn paint_cell(
    cell: &mut ratatui::buffer::Cell,
    symbol: &str,
    width: usize,
    fg: Color,
    bg: Color,
    mods: Modifier,
) {
    cell.set_symbol(symbol);
    cell.diff_option = CellDiffOption::ForcedWidth(
        std::num::NonZeroU16::new(width as u16).expect("nonzero width"),
    );
    cell.fg = fg;
    cell.bg = bg;
    cell.modifier = mods;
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
        let (fg, bg) = self.colors(style);
        self.put_colors(col, row, text, fg, bg, style);
    }

    fn colors(&self, style: Style) -> (Color, Color) {
        let color = |role| self.palette.color(role).unwrap_or(Color::Reset);
        match style.bg {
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
        }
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
        let mods = modifiers(style);
        if text.is_ascii() {
            let left = col.max(usize::from(self.area.left()));
            let end = col
                .saturating_add(text.len())
                .min(usize::from(self.area.right()));
            if left < end {
                let offset = self.buffer.index_of(left as u16, y);
                let text = &text[left - col..end - col];
                for (i, cell) in self.buffer.content[offset..offset + text.len()]
                    .iter_mut()
                    .enumerate()
                {
                    let symbol = if text.as_bytes()[i].is_ascii_control() {
                        " "
                    } else {
                        &text[i..i + 1]
                    };
                    paint_cell(cell, symbol, 1, fg, bg, mods);
                }
            }
            return;
        }
        let mut at = col;
        for (symbol, w) in graphemes(text) {
            if w == 0 {
                continue;
            }
            if at + w > usize::from(self.area.right()) {
                break;
            }
            if at >= usize::from(self.area.left()) {
                let symbol = if symbol.chars().any(char::is_control) {
                    " "
                } else {
                    symbol
                };
                paint_cell(&mut self.buffer[(at as u16, y)], symbol, w, fg, bg, mods);
                for i in 1..w {
                    self.buffer[((at + i) as u16, y)].reset();
                }
            }
            at += w;
        }
    }

    pub fn fill(&mut self, col: usize, row: usize, cols: usize, style: Style) {
        let left = col.max(usize::from(self.area.left()));
        let cols = cols.min(usize::from(self.area.width));
        let end = col.saturating_add(cols).min(usize::from(self.area.right()));
        if left >= end
            || !(usize::from(self.area.top())..usize::from(self.area.bottom())).contains(&row)
        {
            return;
        }
        let offset = self.buffer.index_of(left as u16, row as u16);
        let (fg, bg) = self.colors(style);
        let mods = modifiers(style);
        for cell in &mut self.buffer.content[offset..offset + end - left] {
            paint_cell(cell, " ", 1, fg, bg, mods);
        }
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn searchable_cells_preserve_wide_text_and_overlays() {
        let mut row = Row::new();
        row.push(2, "界a", PAPER);
        row.push(7, "é👪 ", PAPER);
        assert_eq!(row.text(), "  界a  é👪");

        row.push(3, "b", PAPER);
        assert_eq!(row.text(), "  界ba  é👪");
        let mut rows = String::from("prefix");
        row.append_text(&mut rows);
        assert_eq!(rows, "prefix  界ba  é👪");
    }
}
