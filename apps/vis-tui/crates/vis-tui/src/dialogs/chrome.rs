use ratatui::buffer::{Buffer, CellDiffOption, CellWidth};
use ratatui::layout::{Position, Rect};
use ratatui::style::{Color, Modifier, Style};
use std::num::NonZeroU16;
use vis_tui_theme::{Palette, Theme};
use vis_tui_width::{ellipsize, graphemes, width, word_wrap};

pub type Chord<'a> = (&'a str, &'a str);
const HINT_SEPARATOR: &str = "  ·  ";

#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Metrics {
    pub width_ratio: f64,
    pub min_width: u16,
    pub max_width: u16,
    pub height_ratio: f64,
    pub min_height: u16,
    pub max_height: u16,
}

impl Default for Metrics {
    fn default() -> Self {
        Self::from(Theme::by_id(vis_tui_theme::DEFAULT_ID).expect("Built-in theme"))
    }
}

impl From<&Theme> for Metrics {
    fn from(theme: &Theme) -> Self {
        let metric = |role: &str| theme.widths[role];
        Self {
            width_ratio: metric("dialog-width-ratio"),
            min_width: metric("dialog-min-width") as u16,
            max_width: metric("dialog-max-width") as u16,
            height_ratio: metric("dialog-height-ratio"),
            min_height: metric("dialog-min-height") as u16,
            max_height: metric("dialog-max-height") as u16,
        }
    }
}

impl Metrics {
    pub fn default_width(self, cols: u16) -> usize {
        let terminal = cols.saturating_sub(4).max(40);
        let size = (f64::from(cols) * self.width_ratio) as u16;
        usize::from(
            size.max(self.min_width.min(terminal))
                .min(self.max_width)
                .min(terminal),
        )
        .saturating_sub(4)
        .max(1)
    }

    pub fn content_height(self, rows: u16, requested: Option<usize>) -> usize {
        let terminal = rows.saturating_sub(4).max(8);
        if let Some(requested) = requested {
            let max = usize::from(terminal.min(self.max_height))
                .saturating_sub(6)
                .max(1);
            requested.clamp(3.min(max), max)
        } else {
            let size = (f64::from(rows) * self.height_ratio) as u16;
            usize::from(
                size.max(self.min_height.min(terminal))
                    .min(self.max_height)
                    .min(terminal),
            )
            .saturating_sub(6)
            .max(1)
        }
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Chrome {
    #[default]
    Boxed,
    Flat,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct HostOptions {
    pub chrome: Chrome,
    pub content_width: Option<usize>,
    pub content_height: Option<usize>,
    pub fill_height: bool,
    /// A pane-local band. The anchor row is in physical terminal coordinates.
    pub region: Option<Region>,
    pub close_hover: bool,
    pub shadow_ink: Option<Color>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Region {
    pub anchor_row: Option<u16>,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Layout {
    pub bounds: Rect,
    pub footprint: Rect,
    pub content: Rect,
    pub hint_row: u16,
    pub close: Rect,
}

impl Layout {
    pub fn centered(self, count: usize) -> Rect {
        let count = u16::try_from(count).unwrap_or(u16::MAX);
        let offset = self.content.height.saturating_sub(count) / 2;
        Rect::new(
            self.content.x,
            self.content.y + offset,
            self.content.width,
            self.content.height - offset,
        )
    }

    pub fn inner(self) -> u16 {
        self.bounds.width.saturating_sub(2)
    }

    pub fn left(self) -> u16 {
        self.bounds.x
    }
}

fn golden_size(cols: u16, rows: u16, content_width: usize, content_height: usize) -> (u16, u16) {
    let h = content_height.saturating_add(6);
    let w = content_width
        .saturating_add(4)
        .max((h as f64 * 1.618) as usize);
    (
        w.max(40).min(usize::from(cols.saturating_sub(8).max(3))) as u16,
        h.max(7).min(usize::from(rows.saturating_sub(11).max(3))) as u16,
    )
}

pub fn measure_dialog(area: Rect, opts: HostOptions, metrics: Metrics) -> Layout {
    let cols = area.width;
    let rows = area.height;
    let cw = opts
        .content_width
        .unwrap_or_else(|| metrics.default_width(cols));
    let ch = if opts.content_width.is_some() && opts.content_height.is_some() {
        opts.content_height.unwrap_or(0)
    } else {
        metrics.content_height(rows, opts.content_height)
    };
    let (left, top, w, h) = if let Some(region) = opts.region {
        let (w, h) = golden_size(cols.saturating_add(8), rows.saturating_add(11), cw, ch);
        let w = w.min(cols.saturating_sub(5)).max(1);
        let h = h.min(rows.saturating_sub(2)).max(1);
        let last = i32::from(rows) - 2;
        let h32 = i32::from(h);
        let top = if let Some(anchor) = region.anchor_row {
            let anchor = i32::from(anchor) - i32::from(area.y);
            if anchor + h32 <= last {
                anchor + 1
            } else if anchor - h32 >= 1 {
                anchor - h32
            } else {
                (last - h32 + 1).max(1)
            }
        } else {
            i32::from((rows.saturating_sub(h) / 2).max(1))
        };
        (
            (cols.saturating_sub(w + 2) / 2).max(2),
            top.max(0) as u16,
            w,
            h,
        )
    } else {
        let (w, h) = golden_size(cols, rows, cw, ch);
        let pos_h = h.min(rows.saturating_sub(11).max(3));
        if opts.chrome == Chrome::Flat {
            (cols.saturating_sub(w) / 2, rows.saturating_sub(h) / 2, w, h)
        } else {
            (
                (cols.saturating_sub(w) / 2).saturating_sub(3).max(3),
                (rows.saturating_sub(pos_h) / 2).saturating_sub(2).max(2),
                w,
                h,
            )
        }
    };
    let (top, h) = if opts.fill_height {
        let margin = u16::from(rows >= 4);
        let shadow = u16::from(opts.chrome == Chrome::Boxed && rows > 1);
        (margin, rows.saturating_sub(2 * margin + shadow))
    } else {
        (top, h)
    };
    let left = area.x.saturating_add(left);
    let top = area.y.saturating_add(top);
    let bounds = Rect::new(left, top, w, h);
    let extra = u16::from(opts.chrome == Chrome::Boxed);
    let footprint = Rect::new(
        left,
        top,
        w.saturating_add(2 * extra),
        h.saturating_add(extra),
    )
    .intersection(area);
    let content = Rect::new(
        left.saturating_add(1),
        top.saturating_add(3),
        w.saturating_sub(2),
        h.saturating_sub(6).max(1),
    );
    let hint_row = top.saturating_add(h.saturating_sub(2));
    let close = if w >= 5 {
        Rect::new(bounds.right() - 4, top.saturating_add(extra), 3, 1).intersection(area)
    } else {
        Rect::ZERO
    };
    Layout {
        bounds,
        footprint,
        content,
        hint_row,
        close,
    }
}

pub fn render_dialog_host(
    area: Rect,
    buffer: &mut Buffer,
    title: &str,
    options: HostOptions,
    metrics: Metrics,
    palette: &dyn Palette,
) -> Layout {
    render_host_with_ink(area, buffer, title, options, metrics, palette, Color::Reset)
}

pub(super) fn render_host_with_ink(
    area: Rect,
    buffer: &mut Buffer,
    title: &str,
    options: HostOptions,
    metrics: Metrics,
    palette: &dyn Palette,
    ink: Color,
) -> Layout {
    let l = measure_dialog(area, options, metrics);
    let b = l.bounds;
    let mut p = Paint::new(buffer, area, palette);
    let border = p.ink("dialog-border", "dialog-bg");
    let initial = Style::default().fg(ink).bg(p.color("dialog-bg"));
    if options.chrome == Chrome::Boxed {
        let shadow = Style::default()
            .fg(options.shadow_ink.unwrap_or(ink))
            .bg(p.color("dialog-shadow"));
        if options.region.is_some() {
            let backdrop = Style::default().bg(p.color("terminal-bg"));
            p.fill(Rect::new(b.right(), b.top(), 2, 1), " ", backdrop);
            p.fill(Rect::new(b.left(), b.bottom(), 2, 1), " ", backdrop);
        }
        p.fill(
            Rect::new(
                b.right(),
                b.y.saturating_add(1),
                2,
                b.height.saturating_sub(1),
            ),
            " ",
            shadow,
        );
        p.fill(
            Rect::new(b.x.saturating_add(2), b.bottom(), b.width, 1),
            " ",
            shadow,
        );
    }
    p.fill(b, " ", initial);
    p.box_lines(b, border);
    let inner = b.width.saturating_sub(2);
    let title_row = l.close.y;
    if options.chrome == Chrome::Flat {
        if !title.is_empty() {
            let text = ellipsize(title, usize::from(inner.saturating_sub(6)));
            p.put(
                b.x.saturating_add(2),
                b.y,
                &format!(" {text} "),
                p.ink("dialog-title-bg", "dialog-bg")
                    .add_modifier(Modifier::BOLD),
            );
        }
    } else {
        let style = p.ink("dialog-border", "dialog-title-bg");
        p.fill(
            Rect::new(b.x.saturating_add(1), b.y.saturating_add(1), inner, 1),
            " ",
            style,
        );
        let title = ellipsize(title, usize::from(inner.saturating_sub(2)));
        let center = usize::from(inner).saturating_sub(width(&title)) / 2;
        p.put(
            b.x.saturating_add(1 + center as u16),
            b.y.saturating_add(1),
            &title,
            p.ink("dialog-title-fg", "dialog-title-bg")
                .add_modifier(Modifier::BOLD),
        );
        if b.height > 2 {
            p.separator(b, b.y + 2, border);
        }
        if b.height > 6 {
            p.separator(b, b.bottom() - 3, border);
        }
    }
    if !l.close.is_empty() {
        let style = if options.close_hover {
            p.ink("header-active-tab-fg", "close-button-hover-fg")
                .add_modifier(Modifier::BOLD)
        } else {
            p.ink("dialog-title-bg", "dialog-title-fg")
        };
        p.put(l.close.x, title_row, " ✕ ", style);
    }
    l
}

pub(super) struct Paint<'a> {
    pub(super) buffer: &'a mut Buffer,
    pub(super) clip: Rect,
    pub(super) palette: &'a dyn Palette,
}

impl<'a> Paint<'a> {
    pub(super) fn new(buffer: &'a mut Buffer, clip: Rect, palette: &'a dyn Palette) -> Self {
        let clip = clip.intersection(buffer.area);
        Self {
            buffer,
            clip,
            palette,
        }
    }

    pub(super) fn color(&self, role: &str) -> Color {
        self.palette.color(role).unwrap_or(Color::Reset)
    }

    pub(super) fn ink(&self, fg: &str, bg: &str) -> Style {
        Style::default().fg(self.color(fg)).bg(self.color(bg))
    }

    pub(super) fn fill(&mut self, area: Rect, symbol: &str, style: Style) {
        for pos in area.intersection(self.clip).positions() {
            let cell = &mut self.buffer[pos];
            cell.reset();
            cell.set_symbol(symbol).set_style(style);
        }
    }

    pub(super) fn put(&mut self, mut x: u16, y: u16, text: &str, style: Style) {
        if y < self.clip.top() || y >= self.clip.bottom() {
            return;
        }
        for (glyph, w) in graphemes(text) {
            if w == 0 {
                continue;
            }
            if x >= self.clip.right() {
                break;
            }
            let next = x.saturating_add(w as u16);
            if x >= self.clip.left() && next <= self.clip.right() {
                let c = &mut self.buffer[(x, y)];
                c.reset();
                c.set_symbol(glyph).set_style(style);
                let columns = w as u16;
                if glyph.cell_width() != columns {
                    c.set_diff_option(CellDiffOption::ForcedWidth(
                        NonZeroU16::new(columns).expect("Visible cell"),
                    ));
                }
                for trail in x + 1..next {
                    self.buffer[(trail, y)].reset();
                }
            }
            x = next;
        }
    }

    pub(super) fn box_lines(&mut self, b: Rect, style: Style) {
        if b.width < 2 || b.height < 2 {
            return;
        }
        let right = b.right() - 1;
        let bottom = b.bottom() - 1;
        for (x, y, glyph) in [
            (b.x, b.y, "┌"),
            (right, b.y, "┐"),
            (b.x, bottom, "└"),
            (right, bottom, "┘"),
        ] {
            self.put(x, y, glyph, style);
        }
        self.fill(Rect::new(b.x + 1, b.y, b.width - 2, 1), "─", style);
        self.fill(Rect::new(b.x + 1, bottom, b.width - 2, 1), "─", style);
        self.fill(Rect::new(b.x, b.y + 1, 1, b.height - 2), "│", style);
        self.fill(Rect::new(right, b.y + 1, 1, b.height - 2), "│", style);
    }

    pub(super) fn separator(&mut self, b: Rect, row: u16, style: Style) {
        if b.width < 2 {
            return;
        }
        self.put(b.x, row, "├", style);
        self.fill(Rect::new(b.x + 1, row, b.width - 2, 1), "─", style);
        self.put(b.right() - 1, row, "┤", style);
    }

    pub(super) fn hint_bar(&mut self, left: u16, row: u16, inner: u16, hints: &[Chord<'_>]) {
        let style = self.ink("dialog-hint", "dialog-bg");
        self.fill(Rect::new(left.saturating_add(1), row, inner, 1), " ", style);
        let available = usize::from(inner.saturating_sub(2));
        let hints = fit_hint_pairs(hints, available);
        let mut x = left.saturating_add(2 + ((available - hint_width(hints)) / 2) as u16);
        for (n, (key, action)) in hints.iter().copied().enumerate() {
            if n > 0 {
                self.put(x, row, HINT_SEPARATOR, style);
                x += width(HINT_SEPARATOR) as u16;
            }
            self.put(
                x,
                row,
                key,
                self.ink("dialog-hint-key", "dialog-bg")
                    .add_modifier(Modifier::BOLD),
            );
            x += width(key) as u16;
            self.put(
                x,
                row,
                &format!(" {action}"),
                style.add_modifier(Modifier::ITALIC),
            );
            x += 1 + width(action) as u16;
        }
    }

    pub(super) fn query(
        &mut self,
        area: Rect,
        text: &str,
        cursor: usize,
        placeholder: Option<&str>,
    ) -> Position {
        let x = area.x;
        let y = area.y;
        let budget = usize::from(area.width.saturating_sub(5).max(1));
        let cursor = cursor.min(text.chars().count());
        let offset = cursor.saturating_sub(budget - 1);
        let shown: String = text.chars().skip(offset).take(budget).collect();
        self.fill(
            Rect::new(x, y, area.width.saturating_sub(2).max(1), 1),
            " ",
            self.ink("dialog-fg", "dialog-bg"),
        );
        let hint = self.ink("dialog-hint", "dialog-bg");
        self.put(x, y, "> ", hint);
        if let Some(placeholder) = placeholder.filter(|_| text.is_empty()) {
            self.put(
                x.saturating_add(2),
                y,
                &ellipsize(placeholder, budget),
                hint,
            );
        } else {
            self.put(
                x.saturating_add(2),
                y,
                &shown,
                self.ink("dialog-fg", "dialog-bg"),
            );
        }
        Position::new(x.saturating_add(2 + (cursor - offset) as u16), y)
    }
}

pub fn hint_width(hints: &[Chord<'_>]) -> usize {
    hints
        .iter()
        .map(|(key, action)| width(key) + 1 + width(action))
        .sum::<usize>()
        + width(HINT_SEPARATOR) * hints.len().saturating_sub(1)
}

pub fn fit_hint_pairs<'a, 'b>(hints: &'a [Chord<'b>], columns: usize) -> &'a [Chord<'b>] {
    let mut used = 0;
    for (n, (key, action)) in hints.iter().copied().enumerate() {
        used += width(key) + 1 + width(action) + if n == 0 { 0 } else { width(HINT_SEPARATOR) };
        if used > columns {
            return &hints[..n];
        }
    }
    hints
}

pub fn keep_last_hint<'a>(hints: &[Chord<'a>], columns: usize) -> Vec<Chord<'a>> {
    let mut result = hints.to_vec();
    while result.len() > 1 && hint_width(&result) > columns {
        result.remove(result.len() - 2);
    }
    result
}

pub(super) fn footer_content_width(area: Rect, hints: &[Chord<'_>], minimum: usize) -> usize {
    (hint_width(hints) + 2)
        .max(minimum)
        .min(usize::from(area.width.saturating_sub(8).max(1)))
}

pub(super) fn wrap_width(area: Rect, metrics: Metrics, options: HostOptions) -> usize {
    let limits = measure_dialog(
        area,
        HostOptions {
            content_height: Some(3),
            ..options
        },
        metrics,
    );
    metrics
        .default_width(area.width)
        .saturating_sub(2)
        .min(usize::from(limits.bounds.width.saturating_sub(4)))
        .max(1)
}

pub(super) fn wrapped(lines: &[String], cols: usize) -> Vec<String> {
    lines
        .iter()
        .flat_map(|line| {
            if line.trim().is_empty() {
                vec![String::new()]
            } else {
                word_wrap(line, cols.max(1))
            }
        })
        .collect()
}

pub fn visible_window_start(index: usize, start: usize, page: usize, total: usize) -> usize {
    let start = start.min(total.saturating_sub(page));
    if index < start {
        index
    } else if index >= start.saturating_add(page) {
        index.saturating_sub(page.saturating_sub(1))
    } else {
        start
    }
}

pub fn page_selected_index(
    selectable_rows: &[usize],
    selected: usize,
    page: usize,
    forward: bool,
) -> usize {
    let visual = selectable_rows.get(selected).copied().unwrap_or(0);
    if forward {
        let target = visual.saturating_add(page);
        selectable_rows
            .iter()
            .position(|row| *row >= target)
            .unwrap_or(selectable_rows.len().saturating_sub(1))
    } else {
        let target = visual.saturating_sub(page);
        selectable_rows
            .iter()
            .rposition(|row| *row <= target)
            .unwrap_or(0)
    }
}
