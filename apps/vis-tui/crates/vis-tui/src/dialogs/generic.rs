use super::chrome::{
    Chrome, HostOptions, Layout, Metrics, Paint, measure_dialog, render_dialog_host, wrap_width,
    wrapped,
};
use super::picker::scrollbar;
use super::{DialogResult, Key, Painted, Pointer, PointerKind};
use ratatui::{
    buffer::Buffer,
    layout::{Position, Rect},
    style::Modifier,
};
use vis_tui_text::table::{self, Border};
use vis_tui_theme::Palette;
use vis_tui_width::{ellipsize, width};

#[derive(Clone, Debug, Default, PartialEq)]
pub struct TextInput {
    pub label: String,
    pub body: Vec<String>,
    pub text: String,
    pub mask: Option<char>,
    pub(super) cursor: usize,
}

impl TextInput {
    pub fn new(label: impl Into<String>, text: impl Into<String>) -> Self {
        let text = text.into();
        let cursor = text.chars().count();
        Self {
            label: label.into(),
            text,
            cursor,
            ..Self::default()
        }
    }

    pub(super) fn key(&mut self, key: Key) -> Option<DialogResult> {
        match key {
            Key::Escape => return Some(DialogResult::Cancelled),
            Key::Enter => return Some(DialogResult::Text(self.text.trim().to_owned())),
            Key::Left => self.cursor = self.cursor.saturating_sub(1),
            Key::Right => self.cursor = (self.cursor + 1).min(self.text.chars().count()),
            Key::Char {
                ch,
                ctrl: false,
                alt: false,
            } => self.insert(&ch.to_string()),
            Key::Paste(text) => self.insert(&text),
            Key::Backspace if self.cursor > 0 => {
                let end = offset(&self.text, self.cursor);
                self.cursor -= 1;
                self.text
                    .replace_range(offset(&self.text, self.cursor)..end, "");
            }
            _ => {}
        }
        None
    }

    fn insert(&mut self, text: &str) {
        self.text.insert_str(offset(&self.text, self.cursor), text);
        self.cursor += text.chars().count();
    }

    pub(super) fn render(
        &self,
        area: Rect,
        buffer: &mut Buffer,
        title: &str,
        mut host: HostOptions,
        metrics: Metrics,
        palette: &dyn Palette,
    ) -> Painted {
        if host.chrome == Chrome::Flat {
            host.content_height = None;
        } else {
            host.content_height = Some(
                4 + usize::from(!self.body.is_empty())
                    + wrapped(&self.body, wrap_width(area, metrics, host)).len(),
            );
        }
        let l = render_dialog_host(area, buffer, title, host, metrics, palette);
        let text_w = usize::from(l.inner().saturating_sub(2).max(1));
        let mut lines = wrapped(&self.body, text_w);
        let gap = usize::from(!lines.is_empty());
        let content = l.centered(4 + gap + lines.len());
        let max_body = usize::from(content.height).saturating_sub(4 + gap);
        if lines.len() > max_body {
            lines.truncate(max_body.saturating_sub(1));
            lines.push("...".into());
        }
        let label_row = content.y.saturating_add((lines.len() + gap) as u16);
        let mut p = Paint::new(buffer, area, palette);
        let input = self.mask.map_or_else(
            || self.text.clone(),
            |ch| ch.to_string().repeat(self.text.chars().count()),
        );
        let cursor = p.query(
            Rect::new(
                content.x.saturating_add(1),
                label_row.saturating_add(1),
                content.width,
                1,
            ),
            &input,
            self.cursor,
            None,
        );
        for (i, line) in lines.iter().enumerate() {
            body_line(&mut p, content, content.y.saturating_add(i as u16), line);
        }
        body_line(&mut p, content, label_row, &self.label);
        p.hint_bar(
            l.left(),
            l.hint_row,
            l.inner(),
            &[("<-/->", "move"), ("Enter", "confirm"), ("Esc", "cancel")],
        );
        Painted::with(l, Some(cursor))
    }
}

fn offset(text: &str, cursor: usize) -> usize {
    text.char_indices()
        .nth(cursor)
        .map_or(text.len(), |(i, _)| i)
}

fn body_line(p: &mut Paint<'_>, content: Rect, y: u16, text: &str) {
    let normal = p.ink("dialog-fg", "dialog-bg");
    p.fill(Rect::new(content.x, y, content.width, 1), " ", normal);
    p.put(
        content.x.saturating_add(1),
        y,
        &ellipsize(text, usize::from(content.width.saturating_sub(2).max(1))),
        normal,
    );
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct Confirm {
    pub message: Vec<String>,
    pub no: bool,
}

impl Confirm {
    pub(super) fn key(&mut self, key: Key) -> Option<DialogResult> {
        match key {
            Key::Escape => return Some(DialogResult::Cancelled),
            Key::Enter => return Some(DialogResult::Confirmed(!self.no)),
            Key::Char { ch: 'y' | 'Y', .. } => return Some(DialogResult::Confirmed(true)),
            Key::Char { ch: 'n' | 'N', .. } => return Some(DialogResult::Confirmed(false)),
            Key::Left => self.no = false,
            Key::Right => self.no = true,
            Key::Tab => self.no = !self.no,
            _ => {}
        }
        None
    }

    pub(super) fn render(
        &self,
        area: Rect,
        buffer: &mut Buffer,
        title: &str,
        mut host: HostOptions,
        metrics: Metrics,
        palette: &dyn Palette,
    ) -> Painted {
        let requested = wrapped(&self.message, wrap_width(area, metrics, host)).len() + 2;
        host.content_height = Some(requested);
        let l = render_dialog_host(area, buffer, title, host, metrics, palette);
        let content = l.centered(requested);
        let lines = wrapped(&self.message, usize::from(l.inner().saturating_sub(2)));
        let mut p = Paint::new(buffer, area, palette);
        let normal = p.ink("dialog-fg", "dialog-bg");
        for (i, line) in lines.iter().take(usize::from(content.height)).enumerate() {
            let y = content.y.saturating_add(i as u16);
            let x = content
                .x
                .saturating_add(content.width.saturating_sub(width(line) as u16) / 2);
            p.fill(Rect::new(content.x, y, content.width, 1), " ", normal);
            p.put(x, y, line, normal);
        }
        let row = content.y.saturating_add((lines.len() + 1) as u16);
        let start = content
            .x
            .saturating_add(content.width.saturating_sub(14) / 2);
        p.fill(Rect::new(content.x, row, content.width, 1), " ", normal);
        super::components::paint_action_button(
            &mut p,
            Position::new(start, row),
            "Yes",
            super::components::ActionButton {
                primary: true,
                focused: !self.no,
            },
        );
        super::components::paint_action_button(
            &mut p,
            Position::new(start.saturating_add(9), row),
            "No",
            super::components::ActionButton {
                primary: false,
                focused: self.no,
            },
        );
        p.hint_bar(
            l.left(),
            l.hint_row,
            l.inner(),
            &[("<-/->", "switch"), ("Enter", "confirm"), ("Esc", "cancel")],
        );
        Painted::with(l, Some(Position::ORIGIN))
    }
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct TextView {
    pub lines: Vec<String>,
    pub refresh: bool,
    pub tail: bool,
    pub following: bool,
    /// A tall, verbatim view instead of the compact line dialog.
    pub viewer: bool,
    pub scroll: usize,
    mode: ViewMode,
    drag: bool,
}

#[derive(Clone, Debug, Default, PartialEq)]
enum ViewMode {
    #[default]
    Text,
    Log,
    Markdown(String),
}

impl TextView {
    pub fn new(lines: Vec<String>, refresh: bool, tail: bool) -> Self {
        Self {
            lines,
            refresh,
            tail,
            following: tail,
            ..Self::default()
        }
    }

    pub fn verbatim(text: &str) -> Self {
        Self {
            viewer: true,
            lines: text.lines().map(str::to_owned).collect(),
            ..Self::default()
        }
    }

    pub fn log(lines: Vec<String>, refresh: bool, tail: bool) -> Self {
        Self {
            mode: ViewMode::Log,
            ..Self::new(lines, refresh, tail)
        }
    }

    pub fn markdown(text: impl Into<String>) -> Self {
        Self {
            mode: ViewMode::Markdown(text.into()),
            viewer: true,
            ..Self::default()
        }
    }

    fn markdown_rows(&self, columns: usize) -> Vec<vis_tui_text::markdown::Line> {
        use vis_tui_text::markdown::{Options, layout};
        let ViewMode::Markdown(text) = &self.mode else {
            return Vec::new();
        };
        layout(
            text,
            columns,
            Options {
                justify: false,
                ..Options::default()
            },
        )
    }

    fn geometry(
        &self,
        area: Rect,
        mut host: HostOptions,
        metrics: Metrics,
    ) -> (HostOptions, Rect, Vec<String>, usize) {
        host.content_height = Some(if self.viewer {
            usize::from(area.height.saturating_sub(8).max(12))
        } else {
            self.lines.len().max(8)
        });
        let l = measure_dialog(area, host, metrics);
        let lines = wrapped(
            &self.lines,
            usize::from(
                l.inner()
                    .saturating_sub(if self.viewer { 3 } else { 2 })
                    .max(1),
            ),
        );
        let content = if self.viewer {
            l.content
        } else {
            l.centered(lines.len())
        };
        let max = lines.len().saturating_sub(usize::from(content.height));
        (host, content, lines, max)
    }

    pub(super) fn key(
        &mut self,
        area: Rect,
        host: HostOptions,
        metrics: Metrics,
        key: Key,
    ) -> ViewOutcome {
        let (_, mut content, _, mut max) = self.geometry(area, host, metrics);
        if self.mode == ViewMode::Log {
            content = Rect::new(
                area.x,
                area.y.saturating_add(1),
                area.width,
                area.height.saturating_sub(2).max(1),
            );
            max = self.lines.len().saturating_sub(usize::from(content.height));
        } else if matches!(self.mode, ViewMode::Markdown(_)) {
            let budget = usize::from(content.width.saturating_sub(3).max(1));
            max = self
                .markdown_rows(budget)
                .len()
                .saturating_sub(usize::from(content.height));
        }
        let current = if self.following {
            max
        } else {
            self.scroll.min(max)
        };
        let page = content.height as isize;
        let delta = match key {
            Key::Escape => return ViewOutcome::Close,
            Key::Enter if !self.viewer => return ViewOutcome::Close,
            Key::Up => -1,
            Key::Down => 1,
            Key::PageUp => -page,
            Key::PageDown => page,
            Key::Home if !self.viewer => {
                self.following = false;
                self.scroll = 0;
                return ViewOutcome::Stay;
            }
            Key::End if !self.viewer => {
                self.following = self.tail;
                self.scroll = max;
                return ViewOutcome::Stay;
            }
            Key::Char { ch: 'r' | 'R', .. } if self.refresh => {
                self.following = self.tail;
                return ViewOutcome::Refresh;
            }
            Key::Pointer(Pointer {
                kind: PointerKind::Wheel(delta),
                ..
            }) if !self.viewer => delta,
            Key::Pointer(Pointer { point, kind }) if self.mode == ViewMode::Log => {
                let track = Rect::new(
                    content.right().saturating_sub(1),
                    content.y,
                    1,
                    content.height,
                );
                match kind {
                    PointerKind::Up => self.drag = false,
                    PointerKind::Down if max > 0 && track.contains(point) => {
                        self.drag = true;
                        self.seek_track(content, point.y, max);
                    }
                    PointerKind::Drag if self.drag => self.seek_track(content, point.y, max),
                    _ => {}
                }
                return ViewOutcome::Stay;
            }
            _ => return ViewOutcome::Stay,
        };
        self.following = false;
        self.scroll = current.saturating_add_signed(delta).min(max);
        ViewOutcome::Stay
    }

    fn seek_track(&mut self, content: Rect, row: u16, max: usize) {
        let track = usize::from(content.height.saturating_sub(1).max(1));
        let offset = usize::from(row.saturating_sub(content.y)).min(track);
        self.following = false;
        self.scroll = (max.saturating_mul(offset) + track / 2) / track;
    }

    pub(super) fn render(
        &self,
        area: Rect,
        buffer: &mut Buffer,
        title: &str,
        host: HostOptions,
        metrics: Metrics,
        palette: &dyn Palette,
    ) -> Painted {
        if self.mode == ViewMode::Log {
            return self.render_log(area, buffer, title, palette);
        }
        let (host, content, lines, max) = self.geometry(area, host, metrics);
        let l = render_dialog_host(area, buffer, title, host, metrics, palette);
        let mut p = Paint::new(buffer, area, palette);
        if matches!(self.mode, ViewMode::Markdown(_)) {
            return self.render_markdown(&mut p, l);
        }
        let start = if self.following {
            max
        } else {
            self.scroll.min(max)
        };
        if self.viewer {
            p.fill(content, " ", p.ink("dialog-fg", "dialog-bg"));
        }
        for (i, line) in lines
            .iter()
            .skip(start)
            .take(usize::from(content.height))
            .enumerate()
        {
            body_line(&mut p, content, content.y.saturating_add(i as u16), line);
        }
        scrollbar(&mut p, content, lines.len(), start, self.viewer);
        let mut hints = vec![("↑/↓", "scroll")];
        if self.viewer {
            hints.push(("Esc", "close"));
        } else {
            hints.push(("PgUp/PgDn", "page"));
            if self.refresh {
                hints.push(("r", if self.following { "tailing" } else { "refresh" }));
            }
            hints.push(("Enter/Esc", "close"));
        }
        p.hint_bar(l.left(), l.hint_row, l.inner(), &hints);
        Painted::with(l, Some(Position::ORIGIN))
    }

    fn render_log(
        &self,
        area: Rect,
        buffer: &mut Buffer,
        title: &str,
        palette: &dyn Palette,
    ) -> Painted {
        let mut p = Paint::new(buffer, area, palette);
        let body = Rect::new(
            area.x,
            area.y.saturating_add(1),
            area.width,
            area.height.saturating_sub(2).max(1),
        );
        let title_style = p.ink("dialog-title-fg", "dialog-title-bg");
        let page = usize::from(body.height);
        let total = self.lines.len();
        let max = total.saturating_sub(page);
        let start = if self.following {
            max
        } else {
            self.scroll.min(max)
        };
        p.fill(area, " ", p.ink("text-fg", "terminal-bg"));
        p.fill(body, " ", p.ink("code-block-fg", "code-block-bg"));
        p.fill(Rect::new(area.x, area.y, area.width, 1), " ", title_style);
        let tag = if self.following {
            "  ● tailing  ".to_owned()
        } else {
            format!("  {}/{}  ", (start + page).min(total), total)
        };
        let at = area.right().saturating_sub(width(&tag) as u16).max(area.x);
        p.put(
            area.x.saturating_add(1),
            area.y,
            &ellipsize(
                &format!(" {title}"),
                usize::from(at.saturating_sub(area.x + 1).max(1)),
            ),
            title_style,
        );
        p.put(at, area.y, &tag, title_style);
        for (i, line) in self.lines.iter().skip(start).take(page).enumerate() {
            paint_runs(
                &mut p,
                Position::new(body.x, body.y.saturating_add(i as u16)),
                line,
                vis_tui_text::CODE,
                usize::from(body.width),
            );
        }
        scrollbar(&mut p, body, total, start, false);
        let mut hints = vec![
            ("↑/↓", "scroll"),
            ("PgUp/PgDn", "page"),
            ("Home/End", "jump"),
        ];
        if self.refresh {
            hints.push(("r", if self.following { "tailing" } else { "refresh" }));
        }
        hints.push(("Enter/Esc", "close"));
        p.hint_bar(
            area.x,
            area.bottom().saturating_sub(1),
            area.width.saturating_sub(1),
            &hints,
        );
        Painted {
            cursor: None,
            footprint: area,
            close: Rect::ZERO,
        }
    }

    fn render_markdown(&self, p: &mut Paint<'_>, l: Layout) -> Painted {
        let budget = usize::from(l.inner().saturating_sub(3).max(1));
        let lines = self.markdown_rows(budget);
        let page = usize::from(l.content.height);
        let start = self.scroll.min(lines.len().saturating_sub(page));
        p.fill(l.content, " ", p.ink("dialog-fg", "dialog-bg"));
        for (i, line) in lines.iter().skip(start).take(page).enumerate() {
            let mut x = l.content.x.saturating_add(1);
            let y = l.content.y.saturating_add(i as u16);
            for run in &line.runs {
                let role = if run.style.code || run.style.link || run.style.marker {
                    "dialog-hint-key"
                } else if run.style.dim || run.style.quote {
                    "dialog-hint"
                } else {
                    "dialog-fg"
                };
                let style = vis_tui_text::Style {
                    bold: run.style.bold,
                    italic: run.style.italic,
                    ..vis_tui_text::Style::new(role, "dialog-bg")
                };
                paint_runs(
                    p,
                    Position::new(x, y),
                    &run.text,
                    style,
                    usize::from(l.content.right().saturating_sub(x)),
                );
                x = x.saturating_add(width(&vis_tui_text::ansi::strip_sgr(&run.text)) as u16);
            }
        }
        scrollbar(p, l.content, lines.len(), start, true);
        p.hint_bar(
            l.left(),
            l.hint_row,
            l.inner(),
            &[("↑/↓", "scroll"), ("Esc", "close")],
        );
        Painted::with(l, Some(Position::ORIGIN))
    }
}

fn paint_runs(
    p: &mut Paint<'_>,
    at: Position,
    text: &str,
    base: vis_tui_text::Style,
    columns: usize,
) {
    let mut x = at.x;
    let mut remaining = columns;
    for run in vis_tui_text::ansi::styled_runs(text, base, base) {
        let n = width(&run.text);
        let mut style = p.ink(run.style.fg, run.style.bg);
        if run.style.bold {
            style = style.add_modifier(Modifier::BOLD);
        }
        if run.style.italic {
            style = style.add_modifier(Modifier::ITALIC);
        }
        let shown = vis_tui_width::truncate_columns(&run.text, remaining);
        p.put(x, at.y, &shown, style);
        remaining = remaining.saturating_sub(n);
        if remaining == 0 {
            break;
        }
        x = x.saturating_add(n as u16);
    }
}

pub(super) enum ViewOutcome {
    Stay,
    Close,
    Refresh,
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct Table {
    pub grid: Vec<Vec<String>>,
    pub selected: usize,
    pub column: usize,
    pub sort: Option<(usize, bool)>,
}

const TABLE_HINTS: &[super::Chord<'_>] = &[
    ("↑/↓", "row"),
    ("PgUp/PgDn", "page"),
    ("←/→", "col"),
    ("Enter", "sort"),
    ("Esc", "close"),
];

impl Table {
    pub fn from_csv(csv: &str) -> Self {
        Self {
            grid: table::parse_csv(csv),
            ..Self::default()
        }
    }

    fn geometry(
        &self,
        area: Rect,
        mut host: HostOptions,
        metrics: Metrics,
    ) -> (HostOptions, Layout, Vec<Vec<String>>, usize) {
        let mut sizing = self.grid.clone();
        if let Some(head) = sizing.first_mut() {
            for cell in head {
                *cell = format!("▸{cell} ↑");
            }
        }
        host.content_width = Some(super::chrome::footer_content_width(
            area,
            TABLE_HINTS,
            table::csv_natural_width(&sizing),
        ));
        host.content_height = Some(
            metrics
                .content_height(area.height, None)
                .min(4 + self.total().max(1)),
        );
        let l = measure_dialog(area, host, metrics);
        let page = usize::from(l.content.height.saturating_sub(4).max(1));
        (host, l, sizing, page)
    }

    fn total(&self) -> usize {
        self.grid.len().saturating_sub(1)
    }

    fn data(&self) -> Vec<Vec<String>> {
        let rows = self.grid.get(1..).unwrap_or_default();
        self.sort.map_or_else(
            || rows.to_vec(),
            |(index, desc)| table::sort_csv_rows(rows, index, desc),
        )
    }

    pub(super) fn key(
        &mut self,
        area: Rect,
        host: HostOptions,
        metrics: Metrics,
        key: Key,
    ) -> Option<DialogResult> {
        let total = self.total();
        let max = total.saturating_sub(1);
        let page = self.geometry(area, host, metrics).3 as isize;
        match key {
            Key::Escape => return Some(DialogResult::Cancelled),
            Key::Up => self.selected = self.selected.saturating_sub(1),
            Key::Down => self.selected = (self.selected + 1).min(max),
            Key::PageUp => self.selected = self.selected.saturating_add_signed(-page),
            Key::PageDown => self.selected = self.selected.saturating_add_signed(page).min(max),
            Key::Home => self.selected = 0,
            Key::End => self.selected = max,
            Key::Left => self.column = self.column.saturating_sub(1),
            Key::Right => {
                self.column = (self.column + 1)
                    .min(self.grid.first().map_or(0, |h| h.len().saturating_sub(1)))
            }
            Key::Pointer(Pointer {
                kind: PointerKind::Wheel(delta),
                ..
            }) => self.selected = self.selected.saturating_add_signed(delta).min(max),
            Key::Enter => {
                self.sort = Some((self.column, self.sort == Some((self.column, false))));
                self.selected = 0;
            }
            Key::Tab => {
                return self
                    .data()
                    .get(self.selected)
                    .cloned()
                    .map(DialogResult::Row);
            }
            _ => {}
        }
        None
    }

    pub(super) fn render(
        &self,
        area: Rect,
        buffer: &mut Buffer,
        title: &str,
        host: HostOptions,
        metrics: Metrics,
        palette: &dyn Palette,
    ) -> Painted {
        let (host, l, sizing, page) = self.geometry(area, host, metrics);
        let total = self.total();
        let cols = self.grid.first().map_or(1, |r| r.len().max(1));
        let selected = self.selected.min(total.saturating_sub(1));
        let start = table::page_start(selected, page);
        let pages = table::page_count(total, page);
        let title = format!(
            "{title}  {total} row{} x {cols} col{}{}",
            plural(total),
            plural(cols),
            if pages > 1 {
                format!("  page {}/{pages}", 1 + table::page_index(selected, page))
            } else {
                String::new()
            }
        );
        render_dialog_host(area, buffer, &title, host, metrics, palette);
        let widths = table::csv_stretch_widths(
            &table::csv_widths(&sizing, usize::from(l.inner())),
            usize::from(l.inner()),
        );
        let aligns = table::csv_aligns(&self.grid);
        let head = self.grid.first();
        let head: Vec<_> = (0..widths.len())
            .map(|i| {
                format!(
                    "{}{}{}",
                    if i == self.column { "▸" } else { "" },
                    head.and_then(|h| h.get(i)).map_or("", String::as_str),
                    match self.sort {
                        Some((col, desc)) if col == i =>
                            if desc {
                                " ↓"
                            } else {
                                " ↑"
                            },
                        _ => "",
                    }
                )
            })
            .collect();
        let mut p = Paint::new(buffer, area, palette);
        let normal = p.ink("dialog-fg", "dialog-bg");
        p.fill(l.content, " ", normal);
        let x = l.content.x;
        let top = l.content.y;
        let mut line = |delta: u16, selected: bool, text: &str| {
            let style = if selected {
                normal.add_modifier(Modifier::BOLD | Modifier::REVERSED)
            } else {
                normal
            };
            let y = top.saturating_add(delta);
            p.fill(Rect::new(x, y, l.inner(), 1), " ", style);
            p.put(x, y, &ellipsize(text, usize::from(l.inner())), style);
        };
        line(0, false, &table::border(&widths, Border::Top, true));
        line(1, true, &table::boxed_row(&widths, &str_refs(&head), &[]));
        line(2, false, &table::border(&widths, Border::Middle, true));
        let data = self.data();
        let shown = total.saturating_sub(start).min(page);
        if shown == 0 {
            line(3, false, "  No rows");
        } else {
            for (i, row) in data.iter().skip(start).take(shown).enumerate() {
                line(
                    3 + i as u16,
                    start + i == selected,
                    &table::boxed_row(&widths, &str_refs(row), &aligns),
                );
            }
        }
        line(
            3 + shown.max(1) as u16,
            false,
            &table::border(&widths, Border::Bottom, true),
        );
        p.hint_bar(l.left(), l.hint_row, l.inner(), TABLE_HINTS);
        Painted::with(l, None)
    }
}

fn str_refs(items: &[String]) -> Vec<&str> {
    items.iter().map(String::as_str).collect()
}
fn plural(n: usize) -> &'static str {
    if n == 1 { "" } else { "s" }
}
