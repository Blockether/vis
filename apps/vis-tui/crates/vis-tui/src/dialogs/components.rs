//! Shared buttons, form rows, find bar and scrollable help body.

use super::chrome::{HostOptions, Layout, Metrics, Paint, render_host_with_ink};
use super::picker::scrollbar;
use ratatui::{
    buffer::Buffer,
    layout::{Position, Rect},
    style::{Color, Modifier},
};
use serde::{Deserialize, Serialize};
use vis_tui_theme::{Palette, contrast_ratio, mix_color};
use vis_tui_width::{ellipsize, pad_right, width, word_wrap};

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Tint {
    #[default]
    Normal,
    Git,
    Warning,
    Error,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Button {
    pub hovered: bool,
    pub danger: bool,
    pub accent: bool,
    pub plain: bool,
    pub tint: Tint,
}

/// The returned rectangle is the complete click target. The shell associates it
/// with the same action and identity used for hover.
pub fn render_button(
    area: Rect,
    buffer: &mut Buffer,
    at: Position,
    label: &str,
    button: Button,
    palette: &dyn Palette,
) -> Rect {
    let mut p = Paint::new(buffer, area, palette);
    paint_button(&mut p, at, label, button).intersection(area)
}

fn contrast_ink(p: &Paint<'_>, bg: Color) -> Color {
    let fg = p.color("dialog-fg");
    let dialog = p.color("dialog-bg");
    let luminance = |c| match c {
        Color::Rgb(r, g, b) => {
            0.2126 * f64::from(r) + 0.7152 * f64::from(g) + 0.0722 * f64::from(b)
        }
        _ => 0.0,
    };
    if (luminance(bg) - luminance(fg)).abs() >= (luminance(bg) - luminance(dialog)).abs() {
        fg
    } else {
        dialog
    }
}

fn legible_ink(p: &Paint<'_>, ink: Color, bg: Color) -> Color {
    let text = p.color("text-fg");
    let black = Color::Rgb(0, 0, 0);
    let white = Color::Rgb(255, 255, 255);
    let target = if contrast_ratio(text, bg) >= 4.5 {
        text
    } else if contrast_ratio(black, bg) > contrast_ratio(white, bg) {
        black
    } else {
        white
    };
    (0..20)
        .map(|step| mix_color(ink, target, 0.05 * f64::from(step)))
        .find(|color| contrast_ratio(*color, bg) >= 4.5)
        .unwrap_or(target)
}

fn paint_button(p: &mut Paint<'_>, at: Position, label: &str, button: Button) -> Rect {
    let style = if button.plain {
        let bg = p.color("dialog-bg");
        let fg = if button.hovered && button.danger {
            p.color("close-button-hover-fg")
        } else if button.hovered || button.accent {
            p.color("header-active-tab-accent")
        } else {
            legible_ink(p, p.color("dialog-hint"), bg)
        };
        ratatui::style::Style::default().fg(fg).bg(bg)
    } else if button.hovered && button.danger {
        p.ink("header-active-tab-fg", "close-button-hover-fg")
    } else if button.hovered && button.accent {
        p.ink("header-active-tab-fg", "header-hover-fg")
    } else if button.accent {
        let bg = p.color("code-success-fg");
        ratatui::style::Style::default()
            .fg(contrast_ink(p, bg))
            .bg(bg)
    } else if button.hovered && button.tint != Tint::Warning {
        p.ink("header-active-tab-fg", "header-active-tab-accent")
    } else {
        match button.tint {
            Tint::Normal => p.ink("button-fg", "button-bg"),
            Tint::Git => p.ink("header-active-tab-fg", "code-success-fg"),
            Tint::Error => p.ink("header-active-tab-fg", "footer-error-fg"),
            Tint::Warning => {
                let bg = p.color("warning-button-bg");
                ratatui::style::Style::default()
                    .fg(contrast_ink(p, bg))
                    .bg(bg)
            }
        }
    };
    let mut modifiers = Modifier::empty();
    if button.hovered || button.accent || button.tint != Tint::Normal {
        modifiers.insert(Modifier::BOLD);
    }
    if button.hovered && button.tint == Tint::Warning {
        modifiers.insert(Modifier::UNDERLINED);
    }
    p.put(at.x, at.y, label, style.add_modifier(modifiers));
    Rect::new(
        at.x,
        at.y,
        width(label).min(usize::from(u16::MAX)) as u16,
        1,
    )
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct ActionButton {
    pub primary: bool,
    pub focused: bool,
}

pub fn render_action_button(
    area: Rect,
    buffer: &mut Buffer,
    at: Position,
    label: &str,
    button: ActionButton,
    palette: &dyn Palette,
) -> Rect {
    paint_action_button(&mut Paint::new(buffer, area, palette), at, label, button)
        .intersection(area)
}

pub(super) fn paint_action_button(
    p: &mut Paint<'_>,
    at: Position,
    label: &str,
    button: ActionButton,
) -> Rect {
    let style = if button.focused {
        p.ink("header-active-tab-fg", "header-active-tab-bg")
    } else if button.primary {
        p.ink("dialog-bg", "dialog-hint-key")
    } else {
        p.ink("dialog-bg", "dialog-hint")
    };
    p.put(
        at.x,
        at.y,
        &format!(" {label} "),
        style.add_modifier(Modifier::BOLD),
    );
    Rect::new(
        at.x,
        at.y,
        width(label).saturating_add(2).min(usize::from(u16::MAX)) as u16,
        1,
    )
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Level {
    Success,
    Warn,
    Error,
    Info,
    Quiet,
}
impl Level {
    pub fn foreground(self) -> &'static str {
        match self {
            Self::Success => "footer-fg-strong",
            Self::Warn => "footer-warning-fg",
            Self::Error => "footer-error-fg",
            Self::Info => "footer-spinner-fg",
            Self::Quiet => "footer-fg-muted",
        }
    }
}

pub fn render_notification(
    area: Rect,
    buffer: &mut Buffer,
    at: Position,
    text: &str,
    level: Level,
    palette: &dyn Palette,
) {
    let mut p = Paint::new(buffer, area, palette);
    p.put(
        at.x,
        at.y,
        text,
        p.ink(level.foreground(), "terminal-bg")
            .add_modifier(Modifier::BOLD),
    );
}

pub fn render_band_rule(
    area: Rect,
    buffer: &mut Buffer,
    row: u16,
    foreground: &str,
    palette: &dyn Palette,
) {
    let mut p = Paint::new(buffer, area, palette);
    p.fill(
        Rect::new(area.x, row, area.width, 1),
        "─",
        p.ink(foreground, "terminal-bg"),
    );
}

pub fn field_content_width(inner: u16) -> usize {
    usize::from(inner.saturating_sub(5).max(1))
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum FieldKind {
    Typed,
    Toggle,
}

#[derive(Clone, Copy, Debug)]
pub struct Field<'a> {
    pub kind: FieldKind,
    pub text: &'a str,
    pub focused: bool,
    pub placeholder: Option<&'a str>,
    /// A character index, not a byte offset. None paints a line without a caret.
    pub cursor: Option<usize>,
}

/// `row` is the frame's inner rectangle, starting at its gutter cell.
pub fn render_field(
    area: Rect,
    buffer: &mut Buffer,
    row: Rect,
    field: Field<'_>,
    palette: &dyn Palette,
) -> Option<Position> {
    let mut p = Paint::new(buffer, area, palette);
    let w = field_content_width(row.width);
    let normal = p.ink("dialog-fg", "dialog-bg");
    p.fill(row, " ", normal);
    let paper = p.color("dialog-bg");
    let typed = p.color("input-field-bg");
    let (bg, pad) = match field.kind {
        FieldKind::Typed => (
            if field.focused {
                typed
            } else {
                mix_color(typed, paper, 0.6)
            },
            1,
        ),
        FieldKind::Toggle => (paper, 0),
    };
    let text_at = row.x.saturating_add(1);
    let fg = p.color(if field.focused {
        "box-fg"
    } else {
        "dialog-hint"
    });
    let style = ratatui::style::Style::default().fg(fg).bg(bg);
    p.fill(
        Rect::new(
            text_at - pad,
            row.y,
            (w + 1 + 2 * usize::from(pad)) as u16,
            1,
        ),
        " ",
        style,
    );
    let offset = field.cursor.map_or(0, |i| i.saturating_sub(w - 1));
    let shown = if field.cursor.is_some() {
        field.text.chars().skip(offset).take(w).collect()
    } else {
        field.text.to_owned()
    };
    let shown = ellipsize(&shown, w);
    p.put(
        text_at,
        row.y,
        &shown,
        if field.focused {
            style.add_modifier(Modifier::BOLD)
        } else {
            style
        },
    );
    if let Some(placeholder) = field.placeholder.filter(|_| field.text.is_empty()) {
        p.put(
            text_at,
            row.y,
            &ellipsize(placeholder, w),
            style.fg(p.color("dialog-hint")),
        );
    }
    if field.focused {
        p.put(
            row.x,
            row.y,
            "┃",
            style.fg(p.color("header-active-tab-accent")),
        );
    }
    field.cursor.map(|cursor| {
        Position::new(
            text_at.saturating_add(cursor.saturating_sub(offset) as u16),
            row.y,
        )
    })
}

pub fn choice_mark(exclusive: bool, checked: bool) -> &'static str {
    match (exclusive, checked) {
        (true, true) => "● ",
        (true, false) => "○ ",
        (false, true) => "[✓] ",
        (false, false) => "[ ] ",
    }
}

#[derive(Clone, Debug, Default, PartialEq, Eq, Deserialize, Serialize)]
#[serde(default, rename_all = "kebab-case")]
pub struct Find {
    pub active: bool,
    pub query: String,
    pub hits: usize,
    pub index: usize,
    pub total: Option<usize>,
    pub case: bool,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum FindAction {
    Case,
    Previous,
    Next,
    Close,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct FindPaint {
    pub cursor: Position,
    pub footprint: Rect,
    pub buttons: Vec<(Rect, FindAction)>,
}

struct FindLayout {
    area: Rect,
    cursor: Position,
    field: String,
    count: String,
}

const FIND_WIDTH: usize = 22;

fn find_layout(area: Rect, top: u16, find: &Find) -> Option<FindLayout> {
    if !find.active {
        return None;
    }
    let empty = find.query.trim().is_empty();
    let text = ellipsize(
        if empty {
            "type to search…"
        } else {
            &find.query
        },
        FIND_WIDTH,
    );
    let field = format!(" {} ", pad_right(&text, FIND_WIDTH));
    let count = if empty {
        String::new()
    } else if find.hits == 0 {
        "0/0".into()
    } else {
        let shown = format!("{}/{}", find.index + 1, find.hits);
        find.total
            .filter(|total| *total > find.hits)
            .map_or_else(|| shown.clone(), |total| format!("{shown} ({total})"))
    };
    let count = format!(" {count:<9}");
    let w = (1 + width(&field) + 2 + width(&count) + 1 + 5 + 3 * 4 + 1 + 2) as u16;
    let x = area.right().saturating_sub(w + 2).max(area.x);
    let y = top.saturating_add(1);
    let dx = if empty { 0 } else { width(&text) as u16 };
    Some(FindLayout {
        area: Rect::new(x, top, w, 3),
        cursor: Position::new(x.saturating_add(3 + dx), y),
        field,
        count,
    })
}

pub fn find_cursor(area: Rect, top: u16, find: &Find) -> Option<Position> {
    find_layout(area, top, find).map(|l| l.cursor)
}

pub fn render_find(
    area: Rect,
    buffer: &mut Buffer,
    top: u16,
    find: &Find,
    hover: Option<FindAction>,
    palette: &dyn Palette,
) -> Option<FindPaint> {
    let l = find_layout(area, top, find)?;
    let mut p = Paint::new(buffer, area, palette);
    let border = p.ink("dialog-border", "dialog-bg");
    let normal = p.ink("dialog-fg", "dialog-bg");
    p.fill(l.area, " ", border);
    p.box_lines(l.area, border);
    let y = l.cursor.y;
    let mut x = l.area.x.saturating_add(1);
    for (text, style) in [
        (" ", normal),
        (&l.field, p.ink("box-fg", "input-field-bg")),
        ("  ", normal),
        (&l.count, normal),
        (" ", normal),
    ] {
        p.put(x, y, text, style);
        x = x.saturating_add(width(text) as u16);
    }
    let buttons = [
        (FindAction::Case, if find.case { " ABC " } else { " abc " }),
        (FindAction::Previous, " ← "),
        (FindAction::Next, " ▶ "),
        (FindAction::Close, " ✕ "),
    ]
    .into_iter()
    .map(|(action, label)| {
        let rect = paint_button(
            &mut p,
            Position::new(x, y),
            label,
            Button {
                hovered: hover == Some(action),
                danger: action == FindAction::Close,
                ..Button::default()
            },
        );
        x = x.saturating_add(rect.width);
        p.put(x, y, " ", normal);
        x = x.saturating_add(1);
        (rect.intersection(area), action)
    })
    .collect();
    Some(FindPaint {
        cursor: l.cursor,
        footprint: l.area.intersection(area),
        buttons,
    })
}

#[derive(Clone, Debug, Default, PartialEq, Eq, Deserialize, Serialize)]
pub struct HelpSection {
    pub title: String,
    pub rows: Vec<(String, String)>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Segment {
    pub text: String,
    pub foreground: &'static str,
    pub bold: bool,
}
impl Segment {
    pub fn new(text: impl Into<String>, foreground: &'static str, bold: bool) -> Self {
        Self {
            text: text.into(),
            foreground,
            bold,
        }
    }
}

pub type Line = Vec<Segment>;

pub fn help_rows(sections: &[HelpSection], key_width: usize, desc_width: usize) -> Vec<Line> {
    let border = |s: String| vec![Segment::new(s, "dialog-border", false)];
    let table_rule = |l, m, r| {
        border(format!(
            "{l}{}{m}{}{r}",
            "─".repeat(key_width + 2),
            "─".repeat(desc_width + 2)
        ))
    };
    let mut lines = Vec::new();
    for section in sections {
        lines.push(border(format!(
            "┌{}┐",
            "─".repeat(key_width + desc_width + 5)
        )));
        lines.push(vec![
            Segment::new("│ ", "dialog-border", false),
            Segment::new(
                pad_right(&section.title, key_width + desc_width + 3),
                "header-active-tab-accent",
                true,
            ),
            Segment::new(" │", "dialog-border", false),
        ]);
        lines.push(table_rule("├", "┬", "┤"));
        for (i, (key, desc)) in section.rows.iter().enumerate() {
            if i > 0 {
                lines.push(table_rule("├", "┼", "┤"));
            }
            let mut rows = word_wrap(desc, desc_width.max(1));
            if rows.is_empty() {
                rows.push(String::new());
            }
            for (j, text) in rows.iter().enumerate() {
                lines.push(vec![
                    Segment::new("│ ", "dialog-border", false),
                    Segment::new(
                        pad_right(if j == 0 { key } else { "" }, key_width),
                        "footer-fg-strong",
                        true,
                    ),
                    Segment::new(" │ ", "dialog-border", false),
                    Segment::new(pad_right(text, desc_width), "footer-fg", false),
                    Segment::new(" │", "dialog-border", false),
                ]);
            }
        }
        lines.push(table_rule("└", "┴", "┘"));
    }
    lines
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Scroll {
    pub start: usize,
    pub maximum: usize,
    pub shown: usize,
}

pub fn render_overlay_lines(
    area: Rect,
    buffer: &mut Buffer,
    layout: Layout,
    lines: &[Line],
    scroll: usize,
    palette: &dyn Palette,
) -> Scroll {
    let mut p = Paint::new(buffer, area, palette);
    let content = layout.centered(lines.len());
    let maximum = lines.len().saturating_sub(usize::from(content.height));
    let start = scroll.min(maximum);
    let shown = (lines.len() - start).min(usize::from(content.height));
    for (i, line) in lines.iter().skip(start).take(shown).enumerate() {
        let mut x = content.x.saturating_add(1);
        for segment in line {
            let available = usize::from(content.right().saturating_sub(x));
            let text = ellipsize(&segment.text, available);
            p.put(
                x,
                content.y.saturating_add(i as u16),
                &text,
                p.ink(segment.foreground, "dialog-bg")
                    .add_modifier(if segment.bold {
                        Modifier::BOLD
                    } else {
                        Modifier::empty()
                    }),
            );
            x = x.saturating_add(width(&text) as u16);
        }
    }
    if maximum > 0 {
        scrollbar(&mut p, content, lines.len(), start, false);
        let position = format!("{}-{} / {}", start + 1, start + shown, lines.len());
        let x = content.right().saturating_sub(width(&position) as u16);
        p.put(
            x,
            layout.hint_row,
            &position,
            p.ink("dialog-hint", "dialog-bg"),
        );
    }
    Scroll {
        start,
        maximum,
        shown,
    }
}

pub struct HelpChrome {
    pub hovered: bool,
    pub metrics: Metrics,
    pub paper_ink: Color,
}

pub fn render_help(
    area: Rect,
    buffer: &mut Buffer,
    sections: &[HelpSection],
    scroll: usize,
    chrome: HelpChrome,
    palette: &dyn Palette,
) -> (Layout, Scroll) {
    let frame = render_host_with_ink(
        area,
        buffer,
        "Keyboard shortcuts",
        HostOptions::default(),
        chrome.metrics,
        palette,
        chrome.paper_ink,
    );
    let key = sections
        .iter()
        .flat_map(|s| &s.rows)
        .map(|(key, _)| width(key))
        .max()
        .unwrap_or(0);
    let desc = usize::from(frame.inner()).saturating_sub(key + 9).max(12);
    let lines = help_rows(sections, key, desc);
    let scroll = render_overlay_lines(area, buffer, frame, &lines, scroll, palette);
    (
        overlay_close(area, buffer, frame, chrome.hovered, palette),
        scroll,
    )
}

/// The F2 overlay has no live tracking data in the current gateway contract.
pub fn render_context(
    area: Rect,
    buffer: &mut Buffer,
    hovered: bool,
    metrics: Metrics,
    palette: &dyn Palette,
) -> Layout {
    let host = HostOptions {
        content_height: Some(3),
        ..HostOptions::default()
    };
    let ink = overlay_paper_ink(area, buffer);
    let frame = render_host_with_ink(area, buffer, "Context", host, metrics, palette, ink);
    let content = frame.centered(3);
    let mut p = Paint::new(buffer, area, palette);
    p.put(
        content.x,
        content.y.saturating_add(1),
        &vis_tui_width::truncate_columns(
            "  Live task / fact / plan tracking was removed.",
            usize::from(content.width),
        ),
        p.ink("dialog-hint", "dialog-bg"),
    );
    overlay_close(area, buffer, frame, hovered, palette)
}

// On the shared shell surface, backdrop fills change paper but keep its ink.
fn overlay_paper_ink(area: Rect, buffer: &Buffer) -> Color {
    buffer
        .cell(area.as_position())
        .map_or(Color::Reset, |cell| cell.fg)
}

fn overlay_close(
    area: Rect,
    buffer: &mut Buffer,
    frame: Layout,
    hovered: bool,
    palette: &dyn Palette,
) -> Layout {
    let mut p = Paint::new(buffer, area, palette);
    let close = frame.close;
    if !close.is_empty() {
        let style = if hovered {
            p.ink("header-active-tab-fg", "close-button-hover-fg")
                .add_modifier(Modifier::BOLD)
        } else {
            p.ink("dialog-title-bg", "dialog-title-fg")
        };
        p.put(close.x, close.y, " ✕ ", style);
    }
    Layout { close, ..frame }
}
