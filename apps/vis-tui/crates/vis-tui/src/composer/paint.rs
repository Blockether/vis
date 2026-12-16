use ratatui::{
    buffer::Buffer,
    layout::{Position, Rect},
    style::{Color, Modifier, Style},
};
use vis_tui_theme::Palette;
use vis_tui_width::{graphemes, truncate_columns, truncate_middle, width};

use super::{ComposerState, attachments::Attachment, paste, suggest::Suggestion};

pub(super) struct Paint<'a> {
    area: Rect,
    buf: &'a mut Buffer,
    palette: &'a dyn Palette,
}
impl<'a> Paint<'a> {
    pub fn new(area: Rect, buf: &'a mut Buffer, palette: &'a dyn Palette) -> Self {
        Self { area, buf, palette }
    }
    pub fn style(&self, fg: &str, bg: &str) -> Style {
        Style::default()
            .fg(self.palette.color(fg).unwrap_or(Color::Reset))
            .bg(self.palette.color(bg).unwrap_or(Color::Reset))
    }
    pub fn bounds(&self, x: usize, y: usize, n: usize) -> Option<Rect> {
        if x >= self.area.width.into() || y >= self.area.height.into() || n == 0 {
            return None;
        }
        Some(Rect::new(
            self.area.x.saturating_add(x as u16),
            self.area.y.saturating_add(y as u16),
            n.min(usize::from(self.area.width) - x) as u16,
            1,
        ))
    }
    pub fn fill(&mut self, x: usize, y: usize, n: usize, style: Style) {
        let Some(b) = self.bounds(x, y, n) else {
            return;
        };
        for col in b.left()..b.right() {
            if let Some(cell) = self.buf.cell_mut((col, b.y)) {
                cell.reset();
                cell.set_style(style);
            }
        }
    }
    pub fn put(&mut self, x: usize, y: usize, text: &str, style: Style) {
        let Some(b) = self.bounds(x, y, self.area.width.into()) else {
            return;
        };
        let mut col = b.x;
        for (g, w) in graphemes(text) {
            if w == 0 {
                continue;
            }
            if col >= b.right() {
                break;
            }
            if w > usize::from(b.right() - col) {
                break;
            }
            if let Some(cell) = self.buf.cell_mut((col, b.y)) {
                cell.reset();
                cell.set_symbol(if g.starts_with(char::is_control) {
                    " "
                } else {
                    g
                })
                .set_style(style);
            }
            for i in 1..w {
                if let Some(cell) = self.buf.cell_mut((col + i as u16, b.y)) {
                    cell.reset();
                }
            }
            col += w as u16;
        }
    }
}

fn inner_width(cols: u16) -> usize {
    usize::from(cols).saturating_sub(4).max(1)
}

pub fn height(cols: u16, max_text_rows: u16, state: &ComposerState) -> u16 {
    let rows = state.editor.layout(inner_width(cols)).rows.len();
    (rows.min(max_text_rows.into()) as u16).saturating_add(2)
}

pub fn cursor_position(area: Rect, state: &ComposerState) -> Option<Position> {
    if area.height < 3 || area.width == 0 {
        return None;
    }
    let inner = inner_width(area.width);
    let pad = (usize::from(area.width) - inner) / 2;
    let layout = state.editor.layout(inner);
    let y = layout.row.min(usize::from(area.height) - 3) + 1;
    Some(Position::new(
        // A full row can use the right padding for its caret.
        area.x + ((pad + layout.col) as u16).min(area.width - 1),
        area.y + y as u16,
    ))
}

pub fn render(area: Rect, buffer: &mut Buffer, state: &ComposerState, palette: &dyn Palette) {
    if area.height == 0 || area.width == 0 {
        return;
    }
    let cols = usize::from(area.width);
    let h = usize::from(area.height);
    let text_rows = h.saturating_sub(2);
    let inner = inner_width(area.width);
    let pad = (cols - inner) / 2;
    let layout = state.editor.layout(inner);
    let scroll = layout.row.saturating_sub(text_rows.saturating_sub(1));
    let mut p = Paint::new(area, buffer, palette);
    let bang = layout.rows[0].text.trim_start();
    let marker = if bang.starts_with("!&") {
        "!&"
    } else if bang.starts_with('!') {
        "!"
    } else {
        ""
    };
    let stroke = p.style(
        if marker.is_empty() {
            "border-fg"
        } else {
            "code-border-fg"
        },
        "terminal-bg",
    );
    let bar = "─".repeat(cols);
    p.put(0, 0, &bar, stroke);
    p.put(0, h - 1, &bar, stroke);
    if !marker.is_empty() {
        let pill = if marker == "!&" { " bash & " } else { " bash " };
        if width(pill) <= cols {
            p.put((cols - width(pill)) / 2, 0, pill, stroke);
        }
    }
    if layout.rows.len() > text_rows {
        let hint = format!(" {} more ", layout.rows.len() - text_rows);
        p.put(
            2,
            0,
            &truncate_columns(&hint, cols.saturating_sub(4)),
            p.style("border-fg", "terminal-bg"),
        );
    }
    let normal = p.style("box-fg", "box-bg");
    // The chip of a sent message, so a marker looks the same before and after the send.
    let chip = p
        .style("md-summary-fg", "md-summary-bg")
        .add_modifier(Modifier::BOLD);
    let tokens: Vec<_> = paste::tokens(state.editor.text()).collect();
    let selected = state.editor.selection();
    for i in 0..text_rows {
        let y = 1 + i;
        p.fill(0, y, cols, normal);
        if let Some(row) = layout.rows.get(scroll + i) {
            // Compute styles at grapheme boundaries so chips can cross soft wraps.
            let mut x = pad;
            let mut offset = row.start;
            for (g, w) in graphemes(row.text) {
                if w == 0 {
                    offset += g.len();
                    continue;
                }
                if x + w > pad + inner {
                    break;
                }
                // The display prefix has the same width as `[IMAGE `, even across wraps.
                let token = tokens.iter().find(|t| t.range.contains(&offset));
                let glyph = match token {
                    Some(t) if t.kind == paste::Kind::Image => {
                        let i = offset - t.range.start;
                        if offset + 1 == t.range.end {
                            " "
                        } else {
                            " Image ".get(i..i + 1).unwrap_or(g)
                        }
                    }
                    _ => g,
                };
                let mut style = if token.is_some() { chip } else { normal };
                if selected.as_ref().is_some_and(|s| s.contains(&offset)) {
                    style = style.add_modifier(Modifier::REVERSED);
                }
                p.put(x, y, glyph, style);
                x += w;
                offset += g.len();
            }
        }
    }
    if text_rows > 0
        && let Some(text) = state.hint()
    {
        p.put(
            pad,
            1,
            &truncate_columns(&format!("Tab → {text}"), inner),
            p.style("border-fg", "box-bg"),
        );
    }
    if scroll == 0 && !marker.is_empty() && text_rows > 0 {
        let row = layout.rows[0].text;
        let lead = width(&row[..row.len() - row.trim_start().len()]);
        p.put(pad + lead, 1, marker, p.style("code-border-fg", "box-bg"));
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum AttachmentAction {
    Inspect,
    Remove,
}
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct AttachmentHit {
    pub bounds: Rect,
    pub action: AttachmentAction,
    pub id: String,
}

pub fn attachment_height(n: usize) -> usize {
    if n == 0 { 0 } else { n + 2 }
}

pub fn attachment_label(a: &Attachment) -> String {
    a.label()
}

pub fn render_attachments(
    area: Rect,
    buffer: &mut Buffer,
    state: &ComposerState,
    palette: &dyn Palette,
) -> Vec<AttachmentHit> {
    let rows = attachment_height(state.attachments.len());
    if rows == 0 || area.width == 0 {
        return Vec::new();
    }
    let mut p = Paint::new(area, buffer, palette);
    let w = usize::from(area.width);
    let inset = usize::from(w >= 4);
    let inner = w - 2 * inset;
    let label = if inner >= 18 { "Remove" } else { "✕" };
    let cap_w = width(label) + 2;
    let cap = inner >= cap_w;
    let remove_w = if cap { cap_w } else { inner };
    let body_w = inner.saturating_sub(remove_w + usize::from(cap && inner >= 18));
    let border = p.style("dialog-border", "dialog-bg");
    for y in 0..rows.min(area.height.into()) {
        p.fill(0, y, w, border);
    }
    if inset == 1 {
        p.put(0, 0, &format!("┌{}┐", "─".repeat(inner)), border);
        p.put(0, rows - 1, &format!("└{}┘", "─".repeat(inner)), border);
        p.put(2, 0, &truncate_columns(" Attachments ", w - 4), border);
    }
    let mut hits = Vec::new();
    for (i, a) in state.attachments.iter().enumerate() {
        let y = i + 1;
        if inset == 1 {
            p.put(0, y, "│", border);
            p.put(w - 1, y, "│", border);
        }
        let focus = state.attachment_focus == Some(i);
        let plain = if focus || state.editor.all_selected {
            p.style("header-active-tab-fg", "header-active-tab-bg")
                .add_modifier(Modifier::BOLD)
        } else {
            p.style("dialog-fg", "dialog-bg")
        };
        let text = format!("{}{}", if focus { "▶ " } else { "  " }, attachment_label(a));
        p.fill(inset, y, body_w, plain);
        p.put(inset, y, &truncate_columns(&text, body_w), plain);
        let remove_at = inset + body_w;
        if cap {
            let styled = if focus {
                plain
            } else {
                p.style("dialog-bg", "dialog-hint-key")
                    .add_modifier(Modifier::BOLD)
            };
            p.put(remove_at, y, &format!(" {label} "), styled);
        }
        for (x, w, action) in [
            (inset, body_w, AttachmentAction::Inspect),
            (remove_at, remove_w, AttachmentAction::Remove),
        ] {
            if let Some(bounds) = p.bounds(x, y, w) {
                hits.push(AttachmentHit {
                    bounds,
                    action,
                    id: a.id.clone(),
                });
            }
        }
    }
    hits
}

pub fn render_suggestions(
    area: Rect,
    buffer: &mut Buffer,
    suggestions: &[Suggestion],
    palette: &dyn Palette,
) {
    let cols = usize::from(area.width);
    let capacity = usize::from(area.height).saturating_sub(1).min(8);
    let n = suggestions.len().min(capacity);
    if n == 0 || cols == 0 {
        return;
    }
    let selected = suggestions.iter().position(|row| row.selected).unwrap_or(0);
    let first = selected
        .saturating_sub(capacity / 2)
        .min(suggestions.len().saturating_sub(capacity));
    let first_row = usize::from(area.height) - n;
    let border = first_row >= 2;
    let title_row = first_row.saturating_sub(1 + usize::from(border));
    let mut p = Paint::new(area, buffer, palette);
    if title_row > 0 {
        p.fill(0, title_row - 1, cols, p.style("text-fg", "terminal-bg"));
    }
    if border {
        p.put(
            0,
            title_row + 1,
            &"─".repeat(cols),
            p.style("dialog-border", "terminal-bg"),
        );
    }
    let file = suggestions[0].path.is_some();
    paint_suggestion_title(&mut p, title_row, cols, file);
    for (i, row) in suggestions[first..first + n].iter().enumerate() {
        paint_suggestion(&mut p, first_row + i, cols, row);
    }
    if suggestions.len() > n && cols > 2 {
        let thumb = ((n - 1) * first) / (suggestions.len() - n);
        for i in 0..n {
            let fg = if i == thumb {
                "dialog-title-bg"
            } else {
                "dialog-border"
            };
            p.put(
                cols - 1,
                first_row + i,
                if i == thumb { "█" } else { "│" },
                p.style(fg, "dialog-bg"),
            );
        }
    }
}

fn paint_suggestion_title(p: &mut Paint<'_>, y: usize, cols: usize, file: bool) {
    let style = p.style("dialog-title-fg", "dialog-title-bg");
    let bold = style.add_modifier(Modifier::BOLD);
    p.fill(0, y, cols, style);
    let title = if file { "Files" } else { "Slash commands" };
    let items = [
        (title, ""),
        ("↑↓/wheel", " select"),
        ("Enter/Tab", if file { " attach" } else { " complete" }),
    ];
    let total: usize = items.iter().map(|(k, a)| width(k) + width(a)).sum();
    let inner = cols.saturating_sub(2);
    let slack = inner.saturating_sub(total);
    let gap = (slack / 2).max(1);
    let extra = slack.saturating_sub(2 * gap);
    let right = cols.saturating_sub(1);
    let mut x = 1;
    for (i, (k, a)) in items.into_iter().enumerate() {
        if x >= right {
            break;
        }
        p.put(x, y, &truncate_columns(k, right - x), bold);
        let end = x + width(k);
        if end < right {
            p.put(end, y, &truncate_columns(a, right - end), style);
        }
        x = end + width(a) + gap + usize::from(i < extra);
    }
}

fn paint_suggestion(p: &mut Paint<'_>, y: usize, cols: usize, row: &Suggestion) {
    let mut style = p.style("dialog-fg", "dialog-bg");
    if row.selected {
        style = style.add_modifier(Modifier::BOLD | Modifier::REVERSED);
    }
    p.fill(0, y, cols, style);
    let right = cols.saturating_sub(3);
    let avail = right.saturating_sub(1);
    let file = row.path.is_some();
    let usage = if file {
        truncate_middle(&row.usage, avail)
    } else {
        truncate_columns(&row.usage, avail)
    };
    let usage_w = width(&usage);
    let chip_w = if usage_w == 0 { 0 } else { usage_w + 2 };
    let chip_end = 1 + chip_w;
    if chip_w > 0 {
        let chip = if row.selected {
            style
        } else {
            p.style("code-block-fg", "code-block-bg")
        };
        p.fill(1, y, chip_w, chip);
        p.put(2, y, &usage, chip);
    }
    let italic = if row.selected {
        style
    } else {
        p.style("dialog-hint", "dialog-bg")
    }
    .add_modifier(Modifier::ITALIC);
    if file {
        let label = truncate_columns(&row.description, right.saturating_sub(chip_end + 2));
        p.put(
            right.saturating_sub(width(&label)).max(chip_end + 2),
            y,
            &label,
            italic,
        );
    } else {
        let sep = usize::from(chip_w > 0 && chip_w + 3 < avail) * 3;
        if sep > 0 {
            p.put(chip_end, y, " - ", style);
        }
        let label = truncate_columns(&row.description, avail.saturating_sub(chip_w + sep));
        p.put(chip_end + sep, y, &label, italic);
    }
}
