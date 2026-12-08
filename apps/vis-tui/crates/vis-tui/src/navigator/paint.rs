use std::sync::LazyLock;

use ratatui::{
    buffer::Buffer,
    layout::Rect,
    style::{Color, Modifier, Style},
};
use serde_json::Value;
use vis_tui_theme::{Palette, contrast_ratio, mix_color};
use vis_tui_width::{ellipsize, graphemes, truncate_columns, width};

use super::{Hit, model::*, rows::*};

fn color(theme: &dyn Palette, role: &str) -> Color {
    theme.color(role).unwrap_or(Color::Reset)
}

pub(super) fn legible(ink: Color, bg: Color, theme: &dyn Palette) -> Color {
    let fg = color(theme, "text-fg");
    let black = Color::Rgb(0, 0, 0);
    let white = Color::Rgb(255, 255, 255);
    let target = if contrast_ratio(fg, bg) >= 4.5 {
        fg
    } else if contrast_ratio(black, bg) > contrast_ratio(white, bg) {
        black
    } else {
        white
    };
    (0..20)
        .map(|step| mix_color(ink, target, 0.05 * f64::from(step)))
        .find(|ink| contrast_ratio(*ink, bg) >= 4.5)
        .unwrap_or(target)
}

static SWATCHES: LazyLock<Value> = LazyLock::new(|| {
    serde_json::from_str(include_str!(
        "../../../../fixtures/navigator/inputs/group-colors.json"
    ))
    .expect("contract group colors")
});

pub(super) fn group_ink(token: &str, bg: Color, theme: &dyn Palette) -> Color {
    let catalog = &SWATCHES["swatches"];
    let rgb = catalog[token]
        .as_array()
        .or_else(|| catalog[text(&SWATCHES, "default")].as_array())
        .expect("default group color");
    let component = |i: usize| rgb[i].as_u64().unwrap_or_default() as u8;
    legible(
        Color::Rgb(component(0), component(1), component(2)),
        bg,
        theme,
    )
}

pub(super) fn status_ink(status: Status, bg: Color, theme: &dyn Palette) -> Color {
    let role = match status {
        Status::Awaiting(_) | Status::Waiting => "warning-fg",
        Status::Live => "status-ok",
        Status::Stopped => "status-bad",
        Status::New(_) => "header-active-tab-bg",
        Status::Archived | Status::Idle => "dialog-hint",
        Status::Dirty => {
            return legible(
                mix_color(Color::Rgb(169, 112, 63), color(theme, "text-fg"), 0.38),
                bg,
                theme,
            );
        }
    };
    legible(color(theme, role), bg, theme)
}

pub(super) struct Paint<'a> {
    pub buffer: &'a mut Buffer,
    pub area: Rect,
    pub theme: &'a dyn Palette,
}

impl Paint<'_> {
    pub fn color(&self, role: &str) -> Color {
        color(self.theme, role)
    }

    pub fn put(&mut self, x: usize, y: usize, text: &str, style: Style) -> usize {
        let mut x = x;
        if y >= usize::from(self.area.height) {
            return x;
        }
        let limit = usize::from(self.area.width);
        let y = self.area.y.saturating_add(y as u16);
        for (glyph, w) in graphemes(text) {
            if w == 0 {
                continue;
            }
            if x + w > limit {
                break;
            }
            for i in 0..w {
                let xx = self.area.x.saturating_add((x + i) as u16);
                if let Some(cell) = self.buffer.cell_mut((xx, y)) {
                    cell.reset();
                    cell.set_symbol(if i == 0 { glyph } else { " " })
                        .set_style(style);
                }
            }
            x += w;
        }
        x
    }

    pub fn fill(&mut self, x: usize, y: usize, w: usize, style: Style) {
        if y >= usize::from(self.area.height) {
            return;
        }
        let y = self.area.y.saturating_add(y as u16);
        for x in x..x.saturating_add(w).min(usize::from(self.area.width)) {
            if let Some(cell) = self
                .buffer
                .cell_mut((self.area.x.saturating_add(x as u16), y))
            {
                cell.reset();
                cell.set_style(style);
            }
        }
    }
}

pub(super) fn plain(ink: Color, bg: Color) -> Style {
    Style::new().fg(ink).bg(bg)
}
fn bold(style: Style) -> Style {
    style.add_modifier(Modifier::BOLD)
}

fn status_parts(row: &Row, state: &NavigatorState) -> Vec<(String, Option<Status>)> {
    let counts = || {
        [
            (row.counts.waiting, "waiting", Status::Awaiting(1)),
            (row.counts.stopped, "stopped", Status::Stopped),
            (row.counts.running, "running", Status::Live),
            (row.counts.unread, "new", Status::New(1)),
        ]
        .into_iter()
        .filter(|(count, _, _)| *count > 0)
        .map(|(count, word, status)| (format!("{count} {word}"), Some(status)))
        .collect::<Vec<_>>()
    };
    match row.kind {
        RowKind::Group { .. } => counts(),
        RowKind::LocalAttention { waiting: true, .. } => {
            vec![("waiting".into(), Some(Status::Awaiting(1)))]
        }
        RowKind::LocalAttention { waiting: false, .. } => {
            vec![("new".into(), Some(Status::New(1)))]
        }
        RowKind::Session { .. } => row
            .status
            .rail_label()
            .map(|word| (word, Some(row.status)))
            .into_iter()
            .collect(),
        RowKind::Project => {
            if let Some((id, progress)) = &state.removing
                && id == &row.project
            {
                return vec![(progress.clone(), None)];
            }
            let mut parts = counts();
            if parts.is_empty() {
                let noun = match (state.pages.is_some(), row.count) {
                    (true, 1) => "session",
                    (true, _) => "sessions",
                    (false, 1) => "tab",
                    (false, _) => "tabs",
                };
                parts.push((format!("{} {noun}", row.count), None));
            }
            if state.opening.as_deref() == Some(&row.project) {
                parts.insert(0, ("Loading…".into(), None));
            }
            parts
        }
        _ => Vec::new(),
    }
}

fn session_meta(row: &Row, state: &NavigatorState) -> Vec<String> {
    let changed = row
        .changed
        .and_then(|ms| session_time_label(&ms.into(), state.now_ms, state.utc_offset));
    let turns = match row.count {
        0 => None,
        1 => Some("1 turn".to_owned()),
        n => Some(format!("{n} turns")),
    };
    if let (Some(changed), Some(turns)) = (&changed, &turns) {
        vec![
            format!("{changed}  {turns}"),
            turns.clone(),
            changed.clone(),
        ]
    } else {
        turns.into_iter().chain(changed).collect()
    }
}

fn row_indent(row: &Row, searching: bool) -> usize {
    if searching {
        return 0;
    }
    match row.kind {
        RowKind::Project => 0,
        RowKind::Section(_) => 2,
        RowKind::Session { nested: true, .. } => 8,
        RowKind::Session { .. } => 6,
        RowKind::Notice if row.project.is_empty() => 1,
        _ => 4,
    }
}

fn draw_rail_row(p: &mut Paint<'_>, row: &Row, y: usize, state: &NavigatorState) {
    let terminal_bg = p.color("terminal-bg");
    let fg = p.color("dialog-fg");
    let hint = p.color("dialog-hint");
    let accent = p.color("header-active-tab-accent");
    let active_bg = p.color("header-active-tab-bg");
    let focused = state.focused && row.index == state.index;
    let hot = focused || state.hover == Some(Hit::Row(row.index));
    let active = row
        .session_id()
        .is_some_and(|id| Some(id) == state.active_session.as_deref());
    let session = matches!(row.kind, RowKind::Session { .. });
    let columns = usize::from(p.area.width);
    if matches!(row.kind, RowKind::Session { search: true, .. })
        && let Some(s) = super::rows::session(state, row)
    {
        let group = super::rows::group(state, &row.project, text(s, "group_id"));
        let model = super::browser::SessionRow::new(
            s,
            local_tab(state, text(s, "id")),
            active,
            group,
            state.utc_offset,
        );
        p.fill(1, y, columns.saturating_sub(2), plain(fg, terminal_bg));
        super::browser::draw_session(
            p,
            (2, y),
            columns.saturating_sub(4),
            &model,
            focused,
            terminal_bg,
            (state.projects.len() != 1, group.is_some()),
        );
        return;
    }
    let ratio = if focused {
        0.14
    } else if row.selected {
        0.16
    } else if session && active {
        0.10
    } else {
        0.0
    };
    let bg = mix_color(terminal_bg, active_bg, ratio);
    let legible_hint = legible(hint, bg, p.theme);
    let start = 2 + row_indent(row, state.search.is_some());
    p.fill(1, y, columns.saturating_sub(2), plain(fg, bg));
    let marker = if focused || (session && active && !state.focused) {
        Some(accent)
    } else if row.selected {
        Some(hint)
    } else {
        None
    };
    if let Some(marker) = marker {
        let dark = contrast_ratio(terminal_bg, Color::Rgb(255, 255, 255))
            > contrast_ratio(terminal_bg, Color::Rgb(0, 0, 0));
        if dark {
            p.put(1, y, " ", plain(marker, marker));
        } else {
            p.put(1, y, "┃", plain(legible(marker, bg, p.theme), bg));
        }
    }
    if row.session_id().is_some() && start > 3 {
        p.put(
            start - 2,
            y,
            if active {
                "●"
            } else if row.favorite {
                "*"
            } else {
                "-"
            },
            plain(legible(if active { accent } else { hint }, bg, p.theme), bg),
        );
    }
    let fold = if row.fold == Some(true) {
        "▸ "
    } else {
        "▾ "
    };
    let style = plain(fg, bg);
    let hint_style = plain(legible_hint, bg);
    let mut lead = Vec::<(&str, Style)>::new();
    let label = match row.kind {
        RowKind::Project => (
            format!(
                "{}{}",
                if row.fold.is_some() { fold } else { "  " },
                row.label
            ),
            bold(style),
        ),
        RowKind::Section(_) => (
            format!(
                "{}{}",
                if row.fold.is_some() { fold } else { "  " },
                row.label
            ),
            hint_style,
        ),
        RowKind::Group { .. } => {
            lead.push((fold, hint_style));
            lead.push(("■ ", plain(group_ink(&row.color, bg, p.theme), bg)));
            (row.label.clone(), style)
        }
        RowKind::Page { .. } | RowKind::Notice => (row.label.clone(), hint_style),
        _ => (row.label.clone(), style),
    };
    let name_col = start + lead.iter().map(|(s, _)| width(s)).sum::<usize>();
    let end = columns.saturating_sub(2);
    let room = end.saturating_sub(name_col + width(&label.0).min(10) + 1);
    let mut used = 0;
    let mut parts: Vec<_> = status_parts(row, state)
        .into_iter()
        .enumerate()
        .take_while(|(i, (text, _))| {
            used += width(text) + usize::from(*i > 0) * 2;
            used <= room
        })
        .map(|(_, part)| part)
        .collect();
    let mut taken =
        parts.iter().map(|(s, _)| width(s)).sum::<usize>() + parts.len().saturating_sub(1) * 2;
    if session && hot {
        let space = usize::from(!parts.is_empty()) * 2;
        if let Some(meta) = session_meta(row, state)
            .into_iter()
            .find(|m| width(m) + space + taken <= room)
        {
            taken += space + width(&meta);
            parts.insert(0, (meta, None));
        }
    }
    let parts_x = end.saturating_sub(taken);
    let mut x = start;
    for (text, style) in lead {
        x = p.put(x, y, text, style);
    }
    p.put(
        x,
        y,
        &ellipsize(&label.0, parts_x.saturating_sub(x + 1)),
        label.1,
    );
    x = parts_x;
    for (text, status) in parts {
        let ink = status.map_or(legible_hint, |status| status_ink(status, bg, p.theme));
        x = p.put(x, y, &text, plain(ink, bg)) + 2;
    }
}

pub(super) fn divider(p: &mut Paint<'_>, y: usize, fg: Color, bg: Color) {
    let w = usize::from(p.area.width);
    if w >= 2 {
        p.put(0, y, &format!("├{}┤", "─".repeat(w - 2)), plain(fg, bg));
    }
}

pub(super) fn frame(p: &mut Paint<'_>, fg: Color, bg: Color) {
    let w = usize::from(p.area.width);
    let h = usize::from(p.area.height);
    if w < 2 || h < 2 {
        return;
    }
    let style = plain(fg, bg);
    let edge = "─".repeat(w - 2);
    p.put(0, 0, &format!("┌{edge}┐"), style);
    p.put(0, h - 1, &format!("└{edge}┘"), style);
    for y in 1..h - 1 {
        p.put(0, y, "│", style);
        p.put(w - 1, y, "│", style);
    }
}

pub(super) fn footer_pairs(
    state: &NavigatorState,
) -> &'static [(&'static str, &'static str, Option<Hit>)] {
    if state.search.is_some() {
        &[
            ("Enter", "open", None),
            ("Esc", "clear search", None),
            ("↑↓", "results", None),
        ]
    } else if state.folder.as_ref().is_some_and(|f| f.moving.is_some()) {
        &[
            ("Enter", "move", None),
            ("Esc", "cancel", None),
            ("Tab", "complete", None),
            ("C-n", "folder", None),
        ]
    } else if state.folder.is_some() {
        &[
            ("Enter", "add", None),
            ("Esc", "cancel", None),
            ("Tab", "complete", None),
            ("C-n", "folder", None),
        ]
    } else {
        &[
            ("?", "menu", Some(Hit::Help)),
            ("Esc", "chat", Some(Hit::Back)),
        ]
    }
}

pub(super) fn position_pairs<'a, T>(
    pairs: &'a [(&str, &str, Option<T>)],
    w: usize,
) -> impl Iterator<Item = (usize, usize, usize)> + 'a {
    let available = w.saturating_sub(4);
    let mut used = 0;
    let mut keep = 0;
    for (key, label, _) in pairs {
        let len = width(key) + 1 + width(label);
        let with_padding = len + usize::from(keep > 0) * 3;
        if used + with_padding > available {
            break;
        }
        used += with_padding;
        keep += 1;
    }
    let mut x = 2 + (available - used) / 2;
    pairs
        .iter()
        .take(keep)
        .enumerate()
        .map(move |(i, (key, label, _))| {
            let len = width(key) + 1 + width(label);
            let at = x;
            x += len + 3;
            (i, at, len)
        })
}

fn draw_footer(p: &mut Paint<'_>, y: usize, state: &NavigatorState, bg: Color) {
    let pairs = footer_pairs(state);
    let hint = p.color("dialog-hint");
    for (i, x, _) in position_pairs(pairs, usize::from(p.area.width)) {
        let (key, label, hit) = pairs[i];
        let (style, body) = if hit.is_some() && hit == state.hover {
            let hot = plain(
                p.color("header-active-tab-fg"),
                p.color("header-active-tab-accent"),
            );
            (hot, hot)
        } else {
            (plain(p.color("dialog-hint-key"), bg), plain(hint, bg))
        };
        let next = p.put(x, y, key, bold(style));
        let end = p.put(next, y, &format!(" {label}"), body);
        if i + 1 < position_pairs(pairs, usize::from(p.area.width)).count() {
            p.put(end, y, "   ", plain(hint, bg));
        }
    }
}

pub(super) fn field_cursor(left: usize, inner: usize, field: &Field) -> (usize, usize, usize) {
    let cap = inner.saturating_sub(5).max(1);
    let caret = field.cursor.min(field.text.len());
    let mut off = 0;
    let mut used = width(&field.text[..caret]);
    for (g, w) in graphemes(&field.text[..caret]) {
        if used < cap {
            break;
        }
        off += g.len();
        used -= w;
    }
    (left + 3 + used, off, cap)
}

pub(super) fn draw_field(
    p: &mut Paint<'_>,
    left: usize,
    y: usize,
    inner: usize,
    field: &Field,
    placeholder: &str,
    bg: Color,
) {
    let (_, off, cap) = field_cursor(left, inner, field);
    let fg = p.color("dialog-fg");
    let hint = p.color("dialog-hint");
    p.fill(left + 1, y, inner.saturating_sub(2).max(1), plain(fg, bg));
    p.put(left + 1, y, "> ", plain(hint, bg));
    if field.text.is_empty() {
        p.put(left + 3, y, &ellipsize(placeholder, cap), plain(hint, bg));
    } else {
        p.put(
            left + 3,
            y,
            &truncate_columns(&field.text[off..], cap),
            plain(fg, bg),
        );
    }
}

pub(super) fn folder_matches(folder: &Folder) -> impl Iterator<Item = &FolderEntry> {
    let needle = folder
        .field
        .text
        .rsplit('/')
        .next()
        .unwrap_or_default()
        .to_lowercase();
    let prefix = needle.clone();
    folder
        .rows
        .iter()
        .filter(move |r| r.name.to_lowercase().starts_with(&prefix))
        .chain(folder.rows.iter().filter(move |r| {
            let name = r.name.to_lowercase();
            !name.starts_with(&needle) && name.contains(&needle)
        }))
}

pub(super) fn folder_window(
    folder: &Folder,
    capacity: usize,
) -> impl Iterator<Item = (usize, &FolderEntry)> {
    let start = folder.index.map_or(0, |i| (i + 1).saturating_sub(capacity));
    folder_matches(folder)
        .enumerate()
        .skip(start)
        .take(capacity)
}

fn draw_folder(p: &mut Paint<'_>, state: &NavigatorState, folder: &Folder, bg: Color) {
    let w = usize::from(p.area.width);
    let h = usize::from(p.area.height);
    if w <= 8 || h <= 6 {
        return;
    }
    let placeholder = folder
        .moving
        .as_deref()
        .and_then(|id| project(state, id))
        .map_or_else(
            || "/absolute/directory".into(),
            |p| format!("New folder for {}", project_label(p)),
        );
    draw_field(p, 0, 3, w, &folder.field, &placeholder, bg);
    let cap = h.saturating_sub(if state.error.is_some() { 9 } else { 8 });
    let fg = p.color("dialog-fg");
    let hint = p.color("dialog-hint");
    let hint_key = p.color("dialog-hint-key");
    let complete = folder_window(folder, cap).enumerate();
    if cap > 0 && folder_matches(folder).next().is_none() {
        p.put(
            2,
            4,
            &truncate_columns(
                if folder.loading {
                    "Reading directories…"
                } else {
                    "No matching directory"
                },
                w - 4,
            ),
            plain(hint, bg),
        );
    }
    for (offset, (i, row)) in complete {
        let y = 4 + offset;
        let branch = row
            .branch
            .as_deref()
            .filter(|s| !s.trim().is_empty())
            .map(|s| truncate_columns(s, w / 3));
        let hint_x = w - 2 - branch.as_deref().map_or(0, width);
        let active = Some(i) == folder.index;
        let style = if active {
            plain(fg, bg).add_modifier(Modifier::BOLD | Modifier::REVERSED)
        } else {
            plain(fg, bg)
        };
        p.fill(1, y, hint_x.saturating_sub(1), style);
        p.put(
            1,
            y,
            &ellipsize(&format!("{}/", row.name), hint_x.saturating_sub(3)),
            style,
        );
        if let Some(branch) = branch {
            p.put(hint_x, y, &branch, plain(hint_key, bg));
        }
    }
    let y = h.saturating_sub(if state.error.is_some() { 5 } else { 4 });
    let label = if folder.saving {
        "Creating folder…"
    } else {
        "New folder  Ctrl+N"
    };
    let at = ratatui::layout::Position::new(
        p.area.x.saturating_add(2),
        p.area.y.saturating_add(y as u16),
    );
    crate::dialogs::components::render_button(
        p.area,
        p.buffer,
        at,
        label,
        crate::dialogs::components::Button {
            hovered: state.hover == Some(Hit::NewFolder),
            ..Default::default()
        },
        p.theme,
    );
}

/// Paint the sidebar at its measured rail rectangle, not the full terminal.
pub fn render(area: Rect, buffer: &mut Buffer, state: &NavigatorState, palette: &dyn Palette) {
    if !state.open || area.is_empty() {
        return;
    }
    let mut p = Paint {
        area,
        buffer,
        theme: palette,
    };
    let w = usize::from(area.width);
    let h = usize::from(area.height);
    let bg = p.color("terminal-bg");
    let fg = p.color("dialog-fg");
    let hint = p.color("dialog-hint");
    for y in 0..h {
        p.fill(0, y, w, plain(fg, bg));
    }
    frame(&mut p, hint, bg);
    for (i, y) in [2, h.saturating_sub(3)].into_iter().enumerate() {
        if y > 0 && y + 1 < h && (i == 0 || y != 2) {
            divider(&mut p, y, hint, bg);
        }
    }
    if w >= 19 && h > 3 {
        let header = p.color("header-fg");
        p.put(2, 1, "Projects", bold(plain(header, bg)));
    }
    for (i, row) in visible_entries(state, area.height).iter().enumerate() {
        draw_rail_row(&mut p, row, i + top(state), state);
    }
    if state.projects.is_empty() && state.folder.is_none() && h > 8 {
        let message = if state.loading {
            "Loading projects…"
        } else {
            "Press a to add a project"
        };
        p.put(
            2,
            top(state),
            &truncate_columns(message, w.saturating_sub(4)),
            plain(hint, bg),
        );
    }
    if h > 6
        && let Some(error) = &state.error
    {
        let warning = p.color("warning-fg");
        p.put(
            2,
            h - 4,
            &truncate_columns(error, w.saturating_sub(4)),
            plain(warning, bg),
        );
    }
    if h > 5 {
        draw_footer(&mut p, h - 2, state, bg);
    }
    if let Some(folder) = &state.folder {
        draw_folder(&mut p, state, folder, bg);
    } else if let Some(search) = &state.search
        && w > 8
        && h > 6
    {
        draw_field(
            &mut p,
            1,
            3,
            w - 4,
            &search.field,
            "Type to search saved session",
            bg,
        );
        divider(&mut p, 4, hint, bg);
    }
}

pub fn cursor(area: Rect, state: &NavigatorState) -> Option<(u16, u16)> {
    if !state.open || area.width <= 8 || area.height <= 6 {
        return None;
    }
    let w = usize::from(area.width);
    let x = if let Some(folder) = &state.folder {
        field_cursor(0, w, &folder.field).0
    } else {
        field_cursor(1, w - 4, &state.search.as_ref()?.field).0
    };
    Some((area.x + x as u16, area.y + 3))
}
