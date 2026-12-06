//! App cells, cursor and hit regions.

use ratatui::{
    buffer::Buffer,
    layout::{Position, Rect},
    style::{Color, Modifier},
};
use serde_json::Value;
use vis_tui_theme::{Palette, mix_color};
use vis_tui_width::{ellipsize, pad_right, width};

use super::{
    AppsState, Geometry, Outcome, Placement, Save, Send, Side, Status,
    diff::{self, FileStatus, Kind, Row},
    geometry, log, map,
    model::{find_node, flag, icon, items, nodes, text},
    plan::{self, Entry},
    update,
};
use crate::{
    dialogs::{self, Item, Layout, Picker, PickerOptions},
    live_views::{
        layout::{Body, Control, Row as LiveRow},
        paint::{self as live, Surface},
    },
};

const BG: &str = "dialog-bg";
const FG: &str = "dialog-fg";
const HINT: &str = "dialog-hint";
const KEY: &str = "dialog-hint-key";
const B: Modifier = Modifier::BOLD;
const NO: Modifier = Modifier::empty();

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum HitKind {
    Close,
    Log,
    Map,
    Row(usize),
}
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Hit {
    pub area: Rect,
    pub kind: HitKind,
}

fn surface<'a>(buffer: &'a mut Buffer, clip: Rect, palette: &'a dyn Palette) -> Surface<'a> {
    Surface {
        buffer,
        clip,
        palette,
        paper: BG,
    }
}

fn chip(geom: &Geometry, view: &Value, pane: bool) -> Option<(Rect, String)> {
    let b = geom.layout.bounds;
    let label = log::chip_label(items(view, "log"))?;
    let w = width(&label) as u16;
    let x = b.right().saturating_sub(5 + w);
    (x > b.x.saturating_add(8)).then(|| (Rect::new(x, b.y + u16::from(pane), w, 1), label))
}

pub fn hits(area: Rect, state: &AppsState) -> Vec<Hit> {
    let Some(view) = &state.view else {
        return Vec::new();
    };
    if state.log.is_some() {
        let layout = dialogs::measure_dialog(area, plan::host(area, state, true), state.metrics);
        return vec![Hit {
            area: layout.close,
            kind: HitKind::Close,
        }];
    }
    let geom = geometry(area, state);
    let mut hits = vec![Hit {
        area: geom.layout.close,
        kind: HitKind::Close,
    }];
    let pane = matches!(state.placement, Placement::Sidebar | Placement::Inline);
    if let Some((area, _)) = chip(&geom, view, pane) {
        hits.push(Hit {
            area,
            kind: HitKind::Log,
        });
    }
    if state.map.is_none() {
        let list = geom.layout.content;
        hits.extend(
            geom.stops
                .iter()
                .filter(|(i, _)| *i >= state.scroll && *i < state.scroll + geom.list_height)
                .map(|(i, _)| Hit {
                    area: Rect::new(list.x, list.y + (*i - state.scroll) as u16, list.width, 1),
                    kind: HitKind::Row(*i),
                }),
        );
        hits.dedup();
    } else {
        let map_area = Rect::new(
            geom.layout.content.x,
            geom.layout.content.y,
            geom.layout.inner(),
            geom.list_height.saturating_sub(1) as u16,
        );
        hits.push(Hit {
            area: map_area,
            kind: HitKind::Map,
        });
    }
    hits
}

fn pane_chrome(p: &mut Surface<'_>, b: Rect, title: &str, limit: u16, state_dot: Option<bool>) {
    if b.width < 2 || b.height < 2 {
        return;
    }
    let (left, top, inner) = (usize::from(b.x), usize::from(b.y), usize::from(b.width - 2));
    let bottom = usize::from(b.bottom() - 1);
    let right = usize::from(b.right() - 1);
    let (fg, bg) = (p.color(HINT), p.color(BG));
    for y in top..=bottom {
        p.fill_rgb(
            left + 1,
            y,
            inner,
            if state_dot.is_some() {
                Color::Reset
            } else {
                fg
            },
            bg,
        );
        if y != top && y != bottom {
            p.cell(left, y, "│", fg, bg, NO);
            p.cell(right, y, "│", fg, bg, NO);
        }
    }
    let line = "─".repeat(inner);
    for (row, a, b) in [
        (top, '┌', '┐'),
        (bottom, '└', '┘'),
        (top + 2, '├', '┤'),
        (bottom.saturating_sub(2), '├', '┤'),
    ] {
        if row == top && a != '┌' || row >= bottom && a != '└' {
            continue;
        }
        p.write_rgb(left, row, &format!("{a}{line}{b}"), (fg, bg, NO));
    }
    if b.height > 3 {
        let shown = ellipsize(title, usize::from(limit));
        p.write(left + 2, top + 1, &shown, ("header-fg", BG, B));
        if let Some(live) = state_dot
            && shown.ends_with('●')
        {
            p.write(
                left + 1 + width(&shown),
                top + 1,
                "●",
                (if live { "status-ok" } else { "status-bad" }, BG, NO),
            );
        }
    }
}

fn selected(p: &mut Surface<'_>, x: usize, y: usize, inner: usize, text: &str) {
    let style = (p.color(FG), p.color(BG), B | Modifier::REVERSED);
    let mut text = format!(" {text}");
    if width(&text) < inner {
        text.push_str(&" ".repeat(inner - width(&text)));
    }
    p.write_rgb(x + 1, y, &ellipsize(&text, inner), style);
}

fn trim_utf16(s: &str, limit: usize) -> &str {
    let mut len = 0;
    for (byte, ch) in s.char_indices() {
        if len >= limit {
            return &s[byte..];
        }
        len += ch.len_utf16();
    }
    ""
}
fn take_utf16(s: &str, limit: usize) -> &str {
    &s[..s.len() - trim_utf16(s, limit).len()]
}

fn shown(row: &Row, cols: usize, horizontal: usize) -> String {
    let (gutter, body) = row.parts();
    if let Some(counts) = row.count_label() {
        let room = cols.saturating_sub(width(&gutter) + width(&counts) + 2);
        if room > 0 {
            return format!(
                "{gutter}{}{counts}",
                pad_right(&row.file_title(room), room + 2)
            );
        }
    }
    let body = if row.kind.code() || matches!(row.kind, Kind::Hunk | Kind::Meta) {
        trim_utf16(&body, horizontal)
    } else {
        &body
    };
    ellipsize(&format!("{gutter}{body}"), cols.max(1)).into_owned()
}

fn code(
    p: &mut Surface<'_>,
    x: usize,
    y: usize,
    inner: usize,
    row: &Row,
    horizontal: usize,
    selected: bool,
) {
    if inner == 0 {
        return;
    }
    let change = match row.kind {
        Kind::Add => Some(("code-ok-bg", "code-success-fg")),
        Kind::Del => Some(("code-err-bg", "code-error-fg")),
        _ => None,
    };
    let mut paper = p.color(change.map_or(BG, |c| c.0));
    let fg = p.color(FG);
    if selected {
        paper = mix_color(paper, fg, 0.18);
    }
    let gutter_ink = p
        .palette
        .legible_ink(p.color(change.map_or(HINT, |c| c.1)), paper);
    let body_ink = p.palette.legible_ink(fg, paper);
    let cols = inner.saturating_sub(3).max(1);
    let (gutter, _) = row.parts();
    let gw = width(&gutter).min(cols);
    let text = shown(row, cols, horizontal);
    let body = ellipsize(
        text.get(gutter.len()..).unwrap_or_default(),
        cols.saturating_sub(gw),
    );
    p.fill_rgb(x + 1, y, inner, fg, paper);
    if change.is_some() {
        p.write_rgb(x + 1, y, "┃", (gutter_ink, paper, NO));
    }
    p.write_rgb(x + 2, y, &ellipsize(&gutter, gw), (gutter_ink, paper, NO));
    p.write_rgb(x + 2 + gw, y, &body, (body_ink, paper, NO));
    if let (Some(mark), Some((_, ink))) = (&row.mark, change) {
        let from = mark.start.saturating_sub(horizontal);
        let to = mark.end.saturating_sub(horizontal);
        let upto = take_utf16(&body, to);
        let before = take_utf16(upto, from);
        if before.len() < upto.len() {
            let bg = mix_color(paper, p.color(ink), 0.2);
            let fg = p.palette.legible_ink(body_ink, bg);
            p.write_rgb(
                x + 2 + gw + width(before),
                y,
                &upto[before.len()..],
                (fg, bg, NO),
            );
        }
    }
}

fn thread(p: &mut Surface<'_>, x: usize, y: usize, inner: usize, row: &Row, content: &str) {
    let fg = p.color(FG);
    let bg = p.color(BG);
    let paper = p.color("code-block-bg");
    p.fill_rgb(x + 1, y, inner, fg, mix_color(bg, fg, 0.04));
    p.fill_rgb(x + 6, y, inner.saturating_sub(6), fg, paper);
    let edge = p
        .palette
        .legible_ink(p.color("header-active-tab-accent"), paper);
    p.write_rgb(x + 6, y, "┃", (edge, paper, NO));
    let role = if matches!(row.kind, Kind::Thread | Kind::MessageHead | Kind::DraftHead) {
        HINT
    } else {
        "code-block-fg"
    };
    let ink = p.palette.legible_ink(p.color(role), paper);
    p.write_rgb(x + 8, y, trim_utf16(content, 6), (ink, paper, NO));
}

fn file(p: &mut Surface<'_>, x: usize, y: usize, inner: usize, row: &Row, text: &str, fg: Color) {
    let bg = p.color(BG);
    p.fill_rgb(x + 1, y, inner, fg, bg);
    p.write_rgb(x + 2, y, text, (fg, bg, NO));
    let role = match row.status {
        FileStatus::Added => "status-ok",
        FileStatus::Deleted => "footer-error-fg",
        FileStatus::Renamed if row.kind == Kind::FileItem => "footer-warning-fg",
        _ => "header-active-tab-accent",
    };
    let ink = p.palette.legible_ink(p.color(role), bg);
    let after = trim_utf16(text, 2);
    let label = if row.kind == Kind::FileItem {
        after
    } else {
        take_utf16(after, 1)
    };
    p.write_rgb(x + 4, y, label, (ink, bg, NO));
    if row.status == FileStatus::Renamed
        && let Some((before, _)) = after.strip_prefix("R ").and_then(|s| s.split_once(" → "))
    {
        p.write(x + 6, y, before, (HINT, BG, NO));
    }
    if let Some(counts) = row.count_label()
        && let Some(i) = text.rfind(&counts)
    {
        let mut col = x + 2 + width(&text[..i]);
        for part in counts.split(' ') {
            let role = if part.starts_with('-') {
                "footer-error-fg"
            } else {
                "status-ok"
            };
            let color = p.palette.legible_ink(p.color(role), bg);
            p.write_rgb(col, y, part, (color, bg, NO));
            col += width(part) + 1;
        }
    }
}

fn review(
    p: &mut Surface<'_>,
    x: usize,
    y: usize,
    inner: usize,
    row: &Row,
    state: &AppsState,
    focused: bool,
) {
    let bg = p.color(BG);
    let cols = inner.saturating_sub(3).max(1);
    if let Some(split) = &row.split {
        p.fill_rgb(x + 1, y, inner, p.color(FG), bg);
        let half = inner / 2;
        if let Some(left) = &split.old {
            code(
                p,
                x,
                y,
                half,
                left,
                state.horizontal,
                focused && state.side == Side::Old,
            );
        }
        if let Some(right) = &split.new {
            code(
                p,
                x + half,
                y,
                inner - half,
                right,
                state.horizontal,
                focused && state.side == Side::New,
            );
        }
    } else if row.kind.code() {
        code(p, x, y, inner, row, state.horizontal, focused);
    } else {
        let shown = shown(row, cols, state.horizontal);
        if focused {
            selected(p, x, y, inner, &shown);
            return;
        }
        if row.kind.thread() {
            thread(p, x, y, inner, row, &shown);
            return;
        }
        let role = match row.kind {
            Kind::Title | Kind::File => "header-active-tab-accent",
            Kind::Meta => HINT,
            Kind::ReceiptsHead | Kind::Discussion => KEY,
            Kind::Receipt
                if row
                    .preview
                    .as_ref()
                    .is_some_and(|r| r["status"] == "failed") =>
            {
                "footer-error-fg"
            }
            _ => FG,
        };
        let fg = p.palette.legible_ink(p.color(role), bg);
        match row.kind {
            Kind::File | Kind::FileItem => file(p, x, y, inner, row, &shown, fg),
            Kind::Hunk => {
                let base_hint = p.color(HINT);
                p.fill_rgb(x + 1, y, inner, p.palette.legible_ink(base_hint, bg), bg);
                let hunk_bg = mix_color(bg, p.color(FG), 0.06);
                p.write_rgb(
                    x + 2,
                    y,
                    &pad_right(&shown, cols),
                    (p.palette.legible_ink(base_hint, hunk_bg), hunk_bg, NO),
                );
            }
            Kind::Empty => {
                p.fill_rgb(x + 1, y, inner, fg, bg);
                p.write(
                    x + 2 + cols.saturating_sub(width(&shown)) / 2,
                    y,
                    &shown,
                    (HINT, BG, NO),
                );
            }
            _ => {
                p.fill_rgb(x + 1, y, inner, fg, bg);
                p.write_rgb(x + 2, y, &shown, (fg, bg, NO));
            }
        }
    }
}

fn paint_fields(p: &mut Surface<'_>, left: usize, y: usize, inner: usize, row: &LiveRow) {
    let shift = row.indent.min(inner);
    let left = left + shift;
    let inner = inner - shift;
    match &row.body {
        Body::Columns { slots, rows } => {
            for (slot, row) in slots.iter().zip(rows) {
                if let Some(row) = row {
                    paint_fields(
                        p,
                        left + slot.x,
                        y,
                        slot.width.min(inner.saturating_sub(slot.x)),
                        row,
                    );
                }
            }
        }
        Body::SectionChild(row) => paint_fields(p, left + 3, y, inner.saturating_sub(5), row),
        _ if row
            .segments
            .first()
            .is_some_and(|s| s.bg == Some("input-field-bg")) =>
        {
            let bg = p.color("input-field-bg");
            let cols = inner.saturating_sub(5).max(1);
            p.fill_rgb(left + 1, y, (cols + 3).min(inner), p.color("box-fg"), bg);
            p.write_rgb(
                left + 1,
                y,
                "┃",
                (p.color("header-active-tab-accent"), bg, NO),
            );
            if let Some(seg) = row.segments.first() {
                p.write(
                    left + 2,
                    y,
                    &ellipsize(&seg.text, cols),
                    (seg.fg, "input-field-bg", seg.modifiers),
                );
            }
        }
        _ => {}
    }
}

fn status_line(state: &AppsState) -> (String, bool) {
    let mut parts = Vec::new();
    if let Some(notice) = &state.notice {
        parts.push(notice.clone());
    }
    if let Some(save) = &state.save {
        parts.push(match save {
            Save::Saving { .. } => "Saving…".into(),
            Save::Saved(seq) => format!("Saved · state {seq}"),
            Save::Skipped(label) => (*label).into(),
            Save::Refused(_, Some(detail)) => detail.clone(),
            Save::Refused(outcome, None) => match outcome {
                Outcome::Offline => "Offline: not saved",
                Outcome::Conflict => "Conflict: the app changed, review and save again",
                Outcome::Closed => "Closed: read only",
                Outcome::Invalid => "Not saved: check the input",
                _ => "Save failed",
            }
            .into(),
        });
    }
    if let Some(send) = &state.send {
        parts.push(match send {
            Send::Sending { .. } => "Sending…".into(),
            Send::Sent(id) => format!("Sent · {id}"),
            Send::Refused(outcome, _) => match outcome {
                Outcome::Offline => "Offline: not sent, retry keeps the same key",
                Outcome::Conflict => "Conflict: the app changed, send again",
                Outcome::Closed => "Closed: read only",
                Outcome::Invalid => "Not sent: check the input",
                _ => "Send failed, retry keeps the same key",
            }
            .into(),
        });
    }
    let warning = matches!(state.save, Some(Save::Refused(..)))
        || (state.save.is_none() && matches!(state.send, Some(Send::Refused(..))));
    (parts.join("  ·  "), warning)
}

pub(super) fn enter_label(
    geom: &Geometry,
    state: &AppsState,
    view: &Value,
) -> Option<&'static str> {
    let row = geom.rows.get(state.selected)?;
    let cell = state
        .focus
        .filter(|(i, _)| *i == state.selected)
        .map_or(0, |(_, c)| c);
    if let Some(r) = row.review() {
        return match r.kind {
            Kind::File => Some("fold"),
            Kind::FileItem => Some("go to"),
            _ => diff::target(view, r, state.side).map(|_| "comment"),
        };
    }
    if state.focus.is_none()
        && matches!(row, Entry::Live(r) if matches!(r.body, Body::Columns { .. }))
    {
        return Some("press");
    }
    Some(match row.controls().get(cell) {
        Some(Control::Expand(_)) => "fold or expand",
        Some(Control::Edit(_)) => "edit",
        Some(Control::Select { node, .. }) => {
            if let Some(canvas) = find_node(view, node).filter(|n| text(n, "type") == "canvas") {
                if flag(canvas, "is_selectable") {
                    "select"
                } else {
                    "new thread"
                }
            } else {
                "press"
            }
        }
        Some(Control::OpenMedia { play: true, .. }) => "play",
        Some(Control::OpenMedia { .. }) => "open",
        _ => "press",
    })
}

fn footer(geom: &Geometry, state: &AppsState, view: &Value) -> Vec<(String, String)> {
    let pair = |key: &str, action: &str| (key.into(), action.into());
    let rename = |key: &str| {
        if geom.shortcut.iter().any(|s| s["key"] == key) {
            format!("C-x {key}")
        } else {
            key.into()
        }
    };
    if let Some(editor) = &state.editor {
        let mut out = vec![pair("C-Enter/C-s", "save")];
        if editor.target.draft.is_some() {
            out.push(pair("C-d", "remove draft"));
        }
        out.push(pair("Esc", "cancel"));
        return out;
    }
    if state.search.is_some() {
        return vec![pair("Enter/S-Enter", "find"), pair("Esc", "back")];
    }
    if state.prefix {
        return vec![pair("C-x", "surface key"), pair("?", "keys")];
    }
    let enter = enter_label(geom, state, view).map(|label| (rename("Enter"), label.into()));
    if geom.form_id.is_some() {
        return std::iter::once(pair("Esc", "close form"))
            .chain(enter)
            .collect();
    }
    let canvases = nodes(view).any(|n| n["type"] == "canvas");
    let map_letter = !flag(view, "is_transient")
        && !geom.shortcut.iter().any(|s| s["key"] == "m")
        && (state.map.is_some() || enter_label(geom, state, view) != Some("edit"));
    let toggle = if map_letter { "F4/m" } else { "F4" };
    if let Some(map) = &state.map {
        if find_node(view, &map.node_id).is_some_and(|node| flag(node, "is_locked")) {
            return vec![
                pair(toggle, "list"),
                pair("Tab", "cards"),
                pair("", "Locked"),
            ];
        }
        if geom.layout.inner() <= 66 {
            return vec![pair(&format!("{toggle} list   ↑↓←→ +/- 0 Tab"), "")];
        }
        let mut hints = vec![
            pair(toggle, "list"),
            pair("↑↓←→", "pan"),
            pair("+/-", "zoom"),
            pair("0", "fit"),
            pair("Tab", "cards"),
            pair("S-wheel", "sideways"),
            pair("C-wheel", "zoom"),
        ];
        if map.manual {
            hints.push(pair("End", "owner view"));
        }
        return hints;
    }
    let mut out = Vec::new();
    if geom.auto_keys && !Status::from_wire(view).waits() {
        for shortcut in &geom.shortcut {
            let key = text(shortcut, "key");
            let label = text(shortcut, "label");
            let node_label =
                find_node(view, text(shortcut, "node_id")).map_or("", |node| text(node, "label"));
            let label = [label, node_label, text(shortcut, "action")]
                .into_iter()
                .find(|label| !label.is_empty())
                .unwrap_or_default();
            out.push((key.into(), label.into()));
        }
        out.extend(enter);
        out.push(if canvases {
            pair(toggle, "map")
        } else {
            (rename("?"), "keys".into())
        });
    } else {
        out.push((rename("?"), "keys".into()));
        if canvases {
            out.push(pair(toggle, "map"));
        }
        out.extend(enter);
    }
    out
}

fn hints(
    buffer: &mut Buffer,
    geom: Layout,
    palette: &dyn Palette,
    pairs: &[(String, String)],
    editing: bool,
) {
    let pairs: Vec<_> = pairs
        .iter()
        .map(|(k, a)| (k.as_str(), a.as_str()))
        .collect();
    let mut fitted = dialogs::keep_last_hint(&pairs, usize::from(geom.inner().saturating_sub(2)));
    if editing && fitted.len() == 1 {
        fitted = vec![("C-s", "save")];
    }
    dialogs::render_hint_bar(geom, buffer, palette, &fitted);
}

fn editor_lines(state: &AppsState, geom: &Geometry) -> Option<(Position, usize)> {
    let editor = state.editor.as_ref()?;
    if geom.field_height == 0 {
        return None;
    }
    let before = &editor.input.text()[..editor.input.caret()];
    let row = before.bytes().filter(|b| *b == b'\n').count();
    let col = before.rsplit('\n').next().map_or(0, width);
    let first = (row + 1).saturating_sub(geom.field_height);
    let top = usize::from(geom.layout.content.y)
        + geom.list_height
        + usize::from(geom.status)
        + usize::from(geom.editor_title);
    Some((
        Position::new(
            geom.layout
                .bounds
                .x
                .saturating_add(2 + col.min(geom.text_width() - 1) as u16),
            (top + row - first) as u16,
        ),
        first,
    ))
}

pub fn cursor(area: Rect, state: &AppsState) -> Option<Position> {
    if state.log.is_some() || state.key_menu.is_some() {
        return None;
    }
    editor_lines(state, &geometry(area, state)).map(|(at, _)| at)
}

fn paint_editor(p: &mut Surface<'_>, state: &AppsState, geom: &Geometry) {
    let Some(editor) = &state.editor else {
        return;
    };
    let Some((_, first)) = editor_lines(state, geom) else {
        return;
    };
    let x = usize::from(geom.layout.bounds.x) + 2;
    let cols = geom.text_width();
    let top = usize::from(geom.layout.content.y)
        + geom.list_height
        + usize::from(geom.status)
        + usize::from(geom.editor_title);
    if geom.editor_title {
        p.write(
            x,
            top - 1,
            &ellipsize(&editor.target.label(), cols),
            (KEY, BG, NO),
        );
    }
    let fg = p.color("code-block-fg");
    let bg = p.color("code-block-bg");
    for y in top..top + geom.field_height {
        p.fill_rgb(x, y, cols, fg, bg);
    }
    for (i, line) in editor
        .input
        .text()
        .split('\n')
        .skip(first)
        .take(geom.field_height)
        .enumerate()
    {
        p.write_rgb(x, top + i, &ellipsize(line, cols), (fg, bg, NO));
    }
}

fn app_title(view: &Value) -> &str {
    view["title"]
        .as_str()
        .filter(|s| !s.is_empty())
        .unwrap_or("App")
}

pub fn render_log(area: Rect, buffer: &mut Buffer, state: &AppsState, palette: &dyn Palette) {
    let (Some(view), Some(log)) = (&state.view, &state.log) else {
        return;
    };
    let filter = if log.minimum == log::Level::Debug {
        String::new()
    } else {
        format!(" · {} and above", log.minimum.name())
    };
    let title = format!("Log · {}{filter}", app_title(view));
    let geom = dialogs::render_dialog_host(
        area,
        buffer,
        &title,
        plan::host(area, state, true),
        state.metrics,
        palette,
    );
    let (x, inner) = (usize::from(geom.bounds.x), usize::from(geom.inner()));
    let cols = inner.saturating_sub(3).max(1);
    let rows = log::rows(items(view, "log"), log, cols, state.utc_offset_seconds);
    let mut p = surface(buffer, area, palette);
    let top = usize::from(geom.content.y);
    let height = usize::from(geom.content.height);
    for y in top..top + height {
        p.fill(x + 1, y, inner, FG);
    }
    if rows.is_empty() {
        p.write(
            x + 2,
            top,
            &ellipsize("The filter shows no entries", cols),
            (HINT, BG, NO),
        );
    }
    for (i, entry) in rows.iter().enumerate().skip(log.scroll).take(height) {
        let y = top + i - log.scroll;
        let text = ellipsize(&entry.text, cols);
        if i == log.selected {
            selected(&mut p, x, y, inner, &text);
        } else {
            p.write(
                x + 2,
                y,
                &text,
                (
                    if entry.detail {
                        HINT
                    } else {
                        entry.level.role()
                    },
                    BG,
                    NO,
                ),
            );
        }
    }
    let pairs = [
        ("↑/↓", "move"),
        ("Enter", "detail"),
        ("f", "level"),
        ("Esc", "close"),
    ]
    .map(|(k, a)| (k.into(), a.into()));
    hints(buffer, geom, palette, &pairs, false);
}

fn paint_map(p: &mut Surface<'_>, state: &AppsState, geom: &Geometry, view: &Value) -> bool {
    let Some(map_state) = &state.map else {
        return false;
    };
    let Some(node) = find_node(view, &map_state.node_id) else {
        return false;
    };
    let clip = Rect::new(
        geom.layout.content.x,
        geom.layout.content.y,
        geom.layout.inner(),
        geom.list_height.saturating_sub(1) as u16,
    );
    let status = map::paint(p, node, map_state, clip);
    if geom.list_height > 1 {
        p.write(
            clip.x.into(),
            clip.bottom().into(),
            &ellipsize(&status, usize::from(clip.width)),
            (HINT, BG, NO),
        );
    }
    true
}

fn overlays(p: &mut Surface<'_>, geom: &Geometry, state: &AppsState, view: &Value) {
    if let Some((id, at)) = state.menu.last()
        && let Some(node) = find_node(view, id)
    {
        let items = items(node, "children");
        let b = geom.layout.bounds;
        let (width, height) = (
            b.width.min(44),
            b.height.min(items.len().saturating_add(4) as u16),
        );
        if width < 6 || height < 5 {
            return;
        }
        let box_ = Rect::new(
            b.x + (b.width - width) / 2,
            b.y + (b.height - height) / 2,
            width,
            height,
        );
        pane_chrome(p, box_, text(node, "label"), width - 4, None);
        let capacity = usize::from(height - 4);
        let start = (*at + 1).saturating_sub(capacity);
        for (i, item) in items.iter().enumerate().skip(start).take(capacity) {
            let (x, y) = (usize::from(box_.x) + 2, usize::from(box_.y) + 2 + i - start);
            let value = if item["type"] == "divider" {
                "─".repeat(usize::from(width - 4))
            } else {
                format!(
                    "{}{}{}",
                    if flag(item, "is_selected") {
                        "✓ "
                    } else {
                        "  "
                    },
                    text(item, "label"),
                    if item["type"] == "menu" { " ▸" } else { "" }
                )
            };
            let (fg, bg) = if i == *at {
                ("header-active-tab-fg", "header-active-tab-bg")
            } else if flag(item, "is_disabled") {
                (HINT, BG)
            } else {
                (FG, BG)
            };
            p.fill_rgb(x - 1, y, usize::from(width - 2), p.color(fg), p.color(bg));
            p.write(
                x,
                y,
                &ellipsize(&value, usize::from(width - 4)),
                (fg, bg, NO),
            );
        }
    }
}

fn paint_app(
    area: Rect,
    buffer: &mut Buffer,
    state: &AppsState,
    palette: &dyn Palette,
    geom: &Geometry,
    view: &Value,
) {
    let layout = geom.layout;
    let (x, y, inner) = (
        usize::from(layout.bounds.x),
        usize::from(layout.content.y),
        usize::from(layout.inner()),
    );
    let title = format!("{}  {}  ●", icon(view), app_title(view));
    let pane =
        matches!(state.placement, Placement::Sidebar | Placement::Inline) || geom.form_id.is_some();
    let chip = if geom.form_id.is_none() {
        chip(geom, view, pane)
    } else {
        None
    };
    let connected = Status::from_wire(view) == Status::Live;
    if !pane {
        dialogs::render_dialog_host(area, buffer, &title, geom.host, state.metrics, palette);
    }
    let mut p = surface(buffer, area, palette);
    if pane {
        let (title, dot) = if let Some(id) = &geom.form_id {
            (find_node(view, id).map_or("", |n| text(n, "label")), None)
        } else {
            (title.as_str(), Some(connected))
        };
        let limit = chip
            .as_ref()
            .map_or(layout.inner().saturating_sub(2), |(a, _)| {
                a.x.saturating_sub(layout.bounds.x + 4)
            });
        pane_chrome(&mut p, layout.bounds, title, limit, dot);
    } else {
        let painted = ellipsize(&title, inner.saturating_sub(2));
        if painted.ends_with('●') {
            let total = width(&painted);
            let col = x + inner.saturating_sub(total) / 2 + total;
            p.write(
                col,
                usize::from(layout.bounds.y) + 1,
                "●",
                (
                    if connected { "status-ok" } else { "status-bad" },
                    "dialog-title-bg",
                    NO,
                ),
            );
        }
    }
    if let Some((at, label)) = chip {
        p.write(
            at.x.into(),
            at.y.into(),
            &label,
            (
                if log::error_count(items(view, "log")) > 0 {
                    "status-bad"
                } else {
                    HINT
                },
                BG,
                NO,
            ),
        );
    }
    let cols = geom.text_width();
    if geom.form_id.is_none() {
        for row in y..y + usize::from(layout.content.height) {
            p.fill(x + 1, row, inner, FG);
        }
    }
    if !paint_map(&mut p, state, geom, view) {
        if geom.rows.is_empty() && geom.list_height > 0 {
            p.write(
                x + 2,
                y,
                &ellipsize("This app shows nothing yet", cols),
                (HINT, BG, NO),
            );
        }
        for (idx, entry) in geom
            .rows
            .iter()
            .enumerate()
            .skip(state.scroll)
            .take(geom.list_height)
        {
            let ry = y + idx - state.scroll;
            match entry {
                Entry::Review(row) => {
                    review(&mut p, x, ry, inner, row, state, idx == state.selected)
                }
                Entry::Live(row) => {
                    live::paint_row(&mut p, x, ry, inner, text(view, "id"), row, &mut Vec::new());
                    paint_fields(&mut p, x, ry, inner, row);
                    if idx == state.selected && geom.stops.iter().any(|(i, _)| *i == idx) {
                        let focus = state.focus.filter(|(i, _)| *i == idx).map_or(0, |(_, c)| c);
                        if let Some(cell) = entry.cells(inner).get(focus) {
                            let indent = cell.row.indent.min(cell.inner);
                            let left = x + cell.left + indent;
                            let shown = cell.row.text();
                            if shown.trim().is_empty()
                                || cell
                                    .row
                                    .segments
                                    .first()
                                    .is_some_and(|s| s.bg == Some("input-field-bg"))
                            {
                                p.write(
                                    left + 1,
                                    ry,
                                    "▸",
                                    ("header-active-tab-fg", "header-active-tab-bg", NO),
                                );
                            } else {
                                p.write(
                                    left + 2,
                                    ry,
                                    &ellipsize(
                                        &shown,
                                        cell.inner.saturating_sub(indent + 3).max(1),
                                    ),
                                    ("header-active-tab-fg", "header-active-tab-bg", B),
                                );
                            }
                        }
                    }
                }
            }
        }
    }
    if geom.status {
        let (status, warning) = status_line(state);
        p.write(
            x + 2,
            y + geom.list_height,
            &ellipsize(&status, cols),
            (if warning { "footer-warning-fg" } else { HINT }, BG, NO),
        );
    }
    paint_editor(&mut p, state, geom);
    hints(
        buffer,
        layout,
        palette,
        &footer(geom, state, view),
        state.editor.is_some(),
    );
    overlays(&mut surface(buffer, area, palette), geom, state, view);
}

pub fn render(area: Rect, buffer: &mut Buffer, state: &AppsState, palette: &dyn Palette) {
    let area = area.intersection(buffer.area);
    let Some(view) = &state.view else {
        return;
    };
    if state.log.is_some() {
        render_log(area, buffer, state, palette);
        return;
    }
    if let Some(selected) = state.key_menu {
        let geom = geometry(area, state);
        let entries = update::key_menu(state, &geom);
        let items = entries
            .iter()
            .map(|entry| {
                let section = update::menu_section(entry);
                Item {
                    label: entry.1.clone(),
                    hint: (!section).then(|| entry.0.clone()),
                    section,
                    ..Item::default()
                }
            })
            .collect();
        let picker = Picker::new(
            items,
            PickerOptions {
                enter_label: Some("run".into()),
                min_width: 44,
                selected,
                ..PickerOptions::default()
            },
        );
        let host = dialogs::HostOptions {
            shadow_ink: palette.color(FG),
            ..dialogs::HostOptions::default()
        };
        picker.render(area, buffer, "App keys", host, state.metrics, palette);
        return;
    }
    let geom = geometry(area, state);
    if geom.form_id.is_some() {
        let mut background = state.clone();
        background.dismissed.extend(
            nodes(view)
                .filter(|n| n["type"] == "dialog")
                .map(|n| text(n, "id").into()),
        );
        background.editor = None;
        let focus = state.background_focus.unwrap_or_default();
        background.selected = focus.selected;
        background.scroll = focus.scroll;
        background.focus = focus.cell;
        let parent_geom = geometry(area, &background);
        paint_app(area, buffer, &background, palette, &parent_geom, view);
    }
    paint_app(area, buffer, state, palette, &geom, view);
}
