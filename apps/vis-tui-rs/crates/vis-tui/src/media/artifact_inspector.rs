//! Attachment table, selection model, and image viewer geometry.
use std::{
    collections::{HashMap, HashSet},
    sync::Arc,
};

use image::RgbaImage;
use ratatui::{buffer::Buffer, layout::Rect, style::Modifier};
use serde_json::Value;
use vis_tui_theme::Palette;
use vis_tui_width::{ellipsize, width};

use super::{
    attachments::format_bytes,
    fill, ink,
    picture::paint_half_blocks,
    put,
    terminal_image::{Crop, Pixels},
};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Source {
    Staged,
    Sent,
    Produced,
}
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Row {
    pub source: Source,
    pub filename: String,
    pub media_type: String,
    pub version_count: Option<usize>,
    pub value: Value,
}

impl Row {
    pub fn produced(value: &Value) -> Self {
        Self {
            source: Source::Produced,
            filename: value["filename"].as_str().unwrap_or("artifact").to_owned(),
            media_type: value["media_type"]
                .as_str()
                .unwrap_or("application/octet-stream")
                .to_owned(),
            version_count: None,
            value: value.clone(),
        }
    }

    pub fn is_live(&self) -> bool {
        self.media_type.split(';').next().is_some_and(|mime| {
            mime.trim()
                .eq_ignore_ascii_case("application/vnd.vis.live+ndjson")
        })
    }

    pub fn reference(&self) -> bool {
        self.value["storage"] == "reference"
    }
    pub fn mcp_app_locator(&self) -> Option<(&str, u64)> {
        if self.source != Source::Produced
            || !self
                .media_type
                .split(';')
                .next()?
                .trim()
                .eq_ignore_ascii_case("application/vnd.vis.mcp-app+json")
        {
            return None;
        }
        Some((
            self.value["iteration_id"].as_str()?,
            self.value["index"].as_u64()?,
        ))
    }

    pub fn is_image(&self) -> bool {
        !self.reference() && self.media_type.starts_with("image/")
    }

    fn kind(&self) -> String {
        let simple =
            |s: &str| (1..=5).contains(&s.len()) && s.bytes().all(|b| b.is_ascii_alphanumeric());
        self.filename
            .rsplit_once('.')
            .filter(|(_, s)| simple(s))
            .or_else(|| self.media_type.rsplit_once('/').filter(|(_, s)| simple(s)))
            .map_or_else(|| "File".into(), |(_, s)| s.to_ascii_uppercase())
    }

    fn text(&self, n: usize) -> Option<String> {
        match n {
            0 => Some(self.filename.clone()),
            1 if self.source == Source::Sent => self.value["label"]
                .as_str()
                .filter(|s| !s.is_empty())
                .map(str::to_owned),
            1 => {
                let mut out = vec![self.kind()];
                if let Some(size) = self.value["size"].as_u64() {
                    out.push(format_bytes(size));
                }
                if self.source == Source::Produced {
                    if let Some(version) = self.value["version"].as_u64() {
                        out.push(format!("v{version}"));
                    }
                    if let Some(n) = self.version_count.filter(|&n| n > 1) {
                        out.push(format!("{n} versions"));
                    }
                }
                Some(out.join(" · "))
            }
            2 if self.reference() && self.source != Source::Sent => Some(format!(
                "On gateway: {}",
                self.value["path"].as_str().unwrap_or("")
            )),
            _ => None,
        }
    }
}

/// The session artifact list is oldest to newest. Keep newest per filename.
pub fn inspector_rows(staged: &[Value], sent: &[Value], produced: &[Value]) -> Vec<Row> {
    let mut rows = Vec::new();
    let get_name = |value: &Value, source| match source {
        Source::Staged => value["filename"]
            .as_str()
            .unwrap_or("attachment")
            .to_owned(),
        Source::Sent => value["name"].as_str().unwrap_or("picture").to_owned(),
        Source::Produced => value["filename"].as_str().unwrap_or("artifact").to_owned(),
    };
    let row = |value: &Value, source, version_count| Row {
        source,
        filename: get_name(value, source),
        version_count,
        media_type: if source == Source::Sent {
            value["mime"].as_str().unwrap_or("image/png")
        } else {
            value["media_type"]
                .as_str()
                .unwrap_or("application/octet-stream")
        }
        .to_owned(),
        value: value.clone(),
    };
    rows.extend(staged.iter().map(|value| row(value, Source::Staged, None)));
    rows.extend(sent.iter().map(|value| row(value, Source::Sent, None)));
    let mut counts = HashMap::new();
    for value in produced {
        *counts.entry(get_name(value, Source::Produced)).or_insert(0) += 1;
    }
    let mut seen = HashSet::new();
    for value in produced.iter().rev() {
        let name = get_name(value, Source::Produced);
        if seen.insert(name.clone()) {
            rows.push(Row {
                version_count: counts.get(&name).copied(),
                ..Row::produced(value)
            });
        }
    }
    rows
}

#[derive(Debug, Clone, Default)]
pub enum Thumbnail {
    #[default]
    Missing,
    Loading,
    Ready(Arc<RgbaImage>),
}

#[derive(Debug, Clone, Default)]
pub struct InspectorState {
    pub rows: Vec<Row>,
    pub selected: usize,
    pub scroll: usize,
    pub error: Option<String>,
    pub thumbnails: HashMap<usize, Thumbnail>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum InspectorMsg {
    Up,
    Down,
    PageUp,
    PageDown,
    Home,
    End,
    Read,
    External,
    Remove,
    Close,
}
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum InspectorAction {
    Open(Row),
    View(Row),
    Remove(Row),
    Close,
}

impl InspectorState {
    pub fn line_count(&self) -> usize {
        lines(&self.rows).len()
    }

    pub fn reconcile(&mut self, height: u16) {
        self.selected = self.selected.min(self.rows.len().saturating_sub(1));
        let lines = lines(&self.rows);
        let start = lines
            .iter()
            .position(|l| matches!(l, Line::Cell(index, 0) if *index == self.selected))
            .unwrap_or(0);
        let first = (0..start)
            .rev()
            .find(|&i| matches!(lines[i], Line::Cell(_, _)))
            .map_or(0, |i| i + 1);
        let last = (start + BLOCK_H).min(lines.len().saturating_sub(1));
        let height = usize::from(height.max(1));
        self.scroll = self
            .scroll
            .max((last + 1).saturating_sub(height))
            .min(first)
            .min(lines.len().saturating_sub(height));
    }

    pub fn update(&mut self, msg: InspectorMsg, height: u16) -> Option<InspectorAction> {
        let page = (usize::from(height) / (BLOCK_H + 1)).max(1);
        let row = || self.rows.get(self.selected).cloned();
        match msg {
            InspectorMsg::Up => self.selected = self.selected.saturating_sub(1),
            InspectorMsg::Down => self.selected = self.selected.saturating_add(1),
            InspectorMsg::PageUp => self.selected = self.selected.saturating_sub(page),
            InspectorMsg::PageDown => self.selected = self.selected.saturating_add(page),
            InspectorMsg::Home => self.selected = 0,
            InspectorMsg::End => self.selected = self.rows.len().saturating_sub(1),
            InspectorMsg::Read => {
                return row()
                    .map(|r| {
                        if r.source == Source::Sent {
                            InspectorAction::View(r)
                        } else {
                            InspectorAction::Open(r)
                        }
                    })
                    .or(Some(InspectorAction::Close));
            }
            InspectorMsg::External => return row().map(InspectorAction::Open),
            InspectorMsg::Remove => {
                return Some(
                    row()
                        .filter(|r| r.source == Source::Staged)
                        .map_or(InspectorAction::Close, InspectorAction::Remove),
                );
            }
            InspectorMsg::Close => return Some(InspectorAction::Close),
        }
        self.reconcile(height);
        None
    }
}

const BLOCK_H: usize = 3;
const THUMB_COLS: u16 = 12;
const RULE_X: u16 = 14;

#[derive(Clone, Copy)]
enum Line {
    Heading(&'static str),
    Rule(char),
    Cell(usize, usize),
    Empty,
}
fn lines(rows: &[Row]) -> Vec<Line> {
    let mut out = Vec::new();
    for (source, title) in [
        (Source::Staged, "Ready to send"),
        (Source::Sent, "Sent in this session"),
        (Source::Produced, "Produced in this session"),
    ] {
        let mut section = rows
            .iter()
            .enumerate()
            .filter(|(_, row)| row.source == source)
            .peekable();
        if section.peek().is_none() {
            continue;
        }
        out.extend([Line::Heading(title), Line::Rule('┬')]);
        while let Some((i, _)) = section.next() {
            out.extend((0..BLOCK_H).map(|j| Line::Cell(i, j)));
            out.push(Line::Rule(if section.peek().is_some() {
                '┼'
            } else {
                '┴'
            }));
        }
    }
    if out.is_empty() {
        out.push(Line::Empty);
    }
    out
}

/// Paint the table content. The modal host owns its outer border and keys.
pub fn render(area: Rect, buf: &mut Buffer, state: &InspectorState, palette: &dyn Palette) {
    let fg = ink(palette, "dialog-fg");
    let hint = ink(palette, "dialog-hint");
    let rule = ink(palette, "turn-separator-fg");
    fill(buf, area, fg);
    let mut state = std::borrow::Cow::Borrowed(state);
    if state.scroll >= lines(&state.rows).len() {
        state.to_mut().reconcile(area.height);
    }
    for (i, line) in lines(&state.rows)
        .into_iter()
        .skip(state.scroll)
        .take(area.height.into())
        .enumerate()
    {
        let y = area.y + i as u16;
        let x = area.x;
        let max = area.width.saturating_sub(1);
        match line {
            Line::Heading(text) => put(buf, x + 1, y, max, text, fg.add_modifier(Modifier::BOLD)),
            Line::Empty => put(
                buf,
                x + 1,
                y,
                max,
                &ellipsize(
                    state
                        .error
                        .as_deref()
                        .unwrap_or("No attachments in this session"),
                    usize::from(area.width.saturating_sub(3).max(1)),
                ),
                hint,
            ),
            Line::Rule(c) => {
                let line = format!(
                    "{}{c}{}",
                    "─".repeat(usize::from(RULE_X - 1)),
                    "─".repeat(usize::from(area.width.saturating_sub(RULE_X + 3)))
                );
                put(buf, x + 1, y, max, &line, rule);
            }
            Line::Cell(index, n) => {
                let row = &state.rows[index];
                let thumb = state.thumbnails.get(&index);
                if let Some(Thumbnail::Ready(raster)) = thumb {
                    if n == 0 && i + BLOCK_H <= usize::from(area.height) {
                        paint_half_blocks(
                            Rect::new(x + 1, y, THUMB_COLS.min(max), BLOCK_H as u16),
                            buf,
                            raster,
                        );
                    }
                } else if n == 1 {
                    let badge = if matches!(thumb, Some(Thumbnail::Loading)) {
                        "…".into()
                    } else {
                        row.kind()
                    };
                    let pad = (usize::from(THUMB_COLS) - width(&badge)) as u16 / 2;
                    put(buf, x + 1 + pad, y, max.saturating_sub(pad), &badge, hint);
                }
                if area.width > RULE_X {
                    let selected = state.selected == index;
                    let base = if selected {
                        fg.add_modifier(Modifier::BOLD | Modifier::REVERSED)
                    } else {
                        fg
                    };
                    fill(
                        buf,
                        Rect::new(x + RULE_X + 1, y, area.width.saturating_sub(RULE_X + 3), 1),
                        base,
                    );
                    if let Some(text) = row.text(n) {
                        let style = if n == 0 {
                            base.add_modifier(Modifier::BOLD)
                        } else if selected {
                            base
                        } else {
                            hint
                        };
                        let cols = area.width.saturating_sub(RULE_X + 4).max(1);
                        put(
                            buf,
                            x + RULE_X + 2,
                            y,
                            area.width.saturating_sub(RULE_X + 2),
                            &ellipsize(&text, cols.into()),
                            style,
                        );
                    }
                    put(buf, x + RULE_X, y, 1, "│", rule);
                }
            }
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Viewer {
    pub index: usize,
    pub zoom: f64,
    pub cx: f64,
    pub cy: f64,
}
impl Default for Viewer {
    fn default() -> Self {
        Self {
            index: 0,
            zoom: 1.0,
            cx: 0.5,
            cy: 0.5,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub struct ViewerFrame {
    pub area: Rect,
    pub crop: Crop,
    pub scale: f64,
    pub center: (f64, f64),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ViewerKey {
    Left,
    Right,
    Up,
    Down,
    PageUp,
    PageDown,
    Home,
    End,
    Number(usize),
    ZoomIn,
    ZoomOut,
    Fit,
    Open,
    Close,
}
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ViewerAction {
    Open(usize),
    Close,
}

impl Viewer {
    pub fn frame(self, size: Pixels, area: Rect, cell: Pixels) -> Option<ViewerFrame> {
        if size.width == 0 || size.height == 0 || area.is_empty() {
            return None;
        }
        let iw = f64::from(size.width);
        let ih = f64::from(size.height);
        let cw = f64::from(cell.width.max(1));
        let ch = f64::from(cell.height.max(1));
        let room_w = area.width.saturating_sub(4).max(1);
        let room_h = area.height.saturating_sub(2).max(1);
        let (fit_w, fit_h) = super::terminal_image::cell_size(size, room_w, Some(room_h), cell);
        let base = (iw / (f64::from(fit_w) * cw)).max(ih / (f64::from(fit_h) * ch));
        let z = self.zoom.clamp(1.0, 8.0);
        let scale = base / z;
        let (cols, rows) = if z == 1.0 {
            (fit_w, fit_h)
        } else {
            (
                ((iw / (scale * cw)).ceil() as u16).clamp(1, room_w),
                ((ih / (scale * ch)).ceil() as u16).clamp(1, room_h),
            )
        };
        let w = iw.min(f64::from(cols) * cw * scale);
        let h = ih.min(f64::from(rows) * ch * scale);
        let cx = (iw * self.cx).max(w / 2.0).min(iw - w / 2.0);
        let cy = (ih * self.cy).max(h / 2.0).min(ih - h / 2.0);
        let width = (w.round() as u32).clamp(1, size.width);
        let height = (h.round() as u32).clamp(1, size.height);
        Some(ViewerFrame {
            area: Rect::new(
                area.x + (area.width - cols) / 2,
                area.y.saturating_add(2) + (room_h - rows) / 2,
                cols,
                rows,
            ),
            crop: Crop {
                x: ((cx - w / 2.0).round() as u32).min(size.width - width),
                y: ((cy - h / 2.0).round() as u32).min(size.height - height),
                width,
                height,
            },
            scale,
            center: (cx / iw, cy / ih),
        })
    }

    fn fit(&mut self, index: usize) {
        *self = Self {
            index,
            ..Self::default()
        };
    }

    pub fn zoom_at(
        &mut self,
        factor: f64,
        anchor: Option<(u16, u16)>,
        size: Pixels,
        area: Rect,
        cell: Pixels,
    ) {
        let Some(before) = self.frame(size, area, cell) else {
            return;
        };
        self.zoom = (self.zoom * factor).clamp(1.0, 8.0);
        if self.zoom <= 1.0 {
            self.fit(self.index);
            return;
        }
        let Some(after) = self.frame(size, area, cell) else {
            return;
        };
        if let Some((x, y)) = anchor.filter(|&(x, y)| before.area.contains((x, y).into())) {
            let coord = |anchor: u16, origin: u16, scale: f64| {
                (f64::from(anchor) - f64::from(origin) + 0.5) * scale
            };
            let cx = (f64::from(before.crop.x)
                + coord(
                    x,
                    before.area.x,
                    before.scale * f64::from(cell.width.max(1)),
                )
                - coord(x, after.area.x, after.scale * f64::from(cell.width.max(1)))
                + f64::from(after.crop.width) / 2.0)
                / f64::from(size.width);
            let cy = (f64::from(before.crop.y)
                + coord(
                    y,
                    before.area.y,
                    before.scale * f64::from(cell.height.max(1)),
                )
                - coord(y, after.area.y, after.scale * f64::from(cell.height.max(1)))
                + f64::from(after.crop.height) / 2.0)
                / f64::from(size.height);
            (self.cx, self.cy) = (cx, cy);
        }
        if let Some(frame) = self.frame(size, area, cell) {
            (self.cx, self.cy) = frame.center;
        }
    }

    pub fn pan(&mut self, dx: f64, dy: f64, size: Pixels, area: Rect, cell: Pixels) {
        if self.zoom <= 1.0 || size.width == 0 || size.height == 0 {
            return;
        }
        self.cx += dx / f64::from(size.width);
        self.cy += dy / f64::from(size.height);
        if let Some(frame) = self.frame(size, area, cell) {
            (self.cx, self.cy) = frame.center;
        }
    }

    pub fn update(
        &mut self,
        key: ViewerKey,
        count: usize,
        geom: Option<(Pixels, Rect, Pixels)>,
    ) -> Option<ViewerAction> {
        let last = count.saturating_sub(1);
        match key {
            ViewerKey::Close => return Some(ViewerAction::Close),
            ViewerKey::Open => return Some(ViewerAction::Open(self.index)),
            ViewerKey::Home => self.fit(0),
            ViewerKey::End => self.fit(last),
            ViewerKey::Fit => self.fit(self.index),
            ViewerKey::Number(n) => {
                if n > 0 && n <= count {
                    self.fit(n - 1);
                }
            }
            ViewerKey::PageUp => self.fit(self.index.saturating_sub(1)),
            ViewerKey::PageDown => self.fit(self.index.saturating_add(1).min(last)),
            ViewerKey::Left | ViewerKey::Right | ViewerKey::Up | ViewerKey::Down => {
                if let Some((size, area, cell)) = geom
                    && self.zoom > 1.0
                {
                    if let Some(frame) = self.frame(size, area, cell) {
                        let dx = f64::from(frame.crop.width) / 4.0;
                        let dy = f64::from(frame.crop.height) / 4.0;
                        let (dx, dy) = match key {
                            ViewerKey::Left => (-dx, 0.0),
                            ViewerKey::Right => (dx, 0.0),
                            ViewerKey::Up => (0.0, -dy),
                            _ => (0.0, dy),
                        };
                        self.pan(dx, dy, size, area, cell);
                    }
                } else if matches!(key, ViewerKey::Left | ViewerKey::Up) {
                    self.fit(self.index.saturating_sub(1));
                } else {
                    self.fit(self.index.saturating_add(1).min(last));
                }
            }
            ViewerKey::ZoomIn | ViewerKey::ZoomOut => {
                if let Some((size, area, cell)) = geom {
                    self.zoom_at(
                        if key == ViewerKey::ZoomIn {
                            1.5
                        } else {
                            1.0 / 1.5
                        },
                        None,
                        size,
                        area,
                        cell,
                    );
                }
            }
        }
        None
    }
}

pub fn render_viewer(
    area: Rect,
    buf: &mut Buffer,
    images: &[Value],
    viewer: &Viewer,
    palette: &dyn Palette,
) {
    let fg = ink(palette, "dialog-fg");
    let hint = ink(palette, "dialog-hint");
    fill(buf, area, fg);
    let Some(image) = images.get(viewer.index) else {
        return;
    };
    if area.is_empty() {
        return;
    }
    let name = image["name"].as_str().unwrap_or("");
    let ncols = area.width.saturating_sub(4).max(1);
    put(
        buf,
        area.x + 1,
        area.y,
        area.width.saturating_sub(1),
        &ellipsize(name, ncols.into()),
        fg.add_modifier(Modifier::BOLD),
    );
    let mut label = format!("{} / {}", viewer.index + 1, images.len());
    if let Some(facts) = image["label"].as_str().filter(|s| !s.trim().is_empty()) {
        label += &format!("  ·  {facts}");
    }
    if viewer.zoom > 1.0 {
        label += &format!("  ·  {}%", (viewer.zoom * 100.0).round());
    }
    let label_cols = width(&label);
    if 4 + width(name) + label_cols < usize::from(area.width) {
        put(
            buf,
            area.right() - label_cols as u16 - 2,
            area.y,
            label_cols as u16,
            &label,
            hint,
        );
    }
    if area.height > 2 && (image["width"].is_null() || image["height"].is_null()) {
        put(
            buf,
            area.x + 1,
            area.y + 2,
            area.width.saturating_sub(1),
            "No preview. Press Enter to open the picture.",
            hint,
        );
    }
}

impl Row {
    pub fn attachment(&self, session: &str) -> Option<vis_tui_wire::Attachment> {
        let iteration = self.value["iteration_id"].as_str()?.trim();
        if session.trim().is_empty() || iteration.is_empty() {
            return None;
        }
        Some(vis_tui_wire::Attachment::Iteration {
            session: session.into(),
            iteration: iteration.into(),
            index: self.value["index"].as_u64()?,
        })
    }

    pub fn local_reference(&self, is_local: bool) -> Option<&std::path::Path> {
        if !is_local || !self.reference() {
            return None;
        }
        let path = std::path::Path::new(self.value["path"].as_str()?);
        path.is_file().then_some(path)
    }
}

pub fn resolve_link<'a>(url: &str, artifacts: &'a [Value]) -> Option<&'a Value> {
    let (scheme, rest) = url.split_once(':')?;
    if scheme.eq_ignore_ascii_case("attachment") {
        let id = rest.strip_prefix("//")?;
        if id.len() != 36
            || !id.bytes().enumerate().all(|(i, b)| {
                if matches!(i, 8 | 13 | 18 | 23) {
                    b == b'-'
                } else {
                    b.is_ascii_hexdigit()
                }
            })
        {
            return None;
        }
        let id = id.to_ascii_lowercase();
        return artifacts.iter().find(|row| row["attachment_id"] == id);
    }
    if !scheme.eq_ignore_ascii_case("sandbox") {
        return None;
    }
    let filename = rest.rsplit('/').next().filter(|s| !s.is_empty())?;
    let filename = super::external_opener::decode_url_component(filename);
    artifacts
        .iter()
        .filter(|row| row["filename"] == filename)
        .max_by_key(|row| row["version"].as_u64().unwrap_or(1))
}
