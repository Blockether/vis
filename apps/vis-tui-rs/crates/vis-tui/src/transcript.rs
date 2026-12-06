//! Transcript layout, rendering and local interactions. State owns gateway ingress.

// The skeleton still declares this as a binary-only module. The shell's library
// exposes the public API when feature slots replace the skeleton draw adapter.
#![allow(dead_code)]

mod activity;
mod bubble;
mod find;
mod model;
mod paint;
mod prose;
pub mod rich;
mod scroll;
mod selection;

pub use find::{Find, render_bar, render_latest};
pub use scroll::Scroll;

pub fn wheel_step(visible: usize) -> usize {
    scroll::wheel_step(visible)
}
pub use selection::{Point, Selection, clean_copied_text};

use ratatui::{
    Frame,
    buffer::Buffer,
    layout::{Position, Rect},
    style::{Modifier, Style},
    widgets::Paragraph,
};
use serde_json::Value;
use std::collections::BTreeMap;
use vis_tui_theme::Palette;
use vis_tui_wire::model::Session;

use crate::{state::App, view::label};
use model::{list, text};
use paint::{PAPER, Painter, Row};
use selection::take_columns;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Role {
    User,
    Assistant,
}

/// The renderer consumes wire facts, not prewrapped terminal rows.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Bubble {
    pub id: String,
    pub role: Role,
    pub text: String,
    pub iterations: Vec<Value>,
    pub status: String,
    pub error: Value,
    pub session: Option<String>,
    pub position: Option<u64>,
    pub time: Option<String>,
    pub meta: String,
    pub agent_name: String,
    pub request_kind: String,
    pub council: Value,
    pub show_thinking: bool,
    pub show_iterations: bool,
}

impl Bubble {
    pub fn user(id: impl Into<String>, text: impl Into<String>) -> Self {
        Self {
            role: Role::User,
            ..Self::assistant(id, text)
        }
    }

    pub fn assistant(id: impl Into<String>, text: impl Into<String>) -> Self {
        Self {
            id: id.into(),
            role: Role::Assistant,
            text: text.into(),
            iterations: Vec::new(),
            status: String::new(),
            error: Value::Null,
            session: None,
            position: None,
            time: None,
            meta: String::new(),
            agent_name: "Vis".into(),
            request_kind: String::new(),
            council: Value::Null,
            show_thinking: false,
            show_iterations: true,
        }
    }

    /// Project a retained turn without reinterpreting output or guessing provider failures.
    pub fn from_turn(turn: &Value, session: &str) -> Vec<Self> {
        let id = text(turn, "turn_id");
        let request = text(turn, "request");
        let content = list(turn, "content");
        let answer = markdown_content(content);
        let mut user = Self::user(format!("{id}:user"), request);
        user.request_kind = text(turn, "request_kind").to_owned();
        user.council = turn["council"].clone();
        user.position = turn["position"].as_u64().filter(|n| *n > 0);
        let mut assistant = Self::assistant(id, answer);
        assistant.session = Some(session.to_owned());
        assistant.status = text(turn, "status").to_owned();
        assistant.error = turn
            .get("error")
            .filter(|e| !e.is_null())
            .cloned()
            .or_else(|| content.iter().find(|b| text(b, "type") == "error").cloned())
            .unwrap_or_default();
        assistant.iterations = list(turn, "iterations").to_vec();
        assistant.position = user.position;
        assistant.meta = text(turn, "meta_summary").to_owned();
        let mut bubbles = Vec::new();
        if !request.is_empty() {
            bubbles.push(user);
        }
        if !assistant.text.is_empty()
            || !assistant.iterations.is_empty()
            || !assistant.error.is_null()
            || matches!(
                assistant.status.as_str(),
                "running" | "cancelled" | "failed"
            )
        {
            bubbles.push(assistant);
        }
        bubbles
    }
}

pub fn markdown_content(blocks: &[Value]) -> String {
    blocks
        .iter()
        .filter_map(|block| {
            let body = match text(block, "type") {
                "prose" | "visual" => text(block, "markdown").to_owned(),
                "conversation" => text(block, "text")
                    .chars()
                    .flat_map(|c| {
                        [c.is_ascii_punctuation().then_some('\\'), Some(c)]
                            .into_iter()
                            .flatten()
                    })
                    .collect(),
                "code" => prose::fence(text(block, "text"), text(block, "language")),
                "notice" => text(block, "message").to_owned(),
                _ => return None,
            };
            (!body.trim().is_empty()).then_some(body)
        })
        .collect::<Vec<_>>()
        .join("\n\n")
}

#[derive(Clone, Debug, Default)]
pub struct Disclosure {
    all: Option<bool>,
    states: BTreeMap<String, bool>,
}

impl Disclosure {
    pub fn open(&self, key: &str, default: bool) -> bool {
        self.states
            .get(key)
            .copied()
            .or(self.all)
            .unwrap_or(default)
    }
    pub fn set(&mut self, key: impl Into<String>, is_open: bool) {
        self.states.insert(key.into(), is_open);
    }
    pub fn set_all(&mut self, is_open: bool) {
        self.all = Some(is_open);
        self.states.clear();
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum FindAction {
    Case,
    Previous,
    Next,
    Close,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Target {
    Toggle(String),
    Copy(String),
    Link {
        url: String,
        user: bool,
    },
    Path(String),
    ActivityPage {
        id: String,
        after: u64,
        revision: Option<u64>,
    },
    Fork {
        session: String,
        turn: String,
    },
    Find(FindAction),
    Latest,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Hit {
    pub bounds: Rect,
    pub target: Target,
}
impl Hit {
    fn clipped(area: Rect, x: usize, y: usize, n: usize, target: Target) -> Option<Self> {
        let left = x.max(usize::from(area.left()));
        let right = x.saturating_add(n).min(usize::from(area.right()));
        (left < right && (usize::from(area.top())..usize::from(area.bottom())).contains(&y)).then(
            || Self {
                bounds: Rect::new(left as u16, y as u16, (right - left) as u16, 1),
                target,
            },
        )
    }
}

#[derive(Clone, Debug)]
pub enum TranscriptMsg {
    Replace {
        bubbles: Vec<Bubble>,
        has_older: bool,
    },
    Prepend {
        bubbles: Vec<Bubble>,
        has_older: bool,
    },
    Resize {
        columns: usize,
        rows: usize,
        answer_band: bool,
    },
    ScrollUp(usize),
    ScrollDown(usize),
    ScrollTo(usize),
    Top,
    Latest,
    Tick,
    Settle,
    Activate(Target),
    SetAll(bool),
    OpenFind,
    FindQuery(String),
    Find(FindAction),
    BeginSelection(Point),
    ExtendSelection(Point),
    SelectLine(Point),
    EndSelection,
    ClearSelection,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Effect {
    ReadBefore {
        first: String,
    },
    Copy(String),
    OpenLink {
        url: String,
        user: bool,
    },
    OpenPath(String),
    ReadActivity {
        id: String,
        after: u64,
        revision: Option<u64>,
    },
    Fork {
        session: String,
        turn: String,
    },
}

#[derive(Default)]
pub struct TranscriptState {
    messages: Vec<Bubble>,
    offsets: Vec<usize>,
    lines: Vec<Row>,
    cols: usize,
    rows: usize,
    answer_band: bool,
    has_older: bool,
    read_in_flight: bool,
    folds: Disclosure,
    pub scroll: Scroll,
    pub find: Find,
    pub selection: Option<Selection>,
}

impl TranscriptState {
    pub fn messages(&self) -> &[Bubble] {
        &self.messages
    }
    pub fn line_count(&self) -> usize {
        self.lines.len()
    }
    pub fn bottom(&self) -> usize {
        self.lines.len().saturating_sub(self.rows)
    }
    pub fn document_point(&self, area: Rect, pos: Position) -> Point {
        Point {
            row: self.scroll.displayed(self.bottom()) + usize::from(pos.y.saturating_sub(area.y)),
            col: usize::from(pos.x.saturating_sub(area.x)).saturating_sub(1),
        }
    }
    pub fn copy_selection(&self) -> Option<String> {
        let selection = self.selection?;
        let (lo, hi) = selection.ordered();
        let start = lo.row.min(self.lines.len());
        let end = hi.row.saturating_add(1).min(self.lines.len());
        let text = self.lines[start..end]
            .iter()
            .enumerate()
            .filter_map(|(i, row)| {
                let range = selection.range(start + i, self.cols.saturating_sub(4))?;
                Some(take_columns(&row.text(), range.start, range.end))
            })
            .collect::<Vec<_>>()
            .join("\n");
        Some(clean_copied_text(&text))
    }
    fn relayout(&mut self) {
        self.lines.clear();
        self.offsets.clear();
        for bubble in &self.messages {
            self.offsets.push(self.lines.len());
            if self.cols > 4 {
                self.lines.extend(bubble::layout(
                    bubble,
                    self.cols - 4,
                    &self.folds,
                    self.answer_band,
                ));
            }
        }
        if self.find.active {
            self.find.recompute(&self.lines);
        }
    }
    fn anchored_layout(&mut self) {
        let shown = self.scroll.displayed(self.bottom());
        let i = self
            .offsets
            .partition_point(|at| *at <= shown)
            .saturating_sub(1);
        let old = self.offsets.get(i).copied();
        self.relayout();
        if let Some((old, new)) = old
            .zip(self.offsets.get(i).copied())
            .filter(|(o, n)| o != n)
            && (!self.scroll.following() || self.scroll.animating(self.bottom()))
        {
            let delta = new as isize - old as isize;
            self.scroll
                .reanchor(shown.saturating_add_signed(delta), delta);
        }
    }
    fn older(&mut self) -> Option<Effect> {
        if !self.has_older || self.read_in_flight || !self.scroll.waiting() {
            return None;
        }
        // A wire turn may have up to two bubbles; remove the UI-only role suffix.
        let first = &self.messages.first()?.id;
        let first = first.strip_suffix(":user").unwrap_or(first).to_owned();
        self.read_in_flight = true;
        Some(Effect::ReadBefore { first })
    }
    fn find_move(&mut self, action: FindAction) {
        match action {
            FindAction::Close => self.find.active = false,
            FindAction::Case => {
                self.find.case_sensitive = !self.find.case_sensitive;
                self.find.index = 0;
                self.find.recompute(&self.lines);
            }
            FindAction::Previous if !self.find.matches.is_empty() => {
                self.find.index =
                    (self.find.index + self.find.matches.len() - 1) % self.find.matches.len();
                self.reveal_match();
            }
            FindAction::Next if !self.find.matches.is_empty() => {
                self.find.index = (self.find.index + 1) % self.find.matches.len();
                self.reveal_match();
            }
            _ => (),
        }
    }
    fn reveal_match(&mut self) {
        if let Some(&(point, _)) = self.find.matches.get(self.find.index) {
            let bottom = self.bottom();
            let top = self.scroll.displayed(bottom);
            if point.row < top || point.row >= top.saturating_add(self.rows) {
                self.scroll
                    .jump_to(point.row.saturating_sub(self.rows / 2), bottom);
            }
        }
    }
}

pub fn update(state: &mut TranscriptState, msg: TranscriptMsg) -> Vec<Effect> {
    let bottom = state.bottom();
    let mut effects = Vec::new();
    match msg {
        TranscriptMsg::Replace { bubbles, has_older } => {
            state.messages = bubbles;
            state.has_older = has_older;
            state.read_in_flight = false;
            if !has_older {
                state.scroll.no_older();
            }
            state.anchored_layout();
        }
        TranscriptMsg::Prepend {
            mut bubbles,
            has_older,
        } => {
            let old_count = state.messages.len();
            let added = bubbles.len();
            bubbles.append(&mut state.messages);
            state.messages = bubbles;
            state.has_older = has_older;
            state.read_in_flight = false;
            state.relayout();
            let delta = if old_count == 0 {
                state.line_count()
            } else {
                state.offsets[added]
            };
            state.scroll.prepend(delta);
            if let Some(selection) = state.selection.as_mut() {
                selection.anchor.row += delta;
                selection.focus.row += delta;
            }
            if !has_older {
                state.scroll.no_older();
            }
        }
        TranscriptMsg::Resize {
            columns,
            rows,
            answer_band,
        } => {
            if columns != state.cols || answer_band != state.answer_band {
                state.cols = columns;
                state.answer_band = answer_band;
                state.anchored_layout();
            }
            if state.rows != rows {
                state.rows = rows;
                state.scroll.resize();
            }
        }
        TranscriptMsg::ScrollUp(n) => {
            state
                .scroll
                .up(n, bottom, if state.has_older { state.rows * 2 } else { 0 })
        }
        TranscriptMsg::ScrollDown(n) => state.scroll.down(n, bottom),
        TranscriptMsg::ScrollTo(row) => state.scroll.jump_to(row, bottom),
        TranscriptMsg::Top => state.scroll.top(state.has_older),
        TranscriptMsg::Latest => state.scroll.latest(bottom),
        TranscriptMsg::Tick => state.scroll.tick(bottom),
        TranscriptMsg::Settle => state.scroll.settle(),
        TranscriptMsg::SetAll(value) => {
            state.folds.set_all(value);
            state.anchored_layout();
        }
        TranscriptMsg::OpenFind => {
            state.find.active = true;
            state.find.recompute(&state.lines);
        }
        TranscriptMsg::FindQuery(query) => {
            state.find.query = query;
            state.find.index = 0;
            state.find.recompute(&state.lines);
            state.reveal_match();
        }
        TranscriptMsg::Find(action) => state.find_move(action),
        TranscriptMsg::BeginSelection(point) => {
            state.selection = Some(Selection {
                anchor: point,
                focus: point,
            })
        }
        TranscriptMsg::ExtendSelection(point) => {
            if let Some(sel) = state.selection.as_mut() {
                sel.focus = point;
            }
        }
        TranscriptMsg::SelectLine(point) => {
            if let Some(row) = state.lines.get(point.row) {
                let size = vis_tui_text::width(&row.text());
                if point.col < size {
                    state.selection = Some(Selection {
                        anchor: Point {
                            row: point.row,
                            col: 0,
                        },
                        focus: Point {
                            row: point.row,
                            col: size - 1,
                        },
                    });
                }
            }
        }
        TranscriptMsg::EndSelection => {
            if let Some(text) = state.copy_selection().filter(|s| !s.is_empty()) {
                effects.push(Effect::Copy(text));
            }
        }
        TranscriptMsg::ClearSelection => state.selection = None,
        TranscriptMsg::Activate(target) => match target {
            Target::Toggle(key) => {
                let value = !state.folds.open(&key, false);
                state.folds.set(key, value);
                state.anchored_layout();
            }
            Target::Copy(text) => effects.push(Effect::Copy(clean_copied_text(&text))),
            Target::Link { url, user } => effects.push(Effect::OpenLink { url, user }),
            Target::Path(path) => effects.push(Effect::OpenPath(path)),
            Target::ActivityPage {
                id,
                after,
                revision,
            } => effects.push(Effect::ReadActivity {
                id,
                after,
                revision,
            }),
            Target::Fork { session, turn } => effects.push(Effect::Fork { session, turn }),
            Target::Find(action) => state.find_move(action),
            Target::Latest => state.scroll.latest(bottom),
        },
    }
    effects.extend(state.older());
    effects
}

fn visible(state: &TranscriptState) -> impl Iterator<Item = (usize, &Row)> {
    let top = state.scroll.displayed(state.bottom());
    state.lines.iter().enumerate().skip(top).take(state.rows)
}

pub fn render(area: Rect, buffer: &mut Buffer, state: &TranscriptState, palette: &dyn Palette) {
    let mut painter = Painter::new(area, buffer, palette);
    let x = usize::from(area.x) + 1;
    let y = usize::from(area.y);
    for row in 0..usize::from(area.height) {
        painter.fill(usize::from(area.x), y + row, usize::from(area.width), PAPER);
    }
    for (screen, (doc, row)) in visible(state).enumerate() {
        Painter::new(area, buffer, palette).row(x, y + screen, row);
        if let Some(range) = state
            .selection
            .and_then(|s| s.range(doc, usize::from(area.width).saturating_sub(4)))
        {
            for col in range {
                if let Some(cell) = buffer.cell_mut((x as u16 + col as u16, area.y + screen as u16))
                {
                    cell.modifier.insert(Modifier::REVERSED);
                }
            }
        }
    }
    if state.find.active {
        let top = state.scroll.displayed(state.bottom());
        for (i, (point, w)) in state.find.matches.iter().enumerate() {
            if point.row < top || point.row - top >= usize::from(area.height) {
                continue;
            }
            let style = if state.find.index == i {
                Modifier::REVERSED | Modifier::BOLD
            } else {
                Modifier::REVERSED
            };
            for c in point.col..point.col.saturating_add(*w) {
                if let Some(cell) = buffer.cell_mut(((x + c) as u16, (y + point.row - top) as u16))
                {
                    cell.modifier.insert(style);
                }
            }
        }
    }
    if let Some((chip, label)) = latest(area, state) {
        render_latest(chip, buffer, &label, palette);
    }
    render_bar(area, buffer, &state.find, palette);
}

fn latest(area: Rect, state: &TranscriptState) -> Option<(Rect, String)> {
    if !state.scroll.show_latest(state.bottom()) || area.height == 0 {
        return None;
    }
    let label = " ↓ latest ";
    let w = vis_tui_text::width(label) as u16;
    (area.width >= w + 2).then(|| {
        (
            Rect::new(area.right() - w - 2, area.bottom() - 1, w, 1),
            label.to_owned(),
        )
    })
}

pub fn find_cursor(area: Rect, state: &TranscriptState) -> Option<Position> {
    find::cursor(area, &state.find)
}

/// The last region over a cell wins; this keeps nested copy chips above their band.
pub fn hits(area: Rect, state: &TranscriptState) -> Vec<Hit> {
    let x = usize::from(area.x) + 1;
    let y = usize::from(area.y);
    let mut hits = Vec::new();
    for (screen, (_, row)) in visible(state).enumerate() {
        hits.extend(row.hits.iter().filter_map(|(col, w, target)| {
            Hit::clipped(area, x + col, y + screen, *w, target.clone())
        }));
    }
    if let Some((bounds, _)) = latest(area, state) {
        hits.push(Hit {
            bounds,
            target: Target::Latest,
        });
    }
    hits
}

pub fn draw(frame: &mut Frame<'_>, area: Rect, app: &App, session: &Session) {
    frame.render_widget(
        Paragraph::new(format!(
            "{}\n{} turns",
            label(session.title.as_deref().unwrap_or(&session.id)),
            session.turn_count
        ))
        .style(Style::default().fg(app.theme().color("text-fg"))),
        area,
    );
}

#[cfg(test)]
mod tests;
