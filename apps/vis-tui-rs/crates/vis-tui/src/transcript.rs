//! Transcript layout, rendering and local interactions. State owns gateway ingress.

mod activity;
mod activity_copy;
mod activity_pages;
mod artifact;
mod bubble;
mod document;
mod find;
mod model;
mod paint;
mod projection;
mod prose;
pub mod rich;
mod scroll;
mod selection;
mod status;

use crate::media::saved_picture;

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
    style::Modifier,
};
use serde_json::Value;
use std::collections::BTreeMap;
use vis_tui_theme::Palette;
use vis_tui_wire::model::Session;

use crate::state::{App, SessionState};
use document::Document;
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
    progress: Option<std::sync::Arc<status::LiveProgress>>,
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
            progress: None,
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
        assistant.error = model::turn_error(content, turn.get("error"));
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
                "error" => model::error_markdown(block),
                "notice" => text(block, "message").to_owned(),
                "tool" => block
                    .get("output")
                    .filter(|v| !v.is_null())
                    .map(model::display_value)?,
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
    CopyActivity(String),
    Link {
        url: String,
        user: bool,
    },
    Path(String),
    Artifact(Value),
    ActivitySearch(String),
    ClearActivitySearch(String),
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
    Clock(u64),
    Settle,
    Activate(Target),
    SearchActivity {
        id: String,
        query: String,
    },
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
    ExportActivity {
        id: String,
        revision: Option<u64>,
    },
    OpenLink {
        url: String,
        user: bool,
    },
    OpenPath(String),
    OpenSavedPicture(std::path::PathBuf),
    ReadActivity {
        id: String,
        after: u64,
        revision: Option<u64>,
        query: Option<String>,
    },
    Fork {
        session: String,
        turn: String,
    },
}

#[derive(Default)]
pub struct TranscriptState {
    messages: Vec<Bubble>,
    lines: Document,
    session: Option<(String, u64)>,
    pages: activity_pages::ActivityWindows,
    saved_pictures: BTreeMap<String, Option<saved_picture::Picture>>,
    picture_pending: Option<String>,
    pub time_offset: Option<time::UtcOffset>,
    pub show_thinking: bool,
    reading_older: bool,
    cols: usize,
    rows: usize,
    answer_band: bool,
    clock_ms: u64,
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
    pub fn next_visible_picture(
        &mut self,
        session: &SessionState,
    ) -> Option<saved_picture::Request> {
        if self.rows == 0 || self.picture_pending.is_some() {
            return None;
        }
        let top = self.scroll.displayed(self.bottom());
        let (first, _) = self.lines.bubble_at(top)?;
        let (last, _) = self.lines.bubble_at(top + self.rows - 1)?;
        let mut requests = self
            .messages
            .get(first..=last)?
            .iter()
            .rev()
            .filter_map(|bubble| {
                let id = bubble.id.strip_suffix(":user")?;
                session
                    .turns
                    .iter()
                    .find(|turn| turn.id.as_deref() == Some(id))
                    .map(|turn| (id, &turn.attachments))
            })
            .flat_map(|(id, rows)| {
                rows.iter()
                    .filter_map(move |row| saved_picture::Request::from_row(&session.id, id, row))
            });
        let request = requests.find(|request| !self.saved_pictures.contains_key(&request.id))?;
        self.picture_pending = Some(request.id.clone());
        Some(request)
    }

    pub fn save_picture(&mut self, id: String, picture: Option<saved_picture::Picture>) -> bool {
        if self.picture_pending.as_deref() != Some(&id) {
            return false;
        }
        self.picture_pending = None;
        self.saved_pictures.insert(id, picture);
        true
    }

    pub(crate) fn saved_picture(&self, id: &str) -> Option<&saved_picture::Picture> {
        self.saved_pictures.get(id)?.as_ref()
    }

    pub fn line_count(&self) -> usize {
        self.lines.len()
    }
    pub fn bottom(&self) -> usize {
        self.lines.len().saturating_sub(self.rows)
    }
    /// Number of bubbles below the viewport, including the last visible one if clipped.
    /// A reader who follows the live bottom has no jump control.
    pub fn remaining_message_count(&self) -> Option<usize> {
        let bottom = self.bottom();
        self.scroll.show_latest(bottom).then(|| {
            let end = self.scroll.displayed(bottom).saturating_add(self.rows);
            self.lines.remaining_bubbles(end)
        })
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
        let text = self
            .lines
            .window(start..end)
            .filter_map(|(i, row)| {
                let range = selection.range(i, self.cols.saturating_sub(4))?;
                Some(take_columns(&row.text(), range.start, range.end))
            })
            .collect::<Vec<_>>()
            .join("\n");
        Some(clean_copied_text(&text))
    }
    fn layout(&mut self, replacement: Option<Vec<Bubble>>, preserve_anchor: bool) {
        let bottom = self.bottom();
        let shown = self.scroll.displayed(bottom);
        let anchor = (preserve_anchor
            && (!self.scroll.following() || self.scroll.animating(bottom)))
        .then(|| self.lines.bubble_at(shown))
        .flatten()
        .and_then(|(i, relative)| Some((self.messages.get(i)?.id.clone(), relative)));
        let old = replacement.map(|bubbles| std::mem::replace(&mut self.messages, bubbles));
        self.lines.rebuild(
            old.as_deref().unwrap_or_default(),
            &self.messages,
            self.cols,
            &self.folds,
            self.answer_band,
        );
        if self.find.active {
            self.find.recompute(self.lines.rows());
        }
        if let Some((id, relative)) = anchor
            && let Some(i) = self.messages.iter().position(|b| b.id == id)
            && let Some(start) = self.lines.start(i)
        {
            let last = self
                .lines
                .start(i + 1)
                .unwrap_or_else(|| self.lines.len())
                .saturating_sub(1);
            let new = (start + relative).min(last).min(self.bottom());
            if new != shown {
                self.scroll.reanchor(new, new as isize - shown as isize);
            }
        }
    }
    /// Per-tab projection from the session reducer. Keep one state for a tab to preserve scroll and folds.
    pub fn sync(&mut self, session: &SessionState) -> Vec<Effect> {
        let changed_session = self
            .session
            .as_ref()
            .is_none_or(|(id, epoch)| id != &session.id || *epoch != session.epoch);
        if changed_session {
            *self = Self {
                session: Some((session.id.clone(), session.epoch)),
                cols: self.cols,
                rows: self.rows,
                answer_band: self.answer_band,
                clock_ms: self.clock_ms,
                time_offset: self.time_offset,
                show_thinking: self.show_thinking,
                ..Self::default()
            };
        }
        let mut bubbles = projection::session_bubbles(
            session,
            self.time_offset.unwrap_or(time::UtcOffset::UTC),
            self.show_thinking,
            &self.saved_pictures,
        );
        let mut effects = self.pages.walk(&mut bubbles);
        self.pages.overlay(&mut bubbles);
        let previous = self.messages.first().map(|b| b.id.as_str());
        let added = previous
            .and_then(|id| bubbles.iter().position(|b| b.id == id))
            .unwrap_or_default();
        let read_finished = self.reading_older && !session.reading_older;
        self.reading_older = session.reading_older;
        if added > 0 {
            let old = self.messages.len();
            self.layout(Some(bubbles), false);
            let delta = self.lines.start(added).unwrap_or(self.lines.len());
            if old != 0 {
                self.apply_prepend(delta);
            }
            self.read_in_flight = session.reading_older;
        } else if self.messages != bubbles {
            self.layout(Some(bubbles), true);
        }
        if read_finished && added == 0 {
            self.read_in_flight = false;
            self.scroll.no_older();
        }
        self.has_older = session.has_older;
        if !self.has_older {
            self.scroll.no_older();
        }
        effects.extend(self.older());
        effects
    }

    pub fn continue_activity_walk(&mut self, id: &str, page: &Value) -> Option<Effect> {
        self.pages.continue_walk(id, page)
    }

    /// Apply a completed read and keep the transcript anchor.
    pub fn apply_activity_page(&mut self, page: &Value, query: Option<&str>) -> bool {
        let mut bubbles = self.messages.clone();
        if !self.pages.replace(page, query, &mut bubbles) {
            return false;
        }
        self.pages.mark(&mut bubbles);
        self.layout(Some(bubbles), true);
        true
    }

    /// Let the same visible page control retry if its read failed.
    pub fn fail_activity_page(
        &mut self,
        id: &str,
        after: u64,
        revision: Option<u64>,
        query: Option<&str>,
    ) -> bool {
        self.pages.fail(id, after, revision, query)
    }

    fn read_activity(
        &mut self,
        id: String,
        after: u64,
        revision: Option<u64>,
        query: Option<String>,
    ) -> Option<Effect> {
        if query.is_none()
            && let Some(retry) = self.pages.retry(&id, after)
        {
            return Some(retry);
        }
        self.pages
            .request(&id, after, revision, query.clone())
            .then_some(Effect::ReadActivity {
                id,
                after,
                revision,
                query,
            })
    }

    fn apply_prepend(&mut self, delta: usize) {
        self.scroll.prepend(delta);
        if let Some(selection) = self.selection.as_mut() {
            selection.anchor.row = selection.anchor.row.saturating_add(delta);
            selection.focus.row = selection.focus.row.saturating_add(delta);
        }
    }
    fn older(&mut self) -> Option<Effect> {
        if !self.has_older || self.read_in_flight || self.reading_older || !self.scroll.waiting() {
            return None;
        }
        // A wire turn may have up to two bubbles; remove the UI-only role suffix.
        let first = &self.messages.first()?.id;
        let first = first.strip_suffix(":user").unwrap_or(first).to_owned();
        self.read_in_flight = true;
        Some(Effect::ReadBefore { first })
    }
    fn activity_copy(&self, node: &str) -> Option<Effect> {
        let (position, form) = node.rsplit_once(':')?;
        let (bubble, iteration) = position.rsplit_once(':')?;
        let ordinal = |s: &str| s.parse::<usize>().ok()?.checked_sub(1);
        let entry = self.messages.iter().find(|msg| msg.id == bubble)?;
        let step = entry.iterations.get(ordinal(iteration)?)?;
        let form = list(step, "forms").get(ordinal(form)?)?;
        let activity = &form["activity"];
        let history = &activity["history"];
        Some(
            if let Some(id) = history["id"].as_str().filter(|id| !id.is_empty()) {
                Effect::ExportActivity {
                    id: id.into(),
                    revision: history["revision"].as_u64(),
                }
            } else {
                Effect::Copy(clean_copied_text(&activity_copy::copy_text(list(
                    activity, "rows",
                ))))
            },
        )
    }
    fn find_move(&mut self, action: FindAction) {
        match action {
            FindAction::Close => self.find = Find::default(),
            FindAction::Case => {
                self.find.case_sensitive = !self.find.case_sensitive;
                self.find.index = 0;
                self.find.recompute(self.lines.rows());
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
        TranscriptMsg::Replace {
            mut bubbles,
            has_older,
        } => {
            state.pages.overlay(&mut bubbles);
            state.has_older = has_older;
            state.read_in_flight = false;
            if !has_older {
                state.scroll.no_older();
            }
            state.layout(Some(bubbles), true);
        }
        TranscriptMsg::Prepend {
            mut bubbles,
            has_older,
        } => {
            let added = bubbles.len();
            state.pages.overlay(&mut bubbles);
            bubbles.extend_from_slice(&state.messages);
            state.has_older = has_older;
            state.read_in_flight = false;
            state.layout(Some(bubbles), false);
            let delta = state.lines.start(added).unwrap_or(state.lines.len());
            state.apply_prepend(delta);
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
                state.layout(None, true);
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
        TranscriptMsg::Clock(now_ms) => state.clock_ms = now_ms,
        TranscriptMsg::Settle => state.scroll.settle(),
        TranscriptMsg::SetAll(value) => {
            state.folds.set_all(value);
            state.layout(None, true);
        }
        TranscriptMsg::OpenFind => {
            state.find.active = true;
            state.find.recompute(state.lines.rows());
        }
        TranscriptMsg::FindQuery(query) => {
            state.find.query = query;
            state.find.index = 0;
            state.find.recompute(state.lines.rows());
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
            if state.selection.is_some_and(|s| s.anchor != s.focus)
                && let Some(text) = state.copy_selection().filter(|s| !s.trim().is_empty())
            {
                effects.push(Effect::Copy(text));
            }
            state.selection = None;
        }
        TranscriptMsg::ClearSelection => state.selection = None,
        TranscriptMsg::SearchActivity { id, query } => {
            let query = query.trim();
            if !query.is_empty() {
                effects.extend(state.read_activity(id, 0, None, Some(query.into())));
            }
        }
        TranscriptMsg::Activate(target) => match target {
            Target::Toggle(key) => {
                let value = !state.folds.open(&key, false);
                state.folds.set(key, value);
                state.layout(None, true);
            }
            Target::Copy(text) => effects.push(Effect::Copy(clean_copied_text(&text))),
            Target::CopyActivity(node) => {
                if let Some(effect) = state.activity_copy(&node) {
                    effects.push(effect);
                }
            }
            Target::Link { url, user } => effects.push(Effect::OpenLink { url, user }),
            Target::Path(path) => {
                // A downloaded picture is outside the workspace. Only its admitted path
                // may use the picture opener. Other transcript paths keep the workspace check.
                let requested = std::path::Path::new(&path);
                let saved = state
                    .saved_pictures
                    .values()
                    .flatten()
                    .find(|p| p.path == requested);
                effects.push(match saved {
                    Some(picture) => Effect::OpenSavedPicture(picture.path.clone()),
                    None => Effect::OpenPath(path),
                });
            }
            Target::ActivitySearch(_) | Target::Artifact(_) => {}
            Target::ClearActivitySearch(id) => {
                effects.extend(state.read_activity(id, 0, None, None))
            }
            Target::ActivityPage {
                id,
                after,
                revision,
            } => {
                let query = state.pages.query(&id);
                effects.extend(state.read_activity(id, after, revision, query));
            }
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
    state.lines.window(top..top.saturating_add(state.rows))
}

pub fn render(area: Rect, buffer: &mut Buffer, state: &TranscriptState, palette: &dyn Palette) {
    render_view(area, buffer, state, palette, true);
}

/// Paint the transcript and find bar. The shell can place its own jump control.
pub fn render_body(
    area: Rect,
    buffer: &mut Buffer,
    state: &TranscriptState,
    palette: &dyn Palette,
) {
    render_view(area, buffer, state, palette, false);
}

fn render_view(
    area: Rect,
    buffer: &mut Buffer,
    state: &TranscriptState,
    palette: &dyn Palette,
    local_latest: bool,
) {
    let mut painter = Painter::new(area, buffer, palette);
    let x = usize::from(area.x) + 1;
    let y = usize::from(area.y);
    for row in 0..usize::from(area.height) {
        painter.fill(usize::from(area.x), y + row, usize::from(area.width), PAPER);
    }
    for (screen, (doc, row)) in visible(state).enumerate() {
        Painter::new(area, buffer, palette).visible_row(
            x,
            y + screen,
            row,
            state.clock_ms,
            screen == 0 && doc > 0,
        );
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
            let selected = state.find.index == i;
            for c in point.col..point.col.saturating_add(*w) {
                if let Some(cell) = buffer.cell_mut(((x + c) as u16, (y + point.row - top) as u16))
                {
                    if selected {
                        cell.fg = palette.color("dialog-bg").unwrap_or_default();
                        cell.bg = palette
                            .color("header-active-tab-accent")
                            .unwrap_or_default();
                    } else {
                        cell.modifier.insert(Modifier::REVERSED);
                    }
                }
            }
        }
    }
    if local_latest && let Some((chip, label)) = latest(area, state) {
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
    view_hits(area, state, true)
}

/// Collect transcript and find hits without the shell's jump control.
pub fn body_hits(area: Rect, state: &TranscriptState) -> Vec<Hit> {
    view_hits(area, state, false)
}

fn view_hits(area: Rect, state: &TranscriptState, local_latest: bool) -> Vec<Hit> {
    let x = usize::from(area.x) + 1;
    let y = usize::from(area.y);
    let mut hits = Vec::new();
    for (screen, (_, row)) in visible(state).enumerate() {
        hits.extend(row.hits.iter().filter_map(|(col, w, target)| {
            Hit::clipped(area, x + col, y + screen, *w, target.clone())
        }));
    }
    if local_latest && let Some((bounds, _)) = latest(area, state) {
        hits.push(Hit {
            bounds,
            target: Target::Latest,
        });
    }
    hits.extend(find::hits(area, &state.find));
    hits
}

pub fn draw(frame: &mut Frame<'_>, area: Rect, app: &App, session: &Session) {
    let palette = app.theme();
    let mut state = TranscriptState::default();
    update(
        &mut state,
        TranscriptMsg::Resize {
            columns: area.width.into(),
            rows: area.height.into(),
            answer_band: palette.color("answer-bg") != palette.color("terminal-bg"),
        },
    );
    if let Some(session) = app.session(&session.id) {
        state.sync(session);
    }
    render(area, frame.buffer_mut(), &state, palette);
}

#[cfg(test)]
mod tests;
