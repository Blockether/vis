//! Transcript layout, rendering and local interactions. State owns gateway ingress.

mod activity;
mod activity_copy;
mod activity_pages;
mod artifact;
mod bubble;
mod document;
mod execution;
mod find;
mod images;
use crate::media::native::InlineImage;
mod model;
mod paint;
mod projection;
mod prose;
pub mod rich;
mod scroll;
mod selection;
mod status;
mod team;
mod thinking;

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
use std::{collections::BTreeMap, sync::Arc};
use vis_tui_theme::Palette;
use vis_tui_wire::model::Session;

use crate::state::{App, SessionState};
use document::{Document, Layout as RowLayout, RowAt};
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
    team: team::Team,
    pub status: String,
    pub error: Value,
    pub session: Option<String>,
    pub position: Option<u64>,
    pub time: Option<String>,
    pub meta: String,
    pub agent_name: String,
    pub request_kind: String,
    pub council: Value,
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
            team: Default::default(),
            status: String::new(),
            error: Value::Null,
            session: None,
            position: None,
            time: None,
            meta: String::new(),
            agent_name: "Vis".into(),
            request_kind: String::new(),
            council: Value::Null,
            show_iterations: true,
            progress: None,
        }
    }

    /// Project a retained turn without reinterpreting output or guessing provider failures.
    pub fn from_turn(turn: &Value, session: &str) -> Vec<Self> {
        let id = text(turn, "turn_id");
        let request = match text(turn, "display_request") {
            shown if !shown.trim().is_empty() => shown,
            _ => text(turn, "request"),
        };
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
        assistant.team = team::Team::stored(turn);
        assistant.position = user.position;
        assistant.meta = text(turn, "meta_summary").to_owned();
        assistant.request_kind = user.request_kind.clone();
        assistant.council = user.council.clone();
        let mut bubbles = Vec::new();
        if !request.is_empty() {
            bubbles.push(user);
        }
        if !assistant.text.is_empty()
            || !assistant.iterations.is_empty()
            || !assistant.team.agents.is_empty()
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
    /// The chip under the pointer: open until the pointer leaves its bubble.
    peek: Option<String>,
}

impl Disclosure {
    pub fn open(&self, key: &str, default: bool) -> bool {
        self.peek.as_deref() == Some(key)
            || self
                .states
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

/// A chip key: a paste, or the sender of a Council message.
fn is_chip(key: &str) -> bool {
    key.ends_with(":council") || key.contains(":paste:")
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
    AgentSession(String),
    /// The sender session of a Council message; it can lead back here.
    OpenCouncil(String),
    Toggle(String),
    Copy(Arc<str>),
    CopyActivity(String),
    Link {
        url: String,
        user: bool,
    },
    Path(String),
    Table {
        title: Arc<str>,
        csv: Arc<str>,
    },
    Artifact(Value),
    LiveArtifact {
        value: Value,
        receipt: bool,
    },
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
    /// The pointer moved over the transcript.
    Hover(Point),
    BeginSelection(Point),
    ExtendSelection(Point),
    SelectLine(Point),
    EndSelection,
    ClearSelection,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ActivityCopyPart {
    Inline(String),
    History { id: String, revision: Option<u64> },
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Effect {
    OpenSession(String),
    OpenCouncil(String),
    ReadBefore {
        first: String,
    },
    Copy(String),
    ExportActivities(Vec<ActivityCopyPart>),
    ExportActivity {
        id: String,
        revision: Option<u64>,
    },
    OpenLink {
        url: String,
        user: bool,
    },
    OpenPath(String),
    OpenTable {
        title: Arc<str>,
        csv: Arc<str>,
    },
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
    reading_older: bool,
    cols: usize,
    rows: usize,
    answer_band: bool,
    native: bool,
    clock_ms: u64,
    has_older: bool,
    read_in_flight: bool,
    folds: Disclosure,
    pub scroll: Scroll,
    pub find: Find,
    pub selection: Option<Selection>,
    line_selection: Option<std::ops::Range<usize>>,
    live_body: LiveBodyThrottle,
}

#[derive(Default)]
struct LiveBodyThrottle {
    current: Option<(String, u64)>,
}

fn throttle_ms(value: Option<&str>) -> u64 {
    value
        .and_then(|value| value.trim().parse::<i64>().ok())
        .unwrap_or(150)
        .max(0) as u64
}

impl LiveBodyThrottle {
    fn apply(&mut self, now: u64, interval: u64, old: &[Bubble], projected: &mut [Bubble]) {
        let Some(next) = projected
            .iter_mut()
            .rev()
            .find(|row| row.progress.is_some())
        else {
            self.current = None;
            return;
        };
        let previous = old
            .iter()
            .rev()
            .find(|row| row.id == next.id && row.progress.is_some());
        if let Some((id, at)) = &self.current
            && id == &next.id
            && let Some(previous) = previous
        {
            if previous.iterations == next.iterations {
                return;
            }
            if now > *at && now - *at < interval {
                next.iterations.clone_from(&previous.iterations);
                return;
            }
        }
        self.current = Some((next.id.clone(), now));
    }
}

fn live_body_throttle() -> u64 {
    static THROTTLE: std::sync::OnceLock<u64> = std::sync::OnceLock::new();
    *THROTTLE
        .get_or_init(|| throttle_ms(std::env::var("VIS_LIVE_BODY_THROTTLE_MS").ok().as_deref()))
}

impl TranscriptState {
    pub fn set_native_images(&mut self, native: bool) {
        if self.native != native {
            self.native = native;
            self.layout(None, true);
        }
    }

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

    /// The key of the chip the pointer holds open.
    pub fn peeked(&self) -> Option<&str> {
        self.folds.peek.as_deref()
    }

    /// The chip a pointer at this point keeps open: the chip under it, or the peeked chip
    /// while the pointer stays in that chip's bubble.
    fn peek_at(&self, point: Point) -> Option<String> {
        let (index, _) = self.lines.bubble_at(point.row)?;
        let chip = visible(self)
            .find(|(doc, _)| *doc == point.row)
            .and_then(|(_, row)| {
                row.hits.iter().find_map(|(col, w, target)| match target {
                    Target::Toggle(key) if (*col..col + w).contains(&point.col) && is_chip(key) => {
                        Some(key.clone())
                    }
                    _ => None,
                })
            });
        let id = &self.messages.get(index)?.id;
        chip.or_else(|| {
            self.folds.peek.clone().filter(|key| {
                key.strip_prefix(id.as_str())
                    .is_some_and(|rest| rest.starts_with(':'))
            })
        })
    }
    pub fn document_point(&self, area: Rect, pos: Position) -> Point {
        Point {
            row: self.scroll.displayed(self.bottom()) + usize::from(pos.y.saturating_sub(area.y)),
            col: usize::from(pos.x.saturating_sub(area.x)),
        }
    }
    /// Copy source text, not the terminal's wrapping or padding.
    pub fn copy_bubble(&self, point: Point) -> Option<String> {
        let (index, _) = self.lines.bubble_at(point.row)?;
        let bubble = self.messages.get(index)?;
        // The last row is the separator, not part of the bubble.
        if point.row.saturating_add(1) >= self.lines.len()
            || self.lines.start(index + 1) == Some(point.row + 1)
            || point.col >= self.cols.saturating_sub(4)
        {
            return None;
        }
        if !bubble.iterations.is_empty() {
            let text = bubble::copy_trace(bubble, self.cols);
            return (!text.trim().is_empty()).then(|| clean_copied_text(&text));
        }
        let source = if bubble.role == Role::User {
            bubble.council["content"].as_str().unwrap_or(&bubble.text)
        } else {
            &bubble.text
        };
        (!source.trim().is_empty()).then(|| clean_copied_text(source))
    }

    fn select_line(&mut self, point: Point) {
        let Some(hit) = self.row_at(point.row) else {
            return;
        };
        let (left, width) = (usize::from(hit.selection.0), usize::from(hit.selection.1));
        let cols = left..left + width;
        if !cols.contains(&point.col) {
            return;
        }
        // Rebuild wrap groups from adjacent visible text.
        let continues = |a, b| {
            let (Some(a), Some(b)) = (self.row_at(a), self.row_at(b)) else {
                return false;
            };
            if a.selection != hit.selection || b.selection != hit.selection {
                return false;
            }
            let tail = take_columns(&a.text(), left, cols.end);
            let head = take_columns(&b.text(), left, cols.end);
            !head.is_empty()
                && !tail.is_empty()
                && vis_tui_text::width(&tail)
                    + 1
                    + vis_tui_text::width(head.split(' ').next().unwrap_or_default())
                    > width
        };
        let top = self.scroll.displayed(self.bottom());
        let after = top.saturating_add(self.rows);
        let mut start = point.row;
        let mut end = point.row;
        while start > top && continues(start - 1, start) {
            start -= 1;
        }
        while end + 1 < after && continues(end, end + 1) {
            end += 1;
        }
        self.selection = Some(Selection {
            anchor: Point {
                row: start,
                col: cols.start,
            },
            focus: Point {
                row: end,
                col: cols.end - 1,
            },
        });
        self.line_selection = Some(cols);
    }

    fn selection_range(
        &self,
        row: usize,
        line: &Row,
        columns: usize,
    ) -> Option<std::ops::Range<usize>> {
        let mut range = self.selection?.range(row, columns)?;
        let (left, width) = line.selection;
        let left = usize::from(left);
        range.start = range.start.max(left);
        range.end = range.end.min(left + usize::from(width));
        if let Some(cols) = &self.line_selection {
            range.start = range.start.max(cols.start);
            range.end = range.end.min(cols.end);
        }
        (!range.is_empty()).then_some(range)
    }

    pub fn copy_selection(&self) -> Option<String> {
        let selection = self.selection?;
        let (lo, hi) = selection.ordered();
        let start = lo.row.min(self.lines.len());
        let end = hi.row.saturating_add(1).min(self.lines.len());
        let text = self
            .lines
            .window(start..end, &self.messages, self.row_layout())
            .filter_map(|(i, row)| {
                let range = self.selection_range(i, &row, self.cols.saturating_sub(4))?;
                Some(take_columns(&row.text(), range.start, range.end))
            })
            .collect::<Vec<_>>()
            .join("\n");
        Some(clean_copied_text(&text))
    }
    fn row_layout(&self) -> RowLayout<'_> {
        RowLayout {
            cols: self.cols,
            folds: &self.folds,
            answer_band: self.answer_band,
            native: self.native,
        }
    }

    fn row_at(&self, row: usize) -> Option<RowAt> {
        self.lines.get(row, &self.messages, self.row_layout())
    }

    pub fn measuring(&self) -> bool {
        self.lines.measuring()
    }

    fn refine(&mut self, work: impl FnOnce(&mut Document, &[Bubble], RowLayout<'_>)) {
        if !self.measuring() {
            return;
        }
        let bottom = self.bottom();
        let position = self.lines.bubble_at(self.scroll.displayed(bottom));
        // A taller viewport can hide some parked intent without changing it.
        let goal = self
            .scroll
            .parked()
            .and_then(|row| self.lines.bubble_at(row));
        work(
            &mut self.lines,
            &self.messages,
            RowLayout {
                cols: self.cols,
                folds: &self.folds,
                answer_band: self.answer_band,
                native: self.native,
            },
        );
        let bottom = self.bottom();
        self.scroll.refine(
            position
                .and_then(|anchor| self.lines.anchor(anchor))
                .unwrap_or(bottom)
                .min(bottom),
            goal.and_then(|anchor| self.lines.anchor(anchor)),
        );
    }

    fn measure_view(&mut self) {
        if !self.measuring() || self.rows == 0 {
            return;
        }
        let bottom = self.bottom();
        let follow = self.scroll.following() && !self.scroll.animating(bottom);
        let anchor = if follow {
            Some((self.messages.len() - 1, usize::MAX))
        } else {
            self.lines.bubble_at(self.scroll.displayed(bottom))
        };
        let height = self.rows;
        if let Some(anchor) = anchor {
            self.refine(|doc, bubbles, layout| {
                // A shrinking last bubble can move the anchored viewport upward.
                // Keep one full page in both directions so the screen remains exact.
                doc.ensure(anchor, height, height, bubbles, layout);
            });
        }
    }

    fn measure_motion(&mut self, before: usize, after: usize) {
        let bottom = self.bottom();
        let anchor = if self.scroll.following() {
            Some((self.messages.len().saturating_sub(1), usize::MAX))
        } else {
            self.lines.bubble_at(self.scroll.desired(bottom))
        };
        let height = self.rows;
        if let Some(anchor) = anchor {
            self.refine(|doc, bubbles, layout| {
                doc.ensure(
                    anchor,
                    before.saturating_add(height),
                    after.saturating_add(height),
                    bubbles,
                    layout,
                );
            });
        }
    }

    pub fn prefetch(&self) {
        let bottom = self.bottom();
        let mut next = self.scroll;
        next.tick(bottom);
        self.lines.prefetch(
            self.scroll.displayed(bottom),
            next.displayed(bottom),
            &self.messages,
            self.row_layout(),
        );
    }

    pub fn warm(&mut self) {
        self.warm_measurements(8);
    }

    pub(crate) fn prepare_scrollbar(&mut self, area: Rect) {
        let bottom = self.bottom();
        let top = self.scroll.displayed(bottom);
        let following = self.scroll.following() && !self.scroll.animating(bottom);
        if area.width >= 5
            && area.height >= 3
            && !self
                .lines
                .thumb_is_exact(top, self.rows, area.height.into(), following)
        {
            self.finish_measurements();
        }
    }

    pub(crate) fn finish_measurements(&mut self) {
        self.warm_measurements(usize::MAX);
    }

    fn warm_measurements(&mut self, limit: usize) {
        let index = self
            .lines
            .bubble_at(self.scroll.displayed(self.bottom()))
            .map_or(0, |(i, _)| i);
        self.refine(|doc, bubbles, layout| doc.warm(index, limit, bubbles, layout));
    }

    fn exact_point(&mut self, mut point: Point) -> Point {
        if !self.measuring() {
            return point;
        }
        let anchor = self.lines.bubble_at(point.row);
        self.warm_measurements(usize::MAX);
        if let Some(row) = anchor.and_then(|at| self.lines.anchor(at)) {
            point.row = row;
        }
        point
    }
    fn pack_search(&mut self) {
        self.lines.pack_search(
            &self.messages,
            RowLayout {
                cols: self.cols,
                folds: &self.folds,
                answer_band: self.answer_band,
                native: self.native,
            },
        );
    }

    fn recompute_find(&mut self) {
        if self.find.query.trim().is_empty() {
            self.find.recompute(std::iter::empty());
        } else {
            self.pack_search();
            self.find.recompute(self.lines.search_rows(&self.messages));
        }
    }

    fn layout(&mut self, replacement: Option<Vec<Bubble>>, preserve_anchor: bool) {
        self.layout_updated(replacement, preserve_anchor, false);
    }

    fn layout_updated(
        &mut self,
        replacement: Option<Vec<Bubble>>,
        preserve_anchor: bool,
        reflowing: bool,
    ) {
        let bottom = self.bottom();
        let shown = self.scroll.displayed(bottom);
        let hidden_rows = self.scroll.parked().map(|goal| goal.saturating_sub(shown));
        let anchor = (preserve_anchor
            && (!self.scroll.following() || self.scroll.animating(bottom)))
        .then(|| self.lines.bubble_at(shown))
        .flatten();
        let cold = self.messages.is_empty();
        let old = replacement.map(|bubbles| std::mem::replace(&mut self.messages, bubbles));
        let anchor = anchor.and_then(|(i, relative)| {
            let previous = old.as_deref().unwrap_or(&self.messages).get(i)?;
            let index = self.messages.iter().position(|b| b.id == previous.id)?;
            let line = (previous != &self.messages[index])
                .then(|| {
                    self.lines
                        .reading_line(i, relative, previous, self.row_layout())
                })
                .flatten();
            Some((index, relative, line))
        });
        let estimate = self.session.is_some()
            && self.messages.len() > 64
            && self.cols > 4
            && self.selection.is_none()
            && self.find.query.is_empty()
            && (cold || (reflowing && !self.scroll.animating(bottom)));
        let layout = RowLayout {
            cols: self.cols,
            folds: &self.folds,
            answer_band: self.answer_band,
            native: self.native,
        };
        let first_width = self.lines.len() == 0;
        if reflowing {
            self.lines.reflow(&self.messages, layout, estimate);
        } else {
            self.lines.rebuild(
                old.as_deref().unwrap_or_default(),
                &self.messages,
                layout,
                estimate,
            );
        }
        if let Some((i, relative, line)) = anchor {
            let relative = line
                .and_then(|line| self.lines.relocate(i, line))
                .unwrap_or(relative);
            let hidden_by_height = hidden_rows.filter(|_| estimate && reflowing);
            if hidden_by_height.is_some() {
                // Measure the reading row and its suffix before clamping. Keep
                // intent already hidden by the old viewport separate from the
                // clamp caused by the new width.
                self.lines
                    .ensure((i, relative), self.rows, self.rows, &self.messages, layout);
            }
            if let Some(start) = self.lines.start(i) {
                let last = self
                    .lines
                    .start(i + 1)
                    .unwrap_or_else(|| self.lines.len())
                    .saturating_sub(1);
                let new = (start + relative).min(last).min(self.bottom());
                if let Some(hidden) = hidden_by_height {
                    self.scroll.refine(new, Some(new.saturating_add(hidden)));
                } else if new != shown {
                    self.scroll.reanchor(new, new as isize - shown as isize);
                }
            }
        }
        self.measure_view();
        if estimate && first_width {
            // Cold Find already needs the exact wrapped rows. Commit their heights
            // now so the first wheel frame or scrollbar jump doesn't reindex them.
            self.pack_search();
            self.finish_measurements();
        }
        if self.find.active {
            self.recompute_find();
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
                native: self.native,
                clock_ms: self.clock_ms,
                time_offset: self.time_offset,
                ..Self::default()
            };
        }
        let mut bubbles = projection::session_bubbles(
            session,
            self.time_offset.unwrap_or(time::UtcOffset::UTC),
            &self.saved_pictures,
            self.clock_ms,
        );
        let mut effects = self.pages.walk(&mut bubbles);
        self.pages.overlay(&mut bubbles);
        self.live_body.apply(
            self.clock_ms,
            live_body_throttle(),
            &self.messages,
            &mut bubbles,
        );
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
            self.measure_view();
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
            && let Some(retry) = self.pages.retry(&id, after, revision)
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
        let index = ordinal(iteration)?;
        let form_index = ordinal(form)?;
        let run = bubble::runs(&entry.iterations)
            .into_iter()
            .find(|run| run.iter().any(|(i, _)| *i == index))?;
        let groups = execution::groups(&run);
        let group = groups
            .iter()
            .find(|g| g.step == index && g.form == form_index)?;
        let activity = &group.value["activity"];
        let sources = activity["sources"]
            .as_array()
            .map(Vec::as_slice)
            .unwrap_or_else(|| std::slice::from_ref(activity));
        let parts: Vec<_> = sources
            .iter()
            .filter(|a| !a.is_null())
            .map(|a| {
                let history = &a["history"];
                if let Some(id) = history["id"].as_str().filter(|id| !id.is_empty()) {
                    ActivityCopyPart::History {
                        id: id.into(),
                        revision: history["revision"].as_u64(),
                    }
                } else {
                    ActivityCopyPart::Inline(clean_copied_text(&activity_copy::copy_text(list(
                        a, "rows",
                    ))))
                }
            })
            .collect();
        Some(
            if parts
                .iter()
                .all(|p| matches!(p, ActivityCopyPart::Inline(_)))
            {
                Effect::Copy(
                    parts
                        .iter()
                        .filter_map(|p| match p {
                            ActivityCopyPart::Inline(s) => Some(s.as_str()),
                            _ => None,
                        })
                        .collect::<Vec<_>>()
                        .join("\n\n"),
                )
            } else if let [ActivityCopyPart::History { id, revision }] = parts.as_slice() {
                Effect::ExportActivity {
                    id: id.clone(),
                    revision: *revision,
                }
            } else {
                Effect::ExportActivities(parts)
            },
        )
    }

    fn find_move(&mut self, action: FindAction) {
        match action {
            FindAction::Close => self.find = Find::default(),
            FindAction::Case => {
                self.find.case_sensitive = !self.find.case_sensitive;
                self.find.index = 0;
                self.recompute_find();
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
        let Some(found) = self.find.matches.get(self.find.index).copied() else {
            return;
        };
        let at = (found.bubble, found.local.row);
        let height = self.rows;
        self.refine(|doc, bubbles, layout| doc.ensure(at, height, height, bubbles, layout));
        let row = self.lines.start(found.bubble).expect("match bubble") + found.local.row;
        let bottom = self.bottom();
        let top = self.scroll.displayed(bottom);
        if row < top || row >= top.saturating_add(height) {
            self.scroll.jump_to(row.saturating_sub(height / 2), bottom);
        }
    }
}

pub fn update(state: &mut TranscriptState, msg: TranscriptMsg) -> Vec<Effect> {
    let mut effects = Vec::new();
    match &msg {
        TranscriptMsg::ScrollUp(n) => state.measure_motion(*n, 0),
        TranscriptMsg::ScrollDown(n) => state.measure_motion(0, *n),
        TranscriptMsg::Latest | TranscriptMsg::Activate(Target::Latest) => {
            state.warm_measurements(usize::MAX)
        }
        _ => {}
    }
    let bottom = state.bottom();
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
                state.layout_updated(None, true, true);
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
            state.scroll.park(bottom);
            state.folds.set_all(value);
            state.layout(None, true);
        }
        TranscriptMsg::OpenFind => {
            state.find.active = true;
            state.recompute_find();
        }
        TranscriptMsg::FindQuery(query) => {
            state.find.query = query;
            state.find.index = 0;
            state.recompute_find();
            state.reveal_match();
        }
        TranscriptMsg::Find(action) => state.find_move(action),
        TranscriptMsg::BeginSelection(point) => {
            state.line_selection = None;
            let point = state.exact_point(point);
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
            let point = state.exact_point(point);
            state.select_line(point);
        }
        TranscriptMsg::EndSelection => {
            if state.selection.is_some_and(|s| s.anchor != s.focus)
                && let Some(text) = state.copy_selection().filter(|s| !s.trim().is_empty())
            {
                effects.push(Effect::Copy(text));
            }
            state.selection = None;
            state.line_selection = None;
        }
        TranscriptMsg::ClearSelection => {
            state.selection = None;
            state.line_selection = None;
        }
        TranscriptMsg::SearchActivity { id, query } => {
            let query = query.trim();
            if !query.is_empty() {
                effects.extend(state.read_activity(id, 0, None, Some(query.into())));
            }
        }
        TranscriptMsg::Hover(point) => {
            let peek = state.peek_at(point);
            if peek != state.folds.peek {
                state.folds.peek = peek;
                state.layout(None, true);
            }
        }
        TranscriptMsg::Activate(target) => match target {
            Target::Toggle(key) => {
                state.scroll.park(bottom);
                // A press on a peeked chip keeps it open.
                let value = state.folds.peek.take().as_ref() == Some(&key)
                    || !state.folds.open(&key, false);
                state.folds.set(key, value);
                state.layout(None, true);
            }
            Target::AgentSession(sid) => effects.push(Effect::OpenSession(sid)),
            Target::OpenCouncil(sid) => effects.push(Effect::OpenCouncil(sid)),
            Target::Copy(text) => effects.push(Effect::Copy(clean_copied_text(&text))),
            Target::CopyActivity(node) => {
                if let Some(effect) = state.activity_copy(&node) {
                    effects.push(effect);
                }
            }
            Target::Link { url, user } => effects.push(Effect::OpenLink { url, user }),
            Target::Path(path) => {
                // A downloaded picture is outside the session root. Only its admitted path
                // may use the picture opener. Other transcript paths keep the root check.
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
            Target::ActivitySearch(_) | Target::Artifact(_) | Target::LiveArtifact { .. } => {}
            Target::ClearActivitySearch(id) => {
                effects.extend(state.read_activity(id, 0, None, None))
            }
            Target::Table { title, csv } => effects.push(Effect::OpenTable { title, csv }),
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
    state.measure_view();
    effects.extend(state.older());
    effects
}

fn visible(state: &TranscriptState) -> impl Iterator<Item = (usize, RowAt)> + '_ {
    let top = state.scroll.displayed(state.bottom());
    state.lines.paint_window(
        top..top.saturating_add(state.rows),
        &state.messages,
        state.row_layout(),
    )
}

/// Use the same row window and left margin as the cell painter.
pub fn inline_images(area: Rect, state: &TranscriptState) -> Vec<InlineImage> {
    let mut images: Vec<InlineImage> = Vec::new();
    for (screen, (doc, entry)) in visible(state).take(usize::from(area.height)).enumerate() {
        let Some(row) = &entry.image else { continue };
        let col = area.x + row.col as u16;
        if col.saturating_add(row.image.cols) > area.right() {
            continue;
        }
        if let Some(last) = images.last_mut()
            && std::sync::Arc::ptr_eq(&last.source, &row.image)
        {
            last.rows += 1;
        } else {
            let Some((at, _)) = state.lines.bubble_at(doc) else {
                continue;
            };
            images.push(InlineImage {
                source: row.image.clone(),
                col,
                row: area.y + screen as u16,
                top: row.index,
                rows: 1,
                bubble: state.messages[at].id.clone(),
            });
        }
    }
    images
}

/// Keep text off the left edge. The layout reserves the scroll gutter on the right.
pub(crate) fn content_area(area: Rect) -> Rect {
    let left = area.width.min(2);
    Rect::new(
        area.x.saturating_add(left),
        area.y,
        area.width.saturating_sub(left),
        area.height,
    )
}

/// A transcript excerpt with one leading row and no live scroll controls.
/// Development galleries use the same layout and painter as the full transcript.
#[doc(hidden)]
pub fn render_excerpt(
    area: Rect,
    buffer: &mut Buffer,
    bubble: &Bubble,
    disclosure: &Disclosure,
    palette: &dyn Palette,
) {
    let content = content_area(area);
    let answer_band = palette.color("answer-bg") != palette.color("terminal-bg");
    let rows = bubble::layout(
        bubble,
        usize::from(content.width).saturating_sub(4),
        disclosure,
        answer_band,
        false,
    );
    let mut painter = Painter::new(area, buffer, palette);
    for y in 0..usize::from(area.height) {
        painter.fill(
            usize::from(area.x),
            usize::from(area.y) + y,
            usize::from(area.width),
            PAPER,
        );
    }
    for (i, row) in rows.iter().enumerate() {
        painter.visible_row(
            usize::from(content.x),
            usize::from(area.y) + i + 1,
            row,
            0,
            false,
        );
    }
}

/// The rows that `render_excerpt` paints for this bubble, its leading row included.
#[doc(hidden)]
pub fn excerpt_height(bubble: &Bubble, width: u16, disclosure: &Disclosure) -> usize {
    1 + bubble::layout(
        bubble,
        usize::from(content_area(Rect::new(0, 0, width, 0)).width).saturating_sub(4),
        disclosure,
        true,
        false,
    )
    .len()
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
    let x = usize::from(area.x);
    let y = usize::from(area.y);
    for row in 0..usize::from(area.height) {
        painter.fill(usize::from(area.x), y + row, usize::from(area.width), PAPER);
    }
    for (screen, (doc, row)) in visible(state).enumerate() {
        Painter::new(area, buffer, palette).visible_row(
            x,
            y + screen,
            &row,
            state.clock_ms,
            screen == 0 && doc > 0,
        );
        if let Some(range) =
            state.selection_range(doc, &row, usize::from(area.width).saturating_sub(4))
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
        let active = state.find.matches.get(state.find.index).map(|m| m.bubble);
        for found in &state.find.matches {
            let row = state.lines.start(found.bubble).expect("match bubble") + found.local.row;
            if row < top || row - top >= usize::from(area.height) {
                continue;
            }
            let current = active == Some(found.bubble);
            for c in found.local.col..found.local.col.saturating_add(found.width) {
                if let Some(cell) = buffer.cell_mut(((x + c) as u16, (y + row - top) as u16)) {
                    if current {
                        if let Some(bg) = palette.color("header-active-tab-accent") {
                            cell.bg = bg;
                        }
                        if let Some(fg) = palette.color("dialog-bg") {
                            cell.fg = fg;
                        }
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
    let x = usize::from(area.x);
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
