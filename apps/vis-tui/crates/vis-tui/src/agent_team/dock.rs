//! Team dock layout and hit regions.

use super::{
    Chords,
    model::{self, LeaderTurn, Row, TeamClock, Tone},
    paint::{BOLD, Paint, ink, legible},
};
use ratatui::{buffer::Buffer, layout::Rect};
use serde::Deserialize;
use vis_tui_theme::Palette;
use vis_tui_width::{ellipsize, is_inline_sentinel, pad_right, width};

const MAX_ROWS: usize = 6;
const PHONE: usize = 70;
const TITLE: usize = 30;
const TIME: usize = 22;
const STATUS: usize = 7;
const NOTE: usize = 12;

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum Mode {
    #[default]
    Folded,
    Table,
    Timeline,
}

#[derive(Clone, Debug, Default)]
pub struct DockState {
    pub mode: Mode,
    pub offset: usize,
    timeline: bool,
}

impl DockState {
    pub fn toggle(&mut self) {
        self.mode = if self.mode != Mode::Folded {
            Mode::Folded
        } else if self.timeline {
            Mode::Timeline
        } else {
            Mode::Table
        };
    }
    pub fn switch(&mut self) {
        self.timeline = self.mode != Mode::Timeline;
        self.mode = if self.timeline {
            Mode::Timeline
        } else {
            Mode::Table
        };
    }
    pub fn scroll(&mut self, n: usize, delta: isize) {
        if self.mode != Mode::Folded && n > MAX_ROWS {
            let end = n - (MAX_ROWS - 1);
            self.offset = self.offset.min(end).saturating_add_signed(delta).min(end);
        }
    }
}

/// The timeline gets its shared axis marks from `live_views::time_axis::axis_marks`.
pub struct Dock<'a> {
    pub agents: &'a [model::Agent],
    pub running_turn: Option<&'a str>,
    pub clocks: &'a [TeamClock],
    pub leader: Option<&'a LeaderTurn>,
    pub now: i64,
    pub max_lines: Option<usize>,
    pub chords: &'a Chords,
    pub axis_marks: &'a dyn Fn(i64) -> Vec<i64>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Action {
    Scroll,
    Toggle,
    Switch,
    Agent(String),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Hit {
    pub bounds: Rect,
    pub action: Action,
}

#[derive(Clone, Copy)]
enum Ink<'a> {
    Edge,
    Fg,
    Dim,
    Role(Option<&'a str>),
    Tone(Tone),
}

impl Ink<'_> {
    fn role(self) -> (&'static str, bool) {
        match self {
            Self::Edge => ("dialog-border", false),
            Self::Fg => ("code-block-fg", false),
            Self::Dim => ("dialog-hint", false),
            Self::Role(role) => (
                match role {
                    Some("research") => "code-syntax-number-fg",
                    Some("implement") => "code-syntax-string-fg",
                    Some("verify") => "code-syntax-keyword-fg",
                    Some("leader") => "ai-role-fg",
                    _ => "dialog-hint",
                },
                true,
            ),
            Self::Tone(tone) => (
                match tone {
                    Tone::Ok => "status-ok",
                    Tone::Bad => "status-bad",
                    Tone::Running | Tone::Cancelled => "warning-fg",
                    Tone::Muted => "dialog-hint",
                },
                true,
            ),
        }
    }
}
use Ink::{Dim, Edge, Fg};

#[derive(Clone)]
struct Part<'a> {
    text: String,
    ink: Ink<'a>,
    bold: bool,
    marked: bool,
}
type Seg<'a> = (i32, Part<'a>);
type Cell<'a> = (usize, Vec<Part<'a>>, bool);
type LanePart = (i64, i64, bool, Tone);

fn text<'a>(s: impl Into<String>, ink: Ink<'a>) -> Part<'a> {
    Part {
        text: s.into(),
        ink,
        bold: false,
        marked: false,
    }
}
/// A note: dim text with inline Markdown sentinels.
fn note<'a>(s: impl Into<String>) -> Part<'a> {
    Part {
        marked: true,
        ..text(s, Dim)
    }
}
fn bold<'a>(s: impl Into<String>, ink: Ink<'a>) -> Part<'a> {
    Part {
        text: s.into(),
        ink,
        bold: true,
        marked: false,
    }
}
fn parts_width(parts: &[Part<'_>]) -> usize {
    parts.iter().map(|p| width(&p.text)).sum()
}
fn run(mut x: i32, parts: Vec<Part<'_>>) -> Vec<Seg<'_>> {
    parts
        .into_iter()
        .map(|p| {
            let at = x;
            x += width(&p.text) as i32;
            (at, p)
        })
        .collect()
}
fn frame(iw: usize, content: Vec<Seg<'_>>) -> Vec<Seg<'_>> {
    let mut segs = vec![(0, text("│", Edge))];
    segs.extend(content.into_iter().map(|(x, p)| (x + 2, p)));
    segs.push((iw as i32 + 3, text("│", Edge)));
    segs
}
fn rule(iw: usize, left: char, right: char, cuts: &[usize]) -> Vec<Seg<'static>> {
    let out: String = (0..iw + 4)
        .map(|i| {
            if i == 0 {
                left
            } else if i == iw + 3 {
                right
            } else if i >= 2 && cuts.contains(&(i - 2)) {
                '┼'
            } else {
                '─'
            }
        })
        .collect();
    vec![(0, text(out, Edge))]
}
fn cell(w: usize, p: Vec<Part<'_>>) -> Cell<'_> {
    (w, p, false)
}
fn right(w: usize, p: Vec<Part<'_>>) -> Cell<'_> {
    (w, p, true)
}
fn cells<'a>(cells: Vec<Cell<'a>>) -> Vec<Seg<'a>> {
    let n = cells.len();
    let mut out = Vec::new();
    let mut x = 0;
    for (i, (w, parts, right)) in cells.into_iter().enumerate() {
        let mut room = w;
        let mut fitted = Vec::new();
        for mut p in parts {
            if room == 0 {
                break;
            }
            p.text = ellipsize(&p.text, room).into_owned();
            room -= width(&p.text);
            fitted.push(p);
        }
        out.extend(run(x + if right { room as i32 } else { 0 }, fitted));
        x += w as i32;
        if i + 1 < n {
            out.push((x, text(" │ ", Edge)));
            x += 3;
        }
    }
    out
}

fn open_chord(row: &Row<'_>, chords: &Chords) -> Option<String> {
    let n = row.key?;
    row.session_to_open()?;
    chords
        .open_agents
        .get(n - 1)
        .filter(|label| !label.is_empty())
        .map(|s| format!("({s})"))
}
fn title_parts<'a>(row: &Row<'a>, w: usize, chords: &Chords) -> Vec<Part<'a>> {
    let chord = open_chord(row, chords);
    let room = w
        .saturating_sub(chord.as_ref().map_or(0, |s| 1 + width(s)))
        .max(1);
    let mut parts = vec![bold(pad_right(&ellipsize(&row.label, room), room), Fg)];
    if let Some(chord) = chord {
        parts.push(text(format!(" {chord}"), Dim));
    }
    parts
}
fn role_part<'a>(row: &Row<'a>) -> Part<'a> {
    Part {
        text: row.role.clone(),
        ink: Ink::Role(row.role_key),
        bold: row.leader(),
        marked: false,
    }
}
fn status_part<'a>(row: &Row<'a>) -> Part<'a> {
    text(&row.word, Ink::Tone(row.tone()))
}
fn key_part(row: &Row<'_>) -> Part<'static> {
    if row.leader() {
        bold("L", Ink::Role(Some("leader")))
    } else {
        bold(
            row.key.map_or_else(|| "·".into(), |key| key.to_string()),
            Fg,
        )
    }
}

fn header_controls(mode: Mode, short: bool, chords: &Chords) -> (Vec<Part<'static>>, usize) {
    let dock = text(format!(" ({})", chords.toggle_dock), Dim);
    let timeline = text(format!(" ({})", chords.toggle_timeline), Dim);
    let switch = match (mode, short) {
        (Mode::Timeline, true) => "▦",
        (Mode::Timeline, false) => "▦ team",
        (_, true) => "▤",
        _ => "▤ timeline",
    };
    let fold = match (mode, short) {
        (Mode::Folded, true) => "▸",
        (Mode::Folded, false) => "details",
        (_, true) => "▴",
        _ => "fold",
    };
    let rule = text(if short { " │ " } else { "  │  " }, Edge);
    if mode == Mode::Folded {
        (
            vec![bold(fold, Fg), dock, rule, bold(switch, Fg), timeline],
            3,
        )
    } else {
        (
            vec![bold(switch, Fg), timeline, rule, bold(fold, Fg), dock],
            0,
        )
    }
}

type Span = (i32, i32);
fn header<'a>(
    iw: usize,
    mode: Mode,
    rows: &[Row<'a>],
    clock: Option<&str>,
    chords: &Chords,
) -> (Vec<Seg<'a>>, Option<Span>) {
    let mut left = vec![
        text(if mode == Mode::Folded { "▸ " } else { "▾ " }, Dim),
        bold("TEAM", Fg),
    ];
    let mut candidates = Vec::new();
    let dots = rows.len().min(3);
    let extra = rows.len() - dots;
    for (show_extra, show_clock) in [(true, true), (true, false), (false, false)] {
        let mut p = left.clone();
        p.push(text("  ", Dim));
        for (i, row) in rows.iter().take(3).enumerate() {
            if i > 0 {
                p.push(text(" ", Dim));
            }
            p.push(text("●", Ink::Tone(row.tone())));
        }
        if show_extra && extra > 0 {
            p.push(text(
                format!(" +{extra}{}", if iw > PHONE { " more" } else { "" }),
                Dim,
            ));
        }
        if show_clock && let Some(clock) = clock {
            p.push(text(if iw > PHONE { "  │  " } else { " │ " }, Edge));
            p.push(text(clock, Dim));
        }
        candidates.push(p);
    }
    if let Some(p) = candidates.into_iter().find(|p| parts_width(p) <= iw) {
        left = p;
    }
    let room = iw.saturating_sub(parts_width(&left) + 2);
    let mut segments = run(0, left);
    let mut switch = None;
    for short in [false, true] {
        let (parts, pos) = header_controls(mode, short, chords);
        let used = parts_width(&parts);
        if used <= room {
            let x = iw - used;
            switch = Some((
                (x + parts_width(&parts[..pos]) + 3) as i32,
                parts_width(&parts[pos..pos + 2]) as i32,
            ));
            segments.extend(run(x as i32, parts));
            break;
        }
    }
    (frame(iw, segments), switch)
}

#[derive(Clone)]
enum Line {
    Gap,
    Top,
    Header(Mode),
    Mid,
    Bottom,
    More(usize, usize),
    Agent(usize),
    Leader,
    Rule,
    PhoneHead(Option<usize>),
    PhoneTitle(usize),
    PhoneNote(String),
    Faint,
    Axis,
    Lane(Option<usize>),
    Legend(Option<usize>),
}

fn note_width(iw: usize, time: usize) -> Option<usize> {
    iw.checked_sub(model::role_width() + TITLE + time + STATUS + 12)
        .filter(|&n| n >= NOTE)
}

/// The openers of the inline marks that `s` leaves open, so the next line keeps them.
fn open_marks(s: &str) -> String {
    let mut open = 0u8;
    for c in s.chars().filter(|&c| is_inline_sentinel(c)) {
        let n = c as u32 - 0xe110;
        if n & 1 == 0 {
            open |= 1 << (n >> 1);
        } else {
            open &= !(1 << (n >> 1));
        }
    }
    (0..6)
        .filter(|b| open & (1 << b) != 0)
        .filter_map(|b| char::from_u32(0xe110 + 2 * b))
        .collect()
}

fn wrap_note(s: &str, iw: usize) -> Vec<Line> {
    let mut lines = Vec::new();
    let mut line = String::new();
    let mut fresh = true;
    for word in s.split_ascii_whitespace() {
        if !fresh && width(&line) + 1 + width(word) > iw {
            let open = open_marks(&line);
            lines.push(std::mem::replace(&mut line, open));
            fresh = true;
        }
        if !std::mem::take(&mut fresh) {
            line.push(' ');
        }
        line.push_str(word);
    }
    if !line.is_empty() {
        lines.push(line);
    }
    if lines.len() > 2 {
        lines[1] = format!("{} {}", lines[1], lines[2]);
        lines.truncate(2);
    }
    lines
        .into_iter()
        .map(|s| Line::PhoneNote(ellipsize(&s, iw).into_owned()))
        .collect()
}

fn lines(
    mode: Mode,
    iw: usize,
    rows: &[Row<'_>],
    leader: Option<&Row<'_>>,
    start: usize,
    size: usize,
) -> Vec<Line> {
    let mut lines = vec![Line::Gap, Line::Top, Line::Header(mode)];
    let end = start + size;
    let more = (size < rows.len()).then_some(Line::More(start, rows.len() - end));
    match mode {
        Mode::Folded => (),
        Mode::Table => {
            lines.push(Line::Mid);
            let leader = leader.filter(|r| !r.note.is_empty());
            if note_width(iw, TIME).is_some() {
                if leader.is_some() {
                    lines.extend([Line::Leader, Line::Rule]);
                }
                lines.extend((start..end).map(Line::Agent));
            } else {
                if let Some(leader) = leader {
                    lines.push(Line::PhoneHead(None));
                    lines.extend(wrap_note(&leader.note, iw));
                    if size > 0 {
                        lines.push(Line::Mid);
                    }
                }
                for (i, agent) in rows.iter().enumerate().take(end).skip(start) {
                    if i != start {
                        lines.push(Line::Faint);
                    }
                    lines.extend([Line::PhoneHead(Some(i)), Line::PhoneTitle(i)]);
                    lines.extend(wrap_note(&agent.note, iw));
                }
            }
            lines.extend(more);
        }
        Mode::Timeline => {
            lines.extend([Line::Mid, Line::Axis]);
            if leader.is_some() {
                lines.push(Line::Lane(None));
            }
            lines.extend((start..end).map(|i| Line::Lane(Some(i))));
            lines.extend(more);
            lines.push(Line::Mid);
            if leader.is_some() {
                lines.push(Line::Legend(None));
            }
            lines.extend((start..end).map(|i| Line::Legend(Some(i))));
        }
    }
    lines.push(Line::Bottom);
    lines
}

fn chart_span(rows: &[Row<'_>], leader: Option<&Row<'_>>, now: i64) -> Option<(i64, i64)> {
    let start = rows
        .iter()
        .chain(leader)
        .filter_map(|row| {
            row.agent
                .and_then(|a| {
                    a.runs
                        .iter()
                        .find(|r| r.start.is_some() && r.end.is_some())
                        .and_then(|r| r.start)
                })
                .or(if row.word == "QUEUED" {
                    row.agent.and_then(|a| a.created_at)
                } else {
                    row.start
                })
        })
        .min()?;
    let ends = rows.iter().chain(leader).filter_map(|r| r.end);
    let working = rows
        .iter()
        .any(|r| r.agent.is_some_and(model::Agent::active))
        || leader.is_some_and(|r| r.end.is_none());
    let end = if working {
        ends.fold(now, i64::max)
    } else {
        ends.max()?
    };
    (end > start).then_some((start, end))
}

fn lane_parts(row: &Row<'_>, now: i64, chart_end: i64) -> Vec<LanePart> {
    let mut out = Vec::new();
    if let Some(agent) = row.agent {
        let queued = row.word == "QUEUED";
        let start = if queued { agent.created_at } else { row.start };
        let end = if queued {
            Some(chart_end)
        } else if agent.active() {
            Some(now)
        } else {
            row.end
        };
        let runs: Vec<_> = agent
            .runs
            .iter()
            .filter(|r| r.start.is_some() && r.end.is_some())
            .collect();
        for (i, run) in runs.iter().enumerate() {
            let tone = if run.status == "completed" && run.outcome.as_deref() != Some("failed") {
                Tone::Ok
            } else if run.status == "completed"
                || matches!(run.status.as_str(), "failed" | "budget_limited" | "blocked")
            {
                Tone::Bad
            } else if run.status == "cancelled" {
                Tone::Cancelled
            } else if run.status == "running" {
                Tone::Running
            } else {
                Tone::Muted
            };
            let a = run.start.unwrap_or_default();
            let b = run.end.unwrap_or_default();
            out.push((a, b, false, tone));
            if tone == Tone::Bad
                && let Some(next) = runs.get(i + 1).and_then(|r| r.start).or(start)
                && next > b
            {
                out.push((b, next, true, tone));
            }
        }
        if let Some((a, b)) = start.zip(end) {
            out.push((a, b, queued, row.tone()));
        }
    } else if let Some(mut at) = row.start {
        let end = row.end.unwrap_or(now);
        let mut waits = row.waits.clone();
        waits.sort_by_key(|w| w.0);
        for (start, duration) in waits {
            let Some(start) = start else { continue };
            let from = at.max(start);
            let to = end.min(duration.map_or(now, |d| start.saturating_add(d)));
            if to <= from {
                continue;
            }
            if from > at {
                out.push((at, from, false, row.tone()));
            }
            out.push((from, to, true, row.tone()));
            at = to;
        }
        if end > at {
            out.push((at, end, false, row.tone()));
        }
    }
    out
}

fn lane_cells<'a>(
    parts: &[LanePart],
    span: (i64, i64),
    cols: usize,
    marks: &[i64],
) -> Vec<Part<'a>> {
    let (begin, end) = span;
    let total = (end - begin) as f64;
    let at = |ms| ((cols as f64 * (ms as f64 - begin as f64) / total).round() as usize).min(cols);
    let mut filled = vec![text(" ", Dim); cols];
    for &(a, b, wait, tone) in parts {
        let first = at(a).min(cols - 1);
        let last = at(b).max(first + 1);
        let part = if wait {
            text(
                "╌",
                if tone == Tone::Bad {
                    Ink::Tone(tone)
                } else {
                    Dim
                },
            )
        } else {
            text("━", Ink::Tone(tone))
        };
        filled[first..last.min(cols)].fill(part);
    }
    for mark in marks.iter().skip(1) {
        if let Some(part) = filled.get_mut(at(begin.saturating_add(*mark)))
            && part.text == " "
        {
            *part = text("┊", Edge);
        }
    }
    filled
}

fn axis_label(ms: i64) -> String {
    let s = ms / 1000;
    if s < 60 {
        format!("{s}s")
    } else if s % 60 == 0 {
        format!("{}m", s / 60)
    } else {
        format!("{}m {:02}s", s / 60, s % 60)
    }
}

struct Layout<'a> {
    iw: usize,
    rows: Vec<Row<'a>>,
    leader: Option<Row<'a>>,
    team_time: Option<String>,
    lines: Vec<Line>,
    table_time: usize,
    axis_time: usize,
    span: Option<(i64, i64)>,
    marks: Vec<i64>,
}

impl<'a> Layout<'a> {
    fn new(cols: u16, state: &DockState, dock: &'a Dock<'a>) -> Option<Self> {
        let iw = usize::from(cols).saturating_sub(6).max(1);
        let teams = model::dock_team_ids(dock.agents, dock.running_turn);
        if teams.is_empty() {
            return None;
        }
        let rows = model::dock_rows(dock.agents, dock.running_turn);
        let leader = dock
            .leader
            .filter(|_| dock.running_turn.is_some_and(|id| teams.contains(id)))
            .and_then(LeaderTurn::row);
        let team_time = dock
            .clocks
            .iter()
            .filter(|c| teams.contains(c.turn_id.as_str()))
            .map(|clock| clock.elapsed(dock.now))
            .max()
            .and_then(model::duration);
        let n = rows.len();
        let size = if n > MAX_ROWS { MAX_ROWS - 1 } else { n };
        let window = |size| state.offset.min(n - size);
        let (lines, start, shown) = if state.mode == Mode::Folded {
            (
                lines(Mode::Folded, iw, &rows, None, window(size), size),
                0,
                0,
            )
        } else {
            (1..=size)
                .rev()
                .find_map(|shown| {
                    let start = window(shown);
                    let l = lines(state.mode, iw, &rows, leader.as_ref(), start, shown);
                    dock.max_lines
                        .is_none_or(|max| l.len() <= max)
                        .then_some((l, start, shown))
                })
                .unwrap_or_else(|| {
                    (
                        lines(Mode::Folded, iw, &rows, None, window(size), size),
                        0,
                        0,
                    )
                })
        };
        let shown_rows = &rows[start..start + shown];
        let table_leader = leader.as_ref().filter(|r| !r.note.is_empty());
        let table_time = shown_rows
            .iter()
            .chain(table_leader)
            .map(|r| width(&r.time(dock.now, false)))
            .max()
            .unwrap_or(0)
            .max(TIME);
        let short = iw <= PHONE;
        let axis_time = shown_rows
            .iter()
            .chain(leader.as_ref())
            .map(|r| width(&r.time(dock.now, short)))
            .max()
            .unwrap_or(0)
            .max(if short { 6 } else { TIME });
        let span = chart_span(shown_rows, leader.as_ref(), dock.now);
        let marks = (dock.axis_marks)(span.map_or(1, |(start, end)| end - start));
        Some(Self {
            iw,
            rows,
            leader,
            team_time,
            lines,
            table_time,
            axis_time,
            span,
            marks,
        })
    }

    fn row(&self, index: Option<usize>) -> &Row<'a> {
        index.map_or_else(
            || self.leader.as_ref().expect("leader line"),
            |i| &self.rows[i],
        )
    }

    fn table(&self, line: &Line, now: i64, chords: &Chords) -> Vec<Seg<'a>> {
        let iw = self.iw;
        let (time, note) = match note_width(iw, self.table_time) {
            Some(n) => (self.table_time, n),
            None => (TIME, note_width(iw, TIME).unwrap_or(1)),
        };
        let role = model::role_width();
        let c = match line {
            Line::Rule => {
                return rule(
                    iw,
                    '├',
                    '┤',
                    &[
                        role + 1,
                        role + TITLE + note + 7,
                        role + TITLE + note + time + 10,
                    ],
                );
            }
            Line::Leader => {
                let row = self.row(None);
                vec![
                    cell(role, vec![role_part(row)]),
                    cell(TITLE + note + 3, vec![self::note(&row.note)]),
                    right(time, vec![text(row.time(now, false), Dim)]),
                    cell(STATUS, vec![status_part(row)]),
                ]
            }
            Line::Agent(i) => {
                let row = self.row(Some(*i));
                vec![
                    cell(role, vec![role_part(row)]),
                    cell(TITLE, title_parts(row, TITLE, chords)),
                    cell(note, vec![self::note(&row.note)]),
                    right(time, vec![text(row.time(now, false), Dim)]),
                    cell(STATUS, vec![status_part(row)]),
                ]
            }
            _ => unreachable!("table line"),
        };
        frame(iw, cells(c))
    }

    fn chart(&self, line: &Line, now: i64, chords: &Chords) -> Vec<Seg<'a>> {
        let iw = self.iw;
        let bar = iw.saturating_sub(1 + self.axis_time + STATUS + 9).max(1);
        let time = self.axis_time;
        let short = iw <= PHONE;
        let c = match line {
            Line::Axis => {
                let (begin, end) = self.span.unwrap_or((0, 1));
                let mut out = cells(vec![
                    cell(1, vec![]),
                    cell(bar, vec![]),
                    cell(time, vec![]),
                    cell(STATUS, vec![]),
                ]);
                for &at in &self.marks {
                    let label = axis_label(at);
                    if bar >= width(&label) {
                        let x =
                            (bar - width(&label))
                                .min((bar as f64 * (at as f64 / (end - begin) as f64)).floor()
                                    as usize);
                        out.push((4 + x as i32, text(label, Dim)));
                    }
                }
                return frame(iw, out);
            }
            Line::Lane(i) => {
                let row = self.row(*i);
                let fill = self.span.map_or_else(Vec::new, |span| {
                    lane_cells(&lane_parts(row, now, span.1), span, bar, &self.marks)
                });
                vec![
                    cell(1, vec![key_part(row)]),
                    cell(bar, fill),
                    right(time, vec![text(row.time(now, short), Dim)]),
                    cell(STATUS, vec![status_part(row)]),
                ]
            }
            Line::Legend(i) => {
                let row = self.row(*i);
                let role = model::role_width();
                let base = 1 + role + 6;
                let note = iw.checked_sub(base + TITLE + 3).filter(|&n| n >= NOTE);
                let title = if note.is_some() {
                    TITLE
                } else {
                    iw.saturating_sub(base)
                };
                let mut cols = vec![
                    cell(1, vec![key_part(row)]),
                    cell(role, vec![role_part(row)]),
                ];
                if row.leader() {
                    cols.push(cell(
                        title + note.map_or(0, |n| n + 3),
                        vec![self::note(&row.note)],
                    ));
                } else {
                    cols.push(cell(title, title_parts(row, title, chords)));
                    if let Some(n) = note {
                        cols.push(cell(n, vec![self::note(&row.note)]));
                    }
                }
                cols
            }
            _ => unreachable!("chart line"),
        };
        frame(iw, cells(c))
    }

    fn segments(&self, line: &Line, dock: &Dock<'_>) -> (Vec<Seg<'a>>, Option<Span>) {
        let iw = self.iw;
        let c = match line {
            Line::Gap => vec![],
            Line::Top => rule(iw, '┌', '┐', &[]),
            Line::Mid => rule(iw, '├', '┤', &[]),
            Line::Bottom => rule(iw, '└', '┘', &[]),
            Line::Header(mode) => {
                return header(
                    iw,
                    *mode,
                    &self.rows,
                    self.team_time.as_deref(),
                    dock.chords,
                );
            }
            Line::Agent(_) | Line::Leader | Line::Rule => self.table(line, dock.now, dock.chords),
            Line::Axis | Line::Lane(_) | Line::Legend(_) => self.chart(line, dock.now, dock.chords),
            Line::More(above, below) => {
                let mut parts = Vec::new();
                if *above > 0 {
                    parts.push(format!("↑{above} above"));
                }
                if *below > 0 {
                    parts.push(format!("+{below} more"));
                }
                frame(
                    iw,
                    vec![(0, text(ellipsize(&parts.join("  "), iw).into_owned(), Dim))],
                )
            }
            Line::PhoneHead(i) => {
                let row = self.row(*i);
                let t = row.time(dock.now, false);
                let mut right = Vec::new();
                if !t.is_empty() {
                    right.extend([text(t, Dim), text("  ", Dim)]);
                }
                right.push(status_part(row));
                let mut parts = vec![(0, role_part(row))];
                parts.extend(run(iw as i32 - parts_width(&right) as i32, right));
                frame(iw, parts)
            }
            Line::PhoneTitle(i) => {
                let row = self.row(Some(*i));
                let chord = open_chord(row, dock.chords);
                let room = iw
                    .saturating_sub(chord.as_deref().map_or(0, |c| 1 + width(c)))
                    .max(1);
                let mut parts = vec![(0, bold(ellipsize(&row.label, room).into_owned(), Fg))];
                if let Some(chord) = chord {
                    parts.push((iw as i32 - width(&chord) as i32, text(chord, Dim)));
                }
                frame(iw, parts)
            }
            Line::PhoneNote(s) => frame(iw, vec![(0, self::note(s))]),
            Line::Faint => frame(iw, vec![(0, text("┈".repeat(iw), Edge))]),
        };
        (c, None)
    }
}

pub fn height(cols: u16, state: &DockState, dock: &Dock<'_>) -> usize {
    Layout::new(cols, state, dock).map_or(0, |layout| layout.lines.len())
}

pub fn render(
    area: Rect,
    buffer: &mut Buffer,
    state: &DockState,
    dock: &Dock<'_>,
    palette: &dyn Palette,
) -> Vec<Hit> {
    let Some(layout) = Layout::new(area.width, state, dock) else {
        return Vec::new();
    };
    let mut p = Paint {
        area,
        buffer,
        palette,
    };
    let bg = p.color("terminal-bg");
    let base = p.style("code-block-fg", "terminal-bg");
    let all = i32::from(area.width);
    let mut hits = Vec::new();
    for (y, line) in layout
        .lines
        .iter()
        .enumerate()
        .take(usize::from(area.height))
    {
        p.fill(0, y as i32, all, 1, base);
        let (segments, switch) = layout.segments(line, dock);
        for (x, part) in segments {
            let (role, contrast) = part.ink.role();
            let fg = p.color(role);
            let mut style = ink(
                if contrast {
                    legible(palette, fg, bg)
                } else {
                    fg
                },
                bg,
            );
            if part.bold {
                style = style.add_modifier(BOLD);
            }
            if part.marked {
                p.marked(
                    1 + x,
                    y as i32,
                    &part.text,
                    style,
                    ink(p.color("code-block-fg"), bg),
                );
            } else {
                p.text(1 + x, y as i32, &part.text, style);
            }
        }
        let mut hit = |from: i32, to: i32, action| {
            if to > from {
                hits.push(Hit {
                    bounds: Rect::new(
                        area.x + from as u16,
                        area.y + y as u16,
                        (to - from) as u16,
                        1,
                    ),
                    action,
                });
            }
        };
        match line {
            Line::Gap => (),
            Line::Header(_) => {
                if let Some((at, w)) = switch {
                    hit(0, at, Action::Toggle);
                    hit(at, at + w, Action::Switch);
                    hit(at + w, all, Action::Toggle);
                } else {
                    hit(0, all, Action::Toggle);
                }
            }
            _ => {
                let row = match line {
                    Line::Agent(i)
                    | Line::PhoneTitle(i)
                    | Line::PhoneHead(Some(i))
                    | Line::Lane(Some(i))
                    | Line::Legend(Some(i)) => Some(&layout.rows[*i]),
                    _ => None,
                };
                let action = row
                    .and_then(Row::session_to_open)
                    .map_or(Action::Scroll, |sid| Action::Agent(sid.into()));
                hit(0, all, action);
            }
        }
    }
    hits
}

pub(super) fn role_color(
    palette: &dyn Palette,
    role: Option<&str>,
    bg: ratatui::style::Color,
) -> ratatui::style::Color {
    legible(
        palette,
        super::paint::color(palette, Ink::Role(role).role().0),
        bg,
    )
}

pub(super) fn tone_color(
    palette: &dyn Palette,
    tone: Tone,
    bg: ratatui::style::Color,
) -> ratatui::style::Color {
    legible(
        palette,
        super::paint::color(palette, Ink::Tone(tone).role().0),
        bg,
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn header_leaves_one_cell_between_agent_dots() {
        let agents = vec![model::Agent::default(); 3];
        let rows: Vec<_> = agents
            .iter()
            .enumerate()
            .map(|(i, a)| Row::agent(i + 1, None, a, &agents))
            .collect();
        let (segments, _) = header(80, Mode::Table, &rows, None, &Chords::default());
        let positions: Vec<_> = segments
            .iter()
            .filter(|(_, part)| part.text == "●")
            .map(|(x, _)| *x)
            .collect();
        assert_eq!(positions.len(), 3);
        assert!(positions.windows(2).all(|pair| pair[1] - pair[0] == 2));
    }
    #[test]
    fn wrapped_note_keeps_bold_on_its_next_line() {
        let lines = wrap_note("\u{e110}one two three\u{e111} four", 10);
        let texts: Vec<_> = lines
            .iter()
            .map(|line| match line {
                Line::PhoneNote(s) => s.as_str(),
                _ => "",
            })
            .collect();
        assert_eq!(texts, ["\u{e110}one two", "\u{e110}three\u{e111} four"]);
    }
}
