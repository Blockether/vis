//! Presentation and input for the borrowed gateway queue mirror.
use std::collections::BTreeSet;

use crossterm::event::{KeyCode, KeyEvent, KeyModifiers};
use ratatui::{
    buffer::Buffer,
    layout::Rect,
    style::{Modifier, Style},
};
use serde_json::Value;
use vis_tui_theme::Palette;
use vis_tui_width::{ellipsize, width};

use super::{keymap::Keymap, paint::Paint};

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Delivery {
    #[default]
    TurnEnd,
    NextIteration,
}
impl Delivery {
    pub fn from_wire(s: &str) -> Self {
        if s == "next_iteration" {
            Self::NextIteration
        } else {
            Self::TurnEnd
        }
    }
    pub fn wire(self) -> &'static str {
        match self {
            Self::TurnEnd => "turn_end",
            Self::NextIteration => "next_iteration",
        }
    }
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Row {
    pub text: String,
    pub preview: Option<String>,
    pub turn_id: Option<String>,
    pub client_id: Option<String>,
    pub unsent: bool,
    pub deliver: Delivery,
    pub attachments: Vec<String>,
}
impl Row {
    pub fn from_wire(v: &Value) -> Self {
        let get = |key| v[key].as_str().map(str::to_owned);
        Self {
            text: get("text").or_else(|| get("input")).unwrap_or_default(),
            preview: get("preview_text"),
            turn_id: get("turn_id").or_else(|| get("id")),
            client_id: get("client_id"),
            unsent: v["unsent"] == true,
            deliver: Delivery::from_wire(v["deliver"].as_str().unwrap_or_default()),
            attachments: v["attachments"]
                .as_array()
                .into_iter()
                .flatten()
                .filter_map(|name| name.as_str().map(str::to_owned))
                .collect(),
        }
    }
    pub fn identity(&self) -> Option<&str> {
        self.turn_id.as_deref().or(self.client_id.as_deref())
    }
    pub fn markable(&self) -> bool {
        let text = self.text.trim_start();
        let slash = text
            .strip_prefix('/')
            .is_some_and(|s| s.starts_with(|c: char| c.is_ascii_alphabetic()));
        let bang = text.strip_prefix('!').is_some_and(|s| !s.trim().is_empty());
        self.turn_id.is_some() && !self.unsent && !slash && !bang
    }
}

#[derive(Clone, Debug, Default)]
pub struct Focus {
    pub index: usize,
    pub marked: BTreeSet<String>,
    pub undo: bool,
}
/// The gateway hold of the queue (`queue_paused_marker`): held turns wait for a person.
#[derive(Clone, Debug, Default)]
pub struct Pause {
    pub held: Option<u64>,
    pub reason: Option<String>,
}
#[derive(Clone, Copy, Debug, Default)]
pub struct Tray<'a> {
    pub rows: &'a [Row],
    pub focus: Option<&'a Focus>,
    pub pause: Option<&'a Pause>,
    pub session_id: &'a str,
    pub running: bool,
    pub under_team: bool,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum QueueInput {
    Move(isize),
    Reorder(isize),
    Select(usize),
    Edit,
    Remove,
    Mark,
    Deliver(Delivery),
    Undo,
    Resume,
    Blur,
}

pub fn focus_event(key: KeyEvent) -> Option<QueueInput> {
    use KeyCode as K;
    use QueueInput as Q;
    let shift = key.modifiers.contains(KeyModifiers::SHIFT);
    let no_chord = !key
        .modifiers
        .intersects(KeyModifiers::CONTROL | KeyModifiers::ALT);
    Some(match key.code {
        K::Up if shift => Q::Reorder(-1),
        K::Down if shift => Q::Reorder(1),
        K::Up => Q::Move(-1),
        K::Down => Q::Move(1),
        K::Enter => Q::Edit,
        K::Delete | K::Backspace => Q::Remove,
        K::Esc => Q::Blur,
        K::Char(c) if no_chord => match c {
            'K' => Q::Reorder(-1),
            'J' => Q::Reorder(1),
            ' ' => Q::Mark,
            's' => Q::Deliver(Delivery::NextIteration),
            'l' => Q::Deliver(Delivery::TurnEnd),
            'u' => Q::Undo,
            'c' => Q::Resume,
            '1'..='9' => Q::Select((c as u8 - b'1').into()),
            _ => return None,
        },
        _ => return None,
    })
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Control {
    SendAll {
        session_id: String,
    },
    Edit,
    EditRow {
        session_id: String,
        key: String,
    },
    Remove {
        session_id: String,
        key: String,
    },
    Resume {
        session_id: String,
    },
    /// Focus one row, so that its send, edit and remove controls show.
    Focus {
        session_id: String,
        index: usize,
    },
    Send {
        session_id: String,
        turn_id: String,
        deliver: Delivery,
    },
}
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Hit {
    pub bounds: Rect,
    pub action: Control,
}

pub fn height(tray: Tray<'_>) -> usize {
    if tray.rows.is_empty() {
        // A paused queue with no rows still shows its banner, as in Companion.
        return if tray.pause.is_some() {
            3 + usize::from(!tray.under_team)
        } else {
            0
        };
    }
    tray.rows.len() + 2 + usize::from(!tray.under_team) + usize::from(tray.pause.is_some())
}

fn path_preview(line: &str) -> &str {
    let line = line.trim();
    if (line.starts_with('/') || line.starts_with("~/") || line.starts_with("file://"))
        && !line.contains(char::is_whitespace)
        && let Some(file) = line.rsplit('/').find(|s| !s.is_empty())
        && let Some((_, ext)) = file.rsplit_once('.')
        && matches!(
            ext.to_ascii_lowercase().as_str(),
            "png"
                | "jpg"
                | "jpeg"
                | "gif"
                | "webp"
                | "bmp"
                | "mp4"
                | "m4v"
                | "mov"
                | "wav"
                | "m4a"
                | "mp3"
        )
    {
        return file;
    }
    line
}

pub fn preview(row: &Row) -> String {
    let words = row
        .preview
        .as_deref()
        .unwrap_or(&row.text)
        .lines()
        .map(path_preview)
        .flat_map(str::split_whitespace)
        .collect::<Vec<_>>()
        .join(" ");
    // As in Companion: the text, else the attachment names, else "(empty)".
    let words = if !words.is_empty() {
        words
    } else if !row.attachments.is_empty() {
        row.attachments.join(", ")
    } else {
        "(empty)".to_owned()
    };
    let mut chars = words.chars();
    let clipped: String = chars.by_ref().take(240).collect();
    let overflow = if chars.next().is_some() { "…" } else { "" };
    format!(
        "{}{clipped}{overflow}",
        if row.unsent { "unsent: " } else { "" }
    )
}

/// The accent mark of a row that goes into the running turn at its next step.
const NEXT: &str = "next ▸";

struct TrayPaint<'a, 'b> {
    p: Paint<'a>,
    tray: Tray<'b>,
    keymap: &'b Keymap,
    secondary: ratatui::style::Color,
    hits: Vec<Hit>,
    inner: usize,
    /// Rows can go into the running turn: the row number sends now.
    buttons: bool,
    send_all: bool,
    /// Width of the widest row number or mark, so the words of all rows line up.
    prefix: usize,
}

impl TrayPaint<'_, '_> {
    fn hit(&mut self, x: usize, y: usize, text: &str, action: Control) {
        if let Some(bounds) = self.p.bounds(x, y, width(text)) {
            self.hits.push(Hit { bounds, action });
        }
    }
    fn session(&self) -> String {
        self.tray.session_id.to_owned()
    }
    fn stroke(&self) -> Style {
        self.p.style("dialog-border", "terminal-bg")
    }
    fn sides(&mut self, y: usize) {
        let stroke = self.stroke();
        self.p.put(1, y, "│", stroke);
        self.p.put(self.inner + 4, y, "│", stroke);
    }
    /// A rounded frame line: `left label ─── right corner`, with clickable parts on the right.
    fn frame(&mut self, y: usize, corners: (&str, &str), left: &str, right: &[(String, Control)]) {
        let stroke = self.stroke();
        let last = self.inner + 4;
        self.p.put(
            1,
            y,
            &format!("{}{}{}", corners.0, "─".repeat(last - 2), corners.1),
            stroke,
        );
        let mut x = 2;
        if !left.is_empty() {
            let room = last.saturating_sub(4);
            let label = ellipsize(left, room).into_owned();
            let title = self
                .p
                .style("code-block-fg", "terminal-bg")
                .add_modifier(Modifier::BOLD);
            self.p.put(x, y, " ", stroke);
            self.p.put(x + 1, y, &label, title);
            self.p.put(x + 1 + width(&label), y, " ", stroke);
            x += width(&label) + 3;
        }
        // Drop parts from the front until the rest fits after the title.
        let hint = self.p.style("dialog-hint", "terminal-bg");
        let mut parts = right;
        let text = |parts: &[(String, Control)]| {
            parts
                .iter()
                .map(|(t, _)| t.as_str())
                .collect::<Vec<_>>()
                .join(" · ")
        };
        while !parts.is_empty() && x + width(&text(parts)) + 3 > last {
            parts = &parts[1..];
        }
        if parts.is_empty() {
            return;
        }
        let mut px = last - 1 - width(&text(parts));
        self.p.put(px - 1, y, " ", stroke);
        for (n, (label, action)) in parts.iter().enumerate() {
            if n > 0 {
                self.p.put(px, y, " · ", hint);
                px += 3;
            }
            self.p.put(px, y, label, hint);
            self.hit(px, y, label, action.clone());
            px += width(label);
        }
        self.p.put(px, y, " ", stroke);
    }
    fn top(&mut self, y: usize) {
        let suffix = if self.tray.pause.is_some() {
            " · paused"
        } else {
            ""
        };
        let title = format!("Queued · {}{suffix}", self.tray.rows.len());
        let mut right = Vec::new();
        if self.send_all
            && let Some(chord) = self.keymap.chord("queue-send-all-now")
        {
            right.push((
                format!("{chord} send all"),
                Control::SendAll {
                    session_id: self.session(),
                },
            ));
        }
        if self.tray.focus.is_none()
            && !self.tray.rows.is_empty()
            && let Some(chord) = self.keymap.chord("queue-edit")
        {
            right.push((format!("{chord} edit"), Control::Edit));
        }
        self.frame(y, ("╭", "╮"), &title, &right);
    }
    fn bottom(&mut self, y: usize) {
        let note = if let Some(focus) = self.tray.focus {
            format!(
                "↑↓ select · Shift+↑↓ move · Space mark · Enter edit · s send now · l send later · Del remove{} · Esc back",
                if focus.undo { " · u undo" } else { "" }
            )
        } else if self.buttons
            && let Some(chord) = self.keymap.row_chord("queue", 1)
        {
            format!("{}<n> send now", chord.trim_end_matches('1'))
        } else {
            String::new()
        };
        let stroke = self.stroke();
        let last = self.inner + 4;
        self.p
            .put(1, y, &format!("╰{}╯", "─".repeat(last - 2)), stroke);
        if !note.is_empty() {
            let label = ellipsize(&note, last.saturating_sub(5)).into_owned();
            self.p.put(2, y, " ", stroke);
            self.p
                .put(3, y, &label, self.p.style("dialog-hint", "terminal-bg"));
            self.p.put(3 + width(&label), y, " ", stroke);
        }
    }
    fn row(&mut self, y: usize, i: usize, row: &Row) {
        let selected = self.tray.focus.is_some_and(|f| f.index == i);
        let checked = self
            .tray
            .focus
            .is_some_and(|f| row.identity().is_some_and(|key| f.marked.contains(key)));
        let bg = if selected { "dialog-fg" } else { "terminal-bg" };
        let pane = self.p.style("code-block-fg", bg);
        self.p.fill(2, y, self.inner + 2, pane);
        self.sides(y);
        let marked = row.deliver == Delivery::NextIteration && row.markable();
        let sendable = self.buttons && row.markable();
        // The row number is its key (C-x q N). A row sent into the running turn shows
        // the accent mark in its place.
        let (prefix, prefix_style) = if marked {
            (
                NEXT.to_owned(),
                self.p
                    .style("header-active-tab-accent", bg)
                    .add_modifier(Modifier::BOLD),
            )
        } else {
            let style = self.p.style("dialog-hint", bg);
            (
                (i + 1).to_string(),
                if sendable {
                    style.add_modifier(Modifier::BOLD)
                } else {
                    style
                },
            )
        };
        self.p.put(3, y, &prefix, prefix_style);
        let session_id = self.session();
        if let Some(id) = row.turn_id.as_ref().filter(|_| sendable) {
            let deliver = if marked {
                Delivery::TurnEnd
            } else {
                Delivery::NextIteration
            };
            self.hit(
                3,
                y,
                &prefix,
                Control::Send {
                    session_id: session_id.clone(),
                    turn_id: id.clone(),
                    deliver,
                },
            );
        }
        let text_x = 3 + self.prefix.max(width(&prefix)) + 2;
        let end = self.inner + 3;
        // Send, edit and remove show only on the focused row of a focused queue.
        let mut controls: Vec<(String, Control)> = Vec::new();
        if selected {
            if let Some(id) = row.turn_id.as_ref().filter(|_| sendable) {
                controls.push((
                    if marked { " Unsend " } else { " Send " }.to_owned(),
                    Control::Send {
                        session_id: session_id.clone(),
                        turn_id: id.clone(),
                        deliver: if marked {
                            Delivery::TurnEnd
                        } else {
                            Delivery::NextIteration
                        },
                    },
                ));
            }
            if let Some(key) = row.identity().filter(|_| !row.unsent) {
                controls.push((
                    " ✎ ".into(),
                    Control::EditRow {
                        session_id: session_id.clone(),
                        key: key.to_owned(),
                    },
                ));
                controls.push((
                    " ✕ ".into(),
                    Control::Remove {
                        session_id: session_id.clone(),
                        key: key.to_owned(),
                    },
                ));
            }
        }
        let controls_w: usize = controls.iter().map(|(c, _)| width(c)).sum();
        if end < text_x + controls_w + 4 {
            controls.clear();
        }
        let controls_w: usize = controls.iter().map(|(c, _)| width(c)).sum();
        let text_w = end
            .saturating_sub(text_x)
            .saturating_sub(controls_w + usize::from(controls_w > 0));
        let text = format!("{}{}", if checked { "✓ " } else { "" }, preview(row));
        let text_style = if selected {
            self.p.style("terminal-bg", bg).add_modifier(Modifier::BOLD)
        } else {
            pane
        };
        if text_w > 0 {
            self.p.put(text_x, y, &ellipsize(&text, text_w), text_style);
            if let Some(index) = row.identity().map(|_| i).filter(|_| !selected) {
                // A click on the words focuses the row and shows its controls.
                self.hit(
                    text_x,
                    y,
                    &" ".repeat(text_w),
                    Control::Focus {
                        session_id: session_id.clone(),
                        index,
                    },
                );
            }
        }
        let mut x = end - controls_w;
        for (label, action) in controls {
            let style = match action {
                Control::Send {
                    deliver: Delivery::TurnEnd,
                    ..
                } => self.p.style("terminal-bg", "header-active-tab-accent"),
                Control::Send { .. } => self
                    .p
                    .style("code-block-fg", "terminal-bg")
                    .bg(self.secondary),
                _ => self.p.style("dialog-hint", bg),
            };
            self.p.put(x, y, &label, style.add_modifier(Modifier::BOLD));
            self.hit(x, y, &label, action);
            x += width(&label);
        }
    }
    /// Mirror the Companion hold banner: the held count, the reason and Continue queue.
    fn pause(&mut self, y: usize, pause: &Pause) {
        let reason = pause
            .reason
            .as_deref()
            .unwrap_or("turn_failed")
            .replace('_', " ");
        let held = pause.held.unwrap_or(self.tray.rows.len() as u64);
        let cap = if self.tray.focus.is_some() {
            " Continue queue (c) "
        } else {
            " Continue queue "
        };
        let room = self.inner.saturating_sub(width(cap) + 1);
        self.sides(y);
        self.p.put(
            3,
            y,
            &ellipsize(&format!("Queue paused · {held} held · {reason}"), room),
            self.p.style("dialog-hint", "terminal-bg"),
        );
        if self.inner > width(cap) {
            let x = self.inner + 4 - width(cap);
            let style = self
                .p
                .style("code-block-fg", "terminal-bg")
                .bg(self.secondary)
                .add_modifier(Modifier::BOLD);
            self.p.put(x, y, cap, style);
            self.hit(
                x,
                y,
                cap,
                Control::Resume {
                    session_id: self.session(),
                },
            );
        }
    }
    fn note(&mut self, y: usize, note: &str) {
        self.sides(y);
        self.p.put(
            3,
            y,
            &ellipsize(note, self.inner),
            self.p.style("dialog-hint", "terminal-bg"),
        );
    }
}

pub fn render(
    area: Rect,
    buffer: &mut Buffer,
    tray: Tray<'_>,
    palette: &dyn Palette,
    keymap: &Keymap,
    secondary: ratatui::style::Color,
) -> Vec<Hit> {
    let height = height(tray).min(area.height.into());
    if height == 0 {
        return Vec::new();
    }
    let inner = usize::from(area.width).saturating_sub(6).max(1);
    let markable = || tray.rows.iter().filter(|r| r.markable());
    let buttons = tray.running && markable().next().is_some();
    let send_all = buttons
        && tray.focus.is_none()
        && markable().count() >= 2
        && markable().any(|r| r.deliver == Delivery::TurnEnd);
    let mut ui = TrayPaint {
        p: Paint::new(area, buffer, palette),
        tray,
        keymap,
        secondary,
        hits: Vec::new(),
        inner,
        buttons,
        send_all,
        prefix: tray
            .rows
            .iter()
            .enumerate()
            .map(|(i, r)| {
                if r.deliver == Delivery::NextIteration && r.markable() {
                    width(NEXT)
                } else {
                    width(&(i + 1).to_string())
                }
            })
            .max()
            .unwrap_or(1),
    };
    let empty: Style = ui.p.style("code-block-fg", "terminal-bg");
    for y in 0..height {
        ui.p.fill(0, y, area.width.into(), empty);
    }
    let mut y = usize::from(!tray.under_team);
    // A short terminal cannot hold every row. Keep the frame, the notes and the focused
    // row, and count the rest, so a queued message never leaves the screen in silence.
    let room = height.saturating_sub(self::height(tray) - tray.rows.len());
    if room == 0 && !tray.rows.is_empty() {
        ui.top(height - 1);
        return ui.hits;
    }
    ui.top(y);
    y += 1;
    let shown = if room < tray.rows.len() {
        room.saturating_sub(1).max(1).min(room)
    } else {
        tray.rows.len()
    };
    if shown > 0 {
        let focus = tray.focus.map_or(0, |f| f.index);
        let start = (focus + 1)
            .saturating_sub(shown)
            .min(tray.rows.len() - shown);
        for (i, row) in tray.rows.iter().enumerate().skip(start).take(shown) {
            ui.row(y, i, row);
            y += 1;
        }
        if shown < room {
            let hidden = tray.rows.len() - shown;
            ui.note(y, &format!("… {hidden} more queued"));
            y += 1;
        }
    }
    if let Some(pause) = tray.pause {
        ui.pause(y, pause);
        y += 1;
    }
    ui.bottom(y);
    ui.hits
}
