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
    tray.rows.len()
        + 3
        + usize::from(!tray.under_team)
        + usize::from(tray.pause.is_some())
        + usize::from(tray.focus.is_some())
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

const BUTTON: usize = " Unsend (C-x q 9) ".len();
const MARKED: &str = "next iter";
const WIDE: usize = 70;
/// Columns for the two row icons, " ✎ " and " ✕ ".
const ICONS: usize = 6;

struct TrayPaint<'a, 'b> {
    p: Paint<'a>,
    tray: Tray<'b>,
    keymap: &'b Keymap,
    secondary: ratatui::style::Color,
    hits: Vec<Hit>,
    inner: usize,
    buttons: bool,
    send_all: bool,
}

impl TrayPaint<'_, '_> {
    fn hit(&mut self, x: usize, y: usize, text: &str, action: Control) {
        if let Some(bounds) = self.p.bounds(x, y, width(text)) {
            self.hits.push(Hit { bounds, action });
        }
    }
    fn border(&mut self, y: usize, cases: Option<(&str, &str)>) {
        let stroke = self.p.style("dialog-border", "terminal-bg");
        if let Some((l, r)) = cases {
            self.p.put(
                1,
                y,
                &format!("{l}{}{r}", "─".repeat(self.inner + 2)),
                stroke,
            );
        } else {
            self.p.put(1, y, "│", stroke);
            self.p.put(self.inner + 4, y, "│", stroke);
        }
    }
    fn band(&mut self, y: usize) {
        let mono = self.p.style("dialog-title-fg", "dialog-title-bg");
        let bold = mono.add_modifier(Modifier::BOLD);
        self.p.fill(2, y, self.inner + 2, mono);
        self.border(y, None);
        let suffix = if self.tray.pause.is_some() {
            " · paused"
        } else {
            ""
        };
        let title = format!("QUEUED · {}{suffix}", self.tray.rows.len());
        self.p.put(3, y, &title, bold);
        let rule = (self.inner + 2).saturating_sub(BUTTON);
        if self.send_all
            && let Some(chord) = self.keymap.chord("queue-send-all-now")
        {
            let end = rule.saturating_sub(1);
            let room = end.saturating_sub(3 + width(&title) + 2);
            for label in ["send all now", "all now", "all", ""] {
                let tail = if label.is_empty() {
                    format!("({chord}) ")
                } else {
                    format!(" ({chord}) ")
                };
                let len = width(label) + width(&tail);
                if len <= room {
                    let x = end - len;
                    self.p.put(x, y, label, bold);
                    self.p.put(x + width(label), y, &tail, mono);
                    self.hit(
                        x,
                        y,
                        &format!("{label}{tail}"),
                        Control::SendAll {
                            session_id: self.tray.session_id.to_owned(),
                        },
                    );
                    break;
                }
            }
            self.p.put(rule, y, "│", mono);
        }
        if self.tray.focus.is_none() {
            let label = "edit";
            let tail = self
                .keymap
                .chord("queue-edit")
                .map_or(String::new(), |chord| format!(" ({chord})"));
            let x = (self.inner + 3).saturating_sub(width(label) + width(&tail));
            self.p.put(x, y, label, bold);
            self.p.put(x + width(label), y, &tail, mono);
            self.hit(x, y, &format!("{label}{tail}"), Control::Edit);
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
        self.border(y, None);
        let state = self.buttons && self.inner > WIDE;
        let full_w = (self.inner + usize::from(self.buttons))
            .saturating_sub(if self.buttons { BUTTON + 3 } else { 0 })
            .saturating_sub(if state { MARKED.len() + 3 } else { 0 })
            .max(1);
        // Edit and Remove for each row, as the pencil and trash buttons in Companion.
        let icons = row
            .identity()
            .filter(|_| !row.unsent && full_w >= ICONS + 8)
            .map(str::to_owned);
        let text_w = full_w - if icons.is_some() { ICONS } else { 0 };
        let text = format!("{}{}", if checked { "✓ " } else { "" }, preview(row));
        let text_style = if selected {
            self.p.style("terminal-bg", bg).add_modifier(Modifier::BOLD)
        } else {
            pane
        };
        self.p.put(3, y, &ellipsize(&text, text_w), text_style);
        if let Some(key) = icons {
            let icon = self.p.style("dialog-hint", bg);
            let session_id = self.tray.session_id.to_owned();
            let x = 3 + text_w;
            self.p.put(x + 1, y, "✎", icon);
            self.hit(
                x,
                y,
                " ✎ ",
                Control::EditRow {
                    session_id: session_id.clone(),
                    key: key.clone(),
                },
            );
            self.p.put(x + 4, y, "✕", icon);
            self.hit(x + 3, y, " ✕ ", Control::Remove { session_id, key });
        }
        if !self.buttons {
            return;
        }
        let edge = self.p.style("dialog-border", bg);
        self.p.put(4 + full_w, y, "│", edge);
        let mut start = 6 + full_w;
        let marked = row.deliver == Delivery::NextIteration && row.markable();
        if state {
            if marked {
                self.p.put(
                    start,
                    y,
                    MARKED,
                    self.p.style("header-active-tab-accent", bg),
                );
            }
            self.p.put(start + MARKED.len() + 1, y, "│", edge);
            start += MARKED.len() + 3;
        }
        if let Some(id) = row.turn_id.as_ref().filter(|_| row.markable()) {
            let label = if marked { "Unsend" } else { "Send" };
            let tail = self
                .keymap
                .row_chord("queue", i + 1)
                .map_or(String::new(), |c| format!(" ({c})"));
            let cap = format!(" {label}{tail} ");
            let x = start + BUTTON.saturating_sub(width(&cap));
            let style = if marked {
                self.p.style("terminal-bg", "header-active-tab-accent")
            } else {
                self.p
                    .style("code-block-fg", "terminal-bg")
                    .bg(self.secondary)
            };
            self.p.put(x, y, &cap, style.add_modifier(Modifier::BOLD));
            self.hit(
                x,
                y,
                &cap,
                Control::Send {
                    session_id: self.tray.session_id.to_owned(),
                    turn_id: id.clone(),
                    deliver: if marked {
                        Delivery::TurnEnd
                    } else {
                        Delivery::NextIteration
                    },
                },
            );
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
        self.border(y, None);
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
                    session_id: self.tray.session_id.to_owned(),
                },
            );
        }
    }
    fn note(&mut self, y: usize, note: &str) {
        self.border(y, None);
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
    let buttons = tray.running && tray.focus.is_none() && markable().next().is_some();
    let send_all =
        buttons && markable().count() >= 2 && markable().any(|r| r.deliver == Delivery::TurnEnd);
    let mut ui = TrayPaint {
        p: Paint::new(area, buffer, palette),
        tray,
        keymap,
        secondary,
        hits: Vec::new(),
        inner,
        buttons,
        send_all,
    };
    let empty: Style = ui.p.style("code-block-fg", "terminal-bg");
    for y in 0..height {
        ui.p.fill(0, y, area.width.into(), empty);
    }
    let mut y = usize::from(!tray.under_team);
    if tray.rows.is_empty() {
        if let Some(pause) = tray.pause {
            ui.border(y, Some(("┌", "┐")));
            ui.pause(y + 1, pause);
            ui.border(y + 2, Some(("└", "┘")));
        }
        return ui.hits;
    }
    // A short terminal cannot hold every row. Keep the frame, the notes and the focused
    // row, and count the rest, so a queued message never leaves the screen in silence.
    let room = height.saturating_sub(self::height(tray) - tray.rows.len());
    if room == 0 && !tray.rows.is_empty() {
        ui.band(height - 1);
        return ui.hits;
    }
    ui.border(y, Some(("┌", "┐")));
    y += 1;
    ui.band(y);
    y += 1;
    let shown = if room < tray.rows.len() {
        room.saturating_sub(1).max(1).min(room)
    } else {
        tray.rows.len()
    };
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
    if let Some(pause) = tray.pause {
        ui.pause(y, pause);
        y += 1;
    }
    if let Some(focus) = tray.focus {
        ui.note(y,&format!("↑↓ select · Shift+↑↓ move · Space mark · Enter edit · s send now · l send later · Del remove{} · Esc back",if focus.undo { " · u undo" } else { "" }));
        y += 1;
    }
    ui.border(y, Some(("└", "┘")));
    ui.hits
}
