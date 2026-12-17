//! Background task band, stable popover selection, and stop actions.

use super::{
    Chords, Effect,
    paint::{BOLD, LINK, Paint, ink},
};
use ratatui::{buffer::Buffer, layout::Rect, style::Modifier};
use serde::{Deserialize, Serialize};
use std::collections::{BTreeSet, HashSet};
use vis_tui_theme::{Palette, mix_color};
use vis_tui_width::{ellipsize, pad_left, width};

#[derive(Clone, Debug, Default, PartialEq, Eq, Deserialize, Serialize)]
pub struct Task {
    pub id: String,
    #[serde(default)]
    pub name: String,
    #[serde(default)]
    pub kind: String,
    pub label: Option<String>,
    pub started_at: Option<i64>,
    #[serde(default)]
    pub view_ids: Vec<String>,
    pub cancel_reason: Option<String>,
    #[serde(flatten)]
    pub details: serde_json::Map<String, serde_json::Value>,
}

impl Task {
    pub fn label(&self) -> &str {
        if let Some(label) = &self.label
            && !label.is_empty()
        {
            return label;
        }
        // A task name leads with its short ref, such as `a2 council.run()`.
        if let Some(rest) = self.name.strip_prefix(['a', 'w', 'p']) {
            let digits = rest.bytes().take_while(u8::is_ascii_digit).count();
            if digits > 0 && rest[digits..].starts_with(char::is_whitespace) {
                return rest[digits..].trim_start();
            }
        }
        &self.name
    }

    pub fn elapsed(&self, now: i64) -> String {
        self.started_at.map_or_else(String::new, |start| {
            let sec = now.saturating_sub(start).max(0) / 1000;
            if sec < 60 {
                format!("{sec}s")
            } else {
                format!("{}m {:02}s", sec / 60, sec % 60)
            }
        })
    }
}

#[derive(Clone, Debug, Default, PartialEq, Eq, Deserialize, Serialize)]
pub struct Background {
    pub sid: String,
    #[serde(default)]
    pub rows: Vec<Task>,
    #[serde(default)]
    pub agent_count: usize,
    #[serde(default)]
    pub pending: BTreeSet<String>,
    #[serde(default)]
    pub live_view_ids: BTreeSet<String>,
}

impl Background {
    /// `shown` comes from the state's task selector. This only decodes rows for paint.
    pub fn from_wire<'a>(
        sid: &str,
        shown: impl Iterator<Item = &'a serde_json::Value>,
        agent_count: usize,
        pending: &BTreeSet<String>,
        live: impl Iterator<Item = &'a String>,
    ) -> Self {
        Self {
            sid: sid.into(),
            rows: shown
                .filter_map(|row| Task::deserialize(row).ok())
                .collect(),
            agent_count,
            pending: pending.clone(),
            live_view_ids: live.cloned().collect(),
        }
    }

    fn cancelling(&self, row: &Task) -> bool {
        self.pending.contains(&row.id) || row.cancel_reason.is_some()
    }
    fn idle(&self) -> bool {
        self.rows.is_empty() && self.agent_count == 0
    }
    pub fn stop_scope(&self) -> String {
        let plural = |n, noun| format!("{n} {noun}{}", if n == 1 { "" } else { "s" });
        let tasks = plural(self.rows.len(), "task");
        let agents = if self.agent_count == 0 {
            String::new()
        } else {
            format!(" and {}", plural(self.agent_count, "agent"))
        };
        format!("Stop {tasks}{agents}?")
    }
}

/// Keep the shown order of running tasks, put new tasks first and drop ended tasks.
pub fn hold(held: &[Task], running: &[Task]) -> Vec<Task> {
    let known: HashSet<_> = held.iter().map(|h| &h.id).collect();
    let mut out: Vec<_> = running
        .iter()
        .filter(|row| !known.contains(&row.id))
        .cloned()
        .collect();
    out.sort_by_key(|row| std::cmp::Reverse(row.started_at.unwrap_or(i64::MAX)));
    out.extend(
        held.iter()
            .filter_map(|h| running.iter().find(|row| row.id == h.id).cloned()),
    );
    out
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum Input {
    Up,
    Down,
    Stop,
    Open,
    Escape,
    Toggle,
    StopAll,
    Press { x: i32, y: i32 },
}

#[derive(Clone, Debug, Default)]
pub struct Popover {
    pub held: Vec<Task>,
    pub selected: Option<String>,
    pub confirm: bool,
    pub open: bool,
    stop_all: bool,
    owner: String,
    pin: Option<(u16, u16, u16)>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Geometry {
    pub top: i32,
    pub left: i32,
    pub right: i32,
    pub height: i32,
    pub first: usize,
    pub count: usize,
    pub index: usize,
    pub stop_all: bool,
}

impl Geometry {
    fn row(self, i: usize) -> i32 {
        self.top + 3 + (i - self.first) as i32
    }
    fn rules(self) -> [i32; 3] {
        [self.left + 7, self.right - 22, self.right - 12]
    }
    fn stop_x(self) -> i32 {
        self.right - 10
    }
    fn inner(self) -> i32 {
        self.right - self.left - 1
    }
    fn stop_span(self, label: &str) -> (i32, String) {
        let suffix = format!(" ({label})");
        (
            self.left + 1 + (self.inner() - 8 - width(&suffix) as i32) / 2,
            suffix,
        )
    }
}

impl Popover {
    pub fn show(&mut self, confirm: bool) {
        *self = Self {
            open: true,
            confirm,
            ..Self::default()
        };
    }

    pub fn reconcile(&mut self, dock: &Background, cols: u16) {
        if !self.open || cols < 40 {
            return;
        }
        self.owner.clone_from(&dock.sid);
        self.held = hold(&self.held, &dock.rows);
        self.stop_all |= self.confirm || dock.rows.len() > 1;
        if !self
            .held
            .iter()
            .any(|h| self.selected.as_ref() == Some(&h.id))
        {
            self.selected = self.held.first().map(|h| h.id.clone());
        }
    }

    /// Keep the footer anchor until the terminal size changes.
    pub fn pin_frame(&mut self, area: Rect, footer: u16) {
        if self.open
            && self
                .pin
                .is_none_or(|(w, h, _)| (w, h) != (area.width, area.height))
        {
            self.pin = Some((area.width, area.height, footer));
        }
    }

    pub fn measure_frame(&self, area: Rect, footer: u16) -> Option<Geometry> {
        let footer = self
            .pin
            .filter(|&(w, h, _)| (w, h) == (area.width, area.height))
            .map_or(footer, |(_, _, saved)| saved);
        self.measure(area.width, footer)
    }

    pub fn measure(&self, cols: u16, footer: u16) -> Option<Geometry> {
        if !self.open || cols < 40 || self.held.is_empty() {
            return None;
        }
        let cols = i32::from(cols);
        let total = self.held.len();
        let chrome = if self.stop_all { 8 } else { 6 };
        let bottom = i32::from(footer) - 1;
        let count = total.min((bottom - chrome).max(1) as usize);
        let index = self
            .held
            .iter()
            .position(|h| self.selected.as_ref() == Some(&h.id))
            .unwrap_or(0);
        let first = index.saturating_sub(count - 1).min(total - count);
        let right = cols - 2;
        let w = 72.min(cols - 2);
        let height = chrome + count as i32;
        Some(Geometry {
            top: bottom - height + 1,
            left: right - w + 1,
            right,
            height,
            first,
            count,
            index,
            stop_all: self.stop_all,
        })
    }

    fn close(&mut self) {
        *self = Self::default();
    }

    pub fn input(
        &mut self,
        key: Input,
        dock: &Background,
        geom: Option<Geometry>,
        chords: &Chords,
    ) -> Vec<Effect> {
        let Some(g) = geom else {
            self.close();
            return Vec::new();
        };
        match key {
            Input::Toggle => self.close(),
            Input::StopAll => {
                self.confirm |= !dock.idle();
                self.stop_all |= self.confirm;
            }
            Input::Press { x, y } => {
                if x < g.left || x > g.right || y < g.top || y >= g.top + g.height {
                    self.close();
                } else if !self.confirm {
                    let (stop, _) = g.stop_span(&chords.background_stop_all);
                    if g.stop_all
                        && y == g.top + 4 + g.count as i32
                        && (stop..=stop + 8).contains(&x)
                    {
                        self.confirm = !dock.idle();
                    } else if let Some(i) = (g.first..g.first + g.count).find(|&i| g.row(i) == y) {
                        self.selected = Some(self.held[i].id.clone());
                        return if (g.stop_x()..=g.stop_x() + 4).contains(&x) {
                            self.stop(i, dock)
                        } else {
                            self.open(i, dock)
                        };
                    }
                }
            }
            Input::Escape if self.confirm => self.confirm = false,
            Input::Open if self.confirm => {
                self.confirm = false;
                return vec![Effect::StopAll {
                    sid: self.owner.clone(),
                }];
            }
            _ if self.confirm => (),
            Input::Escape => self.close(),
            Input::Up | Input::Down => {
                let size = self.held.len();
                let i = (g.index + if key == Input::Up { size - 1 } else { 1 }) % size;
                self.selected = Some(self.held[i].id.clone());
            }
            Input::Stop => return self.stop(g.index, dock),
            Input::Open => return self.open(g.index, dock),
        }
        Vec::new()
    }

    fn open(&mut self, i: usize, dock: &Background) -> Vec<Effect> {
        let row = &self.held[i];
        let view = row
            .view_ids
            .iter()
            .find(|id| dock.live_view_ids.contains(*id));
        let effect = view.map_or_else(
            || Effect::OpenTaskLog {
                sid: self.owner.clone(),
                row: Box::new(row.clone()),
            },
            |id| Effect::OpenView { id: id.clone() },
        );
        self.close();
        vec![effect]
    }

    fn stop(&self, i: usize, dock: &Background) -> Vec<Effect> {
        let row = &self.held[i];
        if dock.cancelling(row) {
            return Vec::new();
        }
        vec![Effect::CancelTask {
            sid: self.owner.clone(),
            id: row.id.clone(),
        }]
    }
}

pub struct PaintInput<'a> {
    pub dock: &'a Background,
    pub footer: u16,
    pub now: i64,
    pub chords: &'a Chords,
}

pub fn render(
    area: Rect,
    buffer: &mut Buffer,
    state: &Popover,
    input: PaintInput<'_>,
    palette: &dyn Palette,
) {
    let PaintInput {
        dock,
        footer,
        now,
        chords,
    } = input;
    let Some(g) = state.measure_frame(area, footer) else {
        return;
    };
    let mut p = Paint {
        area,
        buffer,
        palette,
    };
    let bottom = g.top + g.height - 1;
    let inner = g.inner();
    let bg = p.color("dialog-bg");
    let fg = p.color("dialog-fg");
    let hint = p.color("dialog-hint");
    let hint_style = ink(hint, bg);
    let accent = p.color("header-active-tab-accent");
    let error = p.color("code-error-fg");
    let border = p.color("dialog-border");
    let edge = ink(border, bg);
    let header = ink(fg, accent);
    p.fill(g.left, g.top, inner + 2, g.height, ink(fg, bg));
    let rule = "─".repeat(inner as usize);
    p.text(g.left, g.top, &format!("┌{rule}┐"), edge);
    p.text(g.left, bottom, &format!("└{rule}┘"), edge);
    for y in g.top + 1..bottom {
        p.text(g.left, y, "│", edge);
        p.text(g.right, y, "│", edge);
    }
    p.fill(g.left + 1, g.top + 1, inner, 1, header);
    p.text(
        g.left + 2,
        g.top + 1,
        &format!("Background · {}", dock.rows.len()),
        header.add_modifier(BOLD),
    );
    p.text(
        g.right - 1 - width(&chords.background_tasks) as i32,
        g.top + 1,
        &chords.background_tasks,
        header.add_modifier(BOLD),
    );
    let separator = format!("├{rule}┤");
    p.text(g.left, g.top + 2, &separator, edge);
    for i in g.first..g.first + g.count {
        let h = &state.held[i];
        let y = g.row(i);
        let selected = !state.confirm && i == g.index;
        let bg = if selected {
            mix_color(bg, accent, 0.12)
        } else {
            bg
        };
        let row = ink(fg, bg);
        p.fill(g.left + 1, y, inner, 1, row);
        p.text(g.left + 2, y, &h.kind.to_uppercase(), ink(hint, bg));
        for x in g.rules() {
            p.text(x, y, "│", ink(border, bg));
        }
        let text = ellipsize(h.label(), (g.right - g.left - 33).max(1) as usize);
        p.text(
            g.left + 9,
            y,
            &text,
            if selected {
                row.add_modifier(BOLD)
            } else {
                row
            },
        );
        p.text(
            g.right - 20,
            y,
            &pad_left(&h.elapsed(now), 7),
            ink(hint, bg),
        );
        let stop = if dock.cancelling(h) {
            "stopping…"
        } else {
            "stop"
        };
        let stop_ink = if stop != "stop" {
            ink(hint, bg)
        } else {
            ink(if selected { error } else { fg }, bg).add_modifier(BOLD | LINK)
        };
        p.text(g.stop_x(), y, stop, stop_ink);
    }
    let after_rows = g.top + 3 + g.count as i32;
    p.text(g.left, after_rows, &separator, edge);
    if g.stop_all {
        if state.confirm {
            let question = dock.stop_scope();
            p.text(
                g.left + 1 + (inner - width(&question) as i32) / 2,
                after_rows + 1,
                &question,
                ink(error, bg).add_modifier(BOLD),
            );
        } else {
            let (x, suffix) = g.stop_span(&chords.background_stop_all);
            let style = if dock.idle() {
                hint_style
            } else {
                ink(error, bg).add_modifier(BOLD | LINK)
            };
            p.text(x, after_rows + 1, "stop all", style);
            p.text(x + 8, after_rows + 1, &suffix, hint_style);
        }
        p.text(g.left, after_rows + 2, &separator, edge);
    }
    let held = &state.held[g.index];
    let opens_view = held
        .view_ids
        .iter()
        .any(|id| dock.live_view_ids.contains(id));
    let hints: &[(&str, &str)] = if state.confirm {
        &[("Enter", "yes"), ("Esc", "no")]
    } else {
        &[
            ("↑↓", "select"),
            ("x", "stop"),
            ("Enter", if opens_view { "open" } else { "output" }),
            ("Esc", "hide"),
        ]
    };
    let y = after_rows + if g.stop_all { 3 } else { 1 };
    p.fill(g.left + 1, y, inner, 1, hint_style);
    let mut total = 0;
    let count = hints
        .iter()
        .enumerate()
        .take_while(|(i, (key, action))| {
            let len = width(key) as i32 + 1 + width(action) as i32 + if *i == 0 { 0 } else { 5 };
            if total + len > inner - 2 {
                false
            } else {
                total += len;
                true
            }
        })
        .count();
    let mut x = g.left + 2 + (inner - 2 - total).max(0) / 2;
    for (i, (key, action)) in hints.iter().take(count).enumerate() {
        if i != 0 {
            p.text(x, y, "  ·  ", hint_style);
            x += 5;
        }
        p.text(
            x,
            y,
            key,
            ink(p.color("dialog-hint-key"), bg).add_modifier(BOLD),
        );
        x += width(key) as i32;
        p.text(
            x,
            y,
            &format!(" {action}"),
            hint_style.add_modifier(Modifier::ITALIC),
        );
        x += 1 + width(action) as i32;
    }
}

#[cfg(test)]
mod owner_ended_tests {
    #[test]
    fn reads_shell_task_after_its_owner_ended() {
        let task: super::Task = serde_json::from_str(include_str!(
            "../../../../../../contract/fixtures/task-owner-ended.json"
        ))
        .unwrap();
        assert_eq!(task.cancel_reason.as_deref(), Some("owner_ended"));
        assert_eq!(task.details["state"], "cancelled");
        assert_eq!(task.details["ended_at"], 200);
        assert_eq!(task.label(), "shell");
    }

    #[test]
    fn label_drops_the_short_ref_of_each_task_kind() {
        for (name, label) in [
            ("a2 council.run()", "council.run()"),
            ("w1 council.changed()", "council.changed()"),
            ("p19 shell", "shell"),
            ("t5 shell", "t5 shell"),
        ] {
            let task = super::Task {
                name: name.into(),
                ..super::Task::default()
            };
            assert_eq!(task.label(), label);
        }
    }
}
