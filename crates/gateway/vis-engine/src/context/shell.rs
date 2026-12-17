//! Sparse receipts for the current turn. Fold visibility is the transcript's, not the gist's.
use super::render::SHELL_UPDATE_HEADER;
use crate::fold::{Ledger, Scope};
use std::collections::BTreeMap;
use vis_gateway_core::services::ShellUpdate;

#[cfg(test)]
mod oracle;

#[derive(Clone, Debug, Default, PartialEq, Eq)]
struct Row {
    command: Option<String>,
    idle: u64,
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
struct View {
    tasks: BTreeMap<String, Row>,
    more: u64,
}

fn idle(value: &serde_json::Value) -> u64 {
    let seconds = value
        .get("idle_ms")
        .and_then(|v| v.as_u64())
        .unwrap_or_default()
        / 1000;
    [1800, 600, 300, 120, 60, 30]
        .into_iter()
        .find(|&n| seconds >= n)
        .unwrap_or_default()
}

fn command(row: &serde_json::Value) -> Option<&str> {
    row.get("command").and_then(|v| v.as_str())
}

fn overflow(update: &ShellUpdate) -> u64 {
    update
        .shells
        .get("_more")
        .and_then(|v| v.get("count"))
        .and_then(|v| v.as_u64())
        .unwrap_or_default()
}

impl View {
    // Compare borrowed input before allocating any projected rows on an idle tick.
    fn matches(&self, update: &ShellUpdate) -> bool {
        self.more == overflow(update)
            && self
                .tasks
                .len()
                .saturating_add(usize::from(update.shells.contains_key("_more")))
                == update.shells.len()
            && self.tasks.iter().all(|(id, row)| {
                update
                    .shells
                    .get(id)
                    .is_some_and(|v| row.idle == idle(v) && row.command.as_deref() == command(v))
            })
    }

    fn project(update: &ShellUpdate) -> Self {
        let tasks = update
            .shells
            .iter()
            .filter(|(id, _)| id.as_str() != "_more")
            .map(|(id, v)| {
                (
                    id.clone(),
                    Row {
                        command: command(v).map(str::to_owned),
                        idle: idle(v),
                    },
                )
            })
            .collect();
        Self {
            tasks,
            more: overflow(update),
        }
    }

    fn patch(&self, current: &Self) -> Frame {
        let mut changes = Vec::new();
        for (id, row) in &current.tasks {
            let change = match self.tasks.get(id) {
                Some(old) if old == row => continue,
                Some(old) if old.command == row.command => Change::Idle(row.idle),
                Some(old) if old.idle == row.idle && row.command.is_some() => {
                    Change::Command(row.command.clone().unwrap_or_default())
                }
                _ => Change::Set(row.clone()),
            };
            changes.push((id.clone(), change));
        }
        for id in self.tasks.keys() {
            if !current.tasks.contains_key(id) {
                changes.push((id.clone(), Change::Remove));
            }
        }
        Frame::Patch(changes)
    }
}

// A surviving idle-only step does not imply that the command survived too.
#[derive(Debug)]
enum Change {
    Set(Row),
    Command(String),
    Idle(u64),
    Remove,
}

#[derive(Debug)]
enum Frame {
    Replace(View),
    Patch(Vec<(String, Change)>),
}

/// A command that reads as a status word would pass for one.
fn reads_as_status(text: &str) -> bool {
    matches!(
        text,
        "active" | "removed" | "finished" | "running" | "none running"
    ) || text
        .strip_prefix("idle ")
        .and_then(|rest| rest.strip_suffix('s'))
        .is_some_and(|seconds| !seconds.is_empty() && seconds.bytes().all(|b| b.is_ascii_digit()))
}

/// One cell of a shell line. A reader splits on "; " and " · ", and an id on
/// ": " too, so a cell that carries one of its splits is quoted instead. A
/// status word is quoted as well, and so is any literal backslash.
fn cell(text: &str, id: bool) -> String {
    let quote = text.is_empty()
        || text.chars().next().is_some_and(char::is_whitespace)
        || text.chars().next_back().is_some_and(char::is_whitespace)
        || (id && text.contains(": "))
        || ["; ", " · "]
            .iter()
            .any(|delimiter| text.contains(delimiter))
        || text.contains(['"', '\\'])
        || reads_as_status(text);
    let mut out = String::with_capacity(text.len() + 2);
    if quote {
        out.push('"');
    }
    for c in text.chars() {
        if c == '\\' || c == '"' {
            out.push('\\');
            out.push(c);
        } else if c.is_control() || matches!(c, '\u{2028}' | '\u{2029}') {
            out.extend(c.escape_default());
        } else {
            out.push(c);
        }
    }
    if quote {
        out.push('"');
    }
    out
}

fn describe(id: &str, row: &Row) -> String {
    let mut parts = Vec::new();
    if let Some(cmd) = &row.command {
        parts.push(cell(cmd, false));
    }
    if row.idle != 0 {
        parts.push(format!("idle {}s", row.idle));
    }
    if parts.is_empty() {
        parts.push("running".to_owned());
    }
    format!("{}: {}", cell(id, true), parts.join(" · "))
}

impl Change {
    fn line(&self, id: &str, update: &ShellUpdate) -> Option<String> {
        Some(match self {
            Self::Remove if update.finished.contains_key(id) => return None,
            Self::Remove => format!("{}: removed", cell(id, true)),
            Self::Idle(0) => format!("{}: active", cell(id, true)),
            Self::Idle(n) => format!("{}: idle {n}s", cell(id, true)),
            Self::Command(cmd) => format!("{}: {}", cell(id, true), cell(cmd, false)),
            Self::Set(row) if row.idle == 0 => format!("{} · active", describe(id, row)),
            Self::Set(row) => describe(id, row),
        })
    }
}

impl Frame {
    fn apply(&self, view: &mut View) {
        let changes = match self {
            Self::Replace(next) => {
                view.clone_from(next);
                return;
            }
            Self::Patch(changes) => changes,
        };
        for (id, change) in changes {
            match change {
                Change::Set(row) => {
                    view.tasks.insert(id.clone(), row.clone());
                }
                Change::Command(cmd) => {
                    view.tasks.entry(id.clone()).or_default().command = Some(cmd.clone())
                }
                Change::Idle(n) => view.tasks.entry(id.clone()).or_default().idle = *n,
                Change::Remove => {
                    view.tasks.remove(id);
                }
            }
        }
    }

    fn render(&self, update: &ShellUpdate) -> String {
        let mut lines = Vec::new();
        match self {
            Self::Replace(view) => {
                let mut tasks: Vec<_> = view
                    .tasks
                    .iter()
                    .map(|(id, row)| describe(id, row))
                    .collect();
                if view.more > 0 {
                    tasks.push(format!("{} more running", view.more));
                }
                lines.push(if tasks.is_empty() {
                    "none running".into()
                } else {
                    format!("running: {}", tasks.join("; "))
                });
            }
            Self::Patch(changes) => {
                lines.extend(
                    changes
                        .iter()
                        .filter_map(|(id, change)| change.line(id, update)),
                );
            }
        }
        for (id, row) in &update.finished {
            let mut line = format!("{}: finished", cell(id, true));
            if let Some(exit) = row.get("exit").and_then(|v| v.as_i64()) {
                line.push_str(&format!(" · exit {exit}"));
            }
            lines.push(line);
        }
        format!("{SHELL_UPDATE_HEADER}{}", lines.join("; "))
    }
}

#[derive(Debug)]
struct Draft {
    iteration: u64,
    text: String,
    frame: Frame,
    update: ShellUpdate,
}

/// The warm path reads only the current projection and the ledger revision.
/// A replacement is a checkpoint. Only a fold can invalidate its prefix.
#[derive(Debug)]
pub struct ShellSync {
    revision: u64,
    visible: View,
    frames: Vec<(u64, Frame)>,
    draft: Option<Draft>,
    unknown_base: bool,
    known: bool,
}

impl ShellSync {
    pub fn new(restarted: bool) -> Self {
        Self {
            unknown_base: restarted,
            known: !restarted,
            revision: 0,
            visible: View::default(),
            frames: Vec::new(),
            draft: None,
        }
    }

    pub fn needs_sample(&self, ledger: Option<&Ledger>) -> bool {
        !self.known || ledger.is_some_and(|l| self.revision != l.revision())
    }

    fn restore(&mut self, turn: u64, ledger: &Ledger) {
        if self.revision == ledger.revision() {
            return;
        }
        let snapshot = ledger.snapshot();
        self.revision = snapshot.revision();
        let visible = snapshot.visibility();
        let mut surviving = Vec::new();
        self.known = !self.unknown_base;
        for (iteration, frame) in self.frames.iter().rev() {
            let scope = Scope {
                turn,
                iteration: *iteration,
            };
            if visible.hidden(turn, Some(scope)) {
                continue;
            }
            surviving.push(frame);
            if matches!(frame, Frame::Replace(_)) {
                self.known = true;
                break;
            }
        }
        self.visible = View::default();
        for frame in surviving.into_iter().rev() {
            frame.apply(&mut self.visible);
        }
    }

    /// Stage only. Replacing an unconfirmed draft must not advance the baseline.
    pub fn prepare(
        &mut self,
        turn: u64,
        iteration: u64,
        ledger: Option<&Ledger>,
        update: ShellUpdate,
    ) -> Option<String> {
        self.draft = None;
        if self.frames.is_empty() && update.had_running {
            self.unknown_base = true;
            self.known = false;
        }
        if let Some(ledger) = ledger {
            self.restore(turn, ledger);
        }
        if self.known && update.finished.is_empty() && self.visible.matches(&update) {
            return None;
        }
        let current = View::project(&update);
        // A task leaving the bounded display window is not a deletion.
        let window = self.visible.more != current.more
            || (current.more != 0 && self.visible.tasks.keys().ne(current.tasks.keys()));
        let patch = (self.known && !window).then(|| self.visible.patch(&current));
        let replace = Frame::Replace(current);
        let (frame, text) = if let Some(frame) = patch {
            let text = frame.render(&update);
            let full = replace.render(&update);
            if full.len() < text.len() {
                (replace, full)
            } else {
                (frame, text)
            }
        } else {
            let text = replace.render(&update);
            (replace, text)
        };
        self.draft = Some(Draft {
            iteration,
            text: text.clone(),
            frame,
            update,
        });
        Some(text)
    }

    /// Finish events are acknowledged here, never by replaying a stored frame.
    pub fn confirm(
        &mut self,
        iteration: u64,
        included: impl FnOnce(&str) -> bool,
    ) -> Option<ShellUpdate> {
        let draft = self.draft.as_ref()?;
        if draft.iteration != iteration || !included(&draft.text) {
            return None;
        }
        let draft = self.draft.take()?;
        draft.frame.apply(&mut self.visible);
        self.known = true;
        self.frames.push((iteration, draft.frame));
        Some(draft.update)
    }
}
