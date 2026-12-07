//! Filter, expand and scroll the app's debug log.

use crossterm::event::KeyCode;
use serde_json::Value;
use std::{collections::BTreeSet, sync::LazyLock};

use super::model::text;

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, PartialOrd, Ord)]
pub enum Level {
    #[default]
    Debug,
    Info,
    Warn,
    Error,
}
impl Level {
    pub fn from_wire(s: &str) -> Self {
        match s {
            "info" => Self::Info,
            "warn" => Self::Warn,
            "error" => Self::Error,
            _ => Self::Debug,
        }
    }
    pub fn name(self) -> &'static str {
        match self {
            Self::Debug => "debug",
            Self::Info => "info",
            Self::Warn => "warn",
            Self::Error => "error",
        }
    }
    pub(super) fn role(self) -> &'static str {
        match self {
            Self::Error => "status-bad",
            Self::Warn => "warning-fg",
            Self::Debug => "dialog-hint",
            Self::Info => "dialog-fg",
        }
    }
    fn next(self) -> Self {
        match self {
            Self::Debug => Self::Info,
            Self::Info => Self::Warn,
            Self::Warn => Self::Error,
            Self::Error => Self::Debug,
        }
    }
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct LogState {
    pub selected: usize,
    pub scroll: usize,
    pub minimum: Level,
    pub expanded: BTreeSet<u64>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Entry {
    pub seq: u64,
    pub level: Level,
    pub detail: bool,
    pub text: String,
}

pub fn error_count(log: &[Value]) -> usize {
    log.iter()
        .filter(|entry| text(entry, "level") == "error")
        .count()
}
pub fn chip_label(log: &[Value]) -> Option<String> {
    let n = error_count(log);
    if n > 0 {
        Some(format!(
            " Log ({n} error{}) ",
            if n == 1 { "" } else { "s" }
        ))
    } else {
        (!log.is_empty()).then(|| format!(" Log ({}) ", log.len()))
    }
}

pub fn entry_columns(cols: usize) -> (bool, usize) {
    if cols >= 41 {
        (true, 5)
    } else if cols >= 35 {
        (false, 5)
    } else {
        (false, 1)
    }
}

pub fn entry_text(entry: &Value, cols: usize, utc_offset_seconds: Option<i32>) -> String {
    static NEWLINE: LazyLock<regex::Regex> =
        LazyLock::new(|| regex::Regex::new(r"\s*\n\s*").unwrap());
    let at = entry["at"].as_i64().unwrap_or_default();
    let offset = utc_offset_seconds.unwrap_or_else(|| {
        time::OffsetDateTime::from_unix_timestamp(at.div_euclid(1000))
            .ok()
            .and_then(|instant| time::UtcOffset::local_offset_at(instant).ok())
            .map_or(0, time::UtcOffset::whole_seconds)
    });
    let seconds = (at.div_euclid(1000) + i64::from(offset)).rem_euclid(86_400);
    let ms = at.rem_euclid(1000);
    let (source, level_w) = entry_columns(cols);
    let level = entry["level"].as_str().unwrap_or("info").to_uppercase();
    let short = if level_w == 1 {
        level.chars().take(1).collect::<String>()
    } else {
        level
    };
    let mut line = format!(
        "{:02}:{:02}:{:02}.{ms:03}  {short:<level_w$}  ",
        seconds / 3600,
        seconds / 60 % 60,
        seconds % 60
    );
    if source {
        line.push_str(&format!(
            "{:<4}  ",
            entry["source"].as_str().unwrap_or("app")
        ));
    }
    line.push_str(&NEWLINE.replace_all(text(entry, "message"), " "));
    if entry["detail"].is_string() {
        line.push_str("  ▸");
    }
    line
}

pub fn rows(
    log: &[Value],
    state: &LogState,
    cols: usize,
    utc_offset_seconds: Option<i32>,
) -> Vec<Entry> {
    let mut out = Vec::new();
    for entry in log {
        let level = Level::from_wire(text(entry, "level"));
        if level < state.minimum {
            continue;
        }
        let seq = entry["seq"].as_u64().unwrap_or_default();
        out.push(Entry {
            seq,
            level,
            detail: false,
            text: entry_text(entry, cols, utc_offset_seconds),
        });
        if state.expanded.contains(&seq) {
            out.extend(text(entry, "detail").lines().map(|line| Entry {
                seq,
                level,
                detail: true,
                text: format!("    {line}"),
            }));
        }
    }
    out
}

impl LogState {
    pub fn key(&mut self, key: KeyCode, rows: &[Entry]) -> bool {
        let stops: Vec<_> = rows
            .iter()
            .enumerate()
            .filter_map(|(i, e)| (!e.detail).then_some(i))
            .collect();
        let at = stops
            .iter()
            .position(|i| *i == self.selected)
            .unwrap_or_default();
        let last = stops.len().saturating_sub(1);
        let next = match key {
            KeyCode::Esc => return false,
            KeyCode::Up => at.saturating_sub(1),
            KeyCode::Down => (at + 1).min(last),
            KeyCode::Home => 0,
            KeyCode::End => last,
            KeyCode::Enter => {
                if let Some(entry) = rows.get(self.selected)
                    && !self.expanded.remove(&entry.seq)
                {
                    self.expanded.insert(entry.seq);
                }
                return true;
            }
            KeyCode::Char('f') => {
                self.minimum = self.minimum.next();
                self.scroll = 0;
                0
            }
            _ => return true,
        };
        self.selected = if key == KeyCode::Char('f') {
            0
        } else {
            stops.get(next).copied().unwrap_or_default()
        };
        true
    }
    pub fn reconcile(&mut self, rows: &[Entry], visible: usize) {
        if rows.get(self.selected).is_none_or(|e| e.detail) {
            self.selected = rows.iter().rposition(|e| !e.detail).unwrap_or_default();
        }
        self.scroll = self
            .scroll
            .min(self.selected)
            .max((self.selected + 1).saturating_sub(visible))
            .min(rows.len().saturating_sub(visible));
    }
}
