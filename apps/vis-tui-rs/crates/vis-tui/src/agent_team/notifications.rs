//! Visible notification pages and their clocks.

use serde::{Deserialize, Serialize};

const MAX_ENTRIES: usize = 20;

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum Level {
    #[default]
    Info,
    Success,
    Warn,
    Error,
}

impl Level {
    pub const fn ttl(self) -> i64 {
        match self {
            Self::Info | Self::Success => 4000,
            Self::Warn | Self::Error => 8000,
        }
    }
}

#[derive(Clone, Debug, Deserialize, Serialize, PartialEq, Eq)]
pub struct NamedLink {
    pub text: String,
    pub path: String,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize, PartialEq, Eq)]
#[serde(rename_all = "snake_case")]
pub struct Notice {
    pub id: String,
    pub text: String,
    #[serde(default)]
    pub level: Level,
    pub title: Option<String>,
    pub source: Option<String>,
    pub session_id: Option<String>,
    pub ttl_ms: Option<i64>,
    #[serde(default)]
    pub links: Vec<NamedLink>,
}

impl Notice {
    /// Decode a notification row after the ingress adapter removes the event envelope.
    pub fn from_wire(value: serde_json::Value) -> Result<Self, serde_json::Error> {
        let has_ttl = value.get("ttl_ms").is_some();
        let mut notice: Self = serde_json::from_value(value)?;
        if !has_ttl {
            notice.ttl_ms = Some(notice.level.ttl());
        }
        notice.title = notice.title.filter(|s| !s.is_empty());
        notice.source = notice.source.filter(|s| !s.is_empty());
        notice.session_id = notice.session_id.filter(|s| !s.is_empty());
        Ok(notice)
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Lane {
    Global,
    Session,
}

impl Lane {
    const ALL: [Self; 2] = [Self::Global, Self::Session];
    const fn index(self) -> usize {
        match self {
            Self::Global => 0,
            Self::Session => 1,
        }
    }
}

#[derive(Clone, Debug)]
struct Entry {
    notice: Notice,
    left_ms: Option<i64>,
    since: Option<i64>,
}

impl Entry {
    fn remaining(&self, now: i64) -> Option<i64> {
        self.left_ms.map(|left| {
            left.saturating_sub(self.since.map_or(0, |since| now.saturating_sub(since)))
                .max(0)
        })
    }

    fn lane(&self) -> Lane {
        if self.notice.session_id.is_some() {
            Lane::Session
        } else {
            Lane::Global
        }
    }
    fn shown_to(&self, sid: Option<&str>) -> bool {
        self.notice
            .session_id
            .as_deref()
            .is_none_or(|owner| Some(owner) == sid)
    }
}

#[derive(Clone, Copy, Debug)]
pub struct Page<'a> {
    pub notice: &'a Notice,
    pub index: usize,
    pub total: usize,
    pub remaining_ms: Option<i64>,
}

#[derive(Clone, Debug, Default)]
pub struct Notifications {
    entries: Vec<Entry>,
    pages: [Option<String>; 2],
    session: Option<String>,
}

impl Notifications {
    pub fn has_expired(&self, now: i64) -> bool {
        self.entries
            .iter()
            .any(|entry| entry.remaining(now) == Some(0))
    }

    pub fn is_timed(&self) -> bool {
        self.entries.iter().any(|entry| entry.since.is_some())
    }

    pub fn tick(&mut self, now: i64) {
        self.entries.retain(|entry| entry.remaining(now) != Some(0));
    }

    pub fn push(&mut self, notice: Notice, now: i64) {
        self.tick(now);
        self.entries.retain(|entry| entry.notice.id != notice.id);
        let entry = Entry {
            left_ms: notice.ttl_ms,
            notice,
            since: None,
        };
        if entry.shown_to(self.session.as_deref()) {
            self.pages[entry.lane().index()] = Some(entry.notice.id.clone());
        }
        self.entries.push(entry);
        if self.entries.len() > MAX_ENTRIES {
            self.entries.remove(0);
        }
    }

    fn visible(&self, lane: Lane) -> Vec<&Entry> {
        self.entries
            .iter()
            .rev()
            .filter(|entry| entry.lane() == lane && entry.shown_to(self.session.as_deref()))
            .collect()
    }

    pub fn pager(&self, lane: Lane, now: i64) -> Option<Page<'_>> {
        let shown = self.visible(lane);
        let index = shown
            .iter()
            .position(|e| Some(&e.notice.id) == self.pages[lane.index()].as_ref())
            .unwrap_or(0);
        let entry = shown.get(index)?;
        Some(Page {
            notice: &entry.notice,
            index,
            total: shown.len(),
            remaining_ms: entry.remaining(now),
        })
    }

    pub fn show(&mut self, sid: Option<String>, now: i64) {
        self.tick(now);
        self.session = sid;
        let ids = Lane::ALL.map(|lane| self.pager(lane, now).map(|page| page.notice.id.clone()));
        for entry in &mut self.entries {
            if ids.iter().flatten().any(|id| id == &entry.notice.id) {
                if entry.left_ms.is_some() && entry.since.is_none() {
                    entry.since = Some(now);
                }
            } else if entry.since.is_some() {
                entry.left_ms = entry.remaining(now);
                entry.since = None;
            }
        }
    }

    pub fn page(&mut self, id: &str, delta: i64, now: i64) -> Option<usize> {
        let lane = self.entries.iter().find(|e| e.notice.id == id)?.lane();
        let page = self.pager(lane, now)?;
        if page.total < 2 {
            return Some(page.index);
        }
        let index = (page.index as i64 + delta.rem_euclid(page.total as i64))
            .rem_euclid(page.total as i64) as usize;
        self.pages[lane.index()] = Some(self.visible(lane)[index].notice.id.clone());
        Some(index)
    }

    pub fn dismiss(&mut self, id: &str, now: i64) -> bool {
        let Some(i) = self.entries.iter().position(|e| e.notice.id == id) else {
            return false;
        };
        let lane = self.entries[i].lane();
        let page = self
            .pager(lane, now)
            .filter(|p| p.notice.id == id)
            .map(|p| p.index);
        self.entries.remove(i);
        if let Some(index) = page {
            let shown = self.visible(lane);
            self.pages[lane.index()] = shown
                .get(index.min(shown.len().saturating_sub(1)))
                .map(|e| e.notice.id.clone());
        }
        true
    }

    pub fn clear(&mut self) {
        self.entries.clear();
        self.pages = [None, None];
    }
}
