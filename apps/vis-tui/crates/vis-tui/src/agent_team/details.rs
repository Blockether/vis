//! Team picker rows for the shared dialog host.

use super::{
    Effect,
    model::{self, Agent, Row},
};
use vis_tui_width::{ellipsize, is_inline_sentinel, pad_right, width};

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Choice {
    Refresh,
    Parent(String),
    Child(String),
}

impl Choice {
    pub fn effect(&self, sid: &str) -> Effect {
        match self {
            Self::Refresh => Effect::RefreshTeam {
                sid: sid.to_owned(),
            },
            Self::Parent(id) | Self::Child(id) => Effect::OpenSession { id: id.clone() },
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Entry {
    pub label: String,
    pub search: String,
    pub section: bool,
    pub choice: Option<Choice>,
}

impl Entry {
    fn plain(text: &str, choice: Option<Choice>) -> Self {
        Self {
            label: text.into(),
            search: text.into(),
            section: false,
            choice,
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Picker {
    pub title: &'static str,
    pub entries: Vec<Entry>,
}

/// Pick the first enabled child on a section header. An unstarted task cannot open.
pub fn choose(entries: &[Entry], selected: usize) -> Option<&Choice> {
    let entry = entries.get(selected)?;
    if entry.section {
        return entries[selected + 1..]
            .first()
            .and_then(|next| next.choice.as_ref());
    }
    entry.choice.as_ref()
}

/// `enabled` is the settings flag; `loading` means the gateway has not returned a snapshot.
pub fn picker(
    agents: &[Agent],
    parent: Option<&str>,
    enabled: bool,
    loading: bool,
    cols: u16,
    now: i64,
) -> Picker {
    if !enabled {
        return Picker {
            title: "Agents · Disabled",
            entries: vec![Entry::plain(
                "Enable Subagents in Settings → Experimental.",
                None,
            )],
        };
    }
    if loading {
        return Picker {
            title: "Agents · Loading…",
            entries: vec![Entry::plain("Loading team…", None)],
        };
    }
    let mut groups: Vec<(Option<&str>, i64)> = Vec::new();
    for (_, agent) in model::numbered(agents) {
        let id = agent.team_id.as_deref();
        let time = agent.created_at.unwrap_or(0).max(0);
        if let Some((_, newest)) = groups.iter_mut().find(|(key, _)| *key == id) {
            *newest = (*newest).max(time);
        } else {
            groups.push((id, time));
        }
    }
    groups.sort_by_key(|(_, newest)| std::cmp::Reverse(*newest));
    let mut entries = Vec::new();
    if groups.is_empty() {
        entries.push(Entry::plain(
            "No subagents yet. Delegate a task to create one.",
            None,
        ));
    }
    for (team, _) in groups {
        let rows = model::team_rows(team.unwrap_or(""), agents);
        let n = rows.len();
        let section = format!("Turn · {n} {}", if n == 1 { "agent" } else { "agents" });
        entries.push(Entry {
            label: section,
            search: String::new(),
            section: true,
            choice: None,
        });
        let label_w = rows
            .iter()
            .map(|row| width(&row.label))
            .max()
            .unwrap_or(0)
            .min(model::title_width());
        let status_w = rows.iter().map(|row| width(&row.word)).max().unwrap_or(0);
        let cols = usize::from(cols).saturating_sub(13).clamp(24, 200);
        entries.extend(rows.into_iter().map(|row| Entry {
            label: row_text(&row, cols, label_w, status_w, now),
            search: format!("{} {}", row.role, row.label),
            section: false,
            choice: row.session_to_open().map(|id| Choice::Child(id.into())),
        }));
    }
    entries.push(Entry::plain("Refresh team", Some(Choice::Refresh)));
    if let Some(parent) = parent {
        entries.push(Entry::plain(
            "Open parent",
            Some(Choice::Parent(parent.into())),
        ));
    }
    Picker {
        title: "Agents",
        entries,
    }
}

fn row_text(row: &Row<'_>, cols: usize, title: usize, status: usize, now: i64) -> String {
    let phone = cols < 64;
    let role = if phone { 0 } else { model::role_width() };
    let label_x = if role == 0 { 0 } else { role + 2 };
    let time_x = cols.saturating_sub(7);
    let label_w = title
        .min(time_x.saturating_sub(3 + label_x + status))
        .max(4);
    let now_x = label_x + label_w + 2;
    let status_x = now_x.max(time_x.saturating_sub(2 + status));
    let mut parts = vec![
        (label_x, ellipsize(&row.label, label_w).into_owned()),
        (status_x, row.word.clone()),
    ];
    if role > 0 {
        parts.push((0, row.role.clone()));
    }
    let note_space = status_x.saturating_sub(now_x + 2);
    let two_lines = phone && (!row.role.is_empty() || !row.note.is_empty());
    if !two_lines && note_space > 3 && !row.note.is_empty() {
        let note = row.note.replace(is_inline_sentinel, "");
        parts.push((now_x, ellipsize(&note, note_space).into_owned()));
    }
    if two_lines || time_x > status_x + status {
        let time = row.time(now, false);
        parts.push((cols.saturating_sub(width(&time)), time));
    }
    parts.sort_by_key(|p| p.0);
    parts
        .into_iter()
        .fold(String::new(), |line, (x, text)| pad_right(&line, x) + &text)
        .trim_end()
        .to_owned()
}
