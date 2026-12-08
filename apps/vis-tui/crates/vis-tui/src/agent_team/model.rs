//! Display models derived from agent rows and turn clocks.

use pulldown_cmark::{Event, Options, Parser, TagEnd};
use serde::Deserialize;
use std::{
    collections::{BTreeMap, BTreeSet},
    sync::LazyLock,
};
use vis_tui_width::{ellipsize, width};

static AGENTS_SCHEMA: LazyLock<serde_json::Value> = LazyLock::new(|| {
    serde_json::from_str(include_str!(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../../../../contract/schema/agents.json"
    )))
    .expect("agents schema")
});

pub(super) fn title_width() -> usize {
    AGENTS_SCHEMA["$defs"]["spawn"]["properties"]["title"]["maxLength"]
        .as_u64()
        .expect("agent title limit") as usize
}

static ROLES: LazyLock<Vec<String>> = LazyLock::new(|| {
    AGENTS_SCHEMA["$defs"]["role"]["oneOf"]
        .as_array()
        .expect("agent roles")
        .iter()
        .filter_map(|role| role["const"].as_str().map(str::to_owned))
        .collect()
});

pub(super) fn role_width() -> usize {
    ROLES.iter().map(|role| width(role)).max().unwrap_or(0)
}

#[derive(Clone, Debug, Default, PartialEq, Eq, Deserialize)]
#[serde(default)]
pub struct Agent {
    pub id: Option<String>,
    pub session_id: Option<String>,
    pub parent_id: Option<String>,
    pub leader_id: Option<String>,
    pub team_id: Option<String>,
    pub role: Option<String>,
    pub title: Option<String>,
    pub status: String,
    pub outcome: Option<String>,
    pub note: Option<String>,
    pub activity: Option<String>,
    pub result: Option<String>,
    pub created_at: Option<i64>,
    pub resumed_at: Option<i64>,
    pub finished_at: Option<i64>,
    pub worked_ms: Option<i64>,
    pub busy_since: Option<i64>,
    pub turn_ids: Vec<String>,
    pub after: Vec<String>,
    pub runs: Vec<Run>,
}

#[derive(Clone, Debug, Default, PartialEq, Eq, Deserialize)]
#[serde(default)]
pub struct Run {
    pub start: Option<i64>,
    pub end: Option<i64>,
    pub status: String,
    pub outcome: Option<String>,
}

#[derive(Clone, Debug, Default, PartialEq, Eq, Deserialize)]
#[serde(default)]
pub struct TeamClock {
    pub turn_id: String,
    pub worked_ms: i64,
    pub busy_since: Option<i64>,
}

/// Decode the reducer-owned wire projections. Do not retain a second team snapshot.
pub fn wire_rows(
    agents: &[serde_json::Value],
    clocks: &[serde_json::Value],
) -> (Vec<Agent>, Vec<TeamClock>) {
    (
        agents
            .iter()
            .filter_map(|row| Agent::deserialize(row).ok())
            .collect(),
        clocks
            .iter()
            .filter_map(|row| TeamClock::deserialize(row).ok())
            .collect(),
    )
}

impl TeamClock {
    pub fn elapsed(&self, now: i64) -> i64 {
        self.worked_ms
            .saturating_add(elapsed_since(self.busy_since, now))
    }
}

fn elapsed_since(since: Option<i64>, now: i64) -> i64 {
    since.map_or(0, |start| now.saturating_sub(start).max(0))
}

fn one_line(text: &str) -> String {
    text.split_ascii_whitespace().collect::<Vec<_>>().join(" ")
}

fn markdown_line(text: &str) -> String {
    let mut plain = String::new();
    for event in Parser::new_ext(text, Options::ENABLE_STRIKETHROUGH | Options::ENABLE_TABLES) {
        match event {
            Event::Text(s) | Event::Html(s) | Event::InlineHtml(s) => plain.push_str(&s),
            Event::Code(s) => {
                plain.push('`');
                plain.push_str(&s);
                plain.push('`');
            }
            Event::SoftBreak
            | Event::HardBreak
            | Event::End(
                TagEnd::Paragraph | TagEnd::Heading(_) | TagEnd::Item | TagEnd::TableCell,
            ) => plain.push(' '),
            _ => (),
        }
    }
    one_line(&plain)
}

fn status_word(status: &str, outcome: Option<&str>) -> String {
    match (status, outcome) {
        ("completed", Some("failed")) | ("failed" | "budget_limited", _) => "FAILED".into(),
        ("completed", _) => "DONE".into(),
        (s, _) => s.replace('_', " ").to_uppercase(),
    }
}

impl Agent {
    pub fn role_name(&self) -> Option<&str> {
        self.role
            .as_deref()
            .filter(|r| ROLES.iter().any(|known| known == r))
    }
    pub fn role_word(&self) -> String {
        self.role_name().unwrap_or("").to_uppercase()
    }
    pub fn label(&self, n: usize) -> String {
        self.title
            .as_deref()
            .map(one_line)
            .filter(|s| !s.is_empty())
            .unwrap_or_else(|| format!("#{n}"))
    }
    pub fn status_word(&self) -> String {
        status_word(&self.status, self.outcome.as_deref())
    }
    pub fn active(&self) -> bool {
        matches!(self.status.as_str(), "queued" | "running")
    }
    pub fn pending(&self) -> bool {
        matches!(self.status.as_str(), "waiting" | "blocked")
    }
    pub fn current_turn(&self) -> Option<&str> {
        self.turn_ids
            .last()
            .or(self.team_id.as_ref())
            .map(String::as_str)
    }
    fn start(&self) -> Option<i64> {
        self.created_at.max(self.resumed_at)
    }
    fn end_reason(&self, agents: &[Self]) -> String {
        match self.status.as_str() {
            "waiting" | "blocked" => {
                let ids = self
                    .after
                    .iter()
                    .filter(|id| {
                        !agents.iter().any(|other| {
                            other.id.as_ref() == Some(id)
                                && other.parent_id == self.parent_id
                                && other.status == "completed"
                        })
                    })
                    .map(String::as_str)
                    .collect::<Vec<_>>()
                    .join(", ");
                match (self.status.as_str(), ids.is_empty()) {
                    ("waiting", true) => "waits for earlier tasks".to_owned(),
                    ("waiting", false) => format!("waiting for {ids}"),
                    (_, true) => "an earlier task did not complete".to_owned(),
                    (_, false) => format!("{ids} did not complete"),
                }
            }
            "budget_limited" => "out of budget".to_owned(),
            _ => String::new(),
        }
    }

    fn note(&self, agents: &[Self]) -> String {
        if self.active() {
            if let Some(note) = &self.note {
                return markdown_line(note);
            }
            if let Some(activity) = &self.activity {
                return one_line(activity);
            }
        }
        self.result
            .as_deref()
            .map_or_else(|| self.end_reason(agents), markdown_line)
    }
}

pub fn numbered(agents: &[Agent]) -> Vec<(usize, &Agent)> {
    let mut counts = BTreeMap::new();
    let mut rows: Vec<_> = agents
        .iter()
        .map(|agent| {
            let n = counts.entry(agent.team_id.as_deref()).or_insert(0);
            *n += 1;
            (*n, agent)
        })
        .collect();
    rows.sort_by_key(|(_, a)| {
        a.role_name()
            .and_then(|r| ROLES.iter().position(|known| known == r))
            .unwrap_or(ROLES.len())
    });
    rows
}

pub fn dock_team_ids<'a>(agents: &'a [Agent], active_turn: Option<&'a str>) -> BTreeSet<&'a str> {
    agents
        .iter()
        .filter_map(|agent| {
            agent
                .current_turn()
                .filter(|turn| agent.active() || Some(*turn) == active_turn)
        })
        .collect()
}

pub fn team_rows<'a>(turn: &str, agents: &'a [Agent]) -> Vec<Row<'a>> {
    let mut pairs: Vec<_> = numbered(agents)
        .into_iter()
        .filter(|(_, agent)| agent.team_id.as_deref() == Some(turn))
        .collect();
    pairs.sort_by_key(|(n, _)| *n);
    pairs
        .into_iter()
        .map(|(n, agent)| Row::agent(n, None, agent, agents))
        .collect()
}

pub fn turn_rows<'a>(turn: &str, agents: &'a [Agent]) -> Vec<Row<'a>> {
    let mut pairs: Vec<_> = numbered(agents)
        .into_iter()
        .filter(|(_, agent)| {
            if agent.turn_ids.is_empty() {
                agent.team_id.as_deref() == Some(turn)
            } else {
                agent.turn_ids.iter().any(|t| t == turn)
            }
        })
        .collect();
    pairs.sort_by_key(|(n, _)| *n);
    pairs
        .into_iter()
        .map(|(n, agent)| Row::agent(n, None, agent, agents))
        .collect()
}

pub fn dock_rows<'a>(agents: &'a [Agent], active_turn: Option<&str>) -> Vec<Row<'a>> {
    let docked = dock_team_ids(agents, active_turn);
    let mut pairs: Vec<_> = numbered(agents)
        .into_iter()
        .filter(|(_, agent)| agent.current_turn().is_some_and(|id| docked.contains(id)))
        .collect();
    pairs.sort_by_key(|(n, agent)| (agent.created_at.unwrap_or(0), agent.team_id.as_deref(), *n));
    pairs
        .into_iter()
        .enumerate()
        .map(|(i, (n, agent))| Row::agent(n, (i < 9).then_some(i + 1), agent, agents))
        .collect()
}

#[derive(Clone, Debug, Default, PartialEq, Eq, Deserialize)]
#[serde(default)]
pub struct LeaderTurn {
    pub start: Option<i64>,
    pub end: Option<i64>,
    #[serde(rename = "failed?")]
    pub failed: bool,
    #[serde(rename = "cancelled?")]
    pub cancelled: bool,
    pub steps: Vec<Step>,
    pub answer: Option<String>,
}

#[derive(Clone, Debug, Default, PartialEq, Eq, Deserialize)]
#[serde(default, rename_all = "kebab-case")]
pub struct Step {
    pub assistant_prose: Option<String>,
    pub forms: Vec<Form>,
}

#[derive(Clone, Debug, Default, PartialEq, Eq, Deserialize)]
#[serde(default, rename_all = "kebab-case")]
pub struct Form {
    pub started_at_ms: Option<i64>,
    pub activity: Activity,
}

#[derive(Clone, Debug, Default, PartialEq, Eq, Deserialize)]
#[serde(default)]
pub struct Activity {
    pub rows: Vec<ActivityRow>,
}

#[derive(Clone, Debug, Default, PartialEq, Eq, Deserialize)]
#[serde(default, rename_all = "kebab-case")]
pub struct ActivityRow {
    pub operation: String,
    pub state: String,
    pub duration_ms: Option<i64>,
}

fn is_heading(line: &str) -> bool {
    let tail = line.trim_start_matches(' ');
    if line.len() - tail.len() > 3 {
        return false;
    }
    let count = tail.bytes().take_while(|c| *c == b'#').count();
    (1..=6).contains(&count) && (tail[count..].is_empty() || tail[count..].starts_with([' ', '\t']))
}

impl LeaderTurn {
    pub fn running(turn: &crate::state::ActiveTurn) -> Self {
        let steps = turn
            .trace
            .entries()
            .into_iter()
            .map(|entry| Step {
                assistant_prose: entry.assistant_prose,
                forms: entry
                    .forms
                    .into_iter()
                    .filter_map(|form| {
                        let rows = form
                            .activity?
                            .get("rows")?
                            .as_array()?
                            .iter()
                            .filter(|row| row["operation"] == "council.wait")
                            .map(|row| ActivityRow {
                                operation: "council.wait".into(),
                                state: row["state"].as_str().unwrap_or_default().into(),
                                duration_ms: row["duration_ms"].as_i64(),
                            })
                            .collect::<Vec<_>>();
                        (!rows.is_empty()).then_some(Form {
                            started_at_ms: form.started_at_ms,
                            activity: Activity { rows },
                        })
                    })
                    .collect(),
            })
            .collect();
        Self {
            start: i64::try_from(turn.local_started_ms).ok(),
            steps,
            ..Self::default()
        }
    }

    pub fn row(&self) -> Option<Row<'_>> {
        let start = self.start?;
        let word = if self.end.is_none() {
            "RUNNING"
        } else if self.cancelled {
            "CANCELLED"
        } else if self.failed {
            "FAILED"
        } else {
            "DONE"
        };
        let note = if self.end.is_some() {
            let lines = self
                .answer
                .as_deref()
                .unwrap_or("")
                .lines()
                .filter(|s| !s.trim().is_empty());
            lines
                .clone()
                .find(|line| !is_heading(line))
                .or_else(|| lines.into_iter().next())
        } else {
            self.steps
                .iter()
                .rev()
                .filter_map(|step| step.assistant_prose.as_deref().map(str::trim))
                .find(|s| !s.is_empty())
        };
        let waits = self
            .steps
            .iter()
            .flat_map(|step| &step.forms)
            .flat_map(|form| {
                form.activity
                    .rows
                    .iter()
                    .filter(|row| {
                        row.operation == "council.wait"
                            && (row.state == "running" || row.duration_ms.is_some())
                    })
                    .map(|row| (form.started_at_ms, row.duration_ms))
            })
            .collect();
        Some(Row {
            number: 0,
            agent: None,
            key: None,
            label: String::new(),
            role: "LEADER".into(),
            role_key: Some("leader"),
            word: word.into(),
            note: note.map_or_else(String::new, markdown_line),
            start: Some(start),
            end: self.end,
            waits,
        })
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum Tone {
    Ok,
    Bad,
    Running,
    Cancelled,
    Muted,
}

impl Tone {
    pub fn of(word: &str) -> Self {
        match word {
            "DONE" => Self::Ok,
            "FAILED" | "BLOCKED" => Self::Bad,
            "RUNNING" => Self::Running,
            "CANCELLED" => Self::Cancelled,
            _ => Self::Muted,
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Row<'a> {
    pub number: usize,
    pub agent: Option<&'a Agent>,
    pub key: Option<usize>,
    pub label: String,
    pub role: String,
    pub role_key: Option<&'a str>,
    pub word: String,
    pub note: String,
    pub start: Option<i64>,
    pub end: Option<i64>,
    pub(super) waits: Vec<(Option<i64>, Option<i64>)>,
}

impl<'a> Row<'a> {
    pub fn agent(n: usize, key: Option<usize>, agent: &'a Agent, agents: &[Agent]) -> Self {
        Self {
            number: n,
            agent: Some(agent),
            key,
            label: agent.label(n),
            role: agent.role_word(),
            role_key: agent.role_name(),
            word: agent.status_word(),
            note: agent.note(agents),
            start: agent.start(),
            end: agent.finished_at.filter(|_| !agent.active()),
            waits: Vec::new(),
        }
    }
    pub fn leader(&self) -> bool {
        self.role_key == Some("leader")
    }
    pub(super) fn tone(&self) -> Tone {
        Tone::of(&self.word)
    }
    pub fn session_to_open(&self) -> Option<&str> {
        self.agent
            .filter(|a| !a.pending())
            .and_then(|a| a.session_id.as_deref())
    }
    pub fn time(&self, now: i64, short: bool) -> String {
        if let Some(agent) = self.agent {
            let worked = agent.worked_ms.unwrap_or(0);
            let total = if agent.busy_since.is_some() {
                Some(worked.saturating_add(elapsed_since(agent.busy_since, now)))
            } else if worked > 0 {
                Some(worked)
            } else if agent.worked_ms.is_some() {
                None
            } else if agent.status == "running" {
                self.start.map(|start| now.saturating_sub(start).max(0))
            } else {
                self.end
                    .zip(self.start)
                    .map(|(end, start)| end.saturating_sub(start))
            };
            return total.and_then(duration).unwrap_or_default();
        }
        let Some(start) = self.start else {
            return String::new();
        };
        let total = self.end.unwrap_or(now).saturating_sub(start).max(0);
        let mut text = duration(total).unwrap_or_default();
        if !short {
            let waited = self
                .waits
                .iter()
                .map(|&(start, duration)| {
                    duration.unwrap_or_else(|| {
                        if self.end.is_some() {
                            0
                        } else {
                            elapsed_since(start, now)
                        }
                    })
                })
                .fold(0_i64, i64::saturating_add);
            if waited > 0 {
                text.push_str(&format!(
                    " (waited {})",
                    duration(total.min(waited)).unwrap_or_default()
                ));
            }
        }
        text
    }
}

pub fn duration(ms: i64) -> Option<String> {
    if ms < 0 {
        return None;
    }
    let s = ms / 1000;
    Some(if s < 60 {
        format!("{s}s")
    } else if s < 3600 {
        format!("{}m {:02}s", s / 60, s % 60)
    } else {
        format!("{}h {:02}m", s / 3600, s % 3600 / 60)
    })
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Breadcrumb {
    pub parent_id: String,
    pub text: String,
}

pub fn breadcrumb(sid: &str, agents: &[Agent]) -> Option<Breadcrumb> {
    let pairs = numbered(agents);
    let (n, agent) = pairs
        .iter()
        .copied()
        .find(|(_, a)| a.session_id.as_deref() == Some(sid))?;
    let parent = agent.parent_id.as_ref()?;
    let name = |n, a: &Agent| {
        a.role_name().map_or_else(
            || a.label(n),
            |_| format!("{} · {}", a.role_word(), a.label(n)),
        )
    };
    let prefix = pairs
        .iter()
        .copied()
        .find(|(_, a)| {
            a.session_id.as_ref() == Some(parent) && agent.leader_id.as_ref() != Some(parent)
        })
        .map_or_else(|| "LEADER".into(), |(n, a)| name(n, a));
    Some(Breadcrumb {
        parent_id: parent.clone(),
        text: format!("{prefix} > {}", name(n, agent)),
    })
}

pub fn wait_line(sid: &str, agents: &[Agent]) -> Option<String> {
    let agent = agents
        .iter()
        .find(|a| a.session_id.as_deref() == Some(sid) && a.pending())?;
    let line = agent.end_reason(agents);
    let mut chars = line.chars();
    Some(chars.next()?.to_uppercase().collect::<String>() + chars.as_str())
}

/// The speaker follows request metadata. Literal Council text is not metadata.
pub fn speaker_label(
    agent_name: &str,
    request_kind: Option<&str>,
    thread: Option<u64>,
    assistant: bool,
    queued: bool,
    cols: usize,
) -> String {
    let label = if queued {
        "Queued".into()
    } else if assistant {
        agent_name.to_owned()
    } else if request_kind == Some("council") {
        thread.map_or_else(|| "Council".into(), |n| format!("Council · Thread #{n}"))
    } else {
        "You".into()
    };
    ellipsize(&label, cols).into_owned()
}

pub fn observation_label(child: bool, checked: bool, stale: bool, agents: &[Agent]) -> String {
    let name = if child { "Subagent" } else { "Agents" };
    if !checked {
        format!("{name} ?")
    } else if stale {
        format!("{name} stale")
    } else {
        format!(
            "{name} {} active/{} cached",
            agents.iter().filter(|a| a.active()).count(),
            agents.len()
        )
    }
}
