//! Team history stays with the leader turn even after the live dock moves on.

use super::{
    Disclosure, Target, activity,
    model::{list, text},
    paint::{PAPER, Row, bold, ink},
    prose::{self, LayoutKind},
};
use crate::{
    agent_team::{
        card,
        model::{self, Agent, TeamClock},
    },
    state::TeamState,
};
use serde_json::Value;
use vis_tui_text::{ellipsize, width};

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub(super) struct Team {
    pub(super) agents: Vec<Agent>,
    clock: Option<TeamClock>,
    now_ms: i64,
}

impl Team {
    pub(super) fn stored(turn: &Value) -> Self {
        Self {
            now_ms: 0,
            agents: model::wire_rows(list(turn, "agents"), &[]).0,
            clock: serde_json::from_value(turn["team_clock"].clone()).ok(),
        }
    }

    pub(super) fn for_turn(turn: &Value, id: &str, team: &TeamState, now_ms: u64) -> Self {
        let mut stored = Self::stored(turn);
        for row in &team.agents {
            let ids = list(row, "turn_ids");
            if !(ids.iter().any(|turn| turn == id) || (ids.is_empty() && row["team_id"] == id)) {
                continue;
            }
            if let Ok(agent) = serde_json::from_value::<Agent>(row.clone()) {
                if let Some(known) = stored
                    .agents
                    .iter_mut()
                    .find(|old| old.session_id == agent.session_id)
                {
                    *known = agent;
                } else {
                    stored.agents.push(agent);
                }
            }
        }
        if let Some(clock) = team.clocks.iter().find(|c| c["turn_id"] == id) {
            stored.clock = serde_json::from_value(clock.clone()).ok().or(stored.clock);
        }
        // The layout cache needs a new row only when a running timer can change its text.
        if stored
            .clock
            .as_ref()
            .is_some_and(|c| c.busy_started_at.is_some())
            || stored
                .agents
                .iter()
                .any(|a| a.busy_started_at.is_some() || a.status == "running")
        {
            stored.now_ms = (now_ms / 1000 * 1000) as i64;
        }
        stored
    }

    pub(super) fn append(
        &self,
        rows: &mut Vec<Row>,
        bubble: &super::Bubble,
        cols: usize,
        folds: &Disclosure,
    ) {
        let id = &bubble.id;
        let team = model::turn_rows(id, &self.agents);
        if team.is_empty() {
            return;
        }
        let key = card::node_id(id);
        let open = folds.open(&key, false);
        let mut header = Row::new();
        let marker = if open { "▾ TEAM" } else { "▸ TEAM" };
        let mut x = header.push(0, ellipsize(marker, cols), bold(PAPER));
        let elapsed = self
            .clock
            .as_ref()
            .and_then(|clock| model::duration(clock.elapsed(self.now_ms)))
            .unwrap_or_default();
        let limit = cols.saturating_sub(width(&elapsed) + 1);
        for child in team.iter().take(3) {
            if x + 2 > limit {
                break;
            }
            let tone = match child.word.as_str() {
                "DONE" => "status-ok",
                "RUNNING" => "header-active-tab-accent",
                "FAILED" | "BLOCKED" => "footer-error-fg",
                _ => "dialog-hint",
            };
            x = header.push(x + 1, "●", ink(PAPER, tone));
        }
        if team.len() > 3 && x + 1 < limit {
            header.push(
                x + 1,
                ellipsize(&format!("+{}", team.len() - 3), limit - x - 1),
                PAPER,
            );
        }
        if !elapsed.is_empty() && limit >= width(marker) {
            header.push(cols - width(&elapsed), elapsed, ink(PAPER, "dialog-hint"));
        }
        header.hit(0, cols, Target::Toggle(key));
        rows.push(Row::new());
        rows.push(header);
        if open {
            if team.iter().any(|child| child.session_to_open().is_some()) {
                let mut hint = Row::new();
                hint.push(
                    0,
                    ellipsize("Click an agent to open its session", cols),
                    ink(PAPER, "dialog-hint"),
                );
                rows.push(hint);
            }
            let answer = match bubble.status.as_str() {
                "completed" | "done" => bubble.text.as_str(),
                _ => "",
            };
            let steps = bubble
                .iterations
                .iter()
                .map(|step| text(step, "assistant_prose"));
            if let Some(note) = model::leader_note(answer, steps) {
                let mut row = Row::new();
                row.push(0, ellipsize("LEADER", cols), bold(PAPER));
                rows.push(row);
                rows.extend(prose::rows(note, cols, 2, LayoutKind::Answer));
            }
            for child in team {
                let mut row = Row::new();
                let time = child.time(self.now_ms, false);
                let label = format!("{} {}", child.role, child.label);
                let tail = format!("{}  {}", child.word, time);
                activity::suffix(&mut row, 0, label.trim(), tail.trim(), cols, PAPER);
                if let Some(sid) = child.session_to_open() {
                    row.hit(0, cols, Target::AgentSession(sid.into()));
                }
                rows.push(row);
                if !child.note.is_empty() {
                    rows.extend(prose::rows(&child.note, cols, 2, LayoutKind::Answer));
                }
            }
        }
    }
}
