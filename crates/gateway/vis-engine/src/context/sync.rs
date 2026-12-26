//! One pending boundary per iteration. Only confirmed, visible facts count.
use super::{ShellSync, inline};
use crate::fold::{Ledger, Scope};
use crate::goal::Status;
use serde_json::Value;
use std::collections::BTreeMap;
use vis_gateway_core::services::ShellUpdate;

/// The line that tells the model that the user cleared the goal.
pub const GOAL_CLEARED: &str = "Goal cleared";

#[derive(Debug, Clone, Ord, PartialOrd, Eq, PartialEq)]
enum Key {
    Goal,
    Objective,
    App(String),
}

/// What the context says about an open goal, or about a goal that ended in this turn.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct GoalNote {
    pub status: Status,
    /// The words of the goal, only when the model does not see the request that set it. The
    /// goal rules then follow them here.
    pub objective: Option<String>,
}

type Facts = BTreeMap<Key, String>;
type Patch = Vec<(Key, Option<String>)>;

fn apply(facts: &mut Facts, patch: &Patch) {
    for (key, value) in patch {
        if let Some(value) = value {
            facts.insert(key.clone(), value.clone());
        } else {
            facts.remove(key);
        }
    }
}

fn changes(old: &Facts, new: &Facts) -> Patch {
    let mut patch = Vec::new();
    for (key, value) in new {
        if old.get(key) != Some(value) {
            patch.push((key.clone(), Some(value.clone())));
        }
    }
    for key in old.keys().filter(|key| !new.contains_key(*key)) {
        patch.push((key.clone(), None));
    }
    patch
}

#[derive(Debug)]
struct Draft {
    iteration: u64,
    patch: Patch,
    text: String,
}

#[derive(Debug)]
pub struct ContextSync {
    shells: ShellSync,
    revision: u64,
    current: Facts,
    visible: Facts,
    frames: Vec<(u64, Patch)>,
    draft: Option<Draft>,
}

impl ContextSync {
    pub fn new(restarted: bool) -> Self {
        Self {
            shells: ShellSync::new(restarted),
            revision: 0,
            current: Facts::new(),
            visible: Facts::new(),
            frames: Vec::new(),
            draft: None,
        }
    }
    pub fn needs_sample(&self, ledger: Option<&Ledger>) -> bool {
        self.shells.needs_sample(ledger)
    }

    pub fn replace_apps(&mut self, rows: Vec<Value>) {
        self.current.retain(|key, _| !matches!(key, Key::App(_)));
        for row in rows {
            let Some(id) = row.get("id").and_then(Value::as_str) else {
                continue;
            };
            let Some(note) = row.get("agent_note").and_then(Value::as_str) else {
                continue;
            };
            let title = row.get("title").and_then(Value::as_str).unwrap_or_default();
            let text = if title.is_empty() {
                format!("{note:?}")
            } else {
                format!("{title:?} · {note:?}")
            };
            self.current.insert(Key::App(id.to_owned()), text);
        }
    }

    fn restore(&mut self, turn: u64, ledger: &Ledger) {
        if self.revision == ledger.revision() {
            return;
        }
        let snapshot = ledger.snapshot();
        self.revision = snapshot.revision();
        if self.frames.is_empty() {
            return;
        }
        let index = snapshot.visibility();
        self.visible.clear();
        for (iteration, patch) in &self.frames {
            if !index.hidden(
                turn,
                Some(Scope {
                    turn,
                    iteration: *iteration,
                }),
            ) {
                apply(&mut self.visible, patch);
            }
        }
    }

    pub fn prepare(
        &mut self,
        turn: u64,
        iteration: u64,
        ledger: Option<&Ledger>,
        goal: Option<GoalNote>,
        update: ShellUpdate,
    ) -> Option<String> {
        self.draft = None;
        if let Some(ledger) = ledger {
            self.restore(turn, ledger);
        }
        self.current.retain(|key, _| matches!(key, Key::App(_)));
        if let Some(goal) = goal {
            let status = if goal.status == Status::Cleared {
                GOAL_CLEARED.into()
            } else {
                format!("Goal: {}", goal.status.wire())
            };
            self.current.insert(Key::Goal, status);
            if let Some(objective) = goal.objective {
                let rules = crate::goal::rules();
                let line = format!("Goal objective: {}\n{rules}", inline(&objective));
                self.current.insert(Key::Objective, line);
            }
        }
        let patch = changes(&self.visible, &self.current);
        let mut lines = Vec::new();
        if let Some(shell) = self.shells.prepare(turn, iteration, ledger, update) {
            lines.push(shell);
        }
        for (key, value) in &patch {
            lines.push(match key {
                Key::Goal => value.clone().unwrap_or_else(|| GOAL_CLEARED.into()),
                Key::Objective => match value {
                    Some(line) => line.clone(),
                    None => continue,
                },
                Key::App(id) => format!(
                    "App · {}: {}",
                    inline(id),
                    value.as_deref().unwrap_or("removed")
                ),
            });
        }
        if lines.is_empty() {
            return None;
        }
        let text = lines.join("\n");
        self.draft = Some(Draft {
            iteration,
            patch,
            text: text.clone(),
        });
        Some(text)
    }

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
        if !draft.patch.is_empty() {
            apply(&mut self.visible, &draft.patch);
            self.frames.push((iteration, draft.patch));
        }
        self.shells.confirm(iteration, |_| true)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::fold::Intent;
    use serde_json::json;

    #[test]
    fn folds_repair_only_lost_facts_and_never_repeat_an_exit() {
        let mut sync = ContextSync::new(false);
        let ledger = Ledger::default();
        let goal = |status| {
            Some(GoalNote {
                status,
                objective: Some("build\nit".into()),
            })
        };
        sync.replace_apps(vec![json!({"id":"a","agent_note":"review"})]);
        let mut update = ShellUpdate::default();
        update.finished.insert("t1".into(), json!({"exit":0}));
        let original = sync
            .prepare(4, 1, Some(&ledger), goal(Status::Active), update.clone())
            .unwrap();
        let rules = crate::goal::rules();
        assert_eq!(
            original,
            format!(
                "Shell · t1: finished · exit 0\nGoal: active\nGoal objective: build\\nit\n{rules}\nApp · a: \"review\""
            )
        );
        assert!(sync.confirm(1, |_| false).is_none());
        assert_eq!(
            sync.prepare(4, 1, Some(&ledger), goal(Status::Active), update),
            Some(original)
        );
        assert!(sync.confirm(1, |_| true).is_some());
        assert!(
            sync.prepare(
                4,
                2,
                Some(&ledger),
                goal(Status::Active),
                ShellUpdate::default()
            )
            .is_none()
        );
        // A new status does not repeat the words.
        assert_eq!(
            sync.prepare(
                4,
                2,
                Some(&ledger),
                goal(Status::Blocked),
                ShellUpdate::default()
            )
            .as_deref(),
            Some("Goal: blocked")
        );
        sync.replace_apps(vec![]);
        let clear = "Goal cleared\nApp · a: removed";
        assert_eq!(
            sync.prepare(4, 3, Some(&ledger), None, ShellUpdate::default())
                .as_deref(),
            Some(clear)
        );
        sync.confirm(3, |_| true);
        ledger.replace(vec![Intent {
            compaction: None,
            issued_turn: 4,
            issued_iteration: Some(4),
            gist: None,
            turns: Default::default(),
            scopes: ["t4/i3".into()].into(),
        }]);
        assert_eq!(
            sync.prepare(4, 5, Some(&ledger), None, ShellUpdate::default())
                .as_deref(),
            Some(clear)
        );
        sync.confirm(5, |_| true);
        assert!(
            sync.prepare(4, 6, Some(&ledger), None, ShellUpdate::default())
                .is_none()
        );
    }
}
