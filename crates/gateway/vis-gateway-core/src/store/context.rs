//! Public session context from host and session facts.

use serde_json::{Value, json};
use vis_contract::sessions::{GoalStatus, SessionGoal};

/// Use the measured input for both the stored snapshot and its public projection.
pub fn budget_metrics(health: &mut Value, input: u64) {
    let Some(fields) = health.as_object_mut() else {
        return;
    };
    let at = |key: &str| {
        fields
            .get(key)
            .and_then(Value::as_u64)
            .is_some_and(|n| input >= n)
    };
    let budget = fields
        .get("budget_tokens")
        .and_then(Value::as_u64)
        .unwrap_or_default();
    let state = if budget == 0 {
        "budget-unreported"
    } else if at("model_input_limit") {
        "input-limit"
    } else if input >= budget {
        "over-budget"
    } else if at("reminder_tokens") {
        "fold-reminder"
    } else {
        "within-budget"
    };
    fields.insert("budget_state".into(), json!(state));
    if budget > 0 {
        let ratio = input as f64 / budget as f64;
        fields.insert(
            "budget_used_percent".into(),
            json!((ratio * 100.0).round() as i64),
        );
        fields.insert("budget_used_ratio".into(), json!(ratio.min(1.0)));
        let key = if input < budget {
            "budget_remaining_tokens"
        } else {
            "budget_overage_tokens"
        };
        fields.insert(key.into(), json!(input.abs_diff(budget)));
    }
}

#[derive(Debug)]
pub struct Snapshot<'a> {
    pub sid: &'a str,
    pub channel: &'a str,
    /// The session root as the model sees it.
    pub root: Option<&'a str>,
    pub vcs_kind: Option<&'a str>,
    pub parent: Option<Parent<'a>>,
    pub scope: (i64, i64),
    pub goal: Option<&'a SessionGoal>,
}

#[derive(Debug)]
pub struct Parent<'a> {
    pub leader: &'a str,
    pub id: &'a str,
    pub team: &'a str,
}

/// A person watches this leader and can answer it.
pub fn interactive(channel: &str, child: bool) -> bool {
    !child && matches!(channel, "web" | "tui")
}

pub fn snapshot(input: Snapshot<'_>) -> Value {
    let Snapshot {
        sid,
        channel,
        root,
        vcs_kind,
        parent,
        scope: (turn, iter),
        goal,
    } = input;
    let mut fields = serde_json::Map::new();
    let turn = turn.max(1);
    fields.insert("session_id".into(), json!(sid));
    fields.insert("session_turn".into(), json!(turn));
    fields.insert(
        "session_scope".into(),
        json!({"turn":turn,"iter":iter.max(1),"next_form":1}),
    );
    if let Some(root) = root {
        fields.insert("session_root".into(), json!(root));
    }
    if let Some(kind) = vcs_kind {
        fields.insert("session_vc".into(), json!({"kind":kind}));
    }
    let mut agent = serde_json::Map::new();
    agent.insert("session_id".into(), json!(sid));
    agent.insert("leader_id".into(), json!(sid));
    agent.insert("role".into(), json!("leader"));
    agent.insert(
        "interactive".into(),
        json!(interactive(channel, parent.is_some())),
    );
    if let Some(parent) = parent {
        agent.insert("leader_id".into(), json!(parent.leader));
        agent.insert("parent_id".into(), json!(parent.id));
        agent.insert("team_id".into(), json!(parent.team));
        agent.insert("role".into(), json!("subagent"));
    }
    fields.insert("session_agent".into(), Value::Object(agent));
    fields.insert(
        "session_goal_status".into(),
        json!(goal.map(|goal| goal.status)),
    );
    let is_open = |goal: &&SessionGoal| match goal.status {
        GoalStatus::Active
        | GoalStatus::Blocked
        | GoalStatus::Paused
        | GoalStatus::BudgetLimited => true,
        GoalStatus::Complete | GoalStatus::Cleared => false,
    };
    if let Some(goal) = goal.filter(is_open) {
        fields.insert("session_goal_objective".into(), json!(goal.objective));
    }
    for key in ["session_symbols", "session_extension_context"] {
        fields.insert(key.into(), json!({}));
    }
    Value::Object(fields)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn only_interactive_leaders_get_updates() {
        for (channel, expected) in [
            ("web", true),
            ("tui", true),
            ("api", false),
            ("cli", false),
            ("automation", false),
        ] {
            let value = snapshot(Snapshot {
                sid: "session",
                channel,
                root: None,
                vcs_kind: None,
                parent: None,
                scope: (1, 1),
                goal: None,
            });
            assert_eq!(value["session_agent"]["interactive"], expected, "{channel}");
        }
    }

    #[test]
    fn child_snapshot_names_its_leader_and_its_open_goal() {
        let goal = SessionGoal::read(json!({
            "id":"goal", "objective":"Ship it", "status":"active", "iteration_budget":null,
            "iterations_used":0, "tokens_used":0, "time_used_ms":0, "revision":1, "version":1,
            "created_at":1, "updated_at":1
        }))
        .unwrap();
        let input = |goal| Snapshot {
            sid: "child",
            channel: "web",
            root: None,
            vcs_kind: None,
            parent: Some(Parent {
                leader: "leader",
                id: "parent",
                team: "team",
            }),
            scope: (1, 1),
            goal: Some(goal),
        };
        let value = snapshot(input(&goal));
        assert_eq!(value["session_goal_status"], "active");
        assert_eq!(value["session_goal_objective"], "Ship it");
        assert_eq!(
            value.get("session_agent"),
            Some(&json!({
                "session_id":"child", "interactive":false, "role":"subagent",
                "leader_id":"leader", "parent_id":"parent", "team_id":"team"
            }))
        );
        let done = SessionGoal {
            status: GoalStatus::Complete,
            ..goal.clone()
        };
        let value = snapshot(input(&done));
        assert_eq!(value["session_goal_status"], "complete");
        assert!(value.get("session_goal_objective").is_none());
    }

    #[test]
    fn snapshot_contains_only_core_fields_and_empty_context_maps() {
        let value = snapshot(Snapshot {
            sid: "session",
            channel: "cli",
            root: Some("/demo"),
            vcs_kind: Some("git"),
            parent: None,
            scope: (0, 3),
            goal: None,
        });
        assert_eq!(
            value,
            json!({
                "session_id": "session",
                "session_turn": 1,
                "session_scope": {"turn": 1, "iter": 3, "next_form": 1},
                "session_root": "/demo",
                "session_vc": {"kind": "git"},
                "session_agent": {
                    "session_id": "session",
                    "leader_id": "session",
                    "role": "leader",
                    "interactive": false
                },
                "session_goal_status": null,
                "session_symbols": {},
                "session_extension_context": {}
            })
        );
    }
}
