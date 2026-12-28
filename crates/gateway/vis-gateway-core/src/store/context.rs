//! Public session context from host and session facts.

use serde_json::{Value, json};
use std::collections::BTreeMap;
use vis_contract::{
    context::{Position, SessionContext},
    sessions::{GoalStatus, SessionAgent, SessionGoal, SessionRole},
};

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

/// What the database knows about a session.
#[derive(Debug)]
pub struct Facts<'a> {
    pub sid: &'a str,
    pub channel: &'a str,
    /// The session root as the model sees it.
    pub root: Option<&'a str>,
    pub parent: Option<Parent<'a>>,
    /// The last turn and its last step.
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

/// The session context without the facts that only the live host has.
pub fn snapshot(facts: Facts<'_>) -> SessionContext {
    let Facts {
        sid,
        channel,
        root,
        parent,
        scope: (turn, iter),
        goal,
    } = facts;
    let at_least_one = |position: i64| u64::try_from(position).unwrap_or_default().max(1);
    let turn = at_least_one(turn);
    let scope = Position {
        turn,
        iter: at_least_one(iter),
        next_form: 1,
    };
    let interactive = interactive(channel, parent.is_some());
    let (role, leader) = parent
        .as_ref()
        .map_or((SessionRole::Leader, sid), |parent| {
            (SessionRole::Subagent, parent.leader)
        });
    let agent = SessionAgent {
        parent_id: parent.as_ref().map(|parent| parent.id.into()),
        team_id: parent.as_ref().map(|parent| parent.team.into()),
        ..SessionAgent::new(role, sid.into(), leader.into(), interactive)
    };
    let is_open = |goal: &&SessionGoal| match goal.status {
        GoalStatus::Active
        | GoalStatus::Blocked
        | GoalStatus::Paused
        | GoalStatus::BudgetLimited => true,
        GoalStatus::Complete | GoalStatus::Cleared => false,
    };
    SessionContext {
        session_root: root.map(str::to_owned),
        session_goal_objective: goal.filter(is_open).map(|goal| goal.objective.clone()),
        ..SessionContext::new(
            sid.into(),
            turn,
            scope,
            agent,
            goal.map(|goal| goal.status),
            Vec::new(),
            BTreeMap::new(),
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn facts(channel: &str) -> Facts<'_> {
        Facts {
            sid: "session",
            channel,
            root: None,
            parent: None,
            scope: (1, 1),
            goal: None,
        }
    }

    #[test]
    fn only_interactive_leaders_get_updates() {
        for (channel, expected) in [
            ("web", true),
            ("tui", true),
            ("api", false),
            ("cli", false),
            ("automation", false),
        ] {
            let agent = snapshot(facts(channel)).session_agent;
            assert_eq!(agent.interactive, expected, "{channel}");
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
        let child = |goal| Facts {
            parent: Some(Parent {
                leader: "leader",
                id: "parent",
                team: "team",
            }),
            goal: Some(goal),
            ..facts("web")
        };
        let value = snapshot(child(&goal));
        assert_eq!(value.session_goal_status, Some(GoalStatus::Active));
        assert_eq!(value.session_goal_objective.as_deref(), Some("Ship it"));
        assert_eq!(
            json!(value.session_agent),
            json!({
                "session_id":"session", "interactive":false, "role":"subagent",
                "leader_id":"leader", "parent_id":"parent", "team_id":"team"
            })
        );
        let done = SessionGoal {
            status: GoalStatus::Complete,
            ..goal.clone()
        };
        let value = snapshot(child(&done));
        assert_eq!(value.session_goal_status, Some(GoalStatus::Complete));
        assert_eq!(value.session_goal_objective, None);
    }

    #[test]
    fn a_new_session_has_its_first_place_and_no_unknown_fact() {
        let value = json!(snapshot(Facts {
            root: Some("/demo"),
            scope: (0, 3),
            ..facts("cli")
        }));
        vis_testkit::validate_schema("gateway", "session_context", &value).unwrap();
        assert_eq!(
            value,
            json!({
                "session_id": "session",
                "session_turn": 1,
                "session_scope": {"turn": 1, "iter": 3, "next_form": 1},
                "session_root": "/demo",
                "session_agent": {
                    "session_id": "session",
                    "leader_id": "session",
                    "role": "leader",
                    "interactive": false
                },
                "session_goal_status": null,
                "session_apps": [],
                "session_shells": {}
            })
        );
    }
}
