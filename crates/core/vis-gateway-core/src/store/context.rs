//! Public session context from host and session facts.

use serde_json::{Value, json};

#[derive(Debug)]
pub struct Snapshot<'a> {
    pub sid: &'a str,
    pub channel: &'a str,
    /// The session root as the model sees it.
    pub root: Option<&'a str>,
    pub vcs_kind: Option<&'a str>,
    pub parent: Option<Parent<'a>>,
    pub scope: (i64, i64),
    pub goal: Option<&'a Value>,
}

#[derive(Debug)]
pub struct Parent<'a> {
    pub leader: &'a str,
    pub id: &'a str,
    pub team: &'a str,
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
    agent.insert("interactive".into(), json!(channel != "cli"));
    if let Some(parent) = parent {
        agent.insert("leader_id".into(), json!(parent.leader));
        agent.insert("parent_id".into(), json!(parent.id));
        agent.insert("team_id".into(), json!(parent.team));
        agent.insert("role".into(), json!("subagent"));
    }
    fields.insert("session_agent".into(), Value::Object(agent));
    let status = goal.and_then(|g| g.get("status"));
    fields.insert(
        "session_goal_status".into(),
        status.cloned().unwrap_or(Value::Null),
    );
    if let Some(goal) = goal
        && matches!(
            status.and_then(Value::as_str),
            Some("active" | "blocked" | "paused" | "budget_limited")
        )
    {
        fields.insert(
            "session_goal_objective".into(),
            goal.get("objective").cloned().unwrap_or(Value::Null),
        );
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
    fn child_snapshot_keeps_a_null_objective_when_active_goal_lacks_one() {
        let value = snapshot(Snapshot {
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
            goal: Some(&json!({"status":"active"})),
        });
        assert_eq!(value.get("session_goal_objective"), Some(&Value::Null));
        assert_eq!(
            value.get("session_agent"),
            Some(&json!({
                "session_id":"child", "interactive":true, "role":"subagent",
                "leader_id":"leader", "parent_id":"parent", "team_id":"team"
            }))
        );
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
