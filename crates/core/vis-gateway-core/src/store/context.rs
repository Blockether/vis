//! Public session context from trusted host and saved session facts.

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
    pub saved: Option<&'a Value>,
}

#[derive(Debug)]
pub struct Parent<'a> {
    pub leader: &'a str,
    pub id: &'a str,
    pub team: &'a str,
}

const SAVED_FIELDS: &[&str] = &[
    "session_access",
    "session_env",
    "session_symbols",
    "session_council",
    "session_shells",
    "session_utilization",
    "session_omitted_images",
];

pub fn snapshot(input: Snapshot<'_>) -> Value {
    let Snapshot {
        sid,
        channel,
        root,
        vcs_kind,
        parent,
        scope: (turn, iter),
        goal,
        saved,
    } = input;
    let mut fields = serde_json::Map::new();
    if let Some(saved) = saved.and_then(Value::as_object) {
        for &key in SAVED_FIELDS {
            if let Some(value) = saved.get(key) {
                fields.insert(key.into(), value.clone());
            }
        }
    }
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
    let mut agent = json!({"session_id":sid,"leader_id":sid,"role":"leader",
        "interactive":channel != "cli"});
    if let Some(parent) = parent {
        agent["leader_id"] = json!(parent.leader);
        agent["parent_id"] = json!(parent.id);
        agent["team_id"] = json!(parent.team);
        agent["role"] = json!("subagent");
    }
    fields.insert("session_agent".into(), agent);
    fields.insert(
        "session_goal_status".into(),
        goal.and_then(|g| g.get("status"))
            .cloned()
            .unwrap_or(Value::Null),
    );
    if let Some(goal) = goal
        && matches!(
            goal["status"].as_str(),
            Some("active" | "blocked" | "paused" | "budget_limited")
        )
    {
        fields.insert("session_goal_objective".into(), goal["objective"].clone());
    }
    for key in ["session_symbols", "session_extension_context"] {
        fields.entry(key).or_insert_with(|| json!({}));
    }
    Value::Object(fields)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn context_only_exposes_public_saved_fields() {
        let saved = json!({"internal_access_token":"private", "session_turn":55, "session_routing":{"temperature":0.5}});
        let value = snapshot(Snapshot {
            sid: "session",
            channel: "cli",
            root: Some("/demo"),
            vcs_kind: Some("git"),
            parent: None,
            scope: (0, 3),
            goal: None,
            saved: Some(&saved),
        });
        assert!(value.get("internal_access_token").is_none());
        assert_eq!(value["session_root"], "/demo");
        assert_eq!(value["session_vc"], json!({"kind":"git"}));
        assert_eq!(
            value["session_scope"],
            json!({"turn":1,"iter":3,"next_form":1})
        );
        assert_eq!(value["session_agent"]["interactive"], false);
        assert!(value["session_agent"].get("routing_locked").is_none());
        assert!(value.get("session_routing").is_none());
    }
}
