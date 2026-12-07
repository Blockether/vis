//! Public session context from trusted host and saved session facts.

use serde_json::{Value, json};

#[derive(Debug)]
pub struct Snapshot<'a> {
    pub sid: &'a str,
    pub channel: &'a str,
    pub state_id: Option<&'a str>,
    pub workspace: Option<Workspace<'a>>,
    pub vcs_kind: Option<&'a str>,
    pub parent: Option<Parent<'a>>,
    pub routing_locked: bool,
    pub routed: Option<(&'a str, &'a str)>,
    pub scope: (i64, i64),
    pub goal: Option<&'a Value>,
    pub saved: Option<&'a Value>,
}

#[derive(Debug)]
pub struct Workspace<'a> {
    pub id: &'a str,
    pub root: &'a str,
    pub label: Option<&'a str>,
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
    "session_routing",
    "session_symbols",
    "session_council",
    "session_goal_objective",
    "session_apps",
    "session_extension_context",
    "session_utilization",
];

pub fn snapshot(input: Snapshot<'_>) -> Value {
    let Snapshot {
        sid,
        channel,
        state_id,
        workspace,
        vcs_kind,
        parent,
        routing_locked,
        routed,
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
    let mut work = json!({});
    if let Some(Workspace { id, root, label }) = workspace {
        work = json!({"id":id,"root":root,"session_id":sid,"session_state_id":state_id});
        if let Some(label) = label {
            work["label"] = json!(label);
        }
        if let Some(kind) = vcs_kind {
            work["vcs_kind"] = json!(kind);
        }
    }
    fields.insert("session_workspace".into(), work);
    let mut agent = json!({"session_id":sid,"leader_id":sid,"role":"leader",
        "interactive":channel != "cli", "routing_locked":routing_locked});
    if let Some(parent) = parent {
        agent["leader_id"] = json!(parent.leader);
        agent["parent_id"] = json!(parent.id);
        agent["team_id"] = json!(parent.team);
        agent["role"] = json!("subagent");
    }
    fields.insert("session_agent".into(), agent);
    if let Some((provider, model)) = routed {
        let route = fields.entry("session_routing").or_insert_with(|| json!({}));
        if !route.is_object() {
            *route = json!({});
        }
        route["provider"] = json!(provider);
        route["model"] = json!(model);
    }
    fields.insert(
        "session_goal_status".into(),
        goal.and_then(|g| g.get("status"))
            .cloned()
            .unwrap_or(Value::Null),
    );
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
            state_id: None,
            workspace: Some(Workspace {
                id: "work",
                root: "/demo",
                label: Some("Demo"),
            }),
            vcs_kind: Some("git"),
            parent: None,
            routing_locked: true,
            routed: Some(("demo", "chat")),
            scope: (0, 3),
            goal: None,
            saved: Some(&saved),
        });
        assert!(value.get("internal_access_token").is_none());
        assert_eq!(
            value["session_workspace"],
            json!({"id":"work","root":"/demo","label":"Demo","session_id":"session",
                "session_state_id":null,"vcs_kind":"git"})
        );
        assert_eq!(
            value["session_scope"],
            json!({"turn":1,"iter":3,"next_form":1})
        );
        assert_eq!(value["session_agent"]["interactive"], false);
        assert_eq!(value["session_agent"]["routing_locked"], true);
        assert_eq!(
            value["session_routing"],
            json!({"provider":"demo","model":"chat","temperature":0.5})
        );
    }
}
