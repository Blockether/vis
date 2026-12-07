//! Read browser session context without a worker or model.

use super::{SqliteStore, statement};
use crate::sql;
use serde_json::{Value, json};
use vis_core::store::{
    Store, StoreError, StoreResult,
    context::{Parent, Snapshot, Workspace, snapshot},
};

pub(super) async fn read(store: &SqliteStore, sid: String) -> StoreResult<Option<Value>> {
    let Some(facts) = store.session_get(sid.clone()).await? else {
        return Ok(None);
    };
    let query = format!("{} SELECT q.position,ts.llm_root_provider AS provider,ts.llm_root_model AS model,
        (SELECT max(i.position) FROM session_turn_iteration i WHERE i.session_turn_state_id=ts.id) AS iteration
        FROM chain c JOIN session_turn_soul q ON q.session_state_id=c.id {}
        ORDER BY c.depth,q.position DESC,q.created_at DESC LIMIT 1", sql::CHAIN, sql::TURN_JOIN);
    let values = store
        .queries(&[
            statement(&query, json!([sid])),
            statement(sql::LATEST_STATE, json!([sid])),
        ])
        .await?;
    let last = &values[0][0];
    let child = store.agent_get(sid.clone()).await?;
    let parent = if let Some(child) = child.as_ref() {
        Some(Parent {
            leader: child["leader_id"].as_str().ok_or(StoreError::Failed)?,
            id: child["parent_id"].as_str().ok_or(StoreError::Failed)?,
            team: child["team_id"].as_str().ok_or(StoreError::Failed)?,
        })
    } else {
        None
    };
    let goal = facts.session.goal.as_ref();
    let mut saved = json!({"session_env":{"host":{"type":"browser"}}});
    if let Some(goal) = goal.filter(|g| {
        matches!(
            g["status"].as_str(),
            Some("active" | "paused" | "blocked" | "budget_limited")
        )
    }) {
        saved["session_goal_objective"] = goal["objective"].clone();
    }
    let routed = last["provider"]
        .as_str()
        .zip(last["model"].as_str())
        .or_else(|| {
            facts
                .session
                .provider
                .as_deref()
                .zip(facts.session.model.as_deref())
        });
    Ok(Some(snapshot(Snapshot {
        sid: &sid,
        channel: &facts.session.channel,
        state_id: values[1][0]["id"].as_str(),
        workspace: facts.workspace.as_ref().map(|w| Workspace {
            id: &w.id,
            root: &w.root,
            label: w.label.as_deref(),
        }),
        vcs_kind: Some("none"),
        parent,
        routing_locked: facts.is_routing_locked,
        routed,
        scope: (
            last["position"].as_i64().unwrap_or(1),
            last["iteration"].as_i64().unwrap_or(1),
        ),
        goal,
        saved: Some(&saved),
    })))
}
