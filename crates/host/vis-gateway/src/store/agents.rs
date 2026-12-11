use super::{NativeStore, db};
use serde_json::Value;
use vis_core::{agents::NewAgent, store::StoreFuture};

fn optional(agent: Option<db::Agent>) -> db::Result<Option<Value>> {
    agent
        .map(|agent| serde_json::to_value(agent).map_err(Into::into))
        .transpose()
}

pub(super) fn get(store: &NativeStore, id: String) -> StoreFuture<'_, Option<Value>> {
    store.call(move |w| optional(w.db.agent_info(&id)?))
}

pub(super) fn display_rows(db: &dyn db::Store, agents: Vec<db::Agent>) -> db::Result<Vec<Value>> {
    let ids = agents
        .iter()
        .map(|a| a.session_id.clone())
        .collect::<Vec<_>>();
    let mut notes = db.agent_latest_notes(&ids)?;
    agents
        .into_iter()
        .map(|agent| {
            let note = notes.remove(&agent.session_id);
            let mut row = serde_json::to_value(agent)?;
            if let Some(note) = note {
                row["note"] = note.into();
            }
            Ok(row)
        })
        .collect()
}

pub(super) fn list(store: &NativeStore, leader: String) -> StoreFuture<'_, Vec<Value>> {
    store.call(move |w| display_rows(&*w.db, w.db.agent_list(Some(&leader))?))
}

/// The stored clock of each team of `leader`, in the `team_clock` wire shape.
pub(super) fn clocks(store: &NativeStore, leader: String) -> StoreFuture<'_, Vec<Value>> {
    store.call(move |w| {
        w.db.team_clocks(&leader)?
            .into_iter()
            .map(|(turn, clock)| {
                let mut row = serde_json::to_value(clock)?;
                if let Some(fields) = row.as_object_mut() {
                    fields.insert("turn_id".into(), Value::String(turn));
                }
                Ok(row)
            })
            .collect()
    })
}

pub(super) fn create(store: &NativeStore, input: NewAgent) -> StoreFuture<'_, Value> {
    store.call(move |w| {
        let input = db::AgentCreate {
            id: input.id,
            state_id: input.state_id,
            parent: input.parent,
            turn: input.turn,
            task: input.task,
            session_title: input.session_title,
            title: input.title,
            role: input.role,
            status: input.status,
            model: input.model,
            provider: input.provider,
            budget: input.budget,
            inherited_turns: input.inherited_turns,
            files: input.files,
            allowed: input.allowed,
            fallback: input.fallback,
            key: input.key,
            fingerprint: input.fingerprint,
            // Alternate turn owners may still submit the full canonical message array.
            checkpoint: if input.checkpoint.is_array() {
                crate::turns::project_agent_checkpoint(input.checkpoint)
                    .ok_or(db::Error::Invalid("Invalid parent checkpoint."))?
            } else {
                input.checkpoint
            },
            created_at: input.created_at,
            after: input.after,
        };
        Ok(serde_json::to_value(w.db.agent_create(&input)?)?)
    })
}

pub(super) fn extend(store: &NativeStore, id: String, n: i64) -> StoreFuture<'_, Option<Value>> {
    store.call(move |w| optional(w.db.agent_extend_budget(&id, n)?))
}

pub(super) fn patch(
    store: &NativeStore,
    id: String,
    patch: Value,
) -> StoreFuture<'_, Option<Value>> {
    store.call(move |w| optional(w.db.agent_update(&id, &serde_json::from_value(patch)?)?))
}

pub(super) fn resume(
    store: &NativeStore,
    id: String,
    turns: i64,
    at: i64,
) -> StoreFuture<'_, Option<Value>> {
    store.call(move |w| optional(w.db.agent_resume(&id, turns, at)?))
}
