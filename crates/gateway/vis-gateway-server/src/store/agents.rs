use super::{NativeStore, db};
use serde_json::{Value, json};
use vis_contract::agents::{Agent, AgentCreate, AgentPatch, SpawnedAgent, TeamClock};
use vis_gateway_core::store::StoreFuture;

pub(super) fn get(store: &NativeStore, id: String) -> StoreFuture<'_, Option<Agent>> {
    store.read_now(move |r| Ok(r.db.agent_info(&id)?.map(Into::into)))
}

/// The agents with the last prose of each as its note.
fn with_notes(db: &dyn db::Store, rows: Vec<db::AgentRow>) -> db::Result<Vec<Agent>> {
    let ids: Vec<_> = rows.iter().map(|row| row.session_id.clone()).collect();
    let mut notes = db.agent_latest_notes(&ids)?;
    let agents = rows.into_iter().map(|row| {
        let note = notes.remove(&row.session_id);
        Agent { note, ..row.into() }
    });
    Ok(agents.collect())
}

/// The agents in the wire form of a transcript.
pub(super) fn display_rows(
    db: &dyn db::Store,
    agents: Vec<db::AgentRow>,
) -> db::Result<Vec<Value>> {
    let agents = with_notes(db, agents)?.into_iter();
    Ok(agents.map(|agent| json!(agent)).collect())
}

pub(super) fn list(store: &NativeStore, leader: String) -> StoreFuture<'_, Vec<Agent>> {
    store.read(move |r| with_notes(r.db, r.db.agent_list(Some(&leader))?))
}

pub(super) fn members(store: &NativeStore, sessions: Vec<String>) -> StoreFuture<'_, Vec<Agent>> {
    store.read(move |r| {
        let pages = r.db.session_page_facts(&sessions)?.into_values();
        Ok(pages
            .filter_map(|page| page.agent.map(Into::into))
            .collect())
    })
}

pub(super) fn spawned(
    store: &NativeStore,
    parent: String,
    key: String,
) -> StoreFuture<'_, Option<SpawnedAgent>> {
    store.read_now(move |r| Ok(r.db.agent_spawned(&parent, &key)?.map(Into::into)))
}

/// The stored clock of each team of `leader`.
pub(super) fn clocks(store: &NativeStore, leader: String) -> StoreFuture<'_, Vec<TeamClock>> {
    store.read_now(move |r| Ok(r.db.team_clocks(&leader)?.into_values().collect()))
}

pub(super) fn create(store: &NativeStore, mut input: AgentCreate) -> StoreFuture<'_, SpawnedAgent> {
    store.call(move |w| {
        // Alternate turn owners may still submit the full canonical message array.
        if input.checkpoint.is_array() {
            input.checkpoint = crate::turns::project_agent_checkpoint(input.checkpoint.take())
                .ok_or(db::Error::Invalid("Invalid parent checkpoint."))?;
        }
        Ok(w.db.agent_create(&input)?.into())
    })
}

pub(super) fn patch(
    store: &NativeStore,
    id: String,
    patch: AgentPatch,
) -> StoreFuture<'_, Option<Agent>> {
    store.call(move |w| Ok(w.db.agent_update(&id, &patch)?.map(Into::into)))
}

pub(super) fn resume(
    store: &NativeStore,
    id: String,
    turns: u64,
    at: u64,
) -> StoreFuture<'_, Option<Agent>> {
    store.call(move |w| Ok(w.db.agent_resume(&id, turns, at)?.map(Into::into)))
}
