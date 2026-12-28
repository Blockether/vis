use super::{NativeStore, db};
use vis_contract::agents::{Agent, AgentCreate, AgentPatch, SpawnedAgent, TeamClock};
use vis_gateway_core::store::StoreFuture;

impl NativeStore {
    /// The JSON text of what a child knows of its parent.
    pub(crate) fn agent_checkpoint(&self, id: String) -> StoreFuture<'_, Option<String>> {
        #[cfg(test)]
        if self
            .fail_checkpoint_read
            .swap(false, std::sync::atomic::Ordering::Relaxed)
        {
            return self.call(|_| Err(db::Error::Closed));
        }
        self.call(move |w| w.db.agent_checkpoint(&id))
    }
}

pub(super) fn get(store: &NativeStore, id: String) -> StoreFuture<'_, Option<Agent>> {
    store.read_now(move |r| Ok(r.db.agent_info(&id)?.map(Into::into)))
}

/// The agents with the last prose of each as its note.
pub(super) fn with_notes(db: &dyn db::Store, rows: Vec<db::AgentRow>) -> db::Result<Vec<Agent>> {
    let ids: Vec<_> = rows.iter().map(|row| row.session_id.clone()).collect();
    let mut notes = db.agent_latest_notes(&ids)?;
    let agents = rows.into_iter().map(|row| {
        let note = notes.remove(&row.session_id);
        Agent { note, ..row.into() }
    });
    Ok(agents.collect())
}

pub(super) fn list(store: &NativeStore, leader: String) -> StoreFuture<'_, Vec<Agent>> {
    store.read(move |r| with_notes(r.db, r.db.agent_list(Some(&leader))?))
}

pub(super) fn members(store: &NativeStore, sessions: Vec<String>) -> StoreFuture<'_, Vec<Agent>> {
    store.read(move |r| {
        let agents = r.db.agents_of(&sessions)?;
        Ok(agents.into_iter().map(Into::into).collect())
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
        if crate::turns::is_history(&input.checkpoint) {
            input.checkpoint = crate::turns::project_agent_checkpoint(&input.checkpoint)
                .ok_or(db::Error::Invalid("Invalid parent checkpoint."))?;
        }
        // A child takes the folder and the owner of its parent.
        if let Some(parent) = w.session_page(&input.parent)? {
            let owner = parent.session.owner_id.as_deref();
            w.keep_apart(owner.unwrap_or(super::MAIN_OWNER), parent.root.as_deref())?;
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
