use crate::{Result, SqliteStore, new_id, now_ms, one};
use rusqlite::{Connection, params};
use vis_store::SessionStateId;

/// Add the root row of a new session state and return its ID.
pub(crate) fn insert_root(db: &Connection, root: &str) -> Result<String> {
    let id = new_id(db)?;
    crate::execute_cached(
        db,
        "INSERT INTO session_root (id,root,created_at) VALUES (?1,?2,?3)",
        params![id, root, now_ms()],
    )?;
    Ok(id)
}

impl SqliteStore {
    /// The root directory of one session state.
    pub(crate) fn state_root(&self, state: &SessionStateId) -> vis_store::Result<Option<String>> {
        self.read(|db| {
            one(
                db,
                "SELECT r.root FROM session_state s JOIN session_root r ON r.id=s.root_id WHERE s.id=?1",
                [state.as_str()],
                |r| r.get(0),
            )
        })
    }

    /// Update the latest state and its project in the same transaction.
    pub(crate) fn session_change_root(&self, session: &str, root: &str) -> vis_store::Result<()> {
        #[cfg(feature = "authority")]
        let _tree = self
            .session_tree()?
            .read()
            .map_err(|_| crate::Error::Closed)?;
        #[cfg(feature = "authority")]
        let gate = self.session_gate(session)?;
        #[cfg(feature = "authority")]
        let _change = crate::steering::changing(&gate)?;
        self.write_session_metadata(session, |db| {
            let Some(state) = one(db, crate::sql::LATEST_STATE, [session], |r| r.get::<_, String>(0))? else {
                return Ok(());
            };
            let current = one(db, "SELECT r.root FROM session_state s JOIN session_root r ON r.id=s.root_id WHERE s.id=?1", [&state], |r| r.get::<_, String>(0))?;
            if current.as_deref() == Some(root) { return Ok(()); }
            // A member stays in the folders of the own projects.
            let is_closed = one(db, "SELECT coalesce(s.owner_id,'local')<>'local' AND NOT EXISTS(SELECT 1 FROM project p
                WHERE p.owner_id=s.owner_id AND p.root=?2 AND p.archived_at IS NULL) FROM session_soul s WHERE s.id=?1",
                params![session,root], |r| r.get::<_, bool>(0))?;
            if is_closed == Some(true) {
                return Err(crate::Error::Invalid("A member session stays in the folder of its project."));
            }
            #[cfg(feature="authority")]
            self.invalidate_assignment(session)?;
            // The old row stays as the root history of the session.
            let id = insert_root(db, root)?;
            crate::execute_cached(db, "UPDATE session_state SET root_id=?2 WHERE id=?1", params![state.as_str(),id])?;
            let project = one(db, "SELECT p.id FROM session_soul s LEFT JOIN project p
                ON p.owner_id=coalesce(s.owner_id,'local') AND p.root=?2
                WHERE s.id=?1 AND s.project_id IS NOT NULL", params![session,root], |r| r.get::<_, Option<String>>(0))?;
            if let Some(project) = project {
                crate::navigation::assign_project(db, session, project.as_deref())?;
            }
            Ok(())
        })
    }
}
