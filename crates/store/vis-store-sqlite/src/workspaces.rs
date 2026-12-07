use crate::{Result, SqliteStore, new_id, now_ms, one, rows};
use rusqlite::{Row, params};
use serde::{Deserialize, Serialize};

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct Workspace {
    pub id: String,
    #[serde(rename = "type")]
    pub kind: String,
    pub repo_id: String,
    pub root: String,
    pub state: String,
    pub created_at: i64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub discarded_at: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub label: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub last_focused_at_ms: Option<i64>,
}

impl Workspace {
    pub(crate) fn row(r: &Row<'_>) -> rusqlite::Result<Self> {
        Ok(Self {
            id: r.get("id")?,
            kind: "workspace".into(),
            repo_id: r.get("repo_id")?,
            root: r.get("root")?,
            state: r.get("state")?,
            created_at: r.get("created_at")?,
            discarded_at: r.get("discarded_at")?,
            label: r.get("label")?,
            last_focused_at_ms: r.get("last_focused_at_ms")?,
        })
    }
}

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct NewWorkspace {
    pub id: Option<String>,
    pub repo_id: String,
    pub root: String,
    pub label: Option<String>,
    pub state: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct RepoFocus {
    pub workspace_id: String,
    pub updated_at_ms: i64,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct WorkspaceSessionState {
    pub id: String,
    pub session_soul_id: String,
    pub title: Option<String>,
    pub version: i64,
    pub workspace_id: String,
    pub created_at: i64,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct WorkspacePin {
    pub session_state_id: String,
    pub workspace_id: String,
}

impl SqliteStore {
    pub fn workspace_insert(&self, input: &NewWorkspace) -> Result<Workspace> {
        self.write(|db| {
            let id = input.id.clone().map_or_else(|| new_id(db), Ok)?;
            Ok(db.query_row(
                "INSERT INTO workspace (id,repo_id,root,label,state,created_at)
                VALUES (?1,?2,?3,?4,coalesce(?5,'active'),?6) RETURNING *",
                params![
                    id,
                    input.repo_id,
                    input.root,
                    input.label,
                    input.state,
                    now_ms()
                ],
                Workspace::row,
            )?)
        })
    }

    pub fn workspace_get(&self, id: &str) -> Result<Option<Workspace>> {
        self.read(|db| {
            one(
                db,
                "SELECT * FROM workspace WHERE id=?1",
                [id],
                Workspace::row,
            )
        })
    }

    pub fn workspace_list_by_repo(&self, repo: &str, states: &[String]) -> Result<Vec<Workspace>> {
        let filter = serde_json::to_string(states)?;
        self.read(|db| rows(db,"SELECT * FROM workspace WHERE repo_id=?1 AND
            (json_array_length(?2)=0 OR state IN (SELECT value FROM json_each(?2))) ORDER BY created_at DESC",params![repo,filter],Workspace::row))
    }

    pub fn workspace_for_session(&self, state: &str) -> Result<Option<Workspace>> {
        self.read(|db| one(db,"SELECT w.* FROM session_state s JOIN workspace w ON w.id=s.workspace_id WHERE s.id=?1",[state],Workspace::row))
    }

    /// Update the latest state and its project in the same transaction.
    pub fn session_change_root(&self, session: &str, root: &str) -> Result<()> {
        self.write(|db| {
            let Some(state) = one(db, crate::sql::LATEST_STATE, [session], |r| r.get::<_, String>(0))? else {
                return Ok(());
            };
            let current = one(db, "SELECT w.root FROM session_state s JOIN workspace w ON w.id=s.workspace_id WHERE s.id=?1", [&state], |r| r.get::<_, String>(0))?;
            if current.as_deref() == Some(root) { return Ok(()); }
            let id = new_id(db)?;
            db.execute("INSERT INTO workspace (id,repo_id,root,state,created_at)
                VALUES (?1,?2,?2,'active',?3)", params![id, root, now_ms()])?;
            db.execute("UPDATE session_state SET workspace_id=?2 WHERE id=?1", params![state,id])?;
            let project = one(db, "SELECT p.id FROM session_soul s LEFT JOIN project p
                ON p.owner_id=coalesce(s.owner_id,'local') AND p.workspace_root=?2
                WHERE s.id=?1 AND s.project_id IS NOT NULL", params![session,root], |r| r.get::<_, Option<String>>(0))?;
            if let Some(project) = project {
                crate::navigation::assign_project(db, session, project.as_deref())?;
            }
            Ok(())
        })
    }
}
