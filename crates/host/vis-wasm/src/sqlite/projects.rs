//! Project edits use virtual roots and one SQLite transaction.
use super::{SqliteStore, integer, project, sql, statement, text};
use crate::ports::{BrowserClock, BrowserRandom};
use serde_json::json;
use vis_core::{
    ports::{Clock, Random},
    store::{NewProject, Project, ProjectPatch, StoreError::Failed, StoreResult},
};

pub(super) async fn create(store: &SqliteStore, input: NewProject) -> StoreResult<Project> {
    let id = BrowserRandom.uuid().ok_or(Failed)?;
    store
        .queries(&[
            statement(
                sql::CREATE_PROJECT,
                json!([
                    id,
                    input.owner_id,
                    input.name,
                    input.color,
                    null,
                    input.workspace_root,
                    BrowserClock.wall_ms()
                ]),
            ),
            statement(&sql::project_get(), json!([id])),
        ])
        .await?
        .get_mut(1)
        .and_then(|rows| rows.get_mut(0))
        .map(|row| project(row.take()))
        .ok_or(Failed)?
}

pub(super) async fn patch(
    store: &SqliteStore,
    id: String,
    patch: ProjectPatch,
) -> StoreResult<Option<Project>> {
    let now = BrowserClock.wall_ms();
    let mut batch = Vec::new();
    if let Some(root) = &patch.workspace_root {
        let values = json!([id, root, vis_codec::etag::sha256_hex(root.as_bytes())]);
        batch.push(statement(
            "UPDATE workspace SET root=?2,repo_id=?3 WHERE root<>?2 AND root=(SELECT workspace_root FROM project WHERE id=?1)",
            values,
        ));
        batch.push(statement(
            "DELETE FROM automation WHERE owner_root=?2 AND (owner_extension,owner_key) IN
                (SELECT owner_extension,owner_key FROM automation WHERE owner_root=(SELECT workspace_root FROM project WHERE id=?1) AND owner_root<>?2)",
            json!([id,root]),
        ));
        batch.push(statement(
            "UPDATE automation SET owner_root=?2,definition=json_set(definition,'$.target.root',?2),updated_at=max(?3,updated_at+1)
                WHERE owner_root<>?2 AND owner_root=(SELECT workspace_root FROM project WHERE id=?1)",
            json!([id,root,now]),
        ));
    }
    batch.extend([
        statement(
            "UPDATE project SET name=coalesce(?2,name),color=CASE WHEN ?3 THEN ?4 ELSE color END,
             position=coalesce(?5,position),archived_at=CASE WHEN ?6 IS NULL THEN archived_at WHEN ?6 THEN ?7 END,
             workspace_root=coalesce(?8,workspace_root) WHERE id=?1",
            json!([id,patch.name,patch.color.is_some(),patch.color.flatten(),patch.position,patch.archived,now,patch.workspace_root]),
        ),
        statement(&sql::project_get(), json!([id])),
    ]);
    store
        .queries(&batch)
        .await?
        .as_array_mut()
        .and_then(|sets| sets.last_mut())
        .and_then(|rows| rows.get_mut(0))
        .map(|row| project(row.take()))
        .transpose()
}

pub(super) async fn delete(store: &SqliteStore, id: String) -> StoreResult<()> {
    store.queries(&[
        statement("DELETE FROM automation WHERE owner_root=(SELECT workspace_root FROM project WHERE id=?1)", json!([id])),
        statement("DELETE FROM project WHERE id=?1",json!([id])),
    ]).await?;
    Ok(())
}

pub(super) async fn members(store: &SqliteStore, id: String) -> StoreResult<Vec<String>> {
    store.query("SELECT id FROM session_soul WHERE project_id=?1 ORDER BY project_position,created_at DESC", json!([id])).await?
        .iter().map(|row| text(row,"id")).collect()
}

pub(super) async fn reorder(
    store: &SqliteStore,
    id: String,
    order: Vec<String>,
) -> StoreResult<usize> {
    let order = json!([id, json!(order).to_string()]);
    let rows = store.queries(&[
        // Adopt unassigned sessions only. Keep other projects unchanged.
        statement("WITH adopted AS MATERIALIZED (
            SELECT s.id,(SELECT coalesce(max(project_position)+1,0) FROM session_soul WHERE project_id=?1)+min(j.key) AS position
            FROM json_each(?2) j JOIN session_soul s ON s.id=j.value WHERE s.project_id IS NULL GROUP BY s.id
          ) UPDATE session_soul SET project_id=?1,project_position=(SELECT position FROM adopted WHERE id=session_soul.id)
            WHERE id IN (SELECT id FROM adopted)", order.clone()),
        // Move every position to a distinct negative slot before writing any final position.
        statement("WITH wanted AS (SELECT value AS id,min(key) AS pos FROM json_each(?2) GROUP BY value),
          ranked AS MATERIALIZED (SELECT s.id,-row_number() OVER (ORDER BY w.pos IS NULL,w.pos,s.project_position,s.created_at DESC) AS position
            FROM session_soul s LEFT JOIN wanted w ON w.id=s.id WHERE s.project_id=?1)
          UPDATE session_soul SET project_position=(SELECT position FROM ranked WHERE id=session_soul.id) WHERE project_id=?1", order),
        statement("UPDATE session_soul SET project_position=-project_position-1 WHERE project_id=?1",json!([id])),
        statement("SELECT count(*) AS count FROM session_soul WHERE project_id=?1",json!([id])),
    ]).await?;
    usize::try_from(integer(&rows[3][0], "count")?).map_err(|_| Failed)
}
