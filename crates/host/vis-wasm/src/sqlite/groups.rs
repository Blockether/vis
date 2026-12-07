//! Group writes change stored sessions, not local workspaces.
use super::{SqliteStore, array, group, sql, statement, text};
use crate::ports::{BrowserClock, BrowserRandom};
use serde_json::json;
use vis_core::{
    ports::{Clock, Random},
    store::{Group, GroupDeletion, GroupPatch, StoreError::Failed, StoreResult},
};

pub(super) async fn create(
    store: &SqliteStore,
    project: String,
    name: String,
    color: Option<String>,
) -> StoreResult<Group> {
    let id = BrowserRandom.uuid().ok_or(Failed)?;
    let rows = store
        .queries(&[
            statement(
                "INSERT INTO session_group(id,project_id,name,color,created_at)
            VALUES(?1,?2,?3,coalesce(?4,'slate'),?5)",
                json!([id, project, name, color, BrowserClock.wall_ms()]),
            ),
            statement(&sql::group_get(), json!([id])),
        ])
        .await?;
    group(rows[1][0].clone())
}

pub(super) async fn patch(
    store: &SqliteStore,
    id: String,
    patch: GroupPatch,
) -> StoreResult<Option<Group>> {
    let rows = store
        .queries(&[
            statement(
                "UPDATE session_group SET name=coalesce(?2,name),color=coalesce(?3,color),
            archived_at=CASE WHEN ?4 IS NULL THEN archived_at WHEN ?4 THEN ?5 END WHERE id=?1",
                json!([
                    id,
                    patch.name,
                    patch.color,
                    patch.archived,
                    BrowserClock.wall_ms()
                ]),
            ),
            statement(&sql::group_get(), json!([id])),
        ])
        .await?;
    rows[1].get(0).cloned().map(group).transpose()
}

pub(super) async fn assign(
    store: &SqliteStore,
    session: &str,
    id: Option<String>,
) -> StoreResult<()> {
    if let Some(id) = id {
        store.query("WITH target AS (SELECT project_id FROM session_group WHERE id=?2)
            UPDATE session_soul SET group_id=?2,project_id=(SELECT project_id FROM target),
                project_position=CASE WHEN project_id=(SELECT project_id FROM target) THEN project_position
                    ELSE (SELECT coalesce(max(project_position)+1,0) FROM session_soul WHERE project_id=(SELECT project_id FROM target)) END
            WHERE id=?1 AND EXISTS(SELECT 1 FROM target)",json!([session,id])).await?;
    } else {
        store
            .query(
                "UPDATE session_soul SET group_id=NULL WHERE id=?1",
                json!([session]),
            )
            .await?;
    }
    Ok(())
}

pub(super) async fn delete(
    store: &SqliteStore,
    id: String,
    delete_sessions: bool,
) -> StoreResult<GroupDeletion> {
    let args = json!([id]);
    let mut batch = vec![statement(sql::GROUP_MEMBERS, args.clone())];
    if delete_sessions {
        batch.push(statement(
            "WITH RECURSIVE tree(id) AS (SELECT id FROM session_soul WHERE group_id=?1 UNION
                    SELECT s.id FROM tree t JOIN session_state st ON st.session_soul_id=t.id
                    JOIN session_soul s ON s.parent_state_id=st.id) SELECT id FROM tree",
            args.clone(),
        ));
        batch.push(statement(
            "DELETE FROM session_soul WHERE group_id=?1",
            args.clone(),
        ));
    }
    batch.push(statement("DELETE FROM session_group WHERE id=?1", args));
    let rows = store.queries(&batch).await?;
    let ids = |index: usize| -> StoreResult<Vec<String>> {
        array(&rows[index])?
            .iter()
            .map(|row| text(row, "id"))
            .collect()
    };
    let mut result = GroupDeletion {
        group_id: id,
        session_count: array(&rows[0])?.len(),
        ..Default::default()
    };
    if delete_sessions {
        result.deleted_session_ids = ids(1)?;
    } else {
        result.scattered_session_ids = ids(0)?;
    }
    Ok(result)
}
