//! View snapshots are browser metadata, not generation-27 rows.
use super::{SqliteStore, statement, text};
use serde_json::{Value, json};
use vis_core::{
    store::{StoreError::Failed, StoreResult},
    views::ViewRecord,
};

fn table() -> Value {
    statement(
        "CREATE TABLE IF NOT EXISTS view_snapshot (scope TEXT NOT NULL,id TEXT NOT NULL,row TEXT NOT NULL,PRIMARY KEY(scope,id))",
        json!([]),
    )
}

pub(super) async fn read(
    store: &SqliteStore,
    sid: Option<String>,
    id: Option<String>,
) -> StoreResult<Vec<ViewRecord>> {
    let rows = store.sidecar(&[table(), statement("SELECT row FROM view_snapshot WHERE scope=?1 AND (?2 IS NULL OR id=?2) ORDER BY id",
        json!([sid.as_deref().unwrap_or_default(), id]))]).await?;
    rows[1]
        .as_array()
        .ok_or(Failed)?
        .iter()
        .map(|row| {
            let record: ViewRecord =
                serde_json::from_str(&text(row, "row")?).map_err(|_| Failed)?;
            if record.view["session_id"].as_str() != sid.as_deref()
                || id.as_deref().is_some_and(|id| record.view["id"] != id)
            {
                return Err(Failed);
            }
            Ok(record)
        })
        .collect()
}

pub(super) async fn put(store: &SqliteStore, row: ViewRecord) -> StoreResult<()> {
    let scope = row.view["session_id"].as_str().unwrap_or_default();
    let id = row.view["id"].as_str().ok_or(Failed)?;
    let encoded = serde_json::to_string(&row).map_err(|_| Failed)?;
    store.sidecar(&[table(), statement("INSERT INTO view_snapshot VALUES(?1,?2,?3) ON CONFLICT(scope,id) DO UPDATE SET row=excluded.row",
        json!([scope,id,encoded]))]).await?;
    Ok(())
}
