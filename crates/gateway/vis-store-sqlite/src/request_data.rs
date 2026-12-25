//! Keep only the request data used by usage views and trajectory exports.
use crate::{Error, Result, execute_cached, now_ms, one, payload};
use rusqlite::{Connection, params};
use serde_json::Value;
use vis_store::SessionStateId;

const HEALTH_BATCH: i64 = 32;
const CACHE_BATCH: usize = 4;

pub(crate) fn install(db: &Connection) -> Result<()> {
    if one(
        db,
        "SELECT 1 FROM sqlite_schema WHERE name='trg_request_health_retention' AND instr(sql,'fold_events')>0",
        [],
        |r| r.get::<_, i64>(0),
    )?
    .is_none()
    {
        let ddl = crate::schema::schema()?;
        let (retention, _) = ddl
            .split_once("-- Begin request health retention.")
            .and_then(|(_, tail)| tail.split_once("-- End request health retention."))
            .ok_or(Error::Invalid("Missing request health retention schema."))?;
        db.execute_batch("DROP TRIGGER IF EXISTS trg_request_health_retention")?;
        db.execute_batch(retention)?;
    }
    Ok(())
}

pub(crate) fn prompt_cache_at(
    db: &Connection,
    state: &SessionStateId,
    now: i64,
) -> Result<Option<Value>> {
    let bytes = one(
        db,
        "SELECT prompt_cache_state FROM session_state WHERE id=?1 AND prompt_cache_expires_at>?2",
        params![state.as_str(), now],
        |r| r.get::<_, Option<String>>(0),
    )?
    .flatten();
    bytes.as_deref().map(payload::json).transpose()
}

fn sweep_cache(db: &Connection, now: i64, limit: usize) -> Result<usize> {
    execute_cached(
        db,
        "UPDATE session_state SET prompt_cache_state=NULL,prompt_cache_expires_at=NULL
         WHERE rowid IN (SELECT rowid FROM session_state INDEXED BY idx_session_state_prompt_cache_expiry
             WHERE prompt_cache_state IS NOT NULL AND prompt_cache_expires_at<=?1
             ORDER BY prompt_cache_expires_at LIMIT ?2)",
        params![now, limit],
    )
}

fn sweep_health(db: &Connection, limit: i64) -> Result<bool> {
    let Some(after) = one(
        db,
        "SELECT last_rowid FROM request_health_sweep WHERE id=1",
        [],
        |r| r.get(0),
    )?
    .unwrap_or(Some(0i64)) else {
        return Ok(false);
    };
    // Limit rows visited, not matches: a sparse table must not turn a tick into a full scan.
    let end: Option<i64> = db
        .prepare_cached(
            "SELECT max(rowid) FROM (SELECT rowid FROM session_turn_iteration
         WHERE rowid>?1 ORDER BY rowid LIMIT ?2)",
        )?
        .query_row(params![after, limit], |r| r.get(0))?;
    if let Some(end) = end {
        execute_cached(
            db,
            "WITH compact AS MATERIALIZED (
                SELECT rowid, CASE WHEN json_valid(request_health) THEN
                  NULLIF(json_patch('{}', json_object(
                    'cache-warms', CASE WHEN json_array_length(request_health, '$.\"cache-warms\"') > 0 THEN json_extract(request_health, '$.\"cache-warms\"') END,
                    'fold_events', CASE WHEN json_array_length(request_health, '$.fold_events') > 0 THEN json_extract(request_health, '$.fold_events') END
                  )), '{}') ELSE request_health END AS health
                FROM session_turn_iteration AS old
                WHERE rowid>?1 AND rowid<=?2 AND request_health IS NOT NULL
                  AND (coalesce(input_tokens, 0)<=0 OR EXISTS (
                    SELECT 1 FROM session_turn_iteration AS newer
                    WHERE newer.session_turn_state_id=old.session_turn_state_id
                      AND newer.position>old.position AND newer.input_tokens>0)))
             UPDATE session_turn_iteration AS i SET request_health=c.health FROM compact AS c
             WHERE i.rowid=c.rowid AND i.request_health IS NOT c.health",
            params![after, end],
        )?;
    }
    execute_cached(
        db,
        "INSERT INTO request_health_sweep VALUES (1,?1)
         ON CONFLICT(id) DO UPDATE SET last_rowid=excluded.last_rowid",
        [end],
    )?;
    Ok(end.is_some())
}

pub(crate) fn maintain(db: &Connection) -> Result<bool> {
    let more = sweep_health(db, HEALTH_BATCH)?;
    let expired = sweep_cache(db, now_ms(), CACHE_BATCH)?;
    Ok(more || expired == CACHE_BATCH)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::SqliteStore;
    use vis_store::{NewSession, SessionStore as _};

    #[test]
    fn expiry_sweep_has_the_same_inclusive_boundary_as_lookup() {
        let db = SqliteStore::memory().unwrap();
        let save = |created: i64| {
            let id = db
                .session_create(&NewSession {
                    root: "/work".into(),
                    ..Default::default()
                })
                .unwrap();
            let state = db.session_latest_state_id(&id).unwrap().unwrap();
            db.session_set_prompt_cache(&state, &serde_json::json!({}), created + 11)
                .unwrap();
            state
        };
        let (old, boundary, fresh) = (save(99), save(100), save(101));
        db.write(|sql| {
            assert!(prompt_cache_at(sql, &boundary, 110)?.is_some());
            assert!(prompt_cache_at(sql, &boundary, 111)?.is_none());
            assert_eq!(sweep_cache(sql, 111, 1)?, 1);
            let stored = |id: &SessionStateId| one(sql,
                "SELECT prompt_cache_state,prompt_cache_expires_at FROM session_state WHERE id=?1", [id.as_str()],
                |r| Ok((r.get::<_, Option<String>>(0)?, r.get::<_, Option<i64>>(1)?)),
            );
            assert_eq!(stored(&old)?, Some((None, None)));
            assert_eq!(stored(&boundary)?.unwrap().1, Some(111));
            assert_eq!(sweep_cache(sql, 111, 1)?, 1);
            assert_eq!(stored(&boundary)?, Some((None, None)));
            assert!(prompt_cache_at(sql, &fresh, 111)?.is_some());
            assert_eq!(sweep_cache(sql, 111, 1)?, 0);
            Ok(())
        }).unwrap();
    }
}
