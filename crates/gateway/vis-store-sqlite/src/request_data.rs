//! The prompt cache of a session, until it expires.
use crate::{Result, execute_cached, now_ms, one};
use rusqlite::{Connection, params};
use vis_store::SessionStateId;

const CACHE_BATCH: usize = 4;

pub(crate) fn prompt_cache_at(
    db: &Connection,
    state: &SessionStateId,
    now: i64,
) -> Result<Option<String>> {
    Ok(one(
        db,
        "SELECT prompt_cache_state FROM session_state WHERE id=?1 AND prompt_cache_expires_at>?2",
        params![state.as_str(), now],
        |r| r.get(0),
    )?
    .flatten())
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

pub(crate) fn maintain(db: &Connection) -> Result<bool> {
    Ok(sweep_cache(db, now_ms(), CACHE_BATCH)? == CACHE_BATCH)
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
            db.session_set_prompt_cache(&state, "{}", created + 11)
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
