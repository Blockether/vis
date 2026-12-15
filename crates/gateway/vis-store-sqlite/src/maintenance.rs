use crate::{Result, attachments, fts_rebuild, one};
use rusqlite::{Connection, TransactionBehavior};

// The remaining indexes have the same columns (or the same leading columns
// for the two aggregate indexes). Leave other partial and expression indexes.
const REDUNDANT: &str = "SELECT name FROM sqlite_schema WHERE type='index' AND name IN (
    'idx_session_turn_iteration_session_turn_state', 'idx_attachment_iteration',
    'idx_session_soul_project', 'idx_session_state_soul', 'idx_session_turn_soul_state',
    'idx_session_turn_state_soul', 'idx_extension_aggregate_ext_kind',
    'idx_extension_aggregate_ext_key'
) LIMIT 1";

pub(crate) fn step(
    db: &mut Connection,
    compaction: &mut attachments::Compaction,
    checkpoint: bool,
) -> Result<bool> {
    let schema = schema_step(db)?;
    let packed = compaction.step(db)?;
    let free: i64 = db.pragma_query_value(None, "freelist_count", |r| r.get(0))?;
    let vacuum =
        free > 0 && db.pragma_query_value(None, "auto_vacuum", |r| r.get::<_, i64>(0))? == 2;
    if vacuum {
        // SQLite returns one row per reclaimed page. Step through all of them.
        let mut stmt = db.prepare_cached("PRAGMA incremental_vacuum(128)")?;
        let mut rows = stmt.query([])?;
        while rows.next()?.is_some() {}
    }
    if checkpoint {
        // With a zero busy timeout, a reader can defer truncation to the next tick.
        db.query_row("PRAGMA wal_checkpoint(TRUNCATE)", [], |_| Ok(()))?;
    }
    Ok(schema || packed || vacuum)
}

fn schema_step(db: &mut Connection) -> Result<bool> {
    for transcript in &fts_rebuild::TABLES {
        if transcript.needs_rebuild(db)? {
            let tx = db.transaction_with_behavior(TransactionBehavior::Immediate)?;
            // Another process may have advanced the migration while we acquired the lock.
            if transcript.needs_rebuild(&tx)? {
                transcript.advance(&tx)?;
            }
            tx.commit()?;
            return Ok(true);
        }
    }
    if let Some(index) = one(db, REDUNDANT, [], |r| r.get::<_, String>(0))? {
        db.execute_batch(&format!("DROP INDEX IF EXISTS {index};"))?;
        return Ok(true);
    }
    Ok(false)
}
