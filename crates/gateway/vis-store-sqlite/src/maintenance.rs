use crate::{Result, attachments};
use rusqlite::Connection;

pub(crate) fn step(
    db: &Connection,
    compaction: &mut attachments::Compaction,
    checkpoint: bool,
) -> Result<bool> {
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
    Ok(packed || vacuum)
}
