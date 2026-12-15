//! Walk the primary rowid order, not a filter over the full legacy table.

use crate::{Result, SqliteStore, execute_cached, one, packed_json, rows};
use rusqlite::{Connection, params, types::Value as Sql};
use std::time::{Duration, Instant};
use vis_store::{PARKED_STEP_KIND, PARKED_STEP_OWNER};

const ROWS: u8 = 32;
const BYTE_BUDGET: usize = 256 * 1024;
// Leave unusually large legacy cells alone. A turn must get the worker back
// between batches, even when one cell is bigger than the whole batch budget.
const MAX_LEGACY_CELL: usize = 1024 * 1024;
const TIME_BUDGET: Duration = Duration::from_millis(8);

struct Target {
    name: &'static str,
    scan: &'static str,
    load: &'static str,
    update: &'static str,
}

const FORMS: Target = Target {
    name: "tool-calls",
    scan: "SELECT rowid, CASE WHEN typeof(tool_calls)='text' THEN octet_length(tool_calls) END
           FROM session_turn_iteration WHERE rowid>?1 ORDER BY rowid LIMIT ?2",
    load: "SELECT CAST(tool_calls AS BLOB) FROM session_turn_iteration WHERE rowid=?1",
    update: "UPDATE session_turn_iteration SET tool_calls=?1 WHERE rowid=?2",
};

const STEPS: Target = Target {
    name: "model-steps",
    scan:
        "SELECT rowid, CASE WHEN extension_id=?3 AND kind=json_quote(?4) AND typeof(content)='text'
           THEN octet_length(content) END
           FROM extension_aggregate WHERE rowid>?1 ORDER BY rowid LIMIT ?2",
    load: "SELECT CAST(content AS BLOB) FROM extension_aggregate WHERE rowid=?1",
    update: "UPDATE extension_aggregate SET content=?1 WHERE rowid=?2",
};

fn candidates(db: &Connection, target: &Target, cursor: i64) -> Result<Vec<(i64, Option<usize>)>> {
    let mut args = vec![Sql::Integer(cursor), Sql::Integer(i64::from(ROWS))];
    if target.name == STEPS.name {
        args.extend([
            Sql::Text(PARKED_STEP_OWNER.into()),
            Sql::Text(PARKED_STEP_KIND.into()),
        ]);
    }
    rows(db, target.scan, rusqlite::params_from_iter(args), |r| {
        Ok((r.get(0)?, r.get(1)?))
    })
}

fn repack(db: &Connection, target: &Target, row: i64, guarded: &mut bool) -> Result<()> {
    let raw = db
        .prepare_cached(target.load)?
        .query_row([row], |r| r.get::<_, Vec<u8>>(0))?;
    if let Some(frame) = packed_json::compressed(&raw) {
        if target.name == FORMS.name && !*guarded {
            execute_cached(
                db,
                "INSERT INTO vis_json_payload_progress(name) VALUES ('repacking-tool-calls')",
                [],
            )?;
            *guarded = true;
        }
        execute_cached(db, target.update, params![frame, row])?;
    }
    Ok(())
}

fn sweep(db: &Connection, target: &Target, started: Instant) -> Result<bool> {
    let cursor = one(
        db,
        "SELECT cursor FROM vis_json_payload_progress WHERE name=?1",
        [target.name],
        |r| r.get::<_, Option<i64>>(0),
    )?;
    if cursor == Some(None) {
        return Ok(false);
    }
    let mut cursor = cursor.flatten().unwrap_or(i64::MIN);
    let batch = candidates(db, target, cursor)?;
    let mut bytes = 0_usize;
    let mut more = batch.len() == usize::from(ROWS);
    let mut guard = false;
    for (row, len) in batch {
        // Always advance at least one row so a slow machine cannot stall here.
        if bytes > 0 && (bytes >= BYTE_BUDGET || started.elapsed() >= TIME_BUDGET) {
            more = true;
            break;
        }
        if let Some(len) =
            len.filter(|n| (vis_codec::attachment::MIN_BYTES..=MAX_LEGACY_CELL).contains(n))
        {
            repack(db, target, row, &mut guard)?;
            bytes = bytes.saturating_add(len);
        }
        cursor = row;
    }
    if guard {
        execute_cached(
            db,
            "DELETE FROM vis_json_payload_progress WHERE name='repacking-tool-calls'",
            [],
        )?;
    }
    execute_cached(
        db,
        "INSERT INTO vis_json_payload_progress(name,cursor) VALUES (?1,?2)
        ON CONFLICT(name) DO UPDATE SET cursor=excluded.cursor",
        params![target.name, more.then_some(cursor)],
    )?;
    Ok(more)
}

impl SqliteStore {
    pub(crate) fn compact_json_payloads(&self) -> vis_store::Result<bool> {
        self.try_write_maintenance(|db| {
            let started = Instant::now();
            // Parked rows are few and may disappear when a run settles.
            let steps = sweep(db, &STEPS, started)?;
            let forms = sweep(db, &FORMS, started)?;
            Ok(steps || forms)
        })
        .map(|more| more.unwrap_or(true))
    }
}
