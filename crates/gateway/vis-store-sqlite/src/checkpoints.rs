//! A generation can publish only from its claimed owner and expected head.

use crate::{Error, Result, new_id, rows};
use rusqlite::{Connection, params};
use vis_store::{
    CheckpointCodec, CheckpointHead, CheckpointIdentity, CheckpointProvenance, RuntimeCheckpoint,
};

const KEEP_TURNS: u32 = 8;

fn history(db: &Connection, session: &str, limit: u32) -> Result<Vec<RuntimeCheckpoint>> {
    rows(
        db,
        "SELECT owner_id,turn_id,generation,runtime_id,codec_id,codec_version,bytes,sha256,artifact,provenance
           FROM runtime_checkpoint WHERE session_id=?1 ORDER BY sequence DESC LIMIT ?2",
        params![session, limit],
        |r| Ok(RuntimeCheckpoint {
            identity: CheckpointIdentity { owner: r.get(0)?, session: session.into(), runtime: r.get(3)? },
            turn: r.get(1)?, generation: r.get(2)?,
            codec: CheckpointCodec { id: r.get(4)?, version: r.get(5)? },
            bytes: r.get(6)?, sha256: r.get(7)?, artifact: r.get(8)?,
            provenance: if r.get::<_, String>(9)? == "local-capture" { CheckpointProvenance::LocalCapture } else { CheckpointProvenance::LocalConversion },
        }),
    )
}

pub(super) fn claim(
    db: &Connection,
    key: &CheckpointIdentity,
    generation: &str,
) -> Result<Option<CheckpointHead>> {
    let changed = db.execute(
        "INSERT INTO runtime_checkpoint_writer(session_id,generation)
         SELECT id,?4 FROM session_soul
         WHERE id=?1 AND owner_id=?2 AND runtime_id=?3
         ON CONFLICT(session_id) DO UPDATE SET generation=excluded.generation",
        params![key.session, key.owner, key.runtime, generation],
    )?;
    if changed == 0 {
        return Ok(None);
    }
    let current = history(db, &key.session, 1)?.pop();
    if current.as_ref().is_some_and(|row| row.identity != *key) {
        return Err(Error::Invalid(
            "The checkpoint belongs to another session or runtime.",
        ));
    }
    let local_origin = db.query_row(
        "SELECT imported_from IS NULL FROM session_soul WHERE id=?1",
        [&key.session],
        |r| r.get(0),
    )?;
    Ok(Some(CheckpointHead {
        current,
        local_origin,
    }))
}

pub(super) fn commit(
    db: &Connection,
    artifact: Option<&str>,
    row: &RuntimeCheckpoint,
) -> Result<Option<Vec<String>>> {
    let key = &row.identity;
    let converting = row.provenance == CheckpointProvenance::LocalConversion;
    let current = db.prepare_cached(
        "SELECT EXISTS(SELECT 1 FROM session_soul
          WHERE id=?1 AND owner_id=?2 AND runtime_id=?3
            AND (NOT ?7 OR (imported_from IS NULL AND ?6 IS NULL))
            AND EXISTS (SELECT 1 FROM runtime_checkpoint_writer WHERE session_id=?1 AND generation=?4)
            AND ((?5 = '' AND NOT ?7) OR EXISTS (SELECT 1 FROM session_turn_soul t
                        JOIN session_state s ON s.id=t.session_state_id
                        WHERE t.id=?5 AND s.session_soul_id=?1))
            AND (SELECT artifact FROM runtime_checkpoint WHERE session_id=?1 ORDER BY sequence DESC LIMIT 1) IS ?6)",
    )?.query_row(
        params![key.session,key.owner,key.runtime,row.generation,row.turn,artifact,converting],
        |r| r.get::<_,bool>(0),
    )?;
    if !current {
        return Ok(None);
    }
    // A repeat still goes through the writer, turn and head checks above.
    if artifact == Some(row.artifact.as_str()) {
        return Ok((history(db, &key.session, 1)?.first() == Some(row)).then(Vec::new));
    }
    insert(db, row)?;
    prune(db, &key.session).map(Some)
}

/// Keep the latest capture per recent transcript turn and the live head (which
/// may be a manual run without a turn). Return only artifacts no row needs.
fn prune(db: &Connection, session: &str) -> Result<Vec<String>> {
    let pruned = rows(
        db,
        "DELETE FROM runtime_checkpoint WHERE session_id=?1 AND sequence NOT IN (
            SELECT max(sequence) FROM runtime_checkpoint WHERE session_id=?1
            UNION ALL SELECT sequence FROM (
                SELECT max(sequence) AS sequence FROM runtime_checkpoint
                 WHERE session_id=?1 AND turn_id<>'' GROUP BY turn_id
                 ORDER BY sequence DESC LIMIT ?2
            )) RETURNING artifact,turn_id",
        params![session, KEEP_TURNS],
        |row| Ok((row.get::<_, String>(0)?, row.get::<_, String>(1)?)),
    )?;
    for (_, turn) in &pruned {
        // Replacing a capture in the same turn does not leave a gap.
        if !turn.is_empty() {
            db.execute(
                "UPDATE session_turn_soul SET checkpoint_pruned=1 WHERE id=?2 AND NOT EXISTS (
                     SELECT 1 FROM runtime_checkpoint WHERE session_id=?1 AND turn_id=?2
                 )",
                params![session, turn],
            )?;
        }
    }
    Ok(pruned.into_iter().map(|(artifact, _)| artifact).collect())
}

pub(super) fn reap(db: &Connection, session: &str) -> Result<Vec<String>> {
    // The host holds the session lock. Fence any leftover publication before it sweeps files.
    db.execute(
        "DELETE FROM runtime_checkpoint_writer WHERE session_id=?1",
        [session],
    )?;
    prune(db, session)?;
    rows(
        db,
        "SELECT artifact FROM runtime_checkpoint WHERE session_id=?1",
        [session],
        |row| row.get(0),
    )
}

/// Copy only ledger entries in the forked prefix. A manual head has no place
/// in a historical prefix, but belongs to a whole-session fork.
pub(super) fn fork(
    db: &Connection,
    session: &str,
    dest: &str,
    turns: &[(String, String)],
    whole: bool,
) -> Result<Vec<(RuntimeCheckpoint, RuntimeCheckpoint)>> {
    let history = history(db, session, KEEP_TURNS + 1)?;
    let mut copies = Vec::new();
    for source in history.into_iter().rev() {
        let turn = if source.turn.is_empty() && whole {
            String::new()
        } else if let Some((_, turn)) = turns.iter().find(|(old, _)| old == &source.turn) {
            turn.clone()
        } else {
            continue;
        };
        let mut row = source.clone();
        row.identity.session = dest.into();
        row.turn = turn;
        row.generation = dest.into();
        row.artifact = new_id(db)?;
        insert(db, &row)?;
        copies.push((source, row));
    }
    if pruned_after(
        db,
        turns,
        copies.last().map(|(source, _)| source.turn.as_str()),
    )? {
        return Err(Error::Invalid(
            "No peer checkpoint is retained for the selected turn.",
        ));
    }
    Ok(copies)
}

/// Only a missing capture newer than the selected state makes that state stale.
/// A selected manual head is already live and includes all past captures.
fn pruned_after(db: &Connection, turns: &[(String, String)], kept: Option<&str>) -> Result<bool> {
    if kept == Some("") {
        return Ok(false);
    }
    let mut statement =
        db.prepare_cached("SELECT checkpoint_pruned FROM session_turn_soul WHERE id=?1")?;
    for (old, _) in turns
        .iter()
        .rev()
        .take_while(|(old, _)| Some(old.as_str()) != kept)
    {
        if statement.query_row([old], |row| row.get::<_, bool>(0))? {
            return Ok(true);
        }
    }
    Ok(false)
}

fn insert(db: &Connection, row: &RuntimeCheckpoint) -> Result<()> {
    let key = &row.identity;
    let provenance = match row.provenance {
        CheckpointProvenance::LocalCapture => "local-capture",
        CheckpointProvenance::LocalConversion => "local-conversion",
    };
    crate::execute_cached(
        db,
        "INSERT INTO runtime_checkpoint(owner_id,session_id,turn_id,generation,runtime_id,
                                        codec_id,codec_version,bytes,sha256,artifact,provenance)
         VALUES (?1,?2,?3,?4,?5,?6,?7,?8,?9,?10,?11)",
        params![
            key.owner,
            key.session,
            row.turn,
            row.generation,
            key.runtime,
            row.codec.id,
            row.codec.version,
            row.bytes,
            row.sha256,
            row.artifact,
            provenance,
        ],
    )?;
    Ok(())
}
