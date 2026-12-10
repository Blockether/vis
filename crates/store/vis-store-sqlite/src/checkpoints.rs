//! A generation can publish only from its claimed owner and expected head.

use crate::{Error, Result, one};
use rusqlite::{Connection, params};
use vis_store::{
    CheckpointCodec, CheckpointHead, CheckpointIdentity, CheckpointProvenance, RuntimeCheckpoint,
};

fn current(db: &Connection, session: &str) -> Result<Option<RuntimeCheckpoint>> {
    one(
        db,
        "SELECT owner_id,turn_id,generation,runtime_id,pin,codec_id,codec_version,bytes,sha256,artifact,
                source_pin
           FROM runtime_checkpoint WHERE session_id=?1 ORDER BY sequence DESC LIMIT 1",
        [session],
        |r| Ok(RuntimeCheckpoint {
            identity: CheckpointIdentity { owner: r.get(0)?, session: session.into(), runtime: r.get(3)? },
            turn: r.get(1)?, generation: r.get(2)?, pin: r.get(4)?,
            codec: CheckpointCodec { id: r.get(5)?, version: r.get(6)? },
            bytes: r.get(7)?, sha256: r.get(8)?, artifact: r.get(9)?,
            provenance: r.get::<_, Option<String>>(10)?.map_or(
                CheckpointProvenance::LocalCapture,
                |source_pin| CheckpointProvenance::LocalConversion { source_pin },
            ),
        }),
    )
}

pub(super) fn claim(
    db: &Connection,
    key: &CheckpointIdentity,
    generation: &str,
    pin: Option<&str>,
) -> Result<Option<CheckpointHead>> {
    let changed = db.execute(
        "INSERT INTO runtime_checkpoint_writer(session_id,generation)
         SELECT id,?5 FROM session_soul
         WHERE id=?1 AND owner_id=?2 AND runtime_id=?3 AND runtime_artifact_digest IS ?4
         ON CONFLICT(session_id) DO UPDATE SET generation=excluded.generation",
        params![key.session, key.owner, key.runtime, pin, generation],
    )?;
    if changed == 0 {
        return Ok(None);
    }
    let current = current(db, &key.session)?;
    if current
        .as_ref()
        .is_some_and(|row| row.identity != *key || Some(row.pin.as_str()) != pin)
    {
        return Err(Error::Invalid(
            "The checkpoint and saved runtime pin disagree.",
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
    pin: Option<&str>,
    artifact: Option<&str>,
    row: &RuntimeCheckpoint,
) -> Result<bool> {
    let key = &row.identity;
    let converting = matches!(row.provenance, CheckpointProvenance::LocalConversion { .. });
    let permitted = match &row.provenance {
        CheckpointProvenance::LocalCapture => pin == Some(row.pin.as_str()),
        CheckpointProvenance::LocalConversion { source_pin } => {
            pin == Some(source_pin.as_str()) && source_pin != &row.pin && artifact.is_none()
        }
    };
    if !permitted {
        return Err(Error::Invalid(
            "Only a verified legacy conversion can replace a checkpoint pin.",
        ));
    }
    let changed = db.execute(
        "UPDATE session_soul SET runtime_artifact_digest=?7
          WHERE id=?1 AND owner_id=?2 AND runtime_id=?3 AND runtime_artifact_digest IS ?4
            AND (NOT ?9 OR imported_from IS NULL)
            AND EXISTS (SELECT 1 FROM runtime_checkpoint_writer WHERE session_id=?1 AND generation=?5)
            AND ((?6 = '' AND NOT ?9) OR EXISTS (SELECT 1 FROM session_turn_soul t
                        JOIN session_state s ON s.id=t.session_state_id
                        WHERE t.id=?6 AND s.session_soul_id=?1))
            AND (SELECT artifact FROM runtime_checkpoint WHERE session_id=?1 ORDER BY sequence DESC LIMIT 1) IS ?8",
        params![key.session,key.owner,key.runtime,pin,row.generation,row.turn,row.pin,artifact,converting],
    )?;
    if changed == 0 {
        return Ok(false);
    }
    insert(db, row)?;
    prune(db, &key.session)?;
    Ok(true)
}

/// The peer ledger has no history references. Worker rollback uses separate files.
fn prune(db: &Connection, session: &str) -> Result<()> {
    db.execute(
        "DELETE FROM runtime_checkpoint WHERE session_id=?1 AND sequence < (
            SELECT max(sequence) FROM runtime_checkpoint WHERE session_id=?1)",
        [session],
    )?;
    Ok(())
}

pub(super) fn reap(db: &Connection, session: &str) -> Result<Option<String>> {
    // The host holds the session lock. Fence any leftover publication before it sweeps files.
    db.execute(
        "DELETE FROM runtime_checkpoint_writer WHERE session_id=?1",
        [session],
    )?;
    prune(db, session)?;
    one(
        db,
        "SELECT artifact FROM runtime_checkpoint WHERE session_id=?1",
        [session],
        |row| row.get(0),
    )
}

fn insert(db: &Connection, row: &RuntimeCheckpoint) -> Result<()> {
    let key = &row.identity;
    let (provenance, source_pin) = match &row.provenance {
        CheckpointProvenance::LocalCapture => ("local-capture", None),
        CheckpointProvenance::LocalConversion { source_pin } => {
            ("local-conversion", Some(source_pin.as_str()))
        }
    };
    db.execute(
        "INSERT INTO runtime_checkpoint(owner_id,session_id,turn_id,generation,runtime_id,pin,
                                        codec_id,codec_version,bytes,sha256,artifact,provenance,source_pin)
         VALUES (?1,?2,?3,?4,?5,?6,?7,?8,?9,?10,?11,?12,?13)",
        params![
            key.owner,
            key.session,
            row.turn,
            row.generation,
            key.runtime,
            row.pin,
            row.codec.id,
            row.codec.version,
            row.bytes,
            row.sha256,
            row.artifact,
            provenance,
            source_pin,
        ],
    )?;
    Ok(())
}
