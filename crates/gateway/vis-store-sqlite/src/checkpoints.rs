//! A generation can publish only from its claimed owner and expected head.

use crate::columns::Cells;
use crate::{Error, Result, one, rows};
use rusqlite::{Connection, OptionalExtension, params};
use std::collections::{BTreeMap, BTreeSet};
use vis_store::{
    CapturedLine, CheckpointCodec, CheckpointHead, CheckpointId, CheckpointIdentity, LineId,
    NewCheckpoint, RuntimeCheckpoint,
};

const KEEP_TURNS: u32 = 8;
const GONE: Error = Error::Invalid("A line of the saved state is gone.");

/// A saved state with the facts that decide who can use it.
struct Row {
    identity: CheckpointIdentity,
    turn: String,
    generation: String,
    saved: RuntimeCheckpoint,
}

fn history(db: &Connection, session: &str, limit: u32) -> Result<Vec<Row>> {
    rows(
        db,
        "SELECT line_ids,sequence,owner_id,turn_id,generation,runtime_id,codec_id,codec_version
           FROM runtime_checkpoint WHERE session_id=?1 ORDER BY sequence DESC LIMIT ?2",
        params![session, limit],
        |r| {
            Ok(Row {
                identity: CheckpointIdentity {
                    owner: r.get(2)?,
                    session: session.into(),
                    runtime: r.get(5)?,
                },
                turn: r.get(3)?,
                generation: r.get(4)?,
                saved: RuntimeCheckpoint {
                    id: CheckpointId(r.get(1)?),
                    codec: CheckpointCodec {
                        id: r.get(6)?,
                        version: r.get(7)?,
                    },
                    lines: Cells::new(r).needed_json()?,
                },
            })
        },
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
    Ok(Some(CheckpointHead {
        current: current.map(|row| row.saved),
    }))
}

/// The packed lines of a saved state of the session, in their order.
pub(super) fn lines(db: &Connection, session: &str, id: CheckpointId) -> Result<Vec<Vec<u8>>> {
    let ids = one(
        db,
        "SELECT line_ids FROM runtime_checkpoint WHERE sequence=?1 AND session_id=?2",
        params![id.0, session],
        |r| Cells::new(r).needed_json::<Vec<LineId>>(),
    )?
    .ok_or(Error::Invalid("The saved state is gone."))?;
    let mut frame = db.prepare_cached(
        "SELECT frame FROM runtime_checkpoint_line WHERE id=?1 AND session_id=?2",
    )?;
    ids.iter()
        .map(|line| {
            let frame = frame.query_row(params![line.0, session], |r| r.get(0));
            frame.optional()?.ok_or(GONE)
        })
        .collect()
}

pub(super) fn commit(
    db: &Connection,
    expected: Option<CheckpointId>,
    new: &NewCheckpoint,
) -> Result<Option<RuntimeCheckpoint>> {
    let key = &new.identity;
    let is_owner = db.prepare_cached(
        "SELECT EXISTS(SELECT 1 FROM session_soul
          WHERE id=?1 AND owner_id=?2 AND runtime_id=?3
            AND EXISTS (SELECT 1 FROM runtime_checkpoint_writer WHERE session_id=?1 AND generation=?4)
            AND (?5 = '' OR EXISTS (SELECT 1 FROM session_turn_soul t
                        JOIN session_state s ON s.id=t.session_state_id
                        WHERE t.id=?5 AND s.session_soul_id=?1)))",
    )?.query_row(
        params![key.session,key.owner,key.runtime,new.generation,new.turn],
        |r| r.get::<_,bool>(0),
    )?;
    let head = history(db, &key.session, 1)?.pop();
    if !is_owner || head.as_ref().map(|row| row.saved.id) != expected {
        return Ok(None);
    }
    let known: BTreeSet<LineId> = head
        .iter()
        .flat_map(|row| row.saved.lines.iter().copied())
        .collect();
    let mut insert =
        db.prepare_cached("INSERT INTO runtime_checkpoint_line(session_id,frame) VALUES(?1,?2)")?;
    let lines = new
        .lines
        .iter()
        .map(|line| match line {
            CapturedLine::Kept(id) if known.contains(id) => Ok(*id),
            CapturedLine::Kept(_) => Err(Error::Invalid("The saved state has no such line.")),
            CapturedLine::New(frame) => {
                insert.execute(params![key.session, frame])?;
                Ok(LineId(db.last_insert_rowid()))
            }
        })
        .collect::<Result<Vec<_>>>()?;
    // The same state of the same turn needs no second row.
    if let Some(head) = head
        && head.turn == new.turn
        && head.generation == new.generation
        && head.saved.codec == new.codec
        && head.saved.lines == lines
    {
        return Ok(Some(head.saved));
    }
    let row = Row {
        identity: key.clone(),
        turn: new.turn.clone(),
        generation: new.generation.clone(),
        saved: RuntimeCheckpoint {
            id: CheckpointId(0),
            codec: new.codec.clone(),
            lines,
        },
    };
    let id = put(db, &row)?;
    prune(db, &key.session)?;
    Ok(Some(RuntimeCheckpoint { id, ..row.saved }))
}

/// Keep the latest capture per recent transcript turn and the live head (which
/// may be a manual run without a turn), and only the lines that they have.
fn prune(db: &Connection, session: &str) -> Result<()> {
    let pruned = rows(
        db,
        "DELETE FROM runtime_checkpoint WHERE session_id=?1 AND sequence NOT IN (
            SELECT max(sequence) FROM runtime_checkpoint WHERE session_id=?1
            UNION ALL SELECT sequence FROM (
                SELECT max(sequence) AS sequence FROM runtime_checkpoint
                 WHERE session_id=?1 AND turn_id<>'' GROUP BY turn_id
                 ORDER BY sequence DESC LIMIT ?2
            )) RETURNING turn_id",
        params![session, KEEP_TURNS],
        |row| row.get::<_, String>(0),
    )?;
    for turn in &pruned {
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
    if !pruned.is_empty() {
        crate::execute_cached(
            db,
            "DELETE FROM runtime_checkpoint_line WHERE session_id=?1 AND id NOT IN (
                SELECT line.value FROM runtime_checkpoint c, json_each(c.line_ids) line
                 WHERE c.session_id=?1)",
            [session],
        )?;
    }
    Ok(())
}

/// Copy only ledger entries in the forked prefix. A manual head has no place
/// in a historical prefix, but belongs to a whole-session fork.
pub(super) fn fork(
    db: &Connection,
    session: &str,
    dest: &str,
    turns: &[(String, String)],
    whole: bool,
) -> Result<()> {
    let mut copied = BTreeMap::new();
    let mut latest = None;
    for mut row in history(db, session, KEEP_TURNS + 1)?.into_iter().rev() {
        let turn = if row.turn.is_empty() && whole {
            String::new()
        } else if let Some((_, turn)) = turns.iter().find(|(old, _)| *old == row.turn) {
            turn.clone()
        } else {
            continue;
        };
        for line in &mut row.saved.lines {
            *line = copy_line(db, (session, dest), *line, &mut copied)?;
        }
        latest = Some(std::mem::replace(&mut row.turn, turn));
        row.identity.session = dest.into();
        row.generation = dest.into();
        put(db, &row)?;
    }
    if pruned_after(db, turns, latest.as_deref())? {
        return Err(Error::Invalid(
            "No peer checkpoint is retained for the selected turn.",
        ));
    }
    Ok(())
}

/// The copied states share their lines, as the states of the source do.
fn copy_line(
    db: &Connection,
    (session, dest): (&str, &str),
    line: LineId,
    copied: &mut BTreeMap<LineId, LineId>,
) -> Result<LineId> {
    if let Some(copy) = copied.get(&line) {
        return Ok(*copy);
    }
    let added = crate::execute_cached(
        db,
        "INSERT INTO runtime_checkpoint_line(session_id,frame)
         SELECT ?3,frame FROM runtime_checkpoint_line WHERE id=?1 AND session_id=?2",
        params![line.0, session, dest],
    )?;
    if added != 1 {
        return Err(GONE);
    }
    let copy = LineId(db.last_insert_rowid());
    copied.insert(line, copy);
    Ok(copy)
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

/// Save a new row. Its number is the next one, not the one of `row`.
fn put(db: &Connection, row: &Row) -> Result<CheckpointId> {
    let key = &row.identity;
    crate::execute_cached(
        db,
        "INSERT INTO runtime_checkpoint(owner_id,session_id,turn_id,generation,runtime_id,
                                        codec_id,codec_version,line_ids)
         VALUES (?1,?2,?3,?4,?5,?6,?7,?8)",
        params![
            key.owner,
            key.session,
            row.turn,
            row.generation,
            key.runtime,
            row.saved.codec.id,
            row.saved.codec.version,
            vis_codec::json::to_string(&row.saved.lines)?,
        ],
    )?;
    Ok(CheckpointId(db.last_insert_rowid()))
}
