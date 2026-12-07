use crate::{NewAggregate, Result, SqliteStore, aggregates, now_ms, one, payload, rows};
use rusqlite::{Connection, Row, params};
use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;
use vis_codec::storage::{self, StoredValue};

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Deserialize, Serialize)]
pub struct PendingOwner {
    pub owner_pid: Option<i64>,
    pub owner_started_at: Option<i64>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum PendingKind {
    Parked,
    Queued,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct PendingTurnInput {
    pub turn_id: String,
    pub payload: StoredValue,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct PendingTurn {
    pub turn_id: String,
    pub session_id: String,
    pub kind: PendingKind,
    pub position: i64,
    pub payload: StoredValue,
    pub owner: PendingOwner,
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct QueueUpdate {
    pub turns: Vec<PendingTurnInput>,
    pub hold: Option<StoredValue>,
    pub owner: PendingOwner,
    pub sent_receipts: Vec<NewAggregate>,
    pub claimed_turn_id: Option<String>,
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct PendingTurns {
    pub turns: Vec<PendingTurn>,
    pub holds: BTreeMap<String, StoredValue>,
}

struct Stored {
    turn_id: String,
    session_id: String,
    kind: PendingKind,
    position: i64,
    blob: Vec<u8>,
    owner: PendingOwner,
}
fn pending(r: &Row<'_>) -> rusqlite::Result<Stored> {
    Ok(Stored {
        turn_id: r.get(0)?,
        session_id: r.get(1)?,
        kind: if r.get::<_, String>(2)? == "parked" {
            PendingKind::Parked
        } else {
            PendingKind::Queued
        },
        position: r.get(3)?,
        blob: r.get(4)?,
        owner: PendingOwner {
            owner_pid: r.get(5)?,
            owner_started_at: r.get(6)?,
        },
    })
}
fn decode(row: Stored) -> Result<PendingTurn> {
    Ok(PendingTurn {
        turn_id: row.turn_id,
        session_id: row.session_id,
        kind: row.kind,
        position: row.position,
        payload: payload::unpack(&row.blob)?,
        owner: row.owner,
    })
}
fn put(
    db: &Connection,
    sid: &str,
    turn: &PendingTurnInput,
    kind: PendingKind,
    position: usize,
    owner: PendingOwner,
    at: i64,
) -> Result<()> {
    crate::execute_cached(db, "INSERT INTO gateway_pending_turn(turn_id,session_id,kind,position,payload,owner_pid,owner_started_at,updated_at) VALUES(?1,?2,?3,?4,?5,?6,?7,?8)
        ON CONFLICT(turn_id) DO UPDATE SET session_id=excluded.session_id,kind=excluded.kind,position=excluded.position,payload=excluded.payload,owner_pid=excluded.owner_pid,owner_started_at=excluded.owner_started_at,updated_at=excluded.updated_at",
        params![turn.turn_id,sid,if kind==PendingKind::Parked{"parked"}else{"queued"},position,storage::pack(&turn.payload)?,owner.owner_pid,owner.owner_started_at,at])?;
    Ok(())
}
fn replace_on(db: &Connection, sid: &str, queue: &QueueUpdate, at: i64) -> Result<()> {
    for receipt in &queue.sent_receipts {
        aggregates::put(db, receipt, true)?;
    }
    crate::execute_cached(
        db,
        "DELETE FROM gateway_pending_turn WHERE session_id=?1 AND kind='queued'",
        [sid],
    )?;
    let committed = match &queue.claimed_turn_id {
        Some(id) => one(
            db,
            "SELECT id FROM session_turn_soul WHERE id=?1",
            [id],
            |r| r.get::<_, String>(0),
        )?,
        None => None,
    };
    for (position, turn) in queue
        .turns
        .iter()
        .filter(|t| Some(&t.turn_id) != committed.as_ref())
        .enumerate()
    {
        put(
            db,
            sid,
            turn,
            PendingKind::Queued,
            position,
            queue.owner,
            at,
        )?;
    }
    if let Some(hold) = queue
        .hold
        .as_ref()
        .filter(|v| !matches!(v, StoredValue::Null | StoredValue::Bool(false)))
    {
        crate::execute_cached(
            db,
            "INSERT INTO gateway_queue_hold(session_id,payload,updated_at) VALUES(?1,?2,?3) ON CONFLICT(session_id) DO UPDATE SET payload=excluded.payload,updated_at=excluded.updated_at",
            params![sid, storage::pack(hold)?, at],
        )?;
    } else {
        crate::execute_cached(
            db,
            "DELETE FROM gateway_queue_hold WHERE session_id=?1",
            [sid],
        )?;
    }
    Ok(())
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct TurnRun {
    pub state_id: String,
    pub position: i64,
}

impl SqliteStore {
    /// Replace queued rows, the queue hold, and sent receipts in one write.
    pub fn replace_session_queue(&self, sid: &str, queue: &QueueUpdate) -> Result<()> {
        self.write(|db| replace_on(db, sid, queue, now_ms()))
    }

    /// Claim a run and replace the queue in the same transaction.
    pub fn claim_session_turn(
        &self,
        turn: &crate::NewTurn,
        queue: &QueueUpdate,
        launch_receipt: Option<&NewAggregate>,
    ) -> Result<TurnRun> {
        self.claim_recoverable_turn(turn, queue, launch_receipt, None)
    }

    /// Commit the new turn, its queue changes, and its initial checkpoint together.
    pub fn claim_recoverable_turn(
        &self,
        turn: &crate::NewTurn,
        queue: &QueueUpdate,
        launch_receipt: Option<&NewAggregate>,
        checkpoint: Option<&PendingTurnInput>,
    ) -> Result<TurnRun> {
        self.write(|db| {
            let at = now_ms();
            crate::turns::require_idle(db, &turn.session_id)?;
            let id = crate::turns::create_on(db, turn, at)?;
            replace_on(db, &turn.session_id, queue, at)?;
            let claim = one(db, "SELECT s.id,q.position FROM session_turn_state s JOIN session_turn_soul q ON q.id=s.session_turn_soul_id WHERE q.id=?1 AND s.version=0", [&id], |r| Ok(TurnRun {state_id:r.get(0)?,position:r.get(1)?}))?
                .ok_or(crate::Error::Invalid("Cannot claim turn."))?;
            if let Some(receipt) = launch_receipt {
                let mut receipt = receipt.clone();
                receipt.scope.session_turn_state_id = Some(claim.state_id.clone());
                aggregates::put(db, &receipt, false)?;
            }
            if let Some(checkpoint) = checkpoint {
                if checkpoint.turn_id != id { return Err(crate::Error::Invalid("Wrong checkpoint turn ID.")); }
                put(db, &turn.session_id, checkpoint, PendingKind::Parked, 0, queue.owner, at)?;
            }
            Ok(claim)
        })
    }

    /// Replace a checkpoint only if the previous owner and active attempt still match.
    pub fn swap_parked_run(
        &self,
        row: &PendingTurn,
        state: &str,
        owner: PendingOwner,
        payload: &StoredValue,
    ) -> Result<bool> {
        self.write(|db| Ok(db.execute("UPDATE gateway_pending_turn SET payload=?5,owner_pid=?6,owner_started_at=?7,updated_at=?8
            WHERE turn_id=?1 AND session_id=?2 AND kind='parked' AND owner_pid IS ?3 AND owner_started_at IS ?4
            AND EXISTS(SELECT 1 FROM session_turn_state WHERE session_turn_soul_id=?1 AND status='running' AND id=?9
                AND version=(SELECT max(version) FROM session_turn_state WHERE session_turn_soul_id=?1))",
            params![row.turn_id,row.session_id,row.owner.owner_pid,row.owner.owner_started_at,storage::pack(payload)?,owner.owner_pid,owner.owner_started_at,now_ms(),state])? == 1))
    }

    /// Interrupt the latest run left by a dead gateway and hold its queue.
    pub fn interrupt_abandoned_run(&self, sid: &str, tid: &str, state: &str) -> Result<bool> {
        self.write(|db| interrupt_run(db, sid, tid, state))
    }

    /// Interrupt each abandoned run in one write transaction. Return how many changed.
    ///
    /// A store keeps a launch receipt for each turn, so startup can check
    /// thousands of runs. Check only the runs whose state is still running.
    pub fn interrupt_abandoned_runs(&self, runs: &[(String, String, String)]) -> Result<usize> {
        if runs.is_empty() {
            return Ok(0);
        }
        self.write(|db| {
            // Only a running state can change. Most receipts are of finished turns.
            let running = rows(
                db,
                "SELECT id FROM session_turn_state WHERE status='running'",
                [],
                |r| r.get::<_, String>(0),
            )?
            .into_iter()
            .collect::<std::collections::BTreeSet<_>>();
            let mut changed = 0_usize;
            for (sid, tid, state) in runs.iter().filter(|(_, _, state)| running.contains(state)) {
                if interrupt_run(db, sid, tid, state)? {
                    changed = changed.saturating_add(1);
                }
            }
            Ok(changed)
        })
    }

    pub fn store_parked_turn(
        &self,
        sid: &str,
        turn: &PendingTurnInput,
        owner: PendingOwner,
    ) -> Result<()> {
        self.write(|db| put(db, sid, turn, PendingKind::Parked, 0, owner, now_ms()))
    }
    pub fn delete_pending_turn(&self, id: &str) -> Result<bool> {
        self.write(|db| {
            Ok(db.execute("DELETE FROM gateway_pending_turn WHERE turn_id=?1", [id])? > 0)
        })
    }
    pub fn parked_run(&self, id: &str) -> Result<Option<PendingTurn>> {
        self.read(|db| one(db, "SELECT turn_id,session_id,kind,position,payload,owner_pid,owner_started_at FROM gateway_pending_turn WHERE turn_id=?1 AND kind='parked'", [id], pending)?.map(decode).transpose())
    }

    pub fn list_pending_turns(&self) -> Result<PendingTurns> {
        self.read(|db|{
            let turns=rows(db,"SELECT turn_id,session_id,kind,position,payload,owner_pid,owner_started_at FROM gateway_pending_turn ORDER BY session_id,kind,position",[],pending)?.into_iter().map(decode).collect::<Result<_>>()?;
            let holds=rows(db,"SELECT session_id,payload FROM gateway_queue_hold",[],|r|Ok((r.get::<_,String>(0)?,r.get::<_,Vec<u8>>(1)?)))?.into_iter().map(|(id,v)|Ok((id,payload::unpack(&v)?))).collect::<Result<_>>()?;
            Ok(PendingTurns{turns,holds})
        })
    }
    pub fn list_session_parked_turns(
        &self,
        sid: &str,
        mut keep_owner: impl FnMut(PendingOwner) -> bool,
    ) -> Result<Vec<PendingTurn>> {
        self.read(|db|rows(db,"SELECT turn_id,session_id,kind,position,payload,owner_pid,owner_started_at FROM gateway_pending_turn WHERE session_id=?1 AND kind='parked' ORDER BY position",[sid],pending)?.into_iter().filter(|r|keep_owner(r.owner)).map(decode).collect())
    }
}

fn interrupt_run(db: &Connection, sid: &str, tid: &str, state: &str) -> Result<bool> {
    let changed = db.execute("UPDATE session_turn_state SET status='interrupted',prior_outcome=NULL WHERE status='running' AND id=(SELECT id FROM session_turn_state WHERE session_turn_soul_id=?1 ORDER BY version DESC LIMIT 1) AND id=?2 AND NOT EXISTS(SELECT 1 FROM gateway_pending_turn WHERE turn_id=?1 AND kind='parked')",[tid,state])?;
    if changed == 0 {
        return Ok(false);
    }
    if one(
        db,
        "SELECT 1 FROM gateway_pending_turn WHERE session_id=?1 AND kind='queued' LIMIT 1",
        [sid],
        |r| r.get::<_, i64>(0),
    )?
    .is_some()
    {
        let now = now_ms();
        let hold =
            payload::pack(&serde_json::json!({"reason":"turn_interrupted","gen":1,"at":now}))?;
        db.execute("INSERT INTO gateway_queue_hold(session_id,payload,updated_at) VALUES(?1,?2,?3) ON CONFLICT(session_id) DO NOTHING",params![sid,hold,now])?;
    }
    Ok(true)
}
