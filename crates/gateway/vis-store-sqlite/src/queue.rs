use crate::columns::{Cells, Columns, Select, columns, select, text};
use crate::types::*;
use crate::{NewAggregate, Result, SqliteStore, aggregates, now_ms, one, payload, rows};
use rusqlite::{Connection, params};
use vis_contract::{
    foreign,
    steps::StepStatus,
    turns::{QueueHold, QueuePauseReason},
};

const OWNER: Columns<PendingOwner> = columns!(PendingOwner {
    owner_pid: "owner_pid",
    owner_started_at: "owner_started_at",
});
const PENDING: Columns<PendingTurn> = columns!(PendingTurn {
    turn_id: "turn_id",
    session_id: "session_id",
    kind: "kind" => kind,
    position: "position",
    payload: "payload",
    owner: OWNER.list => OWNER.read,
});
const ALL_PENDING: Select<PendingTurn> = select!(
    PENDING,
    "FROM gateway_pending_turn ORDER BY session_id,kind,position"
);
const PARKED: Select<PendingTurn> = select!(
    PENDING,
    "FROM gateway_pending_turn WHERE turn_id=?1 AND kind='parked'"
);
const PARKED_OF_SESSION: Select<PendingTurn> = select!(
    PENDING,
    "FROM gateway_pending_turn WHERE session_id=?1 AND kind='parked' ORDER BY position"
);
const QUEUED: Select<PendingTurn> = select!(
    PENDING,
    "FROM gateway_pending_turn WHERE session_id=?1 AND turn_id=?2 AND kind='queued'"
);

fn kind(cells: &mut Cells<'_>) -> rusqlite::Result<PendingKind> {
    // The column is NOT NULL, so a row always has a word.
    Ok(cells
        .word(PendingKind::from_text)?
        .unwrap_or(PendingKind::Queued))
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
        params![turn.turn_id,sid,kind.as_str(),position,turn.payload,owner.owner_pid,owner.owner_started_at,at])?;
    Ok(())
}
/// Save what the queue has sent into running turns.
fn put_sent(db: &Connection, sid: &str, queue: &QueueUpdate, at: i64) -> Result<()> {
    for sent in &queue.sent_messages {
        if !is_current_turn(db, sid, &sent.into_turn_id)? {
            return Err(crate::Error::Invalid("Wrong delivery turn."));
        }
        crate::messages::stage(db, sent, at)?;
    }
    for sent in &queue.sent_attachments {
        if !is_current_turn(db, sid, &sent.into_turn_id)? {
            return Err(crate::Error::Invalid("Wrong delivery turn."));
        }
        crate::attachments::insert_sent(db, sent, at)?;
    }
    for receipt in &queue.sent_receipts {
        aggregates::put(db, receipt)?;
    }
    Ok(())
}
fn replace_on(db: &Connection, sid: &str, queue: &QueueUpdate, at: i64) -> Result<()> {
    if let Some(id) = &queue.settled_shared {
        // Never allow a late writer to replace a successor's accepted queue.
        if crate::execute_cached(db,
            "DELETE FROM gateway_pending_turn WHERE session_id=?1 AND turn_id=?2 AND kind='parked'
             AND owner_pid IS ?3 AND owner_started_at IS ?4
             AND EXISTS (SELECT 1 FROM session_turn_soul WHERE id=?2 AND from_space)
             AND (SELECT status FROM session_turn_state WHERE session_turn_soul_id=?2 ORDER BY version DESC LIMIT 1) <> 'running'",
            params![sid,id,queue.owner.owner_pid,queue.owner.owner_started_at])? != 1 {
            return Err(crate::Error::Invalid("Lost shared turn ownership."));
        }
    }
    put_sent(db, sid, queue, at)?;
    for receipt in &queue.removed_shared_receipts {
        aggregates::put(db, receipt)?;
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
    if let Some(hold) = &queue.hold {
        crate::execute_cached(
            db,
            "INSERT INTO gateway_queue_hold(session_id,payload,updated_at) VALUES(?1,?2,?3) ON CONFLICT(session_id) DO UPDATE SET payload=excluded.payload,updated_at=excluded.updated_at",
            params![sid, payload::pack(hold)?, at],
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

impl SqliteStore {
    /// Claim a run and replace the queue in the same transaction.
    pub fn claim_session_turn(
        &self,
        turn: &NewTurn,
        queue: &QueueUpdate,
        launch_receipt: Option<&NewAggregate<'_>>,
    ) -> vis_store::Result<TurnRun> {
        self.claim_recoverable_turn(turn, queue, launch_receipt, None)
    }

    pub fn store_parked_turn(
        &self,
        sid: &str,
        turn: &PendingTurnInput,
        owner: PendingOwner,
    ) -> vis_store::Result<()> {
        self.write(|db| put(db, sid, turn, PendingKind::Parked, 0, owner, now_ms()))
    }

    pub fn list_session_parked_turns(
        &self,
        sid: &str,
        mut keep_owner: impl FnMut(PendingOwner) -> bool,
    ) -> vis_store::Result<Vec<PendingTurn>> {
        self.read(|db| {
            let mut turns = PARKED_OF_SESSION.all(db, [sid])?;
            turns.retain(|turn| keep_owner(turn.owner));
            Ok(turns)
        })
    }
}

fn interrupt_runs(db: &Connection, runs: &[AbandonedRun]) -> Result<Vec<AbandonedRun>> {
    // Only a running state can change. Most receipts are of finished turns.
    let running = rows(
        db,
        "SELECT id FROM session_turn_state WHERE status='running'",
        [],
        |r| r.get::<_, String>(0),
    )?
    .into_iter()
    .collect::<std::collections::BTreeSet<_>>();
    let mut changed = Vec::new();
    for run in runs {
        if running.contains(run.state_id.as_str())
            && interrupt_run(db, &run.session_id, &run.turn_id, &run.state_id)?
        {
            changed.push(run.clone());
        }
    }
    Ok(changed)
}

// A fork or a later turn can leave the old attempt running. Only the last
// turn of the current branch can resume or put the session queue on hold.
fn is_current_turn(db: &Connection, sid: &str, tid: &str) -> Result<bool> {
    const LAST: &str = text!(
        "SELECT id FROM session_turn_soul WHERE session_state_id=(",
        crate::sessions::LATEST_STATE,
        ") ORDER BY position DESC LIMIT 1"
    );
    Ok(one(db, LAST, [sid], |r| r.get::<_, String>(0))?.as_deref() == Some(tid))
}

fn interrupt_run(db: &Connection, sid: &str, tid: &str, state: &TurnStateId) -> Result<bool> {
    let changed = crate::execute_cached(
        db,
        "UPDATE session_turn_state SET status='interrupted',prior_outcome=NULL WHERE status='running' AND id=(SELECT id FROM session_turn_state WHERE session_turn_soul_id=?1 ORDER BY version DESC LIMIT 1) AND id=?2 AND NOT EXISTS(SELECT 1 FROM gateway_pending_turn WHERE turn_id=?1 AND kind='parked')",
        [tid, state.as_str()],
    )?;
    if changed == 0 {
        return Ok(false);
    }
    crate::steps::close(db, StepStatus::Interrupted, state)?;
    // Settle even an obsolete run so it no longer blocks require_idle.
    if !is_current_turn(db, sid, tid)? {
        return Ok(true);
    }
    // A shared turn can be settled, but cannot take control of the owner queue.
    if one(
        db,
        "SELECT 1 FROM gateway_pending_turn p JOIN session_turn_soul q ON q.id=?2
         WHERE p.session_id=?1 AND p.kind='queued' AND NOT q.from_space LIMIT 1",
        [sid, tid],
        |r| r.get::<_, i64>(0),
    )?
    .is_some()
    {
        let now = now_ms();
        let hold = payload::pack(&QueueHold {
            reason: QueuePauseReason::TurnInterrupted,
            at: u64::try_from(now).unwrap_or_default(),
            ..Default::default()
        })?;
        crate::execute_cached(
            db,
            "INSERT INTO gateway_queue_hold(session_id,payload,updated_at) VALUES(?1,?2,?3) ON CONFLICT(session_id) DO NOTHING",
            params![sid, hold, now],
        )?;
    }
    Ok(true)
}

fn parked_on(db: &Connection, id: &str) -> Result<Option<PendingTurn>> {
    PARKED.one(db, [id])
}

fn abandon_on(db: &Connection, row: &PendingTurn, state: Option<&TurnStateId>) -> Result<bool> {
    // BEGIN IMMEDIATE keeps takeover and retry out until abandonment is committed.
    if parked_on(db, &row.turn_id)?.as_ref() != Some(row)
        || crate::turns::latest_turn(db, &row.turn_id)?.as_ref() != state
    {
        return Ok(false);
    }
    crate::execute_cached(
        db,
        "DELETE FROM gateway_pending_turn WHERE turn_id=?1",
        [&row.turn_id],
    )?;
    if let Some(state) = state {
        aggregates::delete(db, &AggregateFilter::parked_steps(&row.session_id, state))?;
        interrupt_run(db, &row.session_id, &row.turn_id, state)?;
    }
    Ok(true)
}

pub(crate) fn queued_on(db: &Connection, sid: &str, id: &str) -> Result<Option<PendingTurn>> {
    QUEUED.one(db, params![sid, id])
}

fn claim_on(db: &Connection, turn: &NewTurn, at: i64) -> Result<(String, TurnRun)> {
    crate::turns::require_idle(db, &turn.session_id)?;
    let id = crate::turns::create_on(db, turn, at)?;

    let claim = one(
        db,
        "SELECT s.id,q.position FROM session_turn_state s
        JOIN session_turn_soul q ON q.id=s.session_turn_soul_id
        WHERE q.id=?1 AND s.version=0",
        [&id],
        |r| {
            Ok(TurnRun {
                state_id: TurnStateId::from(r.get::<_, String>(0)?),
                position: r.get(1)?,
            })
        },
    )?
    .ok_or(crate::Error::Invalid("Cannot claim turn."))?;

    Ok((id, claim))
}

/// The request of a private turn holds only its text.
#[cfg(feature = "authority")]
#[derive(Default, serde::Deserialize)]
#[serde(deny_unknown_fields)]
struct PrivateRequest {
    input: String,
}

#[cfg(feature = "authority")]
pub(crate) fn claim_private_on(db: &Connection, expected: &PendingTurn) -> Result<TurnRun> {
    let sid = &expected.session_id;
    let tid = &expected.turn_id;
    let invalid = || crate::Error::Invalid("invalid private queue head");
    let request = foreign::read::<PrivateRequest>(&expected.payload);
    let input = request.map_err(|_| invalid())?.input;
    if input.trim().is_empty()
        || queued_on(db, sid, tid)?.as_ref() != Some(expected)
        || crate::value(
            db,
            "SELECT EXISTS(SELECT 1 FROM gateway_queue_hold WHERE session_id=?1)
            OR EXISTS(SELECT 1 FROM gateway_pending_turn WHERE session_id=?1 AND
            (kind='parked' OR (position<=?2 AND turn_id<>?3)))",
            params![sid, expected.position, tid],
            |row| row.get::<_, bool>(0),
        )?
    {
        return Err(invalid());
    }
    let at = now_ms();
    // create_on consumes only this exact ID. Never rewrite a stale queue tail.
    let (_, claim) = claim_on(
        db,
        &NewTurn {
            id: Some(tid.clone()),
            session_id: sid.clone(),
            user_request: Some(input),
            status: Some(TurnStatus::Running),
            ..Default::default()
        },
        at,
    )?;
    put(
        db,
        sid,
        &PendingTurnInput {
            turn_id: tid.clone(),
            payload: expected.payload.clone(),
        },
        PendingKind::Parked,
        0,
        PendingOwner {
            owner_pid: Some(i64::from(std::process::id())),
            owner_started_at: None,
        },
        at,
    )?;
    Ok(claim)
}

impl QueueStore for SqliteStore {
    /// Replace queued rows, the queue hold, and receipts in one write.
    fn replace_session_queue(&self, sid: &str, queue: &QueueUpdate) -> vis_store::Result<()> {
        self.write(|db| replace_on(db, sid, queue, now_ms()))
    }

    /// Commit the new turn, its queue changes, and its initial checkpoint together.
    fn claim_recoverable_turn(
        &self,
        turn: &NewTurn,
        queue: &QueueUpdate,
        launch_receipt: Option<&NewAggregate<'_>>,
        checkpoint: Option<&PendingTurnInput>,
    ) -> vis_store::Result<TurnRun> {
        self.write(|db| {
            let at = now_ms();
            let (id, claim) = claim_on(db, turn, at)?;
            replace_on(db, &turn.session_id, queue, at)?;
            if let Some(receipt) = launch_receipt {
                let mut receipt = receipt.clone();
                receipt.turn_state = Some(claim.state_id.clone());
                aggregates::put(db, &receipt)?;
            }
            if let Some(checkpoint) = checkpoint {
                if checkpoint.turn_id != id {
                    return Err(crate::Error::Invalid("Wrong checkpoint turn ID."));
                }
                put(
                    db,
                    &turn.session_id,
                    checkpoint,
                    PendingKind::Parked,
                    0,
                    queue.owner,
                    at,
                )?;
            }
            Ok(claim)
        })
    }

    /// Replace a checkpoint only if the previous owner and active attempt still match.
    fn swap_parked_run(
        &self,
        row: &PendingTurn,
        state: &TurnStateId,
        owner: PendingOwner,
        payload: &str,
    ) -> vis_store::Result<bool> {
        self.write(|db| {
            let current = is_current_turn(db, &row.session_id, &row.turn_id)?;
            // Only a failed takeover needs cleanup. Leave live owners alone.
            if !current && owner != row.owner {
                abandon_on(db, row, Some(state))?;
            }
            if !current {
                return Ok(false);
            }
            Ok(crate::execute_cached(db, "UPDATE gateway_pending_turn SET payload=?5,owner_pid=?6,owner_started_at=?7,updated_at=?8
            WHERE turn_id=?1 AND session_id=?2 AND kind='parked' AND owner_pid IS ?3 AND owner_started_at IS ?4
            AND EXISTS(SELECT 1 FROM session_turn_state WHERE session_turn_soul_id=?1 AND status='running' AND id=?9
                AND version=(SELECT max(version) FROM session_turn_state WHERE session_turn_soul_id=?1))",
            params![row.turn_id,row.session_id,row.owner.owner_pid,row.owner.owner_started_at,payload,owner.owner_pid,owner.owner_started_at,now_ms(),state.as_str()])? == 1)
        })
    }

    fn abandon_parked_run(
        &self,
        row: &PendingTurn,
        state: Option<&TurnStateId>,
    ) -> vis_store::Result<bool> {
        self.write(|db| abandon_on(db, row, state))
    }

    /// Interrupt the latest run left by a dead gateway. Only owner work can hold the queue.
    fn interrupt_abandoned_run(
        &self,
        sid: &str,
        tid: &str,
        state: &TurnStateId,
    ) -> vis_store::Result<bool> {
        self.write(|db| interrupt_run(db, sid, tid, state))
    }

    /// Interrupt each abandoned run in one write transaction. Return the ones that changed.
    ///
    /// A store keeps a launch receipt for each turn, so startup can check
    /// thousands of runs. Check only the runs whose state is still running.
    fn interrupt_abandoned_runs(
        &self,
        runs: &[AbandonedRun],
    ) -> vis_store::Result<Vec<AbandonedRun>> {
        self.write(|db| interrupt_runs(db, runs))
    }

    fn delete_pending_turn(&self, id: &str) -> vis_store::Result<bool> {
        self.write(|db| {
            Ok(crate::execute_cached(
                db,
                "DELETE FROM gateway_pending_turn WHERE turn_id=?1",
                [id],
            )? > 0)
        })
    }

    fn parked_run(&self, id: &str) -> vis_store::Result<Option<PendingTurn>> {
        self.read(|db| parked_on(db, id))
    }

    fn queued_turn(&self, sid: &str, id: &str) -> vis_store::Result<Option<PendingTurn>> {
        self.read(|db| queued_on(db, sid, id))
    }

    /// Every queued and parked row. One damaged payload never fails the listing: a
    /// single bad row must not stop the start and hide the turns that can recover.
    /// An unreadable hold keeps its session held, as after a failed turn.
    fn list_pending_turns(&self) -> vis_store::Result<PendingTurns> {
        self.read(|db| {
            let turns = ALL_PENDING.all(db, [])?;
            // A damaged hold keeps its session held: dropping it would run a paused queue.
            let holds = rows(
                db,
                "SELECT session_id,payload FROM gateway_queue_hold",
                [],
                |r| Ok((r.get::<_, String>(0)?, r.get::<_, String>(1)?)),
            )?
            .into_iter()
            .map(|(id, v)| (id, foreign::read(&v).unwrap_or_default()))
            .collect();
            Ok(PendingTurns { turns, holds })
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_store::{NewSession, PendingKind, PendingOwner, PendingTurnInput, SessionStore as _};

    fn parked(store: &SqliteStore, sid: &str, tid: &str, position: usize) {
        store
            .write(|db| {
                put(
                    db,
                    sid,
                    &PendingTurnInput {
                        turn_id: tid.to_owned(),
                        payload: r#"{"format":1}"#.into(),
                    },
                    PendingKind::Parked,
                    position,
                    PendingOwner {
                        owner_pid: None,
                        owner_started_at: None,
                    },
                    0,
                )
            })
            .unwrap();
    }

    #[test]
    fn interruption_failure_rolls_back_checkpoint_and_replay_deletion() {
        let store = SqliteStore::memory().unwrap();
        let sid = store
            .session_create(&NewSession {
                root: "/work".into(),
                ..Default::default()
            })
            .unwrap();
        let turn = NewTurn {
            id: Some("turn".into()),
            session_id: sid.clone(),
            status: Some(TurnStatus::Running),
            ..Default::default()
        };
        let claim = store
            .claim_recoverable_turn(&turn, &QueueUpdate::default(), None, None)
            .unwrap();
        parked(&store, &sid, "turn", 0);
        let row = store.parked_run("turn").unwrap().unwrap();
        let filter = AggregateFilter::parked_steps(&sid, &claim.state_id);
        store
            .extension_aggregate_put(&NewAggregate {
                kind: AggregateKind::ParkedStep,
                key: AggregateKey::Text("1".into()),
                index: None,
                content: None,
                session: Some(sid.clone()),
                turn_state: Some(claim.state_id.clone()),
            })
            .unwrap();
        store.write(|db| {
            db.execute_batch("CREATE TEMP TRIGGER refuse_interrupt BEFORE UPDATE OF status ON session_turn_state
                BEGIN SELECT RAISE(ABORT, 'cannot interrupt'); END;")?;
            Ok(())
        }).unwrap();
        assert!(
            !store
                .abandon_parked_run(&row, Some(&TurnStateId::new("stale")))
                .unwrap()
        );
        assert!(
            store
                .abandon_parked_run(&row, Some(&claim.state_id))
                .is_err()
        );
        assert_eq!(store.parked_run("turn").unwrap(), Some(row));
        assert_eq!(store.extension_aggregate_list(&filter).unwrap().len(), 1);
    }

    /// A payload that is not JSON and a hold that is not JSON stay in the store.
    /// Neither may stop the listing: one damaged row would hide every recoverable turn.
    /// The damaged hold still holds its session, because its queue stays paused.
    #[test]
    fn a_damaged_payload_keeps_the_pending_listing_readable() {
        let store = SqliteStore::memory().unwrap();
        let sid = store
            .session_create(&NewSession {
                root: "/work".into(),
                ..Default::default()
            })
            .unwrap();
        parked(&store, &sid, "good", 0);
        parked(&store, &sid, "damaged", 1);
        store
            .write(|db| {
                db.execute(
                    "UPDATE gateway_pending_turn SET payload='}' WHERE turn_id='damaged'",
                    [],
                )?;
                db.execute(
                    "INSERT INTO gateway_queue_hold(session_id,payload,updated_at) VALUES(?1,'}',0)",
                    [&sid],
                )?;
                Ok(())
            })
            .unwrap();
        let listed = store.list_pending_turns().unwrap();
        assert_eq!(listed.turns[0].payload, r#"{"format":1}"#);
        assert_eq!(listed.turns[1].payload, "}");
        assert_eq!(listed.holds[&sid], QueueHold::default());
    }
}
