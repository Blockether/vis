//! The stored transcript steps. A step is stored as the gateway sends it: one row
//! per turn state and position, replaced while the step is open.

use crate::columns::{Cells, Columns, Select, columns, select};
use crate::types::*;
use crate::{Result, SqliteStore, now_ms, packed_json, rows, turns::latest_run};
use rusqlite::{Connection, params};
use std::collections::BTreeMap;
use vis_contract::{
    calls::{StoredCall, Unfinished},
    ids::StepId,
    steps::{Step, StepBlock, StepRecord, StepRevision, StepStatus},
};

/// Write one step of the turn state `state`.
fn upsert(db: &Connection, state: &TurnStateId, step: &PackedStep) -> Result<()> {
    crate::execute_cached(
        db,
        "INSERT INTO session_turn_step(session_turn_state_id,position,revision,status,view,updated_at)
         VALUES(?1,?2,?3,?4,?5,?6)
         ON CONFLICT(session_turn_state_id,position) DO UPDATE SET
         revision=excluded.revision,status=excluded.status,view=excluded.view,updated_at=excluded.updated_at
         WHERE excluded.revision>revision",
        params![
            state.as_str(),
            step.position,
            step.revision,
            step.status.wire(),
            packed_json::column(&step.view),
            now_ms()
        ],
    )?;
    Ok(())
}

/// The short columns of step `p` of turn state `t`.
struct Head {
    turn: String,
    position: u64,
    revision: u64,
    status: StepStatus,
}

const HEAD: Columns<Head> = columns!(Head {
    turn: "t.turn",
    position: "p.position",
    revision: "p.revision",
    status: "p.status" => status,
});

fn status(cells: &mut Cells<'_>) -> rusqlite::Result<StepStatus> {
    let status = cells.text()?.and_then(StepStatus::from_wire);
    Ok(status.unwrap_or(StepStatus::Interrupted))
}

impl Head {
    fn revision(&self) -> StepRevision {
        StepRevision {
            id: StepId::at(&self.turn, self.position),
            position: self.position,
            revision: self.revision,
            status: self.status,
        }
    }
}

/// A step that only its short columns still tell about, so that one bad row never hides a turn.
fn bare(row: StepRevision) -> Step {
    Step::new(row.id, row.position, row.revision, row.status, Vec::new())
}

pub(crate) struct RecordRow {
    head: Head,
    /// The id of the model call.
    call: Option<String>,
    record: Option<StepRecord>,
}

const RECORD: Columns<RecordRow> = columns!(RecordRow {
    head: HEAD.list => HEAD.read,
    call: "p.iteration_id",
    record: "p.view" => record,
});

fn record(cells: &mut Cells<'_>) -> rusqlite::Result<Option<StepRecord>> {
    Ok(cells.packed(StepRecord::from_json)?.flatten())
}

impl RecordRow {
    fn take_record(&mut self) -> StepRecord {
        let record = self.record.take();
        record.unwrap_or_else(|| bare(self.head.revision()).into())
    }
}

/// The step that a client gets. The calls that wait show only when the step is closed.
struct ShownRow {
    head: Head,
    call: Option<String>,
    /// Whether the query reads the view.
    is_shown: bool,
    /// `None` also when the view is not readable.
    step: Option<Step>,
}

const SHOWN: Columns<ShownRow> = columns!(ShownRow {
    head: HEAD.list => HEAD.read,
    call: "p.iteration_id",
    is_shown: "p.position>t.after",
    step: "CASE WHEN p.position>t.after THEN p.view END" => shown,
});

fn shown(cells: &mut Cells<'_>) -> rusqlite::Result<Option<Step>> {
    Ok(cells.packed(Step::from_json)?.flatten())
}

/// The steps of the latest attempt of each turn in a JSON array. Only the views of the newest `?2`
/// are read.
const SHOWN_OF_TURNS: Select<ShownRow> = select!(
    "WITH latest AS MATERIALIZED (SELECT value turn,(SELECT id FROM session_turn_state
         WHERE session_turn_soul_id=value ORDER BY version DESC LIMIT 1) state FROM json_each(?1)),
     whole AS MATERIALIZED (SELECT turn,state,CASE WHEN ?2<0 THEN 0 ELSE coalesce(
         (SELECT position FROM session_turn_step WHERE session_turn_state_id=state
         ORDER BY position DESC LIMIT 1 OFFSET ?2),0) END after FROM latest)" => SHOWN,
    "FROM whole t JOIN session_turn_step p ON p.session_turn_state_id=t.state ORDER BY p.position"
);

/// Close a step that no gateway runs any more.
pub(crate) fn closed(record: &mut StepRecord, status: StepStatus) {
    if record.step.status == StepStatus::Running {
        record.step.revision = record.step.revision.saturating_add(1);
        record.close(status, None);
    }
}

/// Close each running step of the turn state `state` with `status`.
pub(crate) fn close(db: &Connection, status: StepStatus, state: &TurnStateId) -> Result<usize> {
    let open = OPEN_OF_STATE.all(db, [state.as_str()])?;
    let count = open.len();
    for mut row in open {
        let mut record = row.take_record();
        closed(&mut record, status);
        upsert(db, state, &PackedStep::new(&record)?)?;
    }
    Ok(count)
}

/// A step after the id of its model call.
type Linked = (Option<String>, StepRecord);

const STATE_FROM: &str =
    "FROM (SELECT id state,session_turn_soul_id turn FROM session_turn_state WHERE id=?1) t
    JOIN session_turn_step p ON p.session_turn_state_id=t.state";
const OF_STATE: Select<RecordRow> = select!(RECORD, STATE_FROM, " ORDER BY p.position");
const OPEN_OF_STATE: Select<RecordRow> = select!(
    RECORD,
    STATE_FROM,
    " WHERE p.status='running' ORDER BY p.position"
);

/// The stored steps of one turn state.
pub(crate) fn state_steps(db: &Connection, state: &TurnStateId) -> Result<Vec<Linked>> {
    let mut found = Vec::new();
    OF_STATE.each(db, [state.as_str()], |mut row| {
        found.push((row.call.take(), row.take_record()));
        Ok(())
    })?;
    Ok(found)
}

/// Write a copy of `record` into `state`. An open step of the copy is cancelled.
pub(crate) fn put_copy(
    db: &Connection,
    state: &TurnStateId,
    turn: &str,
    mut record: StepRecord,
    call: Option<&str>,
) -> Result<()> {
    closed(&mut record, StepStatus::Cancelled);
    record.step.move_to(turn);
    let step = PackedStep::new(&record)?;
    upsert(db, state, &step)?;
    link(db, state, step.position, call)
}

/// Name the model call of the step at `position`.
pub(crate) fn link(
    db: &Connection,
    state: &TurnStateId,
    position: i64,
    call: Option<&str>,
) -> Result<()> {
    crate::execute_cached(
        db,
        "UPDATE session_turn_step SET iteration_id=?3 WHERE session_turn_state_id=?1 AND position=?2",
        params![state.as_str(), position, call],
    )?;
    Ok(())
}

pub(crate) fn turns_steps_on(
    db: &Connection,
    ids: &[String],
    newest: Option<usize>,
) -> Result<BTreeMap<String, Vec<StoredStep>>> {
    // SQLite reads a negative limit as no limit.
    let newest = newest.map_or(-1, |count| i64::try_from(count).unwrap_or(i64::MAX));
    let mut found: BTreeMap<String, Vec<StoredStep>> =
        ids.iter().map(|id| (id.clone(), Vec::new())).collect();
    for batch in ids.chunks(500) {
        let ids = serde_json::to_string(batch)?;
        SHOWN_OF_TURNS.each(db, params![ids, newest], |row| {
            let revision = row.head.revision();
            let unreadable = || row.is_shown.then(|| bare(revision.clone()));
            let step = row.step.or_else(unreadable);
            found.entry(row.head.turn).or_default().push(StoredStep {
                iteration_id: row.call,
                revision,
                step,
            });
            Ok(())
        })?;
    }
    Ok(found)
}

/// The steps without a saved model call of the latest attempt of each turn in a JSON array.
/// The `CROSS JOIN` sets the order. For the `EXCEPT` alone, SQLite reads the calls of all sessions.
pub(crate) const UNFINISHED: Select<RecordRow> = select!(
    "WITH latest AS MATERIALIZED (SELECT value turn,(SELECT id FROM session_turn_state
        WHERE session_turn_soul_id=value ORDER BY version DESC LIMIT 1) state FROM json_each(?1)),
    open AS MATERIALIZED (
        SELECT p.session_turn_state_id state,p.position FROM latest
        JOIN session_turn_step p ON p.session_turn_state_id=latest.state
        EXCEPT SELECT i.session_turn_state_id,i.position FROM latest
        CROSS JOIN session_turn_iteration i ON i.session_turn_state_id=latest.state
        WHERE i.status!='interrupted')" => RECORD,
    "FROM open JOIN latest t ON t.state=open.state
    JOIN session_turn_step p ON p.session_turn_state_id=open.state AND p.position=open.position
    WHERE p.iteration_id IS NULL ORDER BY p.position"
);

/// The steps of the latest attempt of each turn that have no saved model call. The positions
/// come from the short columns, so that no other step view is read.
pub(crate) fn unfinished_on(
    db: &Connection,
    ids: &[String],
) -> Result<BTreeMap<String, Vec<ReplayIteration>>> {
    let mut found = BTreeMap::<String, Vec<ReplayIteration>>::new();
    for batch in ids.chunks(500) {
        UNFINISHED.each(db, [serde_json::to_string(batch)?], |mut row| {
            let position = i64::try_from(row.head.position).unwrap_or(i64::MAX);
            let step = unfinished(position, row.take_record());
            found.entry(row.head.turn).or_default().push(step);
            Ok(())
        })?;
    }
    Ok(found)
}

/// The replay data of a step whose model call was not saved.
fn unfinished(position: i64, mut record: StepRecord) -> ReplayIteration {
    closed(&mut record, StepStatus::Interrupted);
    let mut step = record.step;
    // The calls that never started are after the ones that ran.
    step.blocks.sort_by_key(|block| block.index);
    ReplayIteration {
        position,
        forms: step.blocks.into_iter().map(stored_call).collect(),
        assistant_prose: step.assistant_prose.filter(|text| !text.trim().is_empty()),
        user_input: step.user_input.unwrap_or_default(),
        is_unfinished: true,
    }
}

/// The call that a block shows.
fn stored_call(block: StepBlock) -> StoredCall {
    let unfinished = match block.status {
        StepStatus::Cancelled | StepStatus::Interrupted => Some(if block.started_at.is_some() {
            Unfinished::Interrupted
        } else {
            Unfinished::NotRun
        }),
        StepStatus::Running | StepStatus::Done | StepStatus::Failed => None,
    };
    StoredCall {
        src: block.code.given().flatten(),
        tool_call_id: block.tool_call_id,
        stdout: block.stdout,
        error: block.error,
        result_detail: block.result_detail,
        unfinished,
        ..StoredCall::default()
    }
}

impl StepStore for SqliteStore {
    fn step_put(
        &self,
        turn_id: &str,
        state: Option<&TurnStateId>,
        step: &PackedStep,
    ) -> vis_store::Result<bool> {
        self.write_scoped(|db| {
            let Some(run) = latest_run(db, turn_id)?.filter(|run| run.accepts(state)) else {
                return Ok((false, None));
            };
            upsert(db, &run.state, step)?;
            Ok((true, Some(run.owner.into())))
        })
    }

    fn turns_steps(
        &self,
        ids: &[String],
        newest: Option<usize>,
    ) -> vis_store::Result<BTreeMap<String, Vec<StoredStep>>> {
        self.read(|db| turns_steps_on(db, ids, newest))
    }

    fn unfinished_steps(
        &self,
        ids: &[String],
    ) -> vis_store::Result<BTreeMap<String, Vec<ReplayIteration>>> {
        self.read(|db| unfinished_on(db, ids))
    }

    fn delivered_input(
        &self,
        ids: &[String],
    ) -> vis_store::Result<BTreeMap<String, Vec<ReplayIteration>>> {
        self.read(|db| crate::iterations::delivered_input_on(db, ids))
    }

    fn interrupt_open_steps(&self, keep: &[TurnStateId]) -> vis_store::Result<usize> {
        self.write(|db| {
            let open = rows(
                db,
                "SELECT DISTINCT session_turn_state_id FROM session_turn_step WHERE status='running'",
                [],
                |r| Ok(TurnStateId::new(r.get::<_, String>(0)?)),
            )?;
            let mut count = 0_usize;
            for state in open.iter().filter(|state| !keep.contains(state)) {
                count = count.saturating_add(close(db, StepStatus::Interrupted, state)?);
            }
            Ok(count)
        })
    }
}
