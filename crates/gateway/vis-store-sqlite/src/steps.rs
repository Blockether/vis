//! The stored transcript steps. A step is stored as the gateway sends it: one row
//! per turn state and position, replaced while the step is open.

use crate::columns::{Cells, Columns, Select, columns, select, text};
use crate::types::*;
use crate::{Result, SqliteStore, now_ms, packed_json, rows, turns::latest_run};
use rusqlite::{Connection, params};
use std::collections::BTreeMap;
use vis_codec::wire::canonical_json_len;
use vis_contract::{
    calls::{StoredCall, Unfinished},
    ids::StepId,
    steps::{Step, StepBlock, StepRead, StepRecord, StepRevision, StepStatus},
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
    cells.packed(StepRecord::from_json)
}

impl RecordRow {
    fn take_record(&mut self) -> StepRecord {
        let record = self.record.take();
        record.unwrap_or_else(|| bare(self.head.revision()).into())
    }
}

/// The short columns of a step that a client gets. Its view is the last column of the query.
struct ShownRow {
    head: Head,
    call: Option<String>,
    /// Whether the read takes the step in full.
    is_shown: bool,
}

const IS_SHOWN: &str =
    "p.position>t.after AND (?4 IS NULL OR p.position IN (SELECT value FROM json_each(?4)))";
const SHOWN: Columns<ShownRow> = columns!(ShownRow {
    head: HEAD.list => HEAD.read,
    call: "p.iteration_id",
    is_shown: IS_SHOWN,
});

/// How many times longer a stored step can be than the one that a client gets: an open one also
/// holds the calls that wait.
const STORED_LONGER: usize = 2;

/// The steps of the latest attempt of each turn in a JSON array, from the newest. A view is read
/// only when it is one of the newest `?2`, these views have at most `?3` stored bytes together, and
/// its position is in the JSON array `?4`. The length of a stored view comes from the head of its
/// row, so a view that is much too large costs nothing.
const SHOWN_OF_TURNS: &str = text!(
    "WITH latest AS MATERIALIZED (SELECT value turn,(SELECT id FROM session_turn_state
         WHERE session_turn_soul_id=value ORDER BY version DESC LIMIT 1) state FROM json_each(?1)),
     whole AS MATERIALIZED (SELECT turn,state,CASE WHEN ?2<0 THEN 0 ELSE max(coalesce(
         (SELECT position FROM session_turn_step WHERE session_turn_state_id=state
         ORDER BY position DESC LIMIT 1 OFFSET ?2),0),coalesce(
         (SELECT max(position) FROM (SELECT position,sum(octet_length(view)) OVER (
             ORDER BY position DESC) bytes FROM session_turn_step
             WHERE session_turn_state_id=state ORDER BY position DESC LIMIT ?2)
         WHERE bytes>?3),0)) END after FROM latest) SELECT ",
    SHOWN.list,
    ",CASE WHEN ",
    IS_SHOWN,
    " THEN p.view END FROM whole t JOIN session_turn_step p ON p.session_turn_state_id=t.state
     ORDER BY p.position DESC"
);

/// The steps of a turn, from the newest, and the bytes that are free for one more. A turn that is
/// full has none.
struct Newest {
    steps: Vec<StoredStep>,
    free: Option<usize>,
}

impl Newest {
    /// Whether a step with this stored length can fit. One that cannot ends the read of the turn.
    fn has_room(&mut self, stored: usize) -> bool {
        self.free = self.free.filter(|free| stored / STORED_LONGER <= *free);
        self.free.is_some()
    }

    /// The step, when it fits. A limit counts what the client gets.
    fn take(&mut self, step: Step, is_limited: bool) -> Option<Step> {
        if is_limited {
            let shown = canonical_json_len(&step);
            self.free = self.free.and_then(|free| free.checked_sub(shown));
        }
        self.free.map(|_| step)
    }
}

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
    read: &StepRead,
) -> Result<BTreeMap<String, Vec<StoredStep>>> {
    let most = |count| i64::try_from(count).unwrap_or(i64::MAX);
    // SQLite reads a negative limit as no limit.
    let (steps, bytes) = match read {
        StepRead::Newest(limit) => (most(limit.steps), limit.bytes),
        StepRead::All | StepRead::At(_) => (-1, usize::MAX),
    };
    let is_limited = matches!(read, StepRead::Newest(_));
    let positions = match read {
        StepRead::At(positions) => Some(vis_codec::json::to_string(positions)?),
        StepRead::All | StepRead::Newest(_) => None,
    };
    let empty = || Newest {
        steps: Vec::new(),
        free: Some(bytes),
    };
    let mut found: BTreeMap<_, _> = ids.iter().map(|id| (id.clone(), empty())).collect();
    for batch in ids.chunks(500) {
        let ids = vis_codec::json::to_string(batch)?;
        let stored = most(bytes.saturating_mul(STORED_LONGER));
        let params = params![ids, steps, stored, positions];
        crate::select_rows(db, SHOWN_OF_TURNS, params, &mut |row| {
            let mut cells = Cells::new(row);
            let row = (SHOWN.read)(&mut cells)?;
            let view = cells.raw()?;
            cells.end();
            let revision = row.head.revision();
            let turn = found.entry(row.head.turn).or_insert_with(empty);
            let is_read = row.is_shown && turn.has_room(packed_json::length(view));
            let step = if is_read {
                let step = cells.unpack(view, |text| serde_json::from_slice(text))?;
                let step = step.unwrap_or_else(|| bare(revision.clone()));
                turn.take(step, is_limited)
            } else {
                None
            };
            turn.steps.push(StoredStep {
                iteration_id: row.call,
                revision,
                step,
            });
            Ok(())
        })?;
    }
    let in_order = |mut turn: Newest| {
        turn.steps.reverse();
        turn.steps
    };
    let found = found.into_iter();
    Ok(found.map(|(id, turn)| (id, in_order(turn))).collect())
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
        UNFINISHED.each(db, [vis_codec::json::to_string(batch)?], |mut row| {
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
        read: &StepRead,
    ) -> vis_store::Result<BTreeMap<String, Vec<StoredStep>>> {
        self.read(|db| turns_steps_on(db, ids, read))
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
