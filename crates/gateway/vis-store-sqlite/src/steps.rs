//! The stored transcript steps. A step is stored as the gateway sends it: one row
//! per turn state and position, replaced while the step is open.

use crate::types::*;
use crate::{Result, SqliteStore, now_ms, packed_json, rows, turns::latest_run};
use rusqlite::{Connection, Row, params};
use serde_json::{Map, Value, json};
use std::collections::BTreeMap;
use vis_contract::gateway::{Step, StepBlock, StepRecord, StepRevision, StepStatus};
use vis_contract::ids::StepId;

/// Write one step of the turn state `state`.
fn upsert(db: &Connection, state: &str, step: &PackedStep) -> Result<()> {
    crate::execute_cached(
        db,
        "INSERT INTO session_turn_step(session_turn_state_id,position,revision,status,view,updated_at)
         VALUES(?1,?2,?3,?4,?5,?6)
         ON CONFLICT(session_turn_state_id,position) DO UPDATE SET
         revision=excluded.revision,status=excluded.status,view=excluded.view,updated_at=excluded.updated_at
         WHERE excluded.revision>revision",
        params![
            state,
            step.position,
            step.revision,
            step.status.wire(),
            packed_json::column(&step.view),
            now_ms()
        ],
    )?;
    Ok(())
}

/// The short columns of the row of a step of `turn`.
fn revision(r: &Row<'_>, turn: &str) -> rusqlite::Result<StepRevision> {
    let position = r.get("position")?;
    let status: String = r.get("status")?;
    Ok(StepRevision {
        id: StepId::at(turn, position),
        position,
        revision: r.get("revision")?,
        status: StepStatus::from_wire(&status).unwrap_or(StepStatus::Interrupted),
    })
}

/// A step that only its short columns still tell about, so that one bad row never hides a turn.
fn bare(row: StepRevision) -> Step {
    Step::new(row.id, row.position, row.revision, row.status, Vec::new())
}

fn record(r: &Row<'_>, turn: &str) -> rusqlite::Result<StepRecord> {
    let view = packed_json::json(r, "view")?;
    Ok(match view.and_then(StepRecord::read) {
        Some(record) => record,
        None => bare(revision(r, turn)?).into(),
    })
}

/// The step that a client gets. The calls that wait show only when the step is closed.
fn step(r: &Row<'_>, row: &StepRevision) -> rusqlite::Result<Option<Step>> {
    let Some(text) = packed_json::text(r, "view")? else {
        return Ok(None);
    };
    if let Ok(step) = serde_json::from_slice(&text) {
        return Ok(Some(step));
    }
    let step = packed_json::json(r, "view")?.and_then(Step::read);
    Ok(Some(step.unwrap_or_else(|| bare(row.clone()))))
}

/// Close a step that no gateway runs any more.
pub(crate) fn closed(record: &mut StepRecord, status: StepStatus) {
    if record.step.status == StepStatus::Running {
        record.step.revision = record.step.revision.saturating_add(1);
        record.close(status, None);
    }
}

/// Close each running step of the turn state `state` with `status`.
pub(crate) fn close(db: &Connection, status: StepStatus, state: &str) -> Result<usize> {
    let open = steps_where(db, state, "AND p.status='running'")?;
    let count = open.len();
    for (_, mut record) in open {
        closed(&mut record, status);
        upsert(db, state, &PackedStep::new(&record)?)?;
    }
    Ok(count)
}

/// A step after the id of its model call.
type Linked = (Option<String>, StepRecord);

/// The stored steps of one turn state.
pub(crate) fn state_steps(db: &Connection, state: &str) -> Result<Vec<Linked>> {
    steps_where(db, state, "")
}

fn steps_where(db: &Connection, state: &str, only: &str) -> Result<Vec<Linked>> {
    rows(
        db,
        &format!(
            "SELECT s.session_turn_soul_id turn,p.position,p.revision,p.status,p.iteration_id,p.view
             FROM session_turn_step p JOIN session_turn_state s ON s.id=p.session_turn_state_id
             WHERE p.session_turn_state_id=?1 {only} ORDER BY p.position"
        ),
        [state],
        |r| {
            Ok((
                r.get("iteration_id")?,
                record(r, &r.get::<_, String>("turn")?)?,
            ))
        },
    )
}

/// Write a copy of `record` into `state`. An open step of the copy is cancelled.
pub(crate) fn put_copy(
    db: &Connection,
    state: &str,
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
pub(crate) fn link(db: &Connection, state: &str, position: i64, call: Option<&str>) -> Result<()> {
    crate::execute_cached(
        db,
        "UPDATE session_turn_step SET iteration_id=?3 WHERE session_turn_state_id=?1 AND position=?2",
        params![state, position, call],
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
        for (turn, step) in rows(
            db,
            "WITH latest AS MATERIALIZED (SELECT value turn,(SELECT id FROM session_turn_state
                 WHERE session_turn_soul_id=value ORDER BY version DESC LIMIT 1) state FROM json_each(?1)),
             whole AS MATERIALIZED (SELECT turn,state,CASE WHEN ?2<0 THEN 0 ELSE coalesce(
                 (SELECT position FROM session_turn_step WHERE session_turn_state_id=state
                 ORDER BY position DESC LIMIT 1 OFFSET ?2),0) END after FROM latest)
             SELECT whole.turn,p.position,p.iteration_id,p.revision,p.status,
                 CASE WHEN p.position>whole.after THEN p.view END view
             FROM whole JOIN session_turn_step p ON p.session_turn_state_id=whole.state
             ORDER BY p.position",
            params![serde_json::to_string(batch)?, newest],
            |r| {
                let turn: String = r.get(0)?;
                let revision = revision(r, &turn)?;
                let stored = StoredStep {
                    iteration_id: r.get("iteration_id")?,
                    step: step(r, &revision)?,
                    revision,
                };
                Ok((turn, stored))
            },
        )? {
            found.entry(turn).or_default().push(step);
        }
    }
    Ok(found)
}

/// The steps of the latest attempt of each turn that have no saved model call. The positions
/// come from the short columns, so that no other step view is read.
pub(crate) fn unfinished_on(
    db: &Connection,
    ids: &[String],
) -> Result<BTreeMap<String, Vec<ReplayIteration>>> {
    let mut found = BTreeMap::<String, Vec<ReplayIteration>>::new();
    for batch in ids.chunks(500) {
        for (turn, step) in rows(
            db,
            "WITH latest AS MATERIALIZED (SELECT value turn,(SELECT id FROM session_turn_state
                 WHERE session_turn_soul_id=value ORDER BY version DESC LIMIT 1) state FROM json_each(?1)),
             open AS MATERIALIZED (
                 SELECT p.session_turn_state_id state,p.position FROM latest
                 JOIN session_turn_step p ON p.session_turn_state_id=latest.state
                 EXCEPT SELECT i.session_turn_state_id,i.position FROM latest
                 JOIN session_turn_iteration i ON i.session_turn_state_id=latest.state
                 WHERE i.status!='interrupted')
             SELECT latest.turn,p.position,p.revision,p.status,p.view FROM open
             JOIN latest ON latest.state=open.state
             JOIN session_turn_step p ON p.session_turn_state_id=open.state AND p.position=open.position
             WHERE p.iteration_id IS NULL ORDER BY p.position",
            [serde_json::to_string(batch)?],
            |r| {
                let turn: String = r.get(0)?;
                let step = unfinished(r.get(1)?, record(r, &turn)?);
                Ok((turn, step))
            },
        )? {
            found.entry(turn).or_default().push(step);
        }
    }
    Ok(found)
}

/// The replay data of a step whose model call was not saved.
fn unfinished(position: i64, mut record: StepRecord) -> ReplayIteration {
    closed(&mut record, StepStatus::Interrupted);
    let mut step = record.step;
    // The calls that never started are after the ones that ran.
    step.blocks.sort_by_key(|block| block.index);
    let input = step.user_input.unwrap_or_default();
    ReplayIteration {
        position,
        forms: step.blocks.into_iter().map(form).collect(),
        assistant_prose: step.assistant_prose.filter(|text| !text.trim().is_empty()),
        user_input: input.into_iter().map(|input| json!(input)).collect(),
        is_unfinished: true,
    }
}

/// The stored form of a call.
fn form(block: StepBlock) -> Value {
    let unfinished = match block.status {
        StepStatus::Cancelled | StepStatus::Interrupted => Some(if block.started_at.is_some() {
            "interrupted"
        } else {
            "not_run"
        }),
        StepStatus::Running | StepStatus::Done | StepStatus::Failed => None,
    };
    let fields = [
        ("tool_call_id", block.tool_call_id),
        ("stdout", block.stdout),
        ("error", block.error),
        ("unfinished", unfinished.map(str::to_owned)),
    ];
    let mut form = Map::from_iter([("src".to_owned(), json!(block.code.value()))]);
    form.extend(
        fields
            .into_iter()
            .filter_map(|(key, value)| Some((key.to_owned(), value?.into()))),
    );
    Value::Object(form)
}

impl StepStore for SqliteStore {
    fn step_put(
        &self,
        turn_id: &str,
        state: Option<&str>,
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

    fn interrupt_open_steps(&self, keep: &[String]) -> vis_store::Result<usize> {
        self.write(|db| {
            let open = rows(
                db,
                "SELECT DISTINCT session_turn_state_id FROM session_turn_step WHERE status='running'",
                [],
                |r| r.get::<_, String>(0),
            )?;
            let mut count = 0_usize;
            for state in open.iter().filter(|state| !keep.contains(state)) {
                count = count.saturating_add(close(db, StepStatus::Interrupted, state)?);
            }
            Ok(count)
        })
    }
}
