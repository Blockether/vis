//! The stored transcript steps. A step is stored as the gateway sends it: one row
//! per turn state and position, replaced while the step is open.

use crate::types::*;
use crate::{Result, SqliteStore, now_ms, packed_json, rows, turns::latest_turn};
use rusqlite::{Connection, params};
use serde_json::{Map, Value};
use std::collections::BTreeMap;

/// Write one step of the turn state `state`.
fn upsert(db: &Connection, state: &str, step: &Value) -> Result<()> {
    let number = |key: &str| {
        step[key]
            .as_i64()
            .filter(|n| *n >= 1)
            .ok_or(Error::Invalid("The step is not valid."))
    };
    let status = step["status"]
        .as_str()
        .ok_or(Error::Invalid("The step is not valid."))?;
    crate::execute_cached(
        db,
        "INSERT INTO session_turn_step(session_turn_state_id,position,revision,status,view,updated_at)
         VALUES(?1,?2,?3,?4,?5,?6)
         ON CONFLICT(session_turn_state_id,position) DO UPDATE SET
         revision=excluded.revision,status=excluded.status,view=excluded.view,updated_at=excluded.updated_at
         WHERE excluded.revision>revision",
        params![
            state,
            number("position")?,
            number("revision")?,
            status,
            packed_json::pack(step)?,
            now_ms()
        ],
    )?;
    Ok(())
}

/// The calls that wait to run. Only the stored open step has them (`vis_engine::step_view`).
const WAITING: &str = "waiting";

pub(crate) fn is_running(step: &Value) -> bool {
    step["status"] == "running"
}

/// Take the field `key` out of `value`, or null.
fn take(value: &mut Value, key: &str) -> Value {
    value.get_mut(key).map(Value::take).unwrap_or_default()
}

/// Close a running step and its running blocks with `status`. A call that never started
/// becomes a block. The start of a call whose reply did not complete goes away.
pub(crate) fn closed(step: &mut Value, status: &str) {
    step["status"] = status.into();
    step["revision"] = step["revision"]
        .as_i64()
        .unwrap_or_default()
        .saturating_add(1)
        .into();
    let waiting = step.as_object_mut().and_then(|row| row.remove(WAITING));
    let Some(blocks) = step["blocks"].as_array_mut() else {
        return;
    };
    blocks.retain(|block| block["status"] != "running" || block.get("started_at").is_some());
    for block in blocks.iter_mut() {
        if block["status"] == "running" {
            block["status"] = status.into();
        }
    }
    let never_ran = if status == "interrupted" {
        status
    } else {
        "cancelled"
    };
    if let Some(Value::Array(waiting)) = waiting {
        blocks.extend(waiting.into_iter().map(|mut call| {
            if let Some(call) = call.as_object_mut() {
                call.insert("status".into(), never_ran.into());
            }
            call
        }));
    }
}

fn open_steps(db: &Connection) -> Result<Vec<(String, Value)>> {
    rows(
        db,
        "SELECT session_turn_state_id,view FROM session_turn_step WHERE status='running'",
        [],
        |r| {
            Ok((
                r.get::<_, String>(0)?,
                packed_json::json(r, "view")?.unwrap_or_default(),
            ))
        },
    )
}

/// Close each running step with `status`, in the states that `wanted` names.
pub(crate) fn close(db: &Connection, status: &str, wanted: impl Fn(&str) -> bool) -> Result<usize> {
    let mut count = 0_usize;
    for (state, mut step) in open_steps(db)? {
        if wanted(&state) {
            closed(&mut step, status);
            upsert(db, &state, &step)?;
            count = count.saturating_add(1);
        }
    }
    Ok(count)
}

/// Give a copied step and its blocks the ids of the turn `turn`.
pub(crate) fn rename(step: &mut Value, turn: &str) {
    let id = format!("{turn}:{}", step["position"].as_i64().unwrap_or_default());
    for block in step["blocks"].as_array_mut().into_iter().flatten() {
        block["id"] = format!("{id}:{}", block["index"].as_i64().unwrap_or_default()).into();
    }
    step["id"] = id.into();
}

/// The stored steps of one turn state, with the model call of each.
pub(crate) fn state_steps(db: &Connection, state: &str) -> Result<Vec<StoredStep>> {
    rows(
        db,
        "SELECT position,iteration_id,view FROM session_turn_step WHERE session_turn_state_id=?1 ORDER BY position",
        [state],
        |r| {
            Ok(StoredStep {
                position: r.get(0)?,
                iteration_id: r.get(1)?,
                step: packed_json::json(r, "view")?.unwrap_or_default(),
            })
        },
    )
}

/// Write a copy of `source` into `state`. An open step of the copy is cancelled.
pub(crate) fn put_copy(
    db: &Connection,
    state: &str,
    turn: &str,
    mut source: StoredStep,
) -> Result<()> {
    if is_running(&source.step) {
        closed(&mut source.step, "cancelled");
    }
    rename(&mut source.step, turn);
    upsert(db, state, &source.step)?;
    link(db, state, source.position, source.iteration_id.as_deref())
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
        for (turn, mut step) in rows(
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
                let position: i64 = r.get(1)?;
                let step = match packed_json::json(r, "view")? {
                    Some(step) => step,
                    None => serde_json::json!({"id":format!("{turn}:{position}"),"position":position,
                        "revision":r.get::<_, i64>(3)?,"status":r.get::<_, String>(4)?}),
                };
                Ok((
                    turn,
                    StoredStep {
                        position,
                        iteration_id: r.get(2)?,
                        step,
                    },
                ))
            },
        )? {
            if let Some(view) = step.step.as_object_mut() {
                view.remove(WAITING);
            }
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
             SELECT latest.turn,p.position,p.view FROM open
             JOIN latest ON latest.state=open.state
             JOIN session_turn_step p ON p.session_turn_state_id=open.state AND p.position=open.position
             WHERE p.iteration_id IS NULL ORDER BY p.position",
            [serde_json::to_string(batch)?],
            |r| {
                Ok((
                    r.get::<_, String>(0)?,
                    unfinished(r.get(1)?, packed_json::json(r, "view")?.unwrap_or_default()),
                ))
            },
        )? {
            found.entry(turn).or_default().push(step);
        }
    }
    Ok(found)
}

/// The replay data of a step view whose model call was not saved.
fn unfinished(position: i64, mut view: Value) -> ReplayIteration {
    if is_running(&view) {
        closed(&mut view, "interrupted");
    }
    let list = |value: Value| match value {
        Value::Array(items) => items,
        _ => Vec::new(),
    };
    let mut blocks = list(take(&mut view, "blocks"));
    // The calls that never started are after the ones that ran.
    blocks.sort_by_key(|block| block["index"].as_u64());
    ReplayIteration {
        position,
        forms: blocks.into_iter().map(form).collect(),
        assistant_prose: view
            .get("assistant_prose")
            .and_then(Value::as_str)
            .filter(|text| !text.trim().is_empty())
            .map(str::to_owned),
        user_input: list(take(&mut view, "user_input")),
        is_unfinished: true,
    }
}

fn form(mut block: Value) -> Value {
    let mut form = Map::new();
    form.insert("src".into(), take(&mut block, "code"));
    for key in ["tool_call_id", "stdout", "error"] {
        if let Some(value) = block.get_mut(key) {
            form.insert(key.into(), value.take());
        }
    }
    if matches!(
        block.get("status").and_then(Value::as_str),
        Some("cancelled" | "interrupted")
    ) {
        let unfinished = if block.get("started_at").is_some() {
            "interrupted"
        } else {
            "not_run"
        };
        form.insert("unfinished".into(), unfinished.into());
    }
    Value::Object(form)
}

impl StepStore for SqliteStore {
    fn step_put(
        &self,
        turn_id: &str,
        state: Option<&str>,
        step: &Value,
    ) -> vis_store::Result<bool> {
        self.write(|db| {
            let Some(latest) = latest_turn(db, turn_id)? else {
                return Ok(false);
            };
            if let Some(state) = state
                && (state != latest
                    || rows(
                        db,
                        "SELECT 1 FROM session_turn_state WHERE id=?1 AND status='running'",
                        [state],
                        |r| r.get::<_, i64>(0),
                    )?
                    .is_empty())
            {
                return Ok(false);
            }
            upsert(db, &latest, step)?;
            Ok(true)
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
            close(db, "interrupted", |state| {
                !keep.iter().any(|kept| kept == state)
            })
        })
    }
}
