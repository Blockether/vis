//! The transcript steps of stored turns. A stored step is the step that the
//! gateway sent. A turn that an earlier Vis ran has only its model calls: its
//! steps come from those rows, with revision 1.

use super::{activity, transcript::descriptors, turn_status};
use serde_json::{Map, Value, json};
use std::{
    collections::{BTreeMap, BTreeSet},
    path::Path,
};
use vis_engine::queue::Status;
use vis_gateway_core::{activity::history_id, store::ActivityQuery, trace_run};
use vis_store as db;

/// The block fields that a stored form carries under the same key.
const BLOCK_FIELDS: [&str; 16] = [
    "display_code",
    "block_kind",
    "display_language",
    "scope",
    "started_at",
    "op",
    "render_segments",
    "result_kind",
    "result_detail",
    "tag",
    "tool_call_id",
    "llm_model",
    "silent",
    "duration_ms",
    "activity",
    "code",
];

const USER_INPUT_FIELDS: [&str; 4] = [
    "queued_turn_id",
    "request",
    "display_request",
    "attachment_previews",
];

#[derive(Default)]
pub(super) struct TurnSteps {
    pub(super) steps: Vec<Value>,
    /// What each saved model call of these steps cost and which model ran it.
    pub(super) calls: Vec<Value>,
}

/// The state of the steps and blocks that a stopped turn left open: that of the turn.
fn left_open(turn: &db::Turn) -> Option<Status> {
    Some(turn_status(turn)).filter(|state| matches!(state, Status::Cancelled | Status::Interrupted))
}

/// The steps of the latest attempt of each turn. With `newest`, a step before that many of
/// the last ones can have only its id, position, revision and status.
pub(super) fn load(
    db: &dyn db::Store,
    sid: &str,
    turns: &BTreeMap<String, db::Turn>,
    newest: Option<usize>,
) -> db::Result<BTreeMap<String, TurnSteps>> {
    let ids: Vec<_> = turns.keys().cloned().collect();
    let mut stored = db.turns_steps(&ids, newest)?;
    let calls = db.turns_iteration_usage(&ids)?;
    let mut old = calls_without_steps(db, &ids, turns, &stored, &calls, newest)?;
    let call_ids: Vec<_> = calls.values().flatten().map(|it| it.id.clone()).collect();
    let mut attachments: BTreeMap<String, Vec<Value>> = db
        .iterations_attachments_meta(&call_ids)?
        .into_iter()
        .map(|(id, rows)| (id.clone(), descriptors(&id, rows)))
        .collect();
    let mut found = BTreeMap::new();
    for (id, turn) in turns {
        let stored = stored.remove(id).unwrap_or_default();
        let calls = calls.get(id).map_or(&[][..], Vec::as_slice);
        let earlier: Vec<_> = old
            .remove(id)
            .unwrap_or_default()
            .into_iter()
            .filter(|call| is_unstored(&stored, &call.id, call.position))
            .collect();
        let first = earlier.first().map(|call| call.position);
        let steps = calls
            .iter()
            .filter(|call| {
                first.is_some_and(|first| call.position < first)
                    && is_unstored(&stored, &call.id, call.position)
            })
            .map(|call| {
                json!({"id":format!("{id}:{}", call.position),"position":call.position,
                    "revision":1,"status":call_status(call.status, left_open(turn))})
            })
            .collect();
        let mut result = TurnSteps {
            steps,
            calls: usages(calls, &stored),
        };
        let read = from_calls(db, sid, turn, earlier, &mut attachments)?;
        result.steps.extend(read);
        for row in stored {
            let mut step = row.step;
            // A copy of a session names its files anew, so read their rows again.
            if let Some(rows) = row
                .iteration_id
                .as_ref()
                .and_then(|id| attachments.remove(id))
                .filter(|rows| !rows.is_empty())
                // A crash can save the files of a step and lose its last form.
                && (step.get("attachments").is_some() || step["status"] == "interrupted")
            {
                step["attachments"] = rows.into();
            }
            result.steps.push(step);
        }
        found.insert(id.clone(), result);
    }
    Ok(found)
}

/// The model calls that have no stored step. Only a turn of an earlier Vis has them.
fn calls_without_steps(
    db: &dyn db::Store,
    ids: &[String],
    turns: &BTreeMap<String, db::Turn>,
    stored: &BTreeMap<String, Vec<db::StoredStep>>,
    calls: &BTreeMap<String, Vec<db::IterationUsage>>,
    newest: Option<usize>,
) -> db::Result<BTreeMap<String, Vec<db::Iteration>>> {
    let old: Vec<_> = ids
        .iter()
        .filter(|id| {
            let rows = stored.get(*id).map_or(&[][..], Vec::as_slice);
            let calls = calls.get(*id).map_or(&[][..], Vec::as_slice);
            calls
                .iter()
                .any(|call| is_unstored(rows, &call.id, call.position))
        })
        .cloned()
        .collect();
    let options = db::IterationReadOptions {
        request_health: false,
    };
    let mut old = db.turns_iterations(&old, options, newest)?;
    if newest.is_some() {
        // A run starts at a step that opens it, so the first step that was read must.
        let cut: Vec<_> = old
            .iter()
            .filter(|(id, read)| {
                let first = calls.get(*id).and_then(|calls| calls.first());
                read.first().is_some_and(|read| {
                    first.is_some_and(|first| first.position < read.position)
                        && !trace_run::opens(&from_call(
                            &turns[*id],
                            read,
                            Vec::new(),
                            &BTreeMap::new(),
                        ))
                })
            })
            .map(|(id, _)| id.clone())
            .collect();
        old.extend(db.turns_iterations(&cut, options, None)?);
    }
    Ok(old)
}

/// The usage of each call, at the position of its stored step.
fn usages(calls: &[db::IterationUsage], stored: &[db::StoredStep]) -> Vec<Value> {
    let linked: BTreeMap<_, _> = stored
        .iter()
        .filter_map(|row| Some((row.iteration_id.as_deref()?, row.position)))
        .collect();
    let position = |call: &db::IterationUsage| linked.get(call.id.as_str()).copied();
    calls
        .iter()
        .map(|call| usage(call, position(call).unwrap_or(call.position)))
        .collect()
}

/// The route of the last model call of a turn: every key, also when it has no call yet.
pub(super) fn route(logs: &Path, sid: &str, last: Option<(&str, Option<&db::Routing>)>) -> Value {
    let routing = last.and_then(|(_, routing)| routing);
    let is_fallback = routing.is_some_and(|routing| routing.fallback);
    // The trace of a fallback call is only in the logs, which log maintenance deletes.
    let trace = last.filter(|_| is_fallback).and_then(|(id, _)| {
        db::logs::read_routing(logs, sid, &BTreeSet::from([id.to_owned()])).remove(id)
    });
    json!({
        "llm_selected":side(routing.and_then(|routing| routing.selected.as_ref())),
        "llm_actual":side(routing.and_then(|routing| routing.actual.as_ref())),
        "is_llm_fallback":is_fallback,
        "llm_routing_trace":trace,
    })
}

/// True for a call from before the first stored step of its turn.
fn is_unstored(stored: &[db::StoredStep], call: &str, position: i64) -> bool {
    stored.first().is_none_or(|first| position < first.position)
        && !stored
            .iter()
            .any(|row| row.iteration_id.as_deref() == Some(call))
}

fn side(route: Option<&db::ModelRoute>) -> Value {
    route.map_or(
        Value::Null,
        |route| json!({"provider":route.provider,"model":route.model}),
    )
}

fn usage(call: &db::IterationUsage, position: i64) -> Value {
    let routing = call.llm_routing.as_ref();
    json!({"iteration_id":call.id,"position":position,"finished_at":call.finished_at,
        "llm_full_duration_ms":call.llm_full_duration_ms,"output_tokens":call.output_tokens,
        "is_llm_fallback":routing.is_some_and(|routing| routing.fallback),
        "llm_selected":side(routing.and_then(|routing| routing.selected.as_ref())),
        "llm_actual":side(routing.and_then(|routing| routing.actual.as_ref()))})
}

/// The state of the step of a model call that has no stored step.
fn call_status(status: db::TurnStatus, open: Option<Status>) -> Value {
    match status {
        db::TurnStatus::Done => json!("done"),
        db::TurnStatus::Error => json!("failed"),
        db::TurnStatus::Running | db::TurnStatus::Interrupted => {
            json!(open.unwrap_or(Status::Interrupted))
        }
    }
}

/// Steps of a turn that has no stored steps for these model calls.
fn from_calls(
    db: &dyn db::Store,
    sid: &str,
    turn: &db::Turn,
    calls: Vec<db::Iteration>,
    attachments: &mut BTreeMap<String, Vec<Value>>,
) -> db::Result<Vec<Value>> {
    let history: BTreeSet<_> = calls
        .iter()
        .filter_map(|call| call.forms.as_ref())
        .flatten()
        .filter_map(history_id)
        .collect();
    let mut pages = BTreeMap::new();
    for id in history {
        let query = ActivityQuery {
            after: 0,
            limit: 32,
            search: None,
        };
        if let Some(page) = activity::page(db, sid, id, query)? {
            pages.insert(id.to_owned(), page.projection);
        }
    }
    let mut steps: Vec<_> = calls
        .into_iter()
        .map(|call| {
            let files = attachments.remove(&call.id).unwrap_or_default();
            from_call(turn, &call, files, &pages)
        })
        .collect();
    trace_run::stamp_turn_error(&mut steps, turn.error.as_ref());
    trace_run::assign(&mut steps);
    Ok(steps)
}

fn text(value: Option<&str>) -> Option<&str> {
    value.filter(|text| !text.trim().is_empty())
}

fn from_call(
    turn: &db::Turn,
    call: &db::Iteration,
    attachments: Vec<Value>,
    pages: &BTreeMap<String, Value>,
) -> Value {
    let id = format!("{}:{}", turn.meta.id, call.position);
    let open = left_open(turn);
    let status = call_status(call.status, open);
    let blocks: Vec<_> = call
        .forms
        .iter()
        .flatten()
        .enumerate()
        .map(|(index, form)| block(&id, index, form, open, pages))
        .collect();
    let mut step =
        json!({"id":id,"position":call.position,"revision":1,"status":status,"blocks":blocks});
    if let Some(ms) = call.duration_ms.filter(|ms| *ms >= 0) {
        step["duration_ms"] = ms.into();
    }
    for (key, value) in [
        ("thinking", call.thinking.as_deref()),
        ("assistant_prose", call.assistant_prose.as_deref()),
        ("llm_model", call.llm_actual_model.as_deref()),
    ] {
        if let (Some(value), Some(step)) = (text(value), step.as_object_mut()) {
            step.insert(key.into(), value.into());
        }
    }
    let input: Vec<_> = call
        .user_input
        .as_ref()
        .and_then(Value::as_array)
        .into_iter()
        .flatten()
        .filter_map(Value::as_object)
        .map(|row| {
            Value::Object(
                row.iter()
                    .filter(|(key, value)| {
                        USER_INPUT_FIELDS.contains(&key.as_str()) && !value.is_null()
                    })
                    .map(|(key, value)| (key.clone(), value.clone()))
                    .collect::<Map<_, _>>(),
            )
        })
        .collect();
    if !input.is_empty() {
        step["user_input"] = input.into();
    }
    if !attachments.is_empty() {
        step["attachments"] = attachments.into();
    }
    step
}

fn block(
    step: &str,
    index: usize,
    form: &Value,
    open: Option<Status>,
    pages: &BTreeMap<String, Value>,
) -> Value {
    let error = match form.get("error") {
        Some(Value::String(message)) => Some(message.clone()),
        Some(Value::Object(error)) => Some(
            error
                .get("message")
                .and_then(Value::as_str)
                .map_or_else(|| Value::Object(error.clone()).to_string(), str::to_owned),
        ),
        _ => None,
    };
    let status = match form["unfinished"].as_str() {
        _ if error.is_some() => json!("failed"),
        None => json!("done"),
        Some(own) => json!(open.unwrap_or(if own == "interrupted" {
            Status::Interrupted
        } else {
            Status::Cancelled
        })),
    };
    let mut block = json!({"id":format!("{step}:{index}"),"index":index,"status":status});
    for key in BLOCK_FIELDS {
        if let Some(value) = form.get(key).filter(|value| !value.is_null())
            && let Some(block) = block.as_object_mut()
        {
            block.insert(key.into(), value.clone());
        }
    }
    if block.get("code").is_none()
        && let Some(source) = form.get("src")
    {
        block["code"] = source.clone();
    }
    if let Some(id) = history_id(form) {
        match pages.get(id) {
            Some(page) => block["activity"] = page.clone(),
            None => {
                block
                    .as_object_mut()
                    .map(|fields| fields.remove("activity"));
            }
        }
    }
    if let Some(output) = form
        .get("stdout_preview")
        .or_else(|| form.get("stdout"))
        .and_then(Value::as_str)
    {
        block["stdout"] = vis_gateway_core::tool_output::inline(output).0.into();
    }
    if let Some(error) = error {
        block["error"] = error.into();
    }
    block
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::store::{NativeStore, tests::Shadow};

    /// A limited read of a turn of an earlier Vis gives the same last steps, runs and
    /// revisions as a whole one, and does not unpack the rest.
    #[tokio::test]
    async fn a_limited_read_of_an_old_turn_matches_the_whole_one() {
        let home = Shadow::new();
        let (store, opened, worker) =
            NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        store
            .call(|w| {
                let sid = w.db.session_create(&db::NewSession {
                    root: "/work".into(),
                    ..Default::default()
                })?;
                // Blank text of a no-break space opens no run, but SQLite does not trim it.
                for texts in [
                    [
                        Some("Start."),
                        None,
                        Some("Next."),
                        None,
                        None,
                        None,
                        None,
                        None,
                    ],
                    [None; 8],
                    [
                        Some("Start."),
                        None,
                        Some("\u{a0}"),
                        None,
                        None,
                        None,
                        None,
                        None,
                    ],
                ] {
                    let id = w.db.turn_create(&db::NewTurn {
                        session_id: sid.clone(),
                        ..Default::default()
                    })?;
                    for (index, text) in texts.into_iter().enumerate() {
                        w.db.iteration_append(&db::NewIteration {
                            turn_id: id.clone(),
                            forms: vec![json!({"src":format!("call({index})")})],
                            assistant_prose: text.map(str::to_owned),
                            ..Default::default()
                        })?;
                    }
                    let turn = w.db.session_turn(&sid, &id)?.unwrap();
                    let turns = BTreeMap::from([(id.clone(), turn)]);
                    let read = |newest| -> db::Result<Vec<Value>> {
                        Ok(load(&*w.db, &sid, &turns, newest)?
                            .remove(&id)
                            .unwrap()
                            .steps)
                    };
                    let whole = read(None)?;
                    assert_eq!(whole.len(), 8);
                    for newest in [1, 3, 8, 20] {
                        let short = read(Some(newest))?;
                        let cut = 8_usize.saturating_sub(newest);
                        assert_eq!(short[cut..], whole[cut..], "{texts:?} {newest}");
                        for (short, whole) in short.iter().zip(&whole) {
                            for key in ["id", "position", "revision", "status"] {
                                assert_eq!(short[key], whole[key]);
                            }
                        }
                    }
                    if texts[2] == Some("Next.") {
                        let short = read(Some(3))?;
                        assert!(short[1].get("blocks").is_none());
                        assert!(short[2].get("blocks").is_some());
                    }
                }
                Ok(())
            })
            .await
            .unwrap();
        drop(store);
        worker.join().unwrap();
    }

    /// The same open call in a turn that a person stopped, in one whose gateway stopped,
    /// and in one that an old gateway closed as a cancel after its stop.
    #[tokio::test]
    async fn an_old_stopped_turn_gives_its_state_to_what_it_left_open() {
        let home = Shadow::new();
        let (store, opened, worker) =
            NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        let found = store
            .call(|w| {
                let mut found = Vec::new();
                let sid = w.db.session_create(&db::NewSession {
                    root: "/work".into(),
                    ..Default::default()
                })?;
                let swept = json!([{"type":"error","code":"turn_interrupted"}]);
                for (outcome, content, expected) in [
                    (Some("cancelled"), json!([]), "cancelled"),
                    (None, json!([]), "interrupted"),
                    (Some("cancelled"), swept, "interrupted"),
                ] {
                    let id = w.db.turn_create(&db::NewTurn {
                        session_id: sid.clone(),
                        ..Default::default()
                    })?;
                    w.db.iteration_append(&db::NewIteration {
                        turn_id: id.clone(),
                        forms: vec![
                            json!({"src":"done()"}),
                            json!({"src":"ran()","unfinished":"interrupted"}),
                            json!({"src":"never()","unfinished":"not_run"}),
                        ],
                        ..Default::default()
                    })?;
                    w.db.turn_finish(
                        &id,
                        &db::FinishTurn {
                            status: Some(db::TurnStatus::Interrupted),
                            prior_outcome: outcome.map(str::to_owned),
                            content: Some(content),
                            ..Default::default()
                        },
                    )?;
                    let turn = w.db.session_turn(&sid, &id)?.unwrap();
                    let options = db::IterationReadOptions {
                        request_health: false,
                    };
                    let mut calls =
                        w.db.turns_iterations(std::slice::from_ref(&id), options, None)?
                            .remove(&id)
                            .unwrap();
                    // No current code writes a model call in this state.
                    calls[0].status = db::TurnStatus::Interrupted;
                    let steps = from_calls(&*w.db, &sid, &turn, calls, &mut BTreeMap::new())?;
                    found.push((expected, json!(turn_status(&turn)), steps));
                }
                Ok(found)
            })
            .await
            .unwrap();
        for (expected, turn, steps) in found {
            assert_eq!(turn, expected);
            assert_eq!(steps[0]["status"], expected);
            let states: Vec<_> = steps[0]["blocks"]
                .as_array()
                .unwrap()
                .iter()
                .map(|block| &block["status"])
                .collect();
            assert_eq!(states, ["done", expected, expected]);
        }
        drop(store);
        worker.join().unwrap();
    }
}
