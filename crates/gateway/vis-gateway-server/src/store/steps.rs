//! The transcript steps of stored turns. A stored step is the step that the
//! gateway sent. A turn that an earlier Vis ran has only its model calls: its
//! steps come from those rows, with revision 1.

use super::{activity, transcript::descriptors, turn_status};
use serde::Deserialize;
use serde_json::{Map, Value, json};
use std::{
    collections::{BTreeMap, BTreeSet},
    path::Path,
};
use vis_contract::{
    activity::Projection,
    gateway::{
        IterationAttachment, Step, StepBlock, StepError, StepRevision, StepStatus, StepUserInput,
    },
    ids::{BlockId, StepId},
    nullable::Nullable,
};
use vis_engine::queue::Status;
use vis_gateway_core::{
    activity::history_id,
    store::{ActivityQuery, CallRoute, ModelRoute, StepCall},
    trace_run,
};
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

#[derive(Default)]
pub(super) struct TurnSteps {
    /// Every step of the turn.
    pub(super) revisions: Vec<StepRevision>,
    /// The steps that were read whole. They follow the ones that a limit left out.
    pub(super) steps: Vec<Step>,
    /// What each saved model call of these steps cost and which model ran it.
    pub(super) calls: Vec<StepCall>,
}

impl TurnSteps {
    fn push(&mut self, step: Step) {
        self.revisions.push((&step).into());
        self.steps.push(step);
    }
}

/// The state of the steps and blocks that a stopped turn left open: that of the turn.
fn left_open(turn: &db::Turn) -> Option<StepStatus> {
    match turn_status(turn) {
        Status::Cancelled => Some(StepStatus::Cancelled),
        Status::Interrupted => Some(StepStatus::Interrupted),
        Status::Queued
        | Status::Streaming
        | Status::Suspended
        | Status::Completed
        | Status::Sent
        | Status::Failed => None,
    }
}

/// A store counts in `i64`, the wire has no negative counts.
fn count(value: i64) -> u64 {
    value.try_into().unwrap_or_default()
}

/// The steps of the latest attempt of each turn. With `newest`, a step before that many of
/// the last ones can have only its revision.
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
    let mut attachments: BTreeMap<String, Vec<IterationAttachment>> = db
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
        let skipped = calls.iter().filter(|call| {
            first.is_some_and(|first| call.position < first)
                && is_unstored(&stored, &call.id, call.position)
        });
        let mut result = TurnSteps {
            revisions: skipped
                .map(|call| StepRevision {
                    id: StepId::at(id, count(call.position)),
                    position: count(call.position),
                    revision: 1,
                    status: call_status(call.status, left_open(turn)),
                })
                .collect(),
            steps: Vec::new(),
            calls: usages(calls, &stored),
        };
        for step in from_calls(db, sid, turn, earlier, &mut attachments)? {
            result.push(step);
        }
        for row in stored {
            let Some(mut step) = row.step else {
                result.revisions.push(row.revision);
                continue;
            };
            // A copy of a session names its files anew, so read their rows again.
            if let Some(rows) = row
                .iteration_id
                .as_ref()
                .and_then(|id| attachments.remove(id))
                .filter(|rows| !rows.is_empty())
                // A crash can save the files of a step and lose its last form.
                && (step.attachments.is_some() || step.status == StepStatus::Interrupted)
            {
                step.attachments = Some(rows);
            }
            result.push(step);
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
fn usages(calls: &[db::IterationUsage], stored: &[db::StoredStep]) -> Vec<StepCall> {
    let linked: BTreeMap<_, _> = stored
        .iter()
        .filter_map(|row| Some((row.iteration_id.as_deref()?, row.revision.position)))
        .collect();
    let position = |call: &db::IterationUsage| {
        let linked = linked.get(call.id.as_str()).copied();
        linked.unwrap_or_else(|| count(call.position))
    };
    calls
        .iter()
        .map(|call| StepCall {
            iteration_id: call.id.clone(),
            position: position(call),
            finished_at: call.finished_at,
            llm_full_duration_ms: call.llm_full_duration_ms,
            output_tokens: Some(call.output_tokens),
            route: route(call.llm_routing.as_ref()),
        })
        .collect()
}

/// The route of the last model call of a turn: every key, also when it has no call yet.
pub(super) fn last_route(
    logs: &Path,
    sid: &str,
    last: Option<(&str, Option<&db::Routing>)>,
) -> CallRoute {
    let Some((id, routing)) = last else {
        return CallRoute::default();
    };
    let mut route = route(routing);
    // The trace of a fallback call is only in the logs, which log maintenance deletes.
    if route.is_llm_fallback {
        route.llm_routing_trace =
            db::logs::read_routing(logs, sid, &BTreeSet::from([id.to_owned()])).remove(id);
    }
    route
}

fn route(routing: Option<&db::Routing>) -> CallRoute {
    let side = |route: &db::ModelRoute| ModelRoute {
        provider: route.provider.clone(),
        model: route.model.clone(),
    };
    routing.map_or_else(CallRoute::default, |routing| CallRoute {
        llm_selected: routing.selected.as_ref().map(side),
        llm_actual: routing.actual.as_ref().map(side),
        is_llm_fallback: routing.fallback,
        llm_routing_trace: None,
    })
}

/// True for a call from before the first stored step of its turn.
fn is_unstored(stored: &[db::StoredStep], call: &str, position: i64) -> bool {
    stored
        .first()
        .is_none_or(|first| count(position) < first.revision.position)
        && !stored
            .iter()
            .any(|row| row.iteration_id.as_deref() == Some(call))
}

/// The state of the step of a model call that has no stored step.
fn call_status(status: db::TurnStatus, open: Option<StepStatus>) -> StepStatus {
    match status {
        db::TurnStatus::Done => StepStatus::Done,
        db::TurnStatus::Error => StepStatus::Failed,
        db::TurnStatus::Running | db::TurnStatus::Interrupted => {
            open.unwrap_or(StepStatus::Interrupted)
        }
    }
}

/// Steps of a turn that has no stored steps for these model calls.
fn from_calls(
    db: &dyn db::Store,
    sid: &str,
    turn: &db::Turn,
    calls: Vec<db::Iteration>,
    attachments: &mut BTreeMap<String, Vec<IterationAttachment>>,
) -> db::Result<Vec<Step>> {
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
            pages.insert(id.to_owned(), Projection::deserialize(page.projection)?);
        }
    }
    let mut steps: Vec<_> = calls
        .into_iter()
        .map(|call| {
            let files = attachments.remove(&call.id).unwrap_or_default();
            from_call(turn, &call, files, &pages)
        })
        .collect();
    let error = turn.error.as_ref().map(StepError::deserialize);
    trace_run::stamp_turn_error(&mut steps, error.and_then(Result::ok));
    trace_run::assign(&mut steps);
    Ok(steps)
}

fn text(value: Option<&String>) -> Option<String> {
    value.filter(|text| !text.trim().is_empty()).cloned()
}

fn from_call(
    turn: &db::Turn,
    call: &db::Iteration,
    attachments: Vec<IterationAttachment>,
    pages: &BTreeMap<String, Projection>,
) -> Step {
    let position = count(call.position);
    let id = StepId::at(&turn.meta.id, position);
    let open = left_open(turn);
    let forms = call.forms.iter().flatten().zip(0..);
    let blocks = forms
        .map(|(form, index)| block(&id, index, form, open, pages))
        .collect();
    let status = call_status(call.status, open);
    let input: Vec<_> = call
        .user_input
        .as_ref()
        .and_then(Value::as_array)
        .into_iter()
        .flatten()
        .filter_map(|row| StepUserInput::read(row.clone()))
        .collect();
    Step {
        duration_ms: call.duration_ms.and_then(|ms| ms.try_into().ok()),
        thinking: text(call.thinking.as_ref()),
        assistant_prose: text(call.assistant_prose.as_ref()),
        llm_model: text(call.llm_actual_model.as_ref()),
        user_input: Some(input).filter(|rows| !rows.is_empty()),
        attachments: Some(attachments).filter(|rows| !rows.is_empty()),
        ..Step::new(id, position, 1, status, blocks)
    }
}

/// The block of a stored form. A form names its call `src`, a block `code`.
fn block(
    step: &StepId,
    index: u64,
    form: &Value,
    open: Option<StepStatus>,
    pages: &BTreeMap<String, Projection>,
) -> StepBlock {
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
        _ if error.is_some() => StepStatus::Failed,
        None => StepStatus::Done,
        Some("interrupted") => open.unwrap_or(StepStatus::Interrupted),
        Some(_) => open.unwrap_or(StepStatus::Cancelled),
    };
    let empty = StepBlock::new(BlockId::at(step, index), index, status);
    let mut fields = Map::from_iter([
        ("id".to_owned(), json!(empty.id)),
        ("index".to_owned(), json!(index)),
        ("status".to_owned(), json!(status)),
    ]);
    for key in BLOCK_FIELDS {
        if let Some(value) = form.get(key).filter(|value| !value.is_null()) {
            fields.insert(key.into(), value.clone());
        }
    }
    let mut block = StepBlock::read(Value::Object(fields)).unwrap_or(empty);
    if block.code.is_absent()
        && let Some(source) = form.get("src")
    {
        block.code = source
            .as_str()
            .map_or(Nullable::Null, |code| Nullable::Value(code.to_owned()));
    }
    if let Some(id) = history_id(form) {
        block.activity = pages.get(id).cloned();
    }
    block.stdout = form
        .get("stdout_preview")
        .or_else(|| form.get("stdout"))
        .and_then(Value::as_str)
        .map(|output| vis_gateway_core::tool_output::inline(output).0.into());
    block.error = error;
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
                    let read = |newest| -> db::Result<TurnSteps> {
                        Ok(load(&*w.db, &sid, &turns, newest)?.remove(&id).unwrap())
                    };
                    let whole = read(None)?;
                    assert_eq!(whole.steps.len(), 8);
                    for newest in [1, 3, 8, 20] {
                        let short = read(Some(newest))?;
                        assert_eq!(short.revisions, whole.revisions, "{texts:?} {newest}");
                        // A run starts at a step that opens it, so there can be more.
                        assert!(short.steps.len() >= newest.min(8), "{texts:?} {newest}");
                        assert!(whole.steps.ends_with(&short.steps), "{texts:?} {newest}");
                    }
                    if texts[2] == Some("Next.") {
                        let read = read(Some(3))?.steps;
                        assert_eq!(read[0].position, 3);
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
                    (Some("cancelled"), json!([]), StepStatus::Cancelled),
                    (None, json!([]), StepStatus::Interrupted),
                    (Some("cancelled"), swept, StepStatus::Interrupted),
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
            assert_eq!(turn, expected.wire());
            assert_eq!(steps[0].status, expected);
            let states: Vec<_> = steps[0].blocks.iter().map(|block| block.status).collect();
            assert_eq!(states, [StepStatus::Done, expected, expected]);
        }
        drop(store);
        worker.join().unwrap();
    }
}
