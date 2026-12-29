//! The transcript steps of stored turns. A stored step is the step that the
//! gateway sent. A turn that an earlier Vis ran has only its model calls: its
//! steps come from those rows, with revision 1.

use super::{activity, transcript::descriptors, turn_status};
use std::{
    collections::{BTreeMap, BTreeSet},
    path::Path,
};
use vis_contract::{
    activity::Projection,
    calls::{StoredCall, Unfinished},
    ids::{BlockId, StepId},
    nullable::Nullable,
    steps::{IterationAttachment, Step, StepBlock, StepRead, StepRevision, StepStatus},
    turns::MessageAuthor,
};
use vis_engine::queue::Status;
use vis_gateway_core::{
    store::{ActivityQuery, CallRoute, StepCall},
    trace_run,
};
use vis_store as db;

#[derive(Default)]
pub(super) struct TurnSteps {
    /// Every step of the turn.
    pub(super) revisions: Vec<StepRevision>,
    /// The steps that were read whole. They follow the ones that a limit left out.
    pub(super) steps: Vec<Step>,
    /// What each saved model call of these steps cost and which model ran it.
    pub(super) calls: Vec<StepCall>,
    /// The stored JSON of `steps`.
    pub(super) bytes: usize,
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

/// Name the sender of each message that the steps got.
fn name_senders(steps: &mut [Step], authors: Option<&db::MessageAuthors>) {
    for message in steps
        .iter_mut()
        .flat_map(|step| step.user_input.iter_mut().flatten())
    {
        message.author = Some(
            authors
                .and_then(|authors| authors.queued.get(message.queued_turn_id.as_str()))
                .cloned()
                .unwrap_or(MessageAuthor::Unknown),
        );
    }
}

/// The steps of the latest attempt of each turn in `ids`. A step that `read` does not name can have
/// only its revision.
pub(super) fn load(
    db: &dyn db::Store,
    sid: &str,
    ids: &[String],
    turns: &BTreeMap<String, db::Turn>,
    authors: &BTreeMap<String, db::MessageAuthors>,
    read: &StepRead,
) -> db::Result<BTreeMap<String, TurnSteps>> {
    let mut stored = db.turns_steps(ids, read)?;
    let calls = db.turns_iteration_usage(ids)?;
    let last = match read {
        StepRead::Newest(limit) => Some(limit.steps),
        StepRead::All | StepRead::At(_) => None,
    };
    let mut old = calls_without_steps(db, ids, turns, &stored, &calls, last)?;
    let call_ids: Vec<_> = calls.values().flatten().map(|it| it.id.clone()).collect();
    let mut attachments: BTreeMap<String, Vec<IterationAttachment>> = db
        .iterations_attachments_meta(&call_ids)?
        .into_iter()
        .map(|(id, rows)| (id.clone(), descriptors(&id, rows)))
        .collect();
    let mut found = BTreeMap::new();
    for id in ids {
        let Some(turn) = turns.get(id) else {
            continue;
        };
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
            bytes: stored.iter().map(|row| row.bytes).sum(),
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
        name_senders(&mut result.steps, authors.get(id));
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
                        && !trace_run::opens(&without_blocks(&turns[*id], read))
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
    routing.map_or_else(CallRoute::default, |routing| CallRoute {
        llm_selected: routing.selected.clone(),
        llm_actual: routing.actual.clone(),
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
        .flat_map(|call| &call.forms)
        .filter_map(|call| Some(call.saved_activity.as_ref()?.history.id.clone()))
        .collect();
    let mut pages = BTreeMap::new();
    for id in history {
        let query = ActivityQuery {
            after: 0,
            limit: 32,
            search: None,
        };
        if let Some(page) = activity::page(db, sid, &id, query)? {
            pages.insert(id, page.projection);
        }
    }
    let mut steps: Vec<_> = calls
        .into_iter()
        .map(|call| {
            let files = attachments.remove(&call.id).unwrap_or_default();
            from_call(turn, call, files, &pages)
        })
        .collect();
    trace_run::stamp_turn_error(&mut steps, turn.error.clone());
    trace_run::assign(&mut steps);
    Ok(steps)
}

fn text(value: Option<&String>) -> Option<String> {
    value.filter(|text| !text.trim().is_empty()).cloned()
}

/// The step of a model call, without its blocks and attachments.
fn without_blocks(turn: &db::Turn, call: &db::Iteration) -> Step {
    let position = count(call.position);
    let id = StepId::at(&turn.meta.id, position);
    let status = call_status(call.status, left_open(turn));
    Step {
        duration_ms: call.duration_ms.and_then(|ms| ms.try_into().ok()),
        thinking: text(call.thinking.as_ref()),
        assistant_prose: text(call.assistant_prose.as_ref()),
        llm_model: text(call.llm_actual_model.as_ref()),
        user_input: call.user_input.clone().filter(|rows| !rows.is_empty()),
        ..Step::new(id, position, 1, status, Vec::new())
    }
}

fn from_call(
    turn: &db::Turn,
    call: db::Iteration,
    attachments: Vec<IterationAttachment>,
    pages: &BTreeMap<String, Projection>,
) -> Step {
    let mut step = without_blocks(turn, &call);
    let open = left_open(turn);
    let calls = call.forms.into_iter().zip(0..);
    step.blocks = calls
        .map(|(call, index)| block(BlockId::at(&step.id, index), index, call, open, pages))
        .collect();
    step.attachments = Some(attachments).filter(|rows| !rows.is_empty());
    step
}

fn block(
    id: BlockId,
    index: u64,
    call: StoredCall,
    open: Option<StepStatus>,
    pages: &BTreeMap<String, Projection>,
) -> StepBlock {
    let status = match call.unfinished {
        _ if call.error.is_some() => StepStatus::Failed,
        None => StepStatus::Done,
        Some(Unfinished::Interrupted) => open.unwrap_or(StepStatus::Interrupted),
        Some(Unfinished::NotRun) => open.unwrap_or(StepStatus::Cancelled),
    };
    let saved = call.saved_activity.as_ref();
    let output = call.stdout.as_deref();
    StepBlock {
        code: call.src.map_or(Nullable::Null, Nullable::Value),
        display_code: call.display_code,
        block_kind: call.block_kind,
        display_language: call.display_language,
        scope: call.scope,
        started_at: call.started_at,
        op: call.op,
        result_kind: call.result_kind,
        result_detail: call.result_detail,
        tag: call.tag,
        tool_call_id: call.tool_call_id,
        llm_model: call.llm_model,
        silent: call.silent,
        stdout: output.map(|output| vis_gateway_core::tool_output::inline(output).0.into()),
        error: call.error,
        duration_ms: call.duration_ms,
        activity: saved.map_or(call.activity, |saved| pages.get(&saved.history.id).cloned()),
        ..StepBlock::new(id, index, status)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::store::{NativeStore, tests::Shadow};
    use serde_json::json;
    use vis_contract::steps::StepLimit;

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
                            forms: vec![StoredCall {
                                src: Some(format!("call({index})")),
                                ..StoredCall::default()
                            }],
                            assistant_prose: text.map(str::to_owned),
                            ..Default::default()
                        })?;
                    }
                    let turn = w.db.session_turn(&sid, &id)?.unwrap();
                    let turns = BTreeMap::from([(id.clone(), turn)]);
                    let read = |newest: Option<usize>| -> db::Result<TurnSteps> {
                        let bytes = usize::MAX;
                        let read = newest.map(|steps| StepLimit { steps, bytes }).into();
                        let ids = std::slice::from_ref(&id);
                        Ok(load(&*w.db, &sid, ids, &turns, &BTreeMap::new(), &read)?
                            .remove(&id)
                            .unwrap())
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

    /// The same open call in a turn that a person stopped, and in one whose gateway stopped.
    #[tokio::test]
    async fn a_stopped_turn_gives_its_state_to_what_it_left_open() {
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
                for (outcome, expected) in [
                    (Some(db::PriorOutcome::Cancelled), StepStatus::Cancelled),
                    (None, StepStatus::Interrupted),
                ] {
                    let id = w.db.turn_create(&db::NewTurn {
                        session_id: sid.clone(),
                        ..Default::default()
                    })?;
                    w.db.iteration_append(&db::NewIteration {
                        turn_id: id.clone(),
                        forms: vec![
                            StoredCall {
                                src: Some("done()".into()),
                                ..StoredCall::default()
                            },
                            StoredCall {
                                src: Some("ran()".into()),
                                unfinished: Some(Unfinished::Interrupted),
                                ..StoredCall::default()
                            },
                            StoredCall {
                                src: Some("never()".into()),
                                unfinished: Some(Unfinished::NotRun),
                                ..StoredCall::default()
                            },
                        ],
                        ..Default::default()
                    })?;
                    w.db.turn_finish(
                        &id,
                        &db::FinishTurn {
                            status: Some(db::TurnStatus::Interrupted),
                            prior_outcome: outcome,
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
