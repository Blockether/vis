//! The transcript steps of stored turns. A stored step is the step that the gateway sent.

use super::transcript::descriptors;
use std::{
    collections::{BTreeMap, BTreeSet},
    path::Path,
};
use vis_contract::{
    steps::{IterationAttachment, Step, StepRead, StepRevision, StepStatus},
    turns::MessageAuthor,
};
use vis_gateway_core::store::{CallRoute, StepCall};
use vis_store as db;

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
    ids: &[String],
    authors: &BTreeMap<String, db::MessageAuthors>,
    read: &StepRead,
) -> db::Result<BTreeMap<String, TurnSteps>> {
    let mut stored = db.turns_steps(ids, read)?;
    let calls = db.turns_iteration_usage(ids)?;
    let call_ids: Vec<_> = calls.values().flatten().map(|it| it.id.clone()).collect();
    let mut attachments: BTreeMap<String, Vec<IterationAttachment>> = db
        .iterations_attachments_meta(&call_ids)?
        .into_iter()
        .map(|(id, rows)| (id.clone(), descriptors(&id, rows)))
        .collect();
    let mut found = BTreeMap::new();
    for id in ids {
        let stored = stored.remove(id).unwrap_or_default();
        let calls = calls.get(id).map_or(&[][..], Vec::as_slice);
        let mut result = TurnSteps {
            calls: usages(calls, &stored),
            ..TurnSteps::default()
        };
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
