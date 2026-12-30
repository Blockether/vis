//! The automations of the store, on its worker.
use super::{NativeStore, db};
use crate::discovery::{has_live_owner, this_owner};
use std::collections::BTreeMap;
use vis_contract::{
    automations::{
        AutomationOwner, AutomationRecord, CallbackRecord, DueCallback, Run, RunOwner, RunRecord,
        RunStatus,
    },
    content::{Block, BlockError},
    extension,
    steps::StepError,
};
use vis_gateway_core::{
    automation::{RunFilter, owned_definition},
    ports::Random,
    store::StoreFuture,
};

impl NativeStore {
    /// End the runs of a gateway that stopped, except those whose turn already ended.
    pub(crate) fn recover_automations(
        &self,
        at: u64,
    ) -> StoreFuture<'_, Vec<(AutomationRecord, Run)>> {
        self.call(move |w| {
            let runs = w.db.automation_runs(db::AutomationRunFilter {
                statuses: &[RunStatus::Queued, RunStatus::Running],
                limit: Some(10_000),
                ..Default::default()
            })?;
            let mut changed = Vec::new();
            for RunRecord { mut run, owner, .. } in runs {
                if owner.is_some_and(is_elsewhere) {
                    continue;
                }
                let automation = w.db.automation_get(&run.automation_id)?;
                if let (Some(sid), Some(tid)) = (&run.session_id, &run.turn_id)
                    && let (sid, tid) = (sid.as_str(), tid.as_str())
                    && let Some(turn) = w.db.session_turn(sid, tid)?
                {
                    if turn.meta.status != db::TurnStatus::Running {
                        // The scheduler can still settle the durable terminal turn.
                        continue;
                    }
                    if automation.as_ref().is_some_and(|row| row.owner.is_some())
                        && let Some(attempt) = w.db.turn_states(tid)?.last()
                    {
                        w.db.interrupt_abandoned_run(sid, tid, &attempt.state_id)?;
                    }
                }
                let before = std::mem::replace(&mut run.status, RunStatus::Unknown);
                run.reason = Some("The gateway stopped before the run finished.".into());
                run.finished_at = Some(at);
                if w.db.automation_transition(&run, before)?
                    && let Some(automation) = automation
                {
                    changed.push((automation, run));
                }
            }
            Ok(changed)
        })
    }

    pub(crate) fn register_automation_callbacks(
        &self,
        root: String,
        catalog: BTreeMap<String, Vec<extension::Automation>>,
        complete: bool,
        now: u64,
    ) -> StoreFuture<'_, ()> {
        self.call(move |w| {
            let extensions: Vec<_> = catalog.keys().cloned().collect();
            for (extension, rows) in catalog {
                let keys: Vec<_> = rows.iter().map(|row| row.key.clone()).collect();
                for row in rows {
                    let key = row.key.clone();
                    let Ok(definition) = owned_definition(row, &root, now) else {
                        continue;
                    };
                    let id = crate::server::NativeRandom
                        .uuid()
                        .ok_or(db::Error::Invalid("Cannot allocate an automation ID."))?;
                    let owner = AutomationOwner {
                        extension: extension.clone(),
                        key,
                        root: root.clone(),
                    };
                    w.db.automation_upsert_owned(&id, &definition, &owner, now)?;
                }
                let keep: Vec<_> = keys.iter().map(String::as_str).collect();
                w.db.automation_delete_owned(&extension, &root, &keep)?;
            }
            if complete {
                let keep: Vec<_> = extensions.iter().map(String::as_str).collect();
                w.db.automation_delete_other_owners(&root, &keep)?;
            }
            Ok(())
        })
    }

    pub(crate) fn begin_automation_callback(
        &self,
        id: String,
        owner: AutomationOwner,
        session: String,
        request: String,
    ) -> StoreFuture<'_, Option<db::CallbackTurn>> {
        self.call(move |w| {
            w.db.automation_callback_turn(
                &id,
                &owner,
                i64::from(std::process::id()),
                &db::NewTurn {
                    session_id: session,
                    user_request: Some(request),
                    status: Some(db::TurnStatus::Running),
                    ..Default::default()
                },
            )
        })
    }

    pub(crate) fn finish_automation_callback(
        &self,
        turn: String,
        attempt: String,
        duration: i64,
        outcome: Result<String, String>,
    ) -> StoreFuture<'_, bool> {
        self.call(move |w| {
            let (status, block, error) = match outcome {
                Ok(markdown) => {
                    let id = format!("{turn}:answer");
                    (db::TurnStatus::Done, Block::Prose { id, markdown }, None)
                }
                Err(message) => {
                    let id = format!("{turn}:error");
                    let reason = StepError::new(message.as_str());
                    let mut error = BlockError::new(id, "automation_failed".into(), message);
                    error.retryable = Some(false);
                    (db::TurnStatus::Error, error.into(), Some(reason))
                }
            };
            w.db.turn_finish_run(
                &turn,
                &db::TurnStateId::new(attempt),
                &db::FinishTurn {
                    status: Some(status),
                    iteration_count: Some(1),
                    duration_ms: Some(duration),
                    content: Some(vec![block]),
                    error,
                    ..Default::default()
                },
            )
        })
    }

    pub(super) fn autos(&self, id: Option<String>) -> StoreFuture<'_, Vec<AutomationRecord>> {
        self.read(move |r| match id {
            Some(id) => Ok(r.db.automation_get(&id)?.into_iter().collect()),
            None => r.db.automation_list(),
        })
    }
    pub(super) fn auto_put(&self, row: AutomationRecord) -> StoreFuture<'_, ()> {
        self.call(move |w| w.db.automation_put(&row))
    }
    pub(super) fn auto_runs(&self, filter: RunFilter) -> StoreFuture<'_, Vec<RunRecord>> {
        self.read(move |r| {
            r.db.automation_runs(db::AutomationRunFilter {
                automation_id: filter.automation_id.as_deref(),
                statuses: filter.status.as_slice(),
                session_id: filter.session_id.as_deref(),
                limit: filter.limit,
            })
        })
    }
    pub(super) fn auto_run(&self, id: String) -> StoreFuture<'_, Option<RunRecord>> {
        self.read(move |r| r.db.automation_run(&id))
    }
    pub(super) fn auto_claim(&self, mut row: RunRecord) -> StoreFuture<'_, Option<RunRecord>> {
        self.call(move |w| {
            let this = this_owner();
            row.owner = this.owner_pid.map(|pid| RunOwner {
                pid,
                started_at: this.owner_started_at,
            });
            w.db.automation_claim_run(&row)
        })
    }
    pub(super) fn auto_update(&self, run: Run, expected: RunStatus) -> StoreFuture<'_, bool> {
        self.call(move |w| {
            let updated = w.db.automation_transition(&run, expected)?;
            if updated && run.status.event().is_some() {
                w.db.automation_prune_runs(&run.automation_id, 200)?;
            }
            Ok(updated)
        })
    }
    pub(super) fn auto_callback_put(&self, row: CallbackRecord) -> StoreFuture<'_, bool> {
        self.call(move |w| w.db.automation_enqueue_callback(&row))
    }
    pub(super) fn auto_callback_due(
        &self,
        now: u64,
        limit: i64,
    ) -> StoreFuture<'_, Vec<DueCallback>> {
        self.call(move |w| w.db.automation_due_callbacks(now, limit))
    }
    pub(super) fn auto_callback_update(&self, row: CallbackRecord) -> StoreFuture<'_, bool> {
        self.call(move |w| w.db.automation_update_callback(&row))
    }
}

/// Another gateway claimed the run and still runs.
fn is_elsewhere(owner: RunOwner) -> bool {
    has_live_owner(db::PendingOwner {
        owner_pid: Some(owner.pid),
        owner_started_at: owner.started_at,
    })
}
