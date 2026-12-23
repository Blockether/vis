//! Map core records to the generation-27 store on the worker.
use super::{NativeStore, db};
use serde_json::{Value, json};
use std::collections::BTreeMap;
use vis_gateway_core::ports::Random;
use vis_gateway_core::{
    automation::{Automation, Owner, Run, RunFilter},
    store::StoreFuture,
};

fn row(a: db::Automation) -> Automation {
    Automation {
        id: a.id,
        name: a.name,
        enabled: a.enabled,
        definition: a.definition,
        webhook_secret: a.webhook_secret,
        callback_secret: a.callback_secret,
        created_at: a.created_at,
        updated_at: a.updated_at,
        owner: a.owner.map(|o| Owner {
            extension: o.extension,
            key: o.key,
            root: o.root,
        }),
    }
}

macro_rules! run_fields {
    ($a:ident, $ty:path) => {{
        let mut r = <$ty>::default();
        r.id = $a.id;
        r.automation_id = $a.automation_id;
        r.automation_name = $a.automation_name;
        r.trigger_kind = $a.trigger_kind;
        r.trigger_key = $a.trigger_key;
        r.status = $a.status;
        r.reason = $a.reason;
        r.request = $a.request;
        r.scheduled_at = $a.scheduled_at;
        r.created_at = $a.created_at;
        r.started_at = $a.started_at;
        r.finished_at = $a.finished_at;
        r.session_id = $a.session_id;
        r.turn_id = $a.turn_id;
        r.answer = $a.answer;
        r.error = $a.error;
        r.is_silent = $a.is_silent;
        r
    }};
}
fn run(r: db::AutomationRun) -> Run {
    run_fields!(r, Run)
}

impl NativeStore {
    pub(crate) fn recover_automations(&self, at: i64) -> StoreFuture<'_, Vec<(Automation, Run)>> {
        self.call(move |w| {
            let runs = w.db.automation_runs(db::AutomationRunFilter {
                statuses: &["queued", "running"],
                limit: Some(10_000),
                ..Default::default()
            })?;
            let mut changed = Vec::new();
            for previous in runs {
                if owned(&previous) {
                    continue;
                }
                if let (Some(sid), Some(tid)) = (&previous.session_id, &previous.turn_id)
                    && let Some(turn) = w.db.session_turn(sid, tid)?
                {
                    if turn.meta.status != db::TurnStatus::Running {
                        // The scheduler can still settle the durable terminal turn.
                        continue;
                    }
                    if w.db
                        .automation_get(&previous.automation_id)?
                        .is_some_and(|a| a.owner.is_some())
                        && let Some(attempt) = w.db.turn_states(tid)?.last()
                    {
                        w.db.interrupt_abandoned_run(sid, tid, &attempt.state_id)?;
                    }
                }
                if let Some(updated) = w.db.automation_update_run(
                    &previous.id,
                    &[previous.status.as_str()],
                    &db::AutomationRunPatch {
                        status: Some("unknown".into()),
                        reason: Some(Some("The gateway stopped before the run finished.".into())),
                        finished_at: Some(Some(at)),
                        ..Default::default()
                    },
                )? && let Some(automation) = w.db.automation_get(&updated.automation_id)?
                {
                    changed.push((row(automation), run(updated)));
                }
            }
            Ok(changed)
        })
    }

    pub(crate) fn register_automation_callbacks(
        &self,
        root: String,
        catalog: BTreeMap<String, Value>,
        complete: bool,
        now: i64,
    ) -> StoreFuture<'_, ()> {
        self.call(move |w| {
            for (extension, rows) in &catalog {
                let mut keep = Vec::new();
                for row in rows.as_array().into_iter().flatten() {
                    let Some(key) = row["key"].as_str() else {
                        continue;
                    };
                    keep.push(key);
                    let Ok(definition) =
                        vis_gateway_core::automation::owned_definition(row, &root, now)
                    else {
                        continue;
                    };
                    let id = crate::server::NativeRandom
                        .uuid()
                        .ok_or(db::Error::Invalid("Cannot allocate an automation ID."))?;
                    w.db.automation_upsert_owned(
                        &db::Automation {
                            id,
                            name: definition["name"].as_str().unwrap_or_default().into(),
                            enabled: definition["enabled"] == true,
                            definition,
                            created_at: now,
                            updated_at: now,
                            ..Default::default()
                        },
                        &db::AutomationOwner {
                            extension: extension.clone(),
                            key: key.into(),
                            root: root.clone(),
                        },
                    )?;
                }
                w.db.automation_delete_owned(extension, &root, &keep)?;
            }
            if complete {
                let keep: Vec<_> = catalog.keys().map(String::as_str).collect();
                w.db.automation_delete_other_owners(&root, &keep)?;
            }
            Ok(())
        })
    }

    pub(crate) fn begin_automation_callback(
        &self,
        id: String,
        owner: Owner,
        session: String,
        request: String,
    ) -> StoreFuture<'_, Option<db::CallbackTurn>> {
        self.call(move |w| {
            w.db.automation_callback_turn(
                &id,
                &db::AutomationOwner {
                    extension: owner.extension,
                    key: owner.key,
                    root: owner.root,
                },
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
            let (status, content, error) = match outcome {
                Ok(answer) => (db::TurnStatus::Done, json!({"type":"prose","markdown":answer}), None),
                Err(message) => {
                    let error = json!({"type":"error","code":"automation_failed","message":message,"is_retryable":false});
                    (db::TurnStatus::Error, error.clone(), Some(error))
                }
            };
            w.db.turn_finish_run(&turn, &attempt, &db::FinishTurn {
                status: Some(status),
                iteration_count: Some(1),
                duration_ms: Some(duration),
                content: Some(Value::Array(vec![content])),
                error,
                ..Default::default()
            })
        })
    }

    pub(super) fn autos(&self, id: Option<String>) -> StoreFuture<'_, Vec<Automation>> {
        self.read(move |r| {
            let rows = match id {
                Some(id) => r.db.automation_get(&id)?.into_iter().collect(),
                None => r.db.automation_list()?,
            };
            Ok(rows.into_iter().map(row).collect())
        })
    }
    pub(super) fn auto_put(&self, a: Automation) -> StoreFuture<'_, ()> {
        self.call(move |w| {
            w.db.automation_put(&db::Automation {
                id: a.id,
                name: a.name,
                enabled: a.enabled,
                definition: a.definition,
                webhook_secret: a.webhook_secret,
                callback_secret: a.callback_secret,
                created_at: a.created_at,
                updated_at: a.updated_at,
                owner: None,
            })
            .map(|_| ())
        })
    }
    pub(super) fn auto_runs(&self, f: RunFilter) -> StoreFuture<'_, Vec<Run>> {
        self.read(move |r| {
            Ok(r.db
                .automation_filtered_runs(
                    f.automation_id.as_deref(),
                    f.status.as_deref(),
                    f.session_id.as_deref(),
                    f.limit.unwrap_or(50),
                )?
                .into_iter()
                .map(run)
                .collect())
        })
    }
    pub(super) fn auto_run(&self, id: String) -> StoreFuture<'_, Option<Run>> {
        self.read(move |r| Ok(r.db.automation_run(&id)?.map(run)))
    }
    pub(super) fn auto_claim(&self, value: Run) -> StoreFuture<'_, Option<Run>> {
        self.call(move |w| {
            let mut r = run_fields!(value, db::AutomationRun);
            let pid = i64::from(std::process::id());
            r.owner_pid = Some(pid);
            r.owner_started_at = crate::discovery::pid_started_ms(pid);
            Ok(w.db.automation_claim_run(&r)?.map(run))
        })
    }
    pub(super) fn auto_update(&self, r: Run, expected: String) -> StoreFuture<'_, bool> {
        self.call(move |w| {
            let status = r.status;
            let updated = w.db.automation_transition(
                &r.id,
                &expected,
                &db::AutomationRunPatch {
                    status: Some(status.clone()),
                    reason: Some(r.reason),
                    started_at: Some(r.started_at),
                    finished_at: Some(r.finished_at),
                    session_id: Some(r.session_id),
                    turn_id: Some(r.turn_id),
                    answer: Some(r.answer),
                    error: Some(r.error),
                    is_silent: Some(r.is_silent),
                    ..Default::default()
                },
            )?;
            if updated && !matches!(status.as_str(), "running" | "queued") {
                w.db.automation_prune_runs(&r.automation_id, 200)?;
            }
            Ok(updated)
        })
    }
}

use vis_gateway_core::automation::Delivery;
macro_rules! delivery_fields {
    ($d:ident,$ty:ident) => {
        $ty {
            id: $d.id,
            run_id: $d.run_id,
            event: $d.event,
            payload: $d.payload,
            status: $d.status,
            attempts: $d.attempts,
            next_attempt_at: $d.next_attempt_at,
            last_error: $d.last_error,
            created_at: $d.created_at,
            updated_at: $d.updated_at,
            callback_url: $d.callback_url,
            callback_secret: $d.callback_secret,
        }
    };
}

impl NativeStore {
    pub(super) fn auto_delivery_put(&self, d: Delivery) -> StoreFuture<'_, bool> {
        use db::AutomationDelivery;
        self.call(move |w| {
            w.db.automation_enqueue_delivery(&delivery_fields!(d, AutomationDelivery))
        })
    }
    pub(super) fn auto_delivery_due(&self, now: i64, limit: i64) -> StoreFuture<'_, Vec<Delivery>> {
        self.call(move |w| {
            Ok(w.db
                .automation_due_deliveries(now, limit)?
                .into_iter()
                .map(|d| delivery_fields!(d, Delivery))
                .collect())
        })
    }
    pub(super) fn auto_delivery_update(&self, d: Delivery) -> StoreFuture<'_, bool> {
        self.call(move |w| {
            w.db.automation_update_delivery(
                &d.id,
                &db::AutomationDeliveryPatch {
                    status: Some(d.status),
                    attempts: Some(d.attempts),
                    next_attempt_at: Some(d.next_attempt_at),
                    last_error: Some(d.last_error),
                    updated_at: Some(d.updated_at),
                },
            )
        })
    }
}

/// The process that claimed the run still runs: same process ID, same start time.
fn owned(run: &db::AutomationRun) -> bool {
    run.owner_pid
        .is_some_and(|pid| crate::discovery::owner_alive(pid, run.owner_started_at))
}
