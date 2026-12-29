use crate::columns::{Cells, Columns, Select, columns, select};
use crate::types::*;
use crate::{Result, SqliteStore, rows};
use rusqlite::{Connection, params, params_from_iter, types::Value as Sql};
use vis_contract::{
    automations::{
        AutomationOwner, AutomationRecord, CallbackRecord, CallbackStatus, Definition, DueCallback,
        Run, RunEventType, RunOwner, RunRecord, RunStatus, RunTriggerKind,
    },
    ids::{SessionId, TurnId},
};

const AUTOMATION: Columns<AutomationRecord> = columns!(AutomationRecord {
    id: "id",
    definition: "definition,name,enabled" => definition,
    webhook_secret: "webhook_secret",
    callback_secret: "callback_secret",
    created_at: "created_at",
    updated_at: "updated_at",
    owner: "owner_extension,owner_key,owner_root" => owner,
});
const AUTOMATIONS: Select<AutomationRecord> =
    select!(AUTOMATION, "FROM automation ORDER BY created_at,id");
const AUTOMATION_BY_ID: Select<AutomationRecord> =
    select!(AUTOMATION, "FROM automation WHERE id=?1");
const AUTOMATION_OF_OWNER: Select<AutomationRecord> = select!(
    AUTOMATION,
    "FROM automation WHERE owner_extension=?1 AND owner_key=?2 AND owner_root=?3"
);

fn definition(cells: &mut Cells<'_>) -> rusqlite::Result<Definition> {
    let stored: Definition = cells.needed_json()?;
    Ok(Definition {
        name: cells.get()?,
        enabled: cells.get()?,
        ..stored
    })
}

fn owner(cells: &mut Cells<'_>) -> rusqlite::Result<Option<AutomationOwner>> {
    let extension: Option<String> = cells.get()?;
    let (key, root): (Option<String>, Option<String>) = (cells.get()?, cells.get()?);
    let Some(extension) = extension else {
        return Ok(None);
    };
    let missing = || cells.refuse(rusqlite::types::FromSqlError::InvalidType);
    let (key, root) = key.zip(root).ok_or_else(missing)?;
    Ok(Some(AutomationOwner {
        extension,
        key,
        root,
    }))
}

fn owned(db: &Connection, owner: &AutomationOwner) -> Result<Option<AutomationRecord>> {
    AUTOMATION_OF_OWNER.one(db, [&owner.extension, &owner.key, &owner.root])
}

const RUN: Columns<RunRecord> = columns!(RunRecord {
    run: RUN_FACTS.list => RUN_FACTS.read,
    key: "r.trigger_key",
    request: "r.request",
    owner: "r.owner_pid,r.owner_started_at" => run_owner,
});
const RUN_FACTS: Columns<Run> = columns!(Run {
    id: "r.id",
    automation_id: "r.automation_id",
    // The automation of an old run can be gone.
    automation_name: "coalesce(a.name,'Automation')",
    trigger: "r.trigger_kind" => trigger,
    status: "r.status" => run_status,
    reason: "r.reason",
    scheduled_at: "r.scheduled_at",
    created_at: "r.created_at",
    started_at: "r.started_at",
    finished_at: "r.finished_at",
    session_id: "r.session_id" => Cells::id_or_none,
    turn_id: "r.turn_id" => Cells::id_or_none,
    answer: "r.answer",
    error: "r.error",
    is_silent: "r.is_silent",
});
const RUN_FROM: &str = "FROM automation_run r LEFT JOIN automation a ON a.id=r.automation_id";
const RUN_BY_ID: Select<RunRecord> = select!(RUN, RUN_FROM, " WHERE r.id=?1");
const RUNS: Select<RunRecord> = select!(RUN, RUN_FROM, " WHERE 1");
const NEWEST: &str = "r.created_at DESC,r.rowid DESC";

// The table refuses each word that is not in the contract.
fn trigger(cells: &mut Cells<'_>) -> rusqlite::Result<RunTriggerKind> {
    let word = cells.text()?.and_then(RunTriggerKind::from_wire);
    Ok(word.unwrap_or(RunTriggerKind::Manual))
}

fn run_status(cells: &mut Cells<'_>) -> rusqlite::Result<RunStatus> {
    let word = cells.text()?.and_then(RunStatus::from_wire);
    Ok(word.unwrap_or(RunStatus::Unknown))
}

fn run_owner(cells: &mut Cells<'_>) -> rusqlite::Result<Option<RunOwner>> {
    let (pid, started_at): (Option<_>, _) = (cells.get()?, cells.get()?);
    Ok(pid.map(|pid| RunOwner { pid, started_at }))
}

const DELIVERY: Columns<DueCallback> = columns!(DueCallback {
    request: CALLBACK.list => CALLBACK.read,
    url: "json_extract(a.definition,'$.delivery.callback.url')",
    secret: "a.callback_secret",
});
const CALLBACK: Columns<CallbackRecord> = columns!(CallbackRecord {
    id: "d.id",
    run_id: "d.run_id",
    event: "d.event" => event,
    payload: "d.payload",
    status: "d.status" => callback_status,
    attempts: "d.attempts",
    next_attempt_at: "d.next_attempt_at",
    last_error: "d.last_error",
    created_at: "d.created_at",
    updated_at: "d.updated_at",
});
const DUE_DELIVERIES: Select<DueCallback> = select!(
    DELIVERY,
    "FROM automation_delivery d LEFT JOIN automation_run r ON r.id=d.run_id
     LEFT JOIN automation a ON a.id=r.automation_id
     WHERE d.status='pending' AND d.next_attempt_at<=?1 ORDER BY d.next_attempt_at,d.id LIMIT ?2"
);

fn event(cells: &mut Cells<'_>) -> rusqlite::Result<RunEventType> {
    let word = cells.text()?.and_then(RunEventType::from_wire);
    Ok(word.unwrap_or(RunEventType::RunUnknown))
}

fn callback_status(cells: &mut Cells<'_>) -> rusqlite::Result<CallbackStatus> {
    let word = cells.text()?.and_then(CallbackStatus::from_wire);
    Ok(word.unwrap_or(CallbackStatus::Failed))
}

fn run(db: &Connection, id: &str) -> Result<Option<RunRecord>> {
    RUN_BY_ID.one(db, [id])
}
fn placeholders(n: usize) -> String {
    std::iter::repeat_n("?", n).collect::<Vec<_>>().join(",")
}
fn add_list(sql: &mut String, args: &mut Vec<Sql>, predicate: &str, list: &[&str]) {
    if list.is_empty() {
        return;
    }
    sql.push_str(&format!(" AND {predicate} ({})", placeholders(list.len())));
    args.extend(list.iter().map(|s| Sql::from((*s).to_string())));
}
impl AutomationStore for SqliteStore {
    fn automation_list(&self) -> vis_store::Result<Vec<AutomationRecord>> {
        self.read(|db| AUTOMATIONS.all(db, []))
    }

    fn automation_get(&self, id: &str) -> vis_store::Result<Option<AutomationRecord>> {
        self.read(|db| AUTOMATION_BY_ID.one(db, [id]))
    }

    fn automation_put(&self, row: &AutomationRecord) -> vis_store::Result<()> {
        let definition = vis_codec::json::to_string(&row.definition)?;
        self.write(|db| {
            db.execute(
                crate::sql::AUTO_PUT,
                params![
                    row.id,
                    row.definition.name,
                    row.definition.enabled,
                    definition,
                    row.webhook_secret,
                    row.callback_secret,
                    row.created_at,
                    row.updated_at
                ],
            )?;
            Ok(())
        })
    }

    fn automation_delete(&self, id: &str) -> vis_store::Result<bool> {
        self.write(|db| Ok(db.execute(crate::sql::AUTO_DELETE, [id])? > 0))
    }

    fn automation_upsert_owned(
        &self,
        id: &str,
        definition: &Definition,
        owner: &AutomationOwner,
        now: u64,
    ) -> vis_store::Result<Option<AutomationRecord>> {
        self.write(|db| {
            if let Some(old) = owned(db, owner)? {
                let new = Definition {
                    enabled: old.definition.enabled,
                    ..definition.clone()
                };
                if new != old.definition {
                    db.execute(
                        "UPDATE automation SET name=?2,definition=?3,updated_at=max(?4,updated_at+1) WHERE id=?1",
                        params![old.id, new.name, vis_codec::json::to_string(&new)?, now],
                    )?;
                }
            } else {
                db.execute(
                    "INSERT INTO automation(id,name,enabled,definition,created_at,updated_at,owner_extension,owner_key,owner_root) VALUES(?1,?2,?3,?4,?5,?5,?6,?7,?8) ON CONFLICT(owner_extension,owner_key,owner_root) DO NOTHING",
                    params![
                        id,
                        definition.name,
                        definition.enabled,
                        vis_codec::json::to_string(definition)?,
                        now,
                        owner.extension,
                        owner.key,
                        owner.root
                    ],
                )?;
            }
            owned(db, owner)
        })
    }

    fn automation_delete_owned(
        &self,
        extension: &str,
        root: &str,
        keep: &[&str],
    ) -> vis_store::Result<usize> {
        let mut sql =
            String::from("DELETE FROM automation WHERE owner_extension=? AND owner_root=?");
        let mut args = vec![extension.to_string().into(), root.to_string().into()];
        add_list(&mut sql, &mut args, "owner_key NOT IN", keep);
        self.write(|db| Ok(db.execute(&sql, params_from_iter(&args))?))
    }

    fn automation_delete_other_owners(
        &self,
        root: &str,
        keep: &[&str],
    ) -> vis_store::Result<usize> {
        let mut sql = String::from(
            "DELETE FROM automation WHERE owner_root=? AND owner_extension IS NOT NULL",
        );
        let mut args = vec![root.to_string().into()];
        add_list(&mut sql, &mut args, "owner_extension NOT IN", keep);
        self.write(|db| Ok(db.execute(&sql, params_from_iter(&args))?))
    }

    fn automation_run(&self, id: &str) -> vis_store::Result<Option<RunRecord>> {
        self.read(|db| run(db, id))
    }

    /// Link a callback turn before it can have an effect. Only the writer that
    /// creates the turn can invoke the callback, even after a gateway restart.
    fn automation_callback_turn(
        &self,
        id: &str,
        owner: &AutomationOwner,
        owner_pid: i64,
        input: &NewTurn,
    ) -> vis_store::Result<Option<CallbackTurn>> {
        self.write(|db| {
            let Some(RunRecord {
                run, owner: host, ..
            }) = run(db, id)?
            else {
                return Ok(None);
            };
            if owned(db, owner)?.is_none_or(|a| a.id != run.automation_id) {
                return Ok(None);
            }
            if let Some(turn) = run.turn_id {
                return Ok((run.session_id.as_ref().map(SessionId::as_str)
                    == Some(&input.session_id))
                .then(|| CallbackTurn {
                    turn_id: turn.as_str().to_owned(),
                    attempt_id: None,
                }));
            }
            if run.status != RunStatus::Running
                || host.is_none_or(|process| process.pid != owner_pid)
            {
                return Ok(None);
            }
            crate::turns::require_idle(db, &input.session_id)?;
            let turn = crate::turns::create_on(db, input, crate::now_ms())?;
            db.execute(
                "UPDATE automation_run SET session_id=?2,turn_id=?3 WHERE id=?1",
                params![id, input.session_id, turn],
            )?;
            let attempt = crate::turns::latest_turn(db, &turn)?
                .ok_or(crate::Error::Invalid("Cannot claim the callback turn."))?;
            Ok(Some(CallbackTurn {
                turn_id: turn,
                attempt_id: Some(attempt.into_string()),
            }))
        })
    }

    fn automation_claim_run(&self, row: &RunRecord) -> vis_store::Result<Option<RunRecord>> {
        let r = &row.run;
        self.write(|db| {
            let n = db.execute(
                crate::sql::AUTO_CLAIM,
                params![
                    r.id,
                    r.automation_id,
                    r.trigger.wire(),
                    row.key,
                    r.status.wire(),
                    r.reason,
                    row.request,
                    r.scheduled_at,
                    r.created_at,
                    r.started_at,
                    r.finished_at,
                    r.session_id.as_ref().map(SessionId::as_str),
                    r.turn_id.as_ref().map(TurnId::as_str),
                    r.answer,
                    r.error,
                    r.is_silent,
                    row.owner.map(|process| process.pid),
                    row.owner.and_then(|process| process.started_at)
                ],
            )?;
            if n > 0 { run(db, &r.id) } else { Ok(None) }
        })
    }

    fn automation_runs(&self, f: AutomationRunFilter<'_>) -> vis_store::Result<Vec<RunRecord>> {
        let mut sql = String::from(RUNS.sql);
        let mut args = Vec::new();
        for (field, val) in [
            ("automation_id", f.automation_id),
            ("session_id", f.session_id),
        ] {
            if let Some(s) = val {
                sql.push_str(&format!(" AND r.{field}=?"));
                args.push(Sql::from(s.to_string()));
            }
        }
        let statuses: Vec<_> = f.statuses.iter().map(|status| status.wire()).collect();
        add_list(&mut sql, &mut args, "r.status IN", &statuses);
        sql.push_str(&format!(" ORDER BY {NEWEST} LIMIT ?"));
        args.push(f.limit.unwrap_or(50).into());
        self.read(|db| rows(db, &sql, params_from_iter(&args), |r| RUN.row(r)))
    }

    fn automation_prune_runs(&self, id: &str, limit: i64) -> vis_store::Result<usize> {
        self.write(|db|Ok(db.execute(&format!("DELETE FROM automation_run WHERE automation_id=?1 AND status NOT IN ('queued','running') AND id NOT IN (SELECT r.id FROM automation_run r WHERE r.automation_id=?1 ORDER BY {NEWEST} LIMIT ?2)"),params![id,limit])?))
    }

    fn automation_enqueue_callback(&self, row: &CallbackRecord) -> vis_store::Result<bool> {
        self.write(|db| {
            Ok(db.execute(
                crate::sql::AUTO_DELIVERY_PUT,
                params![
                    row.id,
                    row.run_id,
                    row.event.wire(),
                    row.payload,
                    row.status.wire(),
                    row.attempts,
                    row.next_attempt_at,
                    row.last_error,
                    row.created_at,
                    row.updated_at
                ],
            )? > 0)
        })
    }

    fn automation_due_callbacks(
        &self,
        now: u64,
        limit: i64,
    ) -> vis_store::Result<Vec<DueCallback>> {
        self.read(|db| DUE_DELIVERIES.all(db, params![now, limit]))
    }

    fn automation_update_callback(&self, row: &CallbackRecord) -> vis_store::Result<bool> {
        self.write(|db| {
            Ok(db.execute(
                "UPDATE automation_delivery SET status=?2,attempts=?3,next_attempt_at=?4,last_error=?5,updated_at=?6 WHERE id=?1",
                params![
                    row.id,
                    row.status.wire(),
                    row.attempts,
                    row.next_attempt_at,
                    row.last_error,
                    row.updated_at
                ],
            )? > 0)
        })
    }

    /// A status transition used by both gateway hosts. Starting a queued run
    /// cannot race another gateway into a second run for the same automation.
    fn automation_transition(&self, run: &Run, expected: RunStatus) -> vis_store::Result<bool> {
        self.write(|db| {
            Ok(db.execute(
                crate::sql::AUTO_UPDATE,
                params![
                    run.id,
                    run.status.wire(),
                    run.reason,
                    run.started_at,
                    run.finished_at,
                    run.session_id.as_ref().map(SessionId::as_str),
                    run.turn_id.as_ref().map(TurnId::as_str),
                    run.answer,
                    run.error,
                    run.is_silent,
                    expected.wire()
                ],
            )? > 0)
        })
    }
}
