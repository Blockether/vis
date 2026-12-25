use crate::types::*;
use crate::{Result, SqliteStore, json_col, one, rows};
use rusqlite::{Connection, Row, params, params_from_iter, types::Value as Sql};
use vis_contract::{
    automations::{
        AutomationOwner, AutomationRecord, CallbackRecord, CallbackStatus, Definition, DueCallback,
        Run, RunEventType, RunOwner, RunRecord, RunStatus, RunTriggerKind,
    },
    ids::{SessionId, TurnId},
};

fn automation(r: &Row<'_>) -> rusqlite::Result<AutomationRecord> {
    let stored = json_col(r, "definition")?.unwrap_or_default();
    Ok(AutomationRecord {
        id: r.get("id")?,
        definition: Definition::read(stored, r.get("name")?, r.get("enabled")?),
        webhook_secret: r.get("webhook_secret")?,
        callback_secret: r.get("callback_secret")?,
        created_at: r.get("created_at")?,
        updated_at: r.get("updated_at")?,
        owner: match r.get::<_, Option<String>>("owner_extension")? {
            Some(extension) => Some(AutomationOwner {
                extension,
                key: r.get("owner_key")?,
                root: r.get("owner_root")?,
            }),
            None => None,
        },
    })
}
fn get(db: &Connection, id: &str) -> Result<Option<AutomationRecord>> {
    one(db, crate::sql::AUTO_GET, [id], automation)
}
fn owned(db: &Connection, owner: &AutomationOwner) -> Result<Option<AutomationRecord>> {
    one(
        db,
        "SELECT * FROM automation WHERE owner_extension=?1 AND owner_key=?2 AND owner_root=?3",
        params![owner.extension, owner.key, owner.root],
        automation,
    )
}

/// The table refuses each word that is not in the contract.
fn decode_run(r: &Row<'_>) -> rusqlite::Result<RunRecord> {
    let trigger: String = r.get("trigger_kind")?;
    let status: String = r.get("status")?;
    let owner = match r.get("owner_pid")? {
        Some(pid) => Some(RunOwner {
            pid,
            started_at: r.get("owner_started_at")?,
        }),
        None => None,
    };
    Ok(RunRecord {
        run: Run {
            id: r.get("id")?,
            automation_id: r.get("automation_id")?,
            // The automation of an old run can be gone.
            automation_name: r
                .get::<_, Option<String>>("automation_name")?
                .unwrap_or_else(|| "Automation".into()),
            trigger: RunTriggerKind::from_wire(&trigger).unwrap_or(RunTriggerKind::Manual),
            status: RunStatus::from_wire(&status).unwrap_or(RunStatus::Unknown),
            reason: r.get("reason")?,
            scheduled_at: r.get("scheduled_at")?,
            created_at: r.get("created_at")?,
            started_at: r.get("started_at")?,
            finished_at: r.get("finished_at")?,
            session_id: r.get::<_, Option<String>>("session_id")?.map(Into::into),
            turn_id: r.get::<_, Option<String>>("turn_id")?.map(Into::into),
            answer: r.get("answer")?,
            error: r.get("error")?,
            is_silent: r.get("is_silent")?,
        },
        key: r.get("trigger_key")?,
        request: r.get("request")?,
        owner,
    })
}

fn decode_callback(r: &Row<'_>) -> rusqlite::Result<DueCallback> {
    let event: String = r.get("event")?;
    let status: String = r.get("status")?;
    Ok(DueCallback {
        request: CallbackRecord {
            id: r.get("id")?,
            run_id: r.get("run_id")?,
            event: RunEventType::from_wire(&event).unwrap_or(RunEventType::RunUnknown),
            payload: r.get("payload")?,
            status: CallbackStatus::from_wire(&status).unwrap_or(CallbackStatus::Failed),
            attempts: r.get("attempts")?,
            next_attempt_at: r.get("next_attempt_at")?,
            last_error: r.get("last_error")?,
            created_at: r.get("created_at")?,
            updated_at: r.get("updated_at")?,
        },
        url: r.get("callback_url")?,
        secret: r.get("callback_secret")?,
    })
}

const RUNS: &str = "SELECT r.*,a.name automation_name FROM automation_run r LEFT JOIN automation a ON a.id=r.automation_id";
const NEWEST: &str = "r.created_at DESC,r.rowid DESC";
fn run(db: &Connection, id: &str) -> Result<Option<RunRecord>> {
    one(db, crate::sql::AUTO_RUN_GET, [id], decode_run)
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
        self.read(|db| rows(db, crate::sql::AUTO_LIST, [], automation))
    }

    fn automation_get(&self, id: &str) -> vis_store::Result<Option<AutomationRecord>> {
        self.read(|db| get(db, id))
    }

    fn automation_put(&self, row: &AutomationRecord) -> vis_store::Result<()> {
        let definition = serde_json::to_string(&row.definition)?;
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
                        params![old.id, new.name, serde_json::to_string(&new)?, now],
                    )?;
                }
            } else {
                db.execute(
                    "INSERT INTO automation(id,name,enabled,definition,created_at,updated_at,owner_extension,owner_key,owner_root) VALUES(?1,?2,?3,?4,?5,?5,?6,?7,?8) ON CONFLICT(owner_extension,owner_key,owner_root) DO NOTHING",
                    params![
                        id,
                        definition.name,
                        definition.enabled,
                        serde_json::to_string(definition)?,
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
        let mut sql = format!("{RUNS} WHERE 1");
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
        self.read(|db| rows(db, &sql, params_from_iter(&args), decode_run))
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
        self.read(|db| {
            rows(
                db,
                crate::sql::AUTO_DELIVERY_DUE,
                params![now, limit],
                decode_callback,
            )
        })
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
