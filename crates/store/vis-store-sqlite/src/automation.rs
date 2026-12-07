use crate::{Result, SqliteStore, json_col, one, rows};
use rusqlite::{Connection, Row, params, params_from_iter, types::Value as Sql};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::collections::BTreeMap;

#[derive(Clone, Debug, Default, PartialEq, Deserialize, Serialize)]
pub struct Automation {
    pub id: String,
    pub name: String,
    pub enabled: bool,
    pub definition: Value,
    pub webhook_secret: Option<String>,
    pub callback_secret: Option<String>,
    pub created_at: i64,
    pub updated_at: i64,
    pub owner: Option<AutomationOwner>,
}

#[derive(Clone, Debug, PartialEq, Eq, Deserialize, Serialize)]
pub struct AutomationOwner {
    pub extension: String,
    pub key: String,
    pub root: String,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CallbackTurn {
    pub turn_id: String,
    /// A replay has no attempt ID and cannot call the extension again.
    pub attempt_id: Option<String>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct AutomationStamp {
    pub id: String,
    pub enabled: bool,
    pub updated_at: i64,
}

fn automation(r: &Row<'_>) -> rusqlite::Result<Automation> {
    Ok(Automation {
        id: r.get("id")?,
        name: r.get("name")?,
        enabled: r.get("enabled")?,
        definition: json_col(r, "definition")?.unwrap_or(Value::Null),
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
fn get(db: &Connection, id: &str) -> Result<Option<Automation>> {
    one(db, crate::sql::AUTO_GET, [id], automation)
}
fn owned(db: &Connection, owner: &AutomationOwner) -> Result<Option<Automation>> {
    one(
        db,
        "SELECT * FROM automation WHERE owner_extension=?1 AND owner_key=?2 AND owner_root=?3",
        params![owner.extension, owner.key, owner.root],
        automation,
    )
}

macro_rules! row_type {
    ($name:ident { $($key:ident:$ty:ty),* $(,)? }) => {
        #[derive(Clone, Debug, Default, PartialEq, Eq, Deserialize, Serialize)]
        pub struct $name { $(pub $key:$ty,)* }
        impl $name {
            fn decode(r:&Row<'_>)->rusqlite::Result<Self>{Ok(Self{$($key:r.get(stringify!($key))?,)*})}
        }
    }
}
row_type!(AutomationRun {
    id:String, automation_id:String, trigger_kind:String, trigger_key:String, status:String,
    reason:Option<String>, request:Option<String>, scheduled_at:Option<i64>, created_at:i64,
    started_at:Option<i64>, finished_at:Option<i64>, session_id:Option<String>, turn_id:Option<String>,
    answer:Option<String>, error:Option<String>, is_silent:bool, owner_pid:Option<i64>,
    owner_started_at:Option<i64>, automation_name:Option<String>,
});
row_type!(AutomationDelivery {
    id:String, run_id:String, event:String, payload:String, status:String, attempts:i64,
    next_attempt_at:i64, last_error:Option<String>, created_at:i64, updated_at:i64,
    callback_url:Option<String>, callback_secret:Option<String>,
});

#[derive(Clone, Copy, Debug, Default)]
pub struct AutomationRunFilter<'a> {
    pub automation_id: Option<&'a str>,
    pub statuses: &'a [&'a str],
    pub session_id: Option<&'a str>,
    pub limit: Option<i64>,
}

macro_rules! patch_type {
    ($name:ident { $($key:ident:$ty:ty),* $(,)? }) => {
        #[derive(Clone, Debug, Default, PartialEq, Eq)]
        pub struct $name { $(pub $key:Option<$ty>,)* }
        impl $name {
            fn update(&self)->(Vec<&'static str>,Vec<Sql>){
                let mut sets=Vec::new(); let mut args=Vec::new();
                $(if let Some(v)=&self.$key {sets.push(concat!(stringify!($key),"=?"));args.push(v.clone().into());})*
                (sets,args)
            }
        }
    }
}
patch_type!(AutomationRunPatch {
    status:String, reason:Option<String>, request:Option<String>, scheduled_at:Option<i64>,
    started_at:Option<i64>, finished_at:Option<i64>, session_id:Option<String>, turn_id:Option<String>,
    answer:Option<String>, error:Option<String>, is_silent:bool, owner_pid:Option<i64>, owner_started_at:Option<i64>,
});
patch_type!(AutomationDeliveryPatch {
    status:String, attempts:i64, next_attempt_at:i64, last_error:Option<String>, updated_at:i64,
});

const RUNS: &str = "SELECT r.*,a.name automation_name FROM automation_run r LEFT JOIN automation a ON a.id=r.automation_id";
const NEWEST: &str = "r.created_at DESC,r.rowid DESC";
fn run(db: &Connection, id: &str) -> Result<Option<AutomationRun>> {
    one(db, crate::sql::AUTO_RUN_GET, [id], AutomationRun::decode)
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
impl SqliteStore {
    pub fn automation_list(&self) -> Result<Vec<Automation>> {
        self.read(|db| rows(db, crate::sql::AUTO_LIST, [], automation))
    }
    pub fn automation_stamps(&self) -> Result<Vec<AutomationStamp>> {
        self.read(|db| {
            rows(
                db,
                "SELECT id,enabled,updated_at FROM automation ORDER BY created_at,id",
                [],
                |r| {
                    Ok(AutomationStamp {
                        id: r.get(0)?,
                        enabled: r.get(1)?,
                        updated_at: r.get(2)?,
                    })
                },
            )
        })
    }
    pub fn automation_get(&self, id: &str) -> Result<Option<Automation>> {
        self.read(|db| get(db, id))
    }
    pub fn automation_put(&self, a: &Automation) -> Result<Option<Automation>> {
        let def = serde_json::to_string(&a.definition)?;
        self.write(|db| {
            db.execute(
                crate::sql::AUTO_PUT,
                params![
                    a.id,
                    a.name,
                    a.enabled,
                    def,
                    a.webhook_secret,
                    a.callback_secret,
                    a.created_at,
                    a.updated_at
                ],
            )?;
            get(db, &a.id)
        })
    }
    pub fn automation_delete(&self, id: &str) -> Result<bool> {
        self.write(|db| Ok(db.execute(crate::sql::AUTO_DELETE, [id])? > 0))
    }
    pub fn automation_upsert_owned(
        &self,
        a: &Automation,
        owner: &AutomationOwner,
    ) -> Result<Option<Automation>> {
        self.write(|db|{
            if let Some(old)=owned(db,owner)? {
                let mut def=a.definition.clone();
                def.as_object_mut().ok_or(crate::Error::Invalid("An owned automation needs a definition map."))?.insert("enabled".into(),old.enabled.into());
                if a.name!=old.name || def!=old.definition {
                    db.execute("UPDATE automation SET name=?2,definition=?3,updated_at=max(?4,updated_at+1) WHERE id=?1",params![old.id,a.name,serde_json::to_string(&def)?,a.updated_at])?;
                }
            }else{
                db.execute("INSERT INTO automation(id,name,enabled,definition,created_at,updated_at,owner_extension,owner_key,owner_root) VALUES(?1,?2,?3,?4,?5,?6,?7,?8,?9) ON CONFLICT(owner_extension,owner_key,owner_root) DO NOTHING",params![a.id,a.name,a.enabled,serde_json::to_string(&a.definition)?,a.created_at,a.updated_at,owner.extension,owner.key,owner.root])?;
            }
            owned(db,owner)
        })
    }
    pub fn automation_delete_owned(
        &self,
        extension: &str,
        root: &str,
        keep: &[&str],
    ) -> Result<usize> {
        let mut sql =
            String::from("DELETE FROM automation WHERE owner_extension=? AND owner_root=?");
        let mut args = vec![extension.to_string().into(), root.to_string().into()];
        add_list(&mut sql, &mut args, "owner_key NOT IN", keep);
        self.write(|db| Ok(db.execute(&sql, params_from_iter(&args))?))
    }
    pub fn automation_delete_other_owners(&self, root: &str, keep: &[&str]) -> Result<usize> {
        let mut sql = String::from(
            "DELETE FROM automation WHERE owner_root=? AND owner_extension IS NOT NULL",
        );
        let mut args = vec![root.to_string().into()];
        add_list(&mut sql, &mut args, "owner_extension NOT IN", keep);
        self.write(|db| Ok(db.execute(&sql, params_from_iter(&args))?))
    }
    pub fn automation_run(&self, id: &str) -> Result<Option<AutomationRun>> {
        self.read(|db| run(db, id))
    }
    /// Link a callback turn before it can have an effect. Only the writer that
    /// creates the turn can invoke the callback, even after a gateway restart.
    pub fn automation_callback_turn(
        &self,
        id: &str,
        owner: &AutomationOwner,
        owner_pid: i64,
        input: &crate::NewTurn,
    ) -> Result<Option<CallbackTurn>> {
        self.write(|db| {
            let Some(run) = run(db, id)? else {
                return Ok(None);
            };
            if owned(db, owner)?.is_none_or(|a| a.id != run.automation_id) {
                return Ok(None);
            }
            if let Some(turn) = run.turn_id {
                return Ok(
                    (run.session_id.as_ref() == Some(&input.session_id)).then_some(CallbackTurn {
                        turn_id: turn,
                        attempt_id: None,
                    }),
                );
            }
            if run.status != "running" || run.owner_pid != Some(owner_pid) {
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
                attempt_id: Some(attempt),
            }))
        })
    }

    pub fn automation_last_runs(&self) -> Result<BTreeMap<String, AutomationRun>> {
        self.read(|db|Ok(rows(db,"SELECT r.*,NULL automation_name FROM automation a JOIN automation_run r ON r.id=(SELECT x.id FROM automation_run x WHERE x.automation_id=a.id ORDER BY x.created_at DESC,x.rowid DESC LIMIT 1)",[],AutomationRun::decode)?.into_iter().map(|r|(r.automation_id.clone(),r)).collect()))
    }
    pub fn automation_claim_run(&self, r: &AutomationRun) -> Result<Option<AutomationRun>> {
        self.write(|db| {
            let n = db.execute(
                crate::sql::AUTO_CLAIM,
                params![
                    r.id,
                    r.automation_id,
                    r.trigger_kind,
                    r.trigger_key,
                    r.status,
                    r.reason,
                    r.request,
                    r.scheduled_at,
                    r.created_at,
                    r.started_at,
                    r.finished_at,
                    r.session_id,
                    r.turn_id,
                    r.answer,
                    r.error,
                    r.is_silent,
                    r.owner_pid,
                    r.owner_started_at
                ],
            )?;
            if n > 0 { run(db, &r.id) } else { Ok(None) }
        })
    }
    pub fn automation_runs(&self, f: AutomationRunFilter<'_>) -> Result<Vec<AutomationRun>> {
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
        add_list(&mut sql, &mut args, "r.status IN", f.statuses);
        sql.push_str(&format!(" ORDER BY {NEWEST} LIMIT ?"));
        args.push(f.limit.unwrap_or(50).into());
        self.read(|db| rows(db, &sql, params_from_iter(&args), AutomationRun::decode))
    }
    pub fn automation_update_run(
        &self,
        id: &str,
        statuses: &[&str],
        patch: &AutomationRunPatch,
    ) -> Result<Option<AutomationRun>> {
        let (sets, mut args) = patch.update();
        if sets.is_empty() {
            return Ok(None);
        }
        let mut sql = format!("UPDATE automation_run SET {} WHERE id=?", sets.join(","));
        args.push(id.to_string().into());
        add_list(&mut sql, &mut args, "status IN", statuses);
        self.write(|db| {
            if db.execute(&sql, params_from_iter(&args))? > 0 {
                run(db, id)
            } else {
                Ok(None)
            }
        })
    }
    pub fn automation_prune_runs(&self, id: &str, limit: i64) -> Result<usize> {
        self.write(|db|Ok(db.execute(&format!("DELETE FROM automation_run WHERE automation_id=?1 AND status NOT IN ('queued','running') AND id NOT IN (SELECT r.id FROM automation_run r WHERE r.automation_id=?1 ORDER BY {NEWEST} LIMIT ?2)"),params![id,limit])?))
    }
    pub fn automation_enqueue_delivery(&self, d: &AutomationDelivery) -> Result<bool> {
        self.write(|db| {
            Ok(db.execute(
                crate::sql::AUTO_DELIVERY_PUT,
                params![
                    d.id,
                    d.run_id,
                    d.event,
                    d.payload,
                    d.status,
                    d.attempts,
                    d.next_attempt_at,
                    d.last_error,
                    d.created_at,
                    d.updated_at
                ],
            )? > 0)
        })
    }
    pub fn automation_due_deliveries(
        &self,
        now: i64,
        limit: i64,
    ) -> Result<Vec<AutomationDelivery>> {
        self.read(|db| {
            rows(
                db,
                crate::sql::AUTO_DELIVERY_DUE,
                params![now, limit],
                AutomationDelivery::decode,
            )
        })
    }
    pub fn automation_update_delivery(
        &self,
        id: &str,
        patch: &AutomationDeliveryPatch,
    ) -> Result<bool> {
        let (sets, mut args) = patch.update();
        if sets.is_empty() {
            return Ok(false);
        }
        args.push(id.to_string().into());
        self.write(|db| {
            Ok(db.execute(
                &format!(
                    "UPDATE automation_delivery SET {} WHERE id=?",
                    sets.join(",")
                ),
                params_from_iter(&args),
            )? > 0)
        })
    }
}

impl SqliteStore {
    /// A status transition used by both gateway hosts. Starting a queued run
    /// cannot race another gateway into a second run for the same automation.
    pub fn automation_transition(
        &self,
        id: &str,
        expected: &str,
        patch: &AutomationRunPatch,
    ) -> Result<bool> {
        self.write(|db| {
            Ok(db.execute(
                crate::sql::AUTO_UPDATE,
                params![
                    id,
                    patch.status,
                    patch.reason.as_ref().and_then(Option::as_ref),
                    patch.started_at.flatten(),
                    patch.finished_at.flatten(),
                    patch.session_id.as_ref().and_then(Option::as_ref),
                    patch.turn_id.as_ref().and_then(Option::as_ref),
                    patch.answer.as_ref().and_then(Option::as_ref),
                    patch.error.as_ref().and_then(Option::as_ref),
                    patch.is_silent,
                    expected
                ],
            )? > 0)
        })
    }

    pub fn automation_filtered_runs(
        &self,
        automation_id: Option<&str>,
        status: Option<&str>,
        session_id: Option<&str>,
        limit: i64,
    ) -> Result<Vec<AutomationRun>> {
        self.read(|db| {
            rows(
                db,
                crate::sql::AUTO_RUNS,
                params![automation_id, status, session_id, limit],
                AutomationRun::decode,
            )
        })
    }
}
