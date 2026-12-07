use crate::{Error, Result, SqliteStore, blob_json, one, payload, rows};
use rusqlite::params;
use serde::{Deserialize, Serialize};
use serde_json::Value;

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
pub struct TaskIntent {
    pub session_id: String,
    pub task_id: String,
    pub owner_pid: i64,
    pub owner_started_at: Option<i64>,
    pub started: bool,
    pub ended: bool,
    pub payload: Value,
}

fn task_id(row: &Value) -> Result<&str> {
    row.get("id")
        .and_then(Value::as_str)
        .filter(|id| !id.is_empty())
        .ok_or(Error::Invalid("Task intent needs an ID."))
}

impl SqliteStore {
    pub fn next_task_number(&self, sid: &str) -> Result<i64> {
        self.write(|db| {
            one(db, crate::sql::NEXT_TASK_NUMBER, params![sid, 1], |r| {
                r.get(0)
            })?
            .ok_or(Error::Invalid("Unknown session."))
        })
    }

    /// A retry can call `row_for` again. It must not perform external effects.
    pub fn task_reserve(
        &self,
        sid: &str,
        owner_pid: i64,
        owner_started_at: Option<i64>,
        minimum: i64,
        mut row_for: impl FnMut(i64) -> Result<Value>,
    ) -> Result<Option<i64>> {
        self.write(|db|{
            let Some(number)=one(db,crate::sql::NEXT_TASK_NUMBER,params![sid,minimum],|r|r.get::<_,i64>(0))? else{return Ok(None)};
            let row=row_for(number)?;
            db.execute("INSERT INTO host_task_intent(session_id,task_id,owner_pid,owner_started_at,payload) VALUES(?1,?2,?3,?4,?5)",params![sid,task_id(&row)?,owner_pid,owner_started_at,payload::pack(&row)?])?;
            Ok(Some(number))
        })
    }
    pub fn task_stage_end(&self, sid: &str, row: &Value) -> Result<()> {
        let id = task_id(row)?;
        let bytes = payload::pack(row)?;
        self.write(|db| {
            db.execute(
                "UPDATE host_task_intent SET ended=1,payload=?3 WHERE session_id=?1 AND task_id=?2",
                params![sid, id, bytes],
            )?;
            Ok(())
        })
    }
    pub fn task_published(&self, sid: &str, id: &str, ended: bool) -> Result<()> {
        self.write(|db| {
            db.execute(
                if ended {
                    "DELETE FROM host_task_intent WHERE session_id=?1 AND task_id=?2"
                } else {
                    "UPDATE host_task_intent SET started=1 WHERE session_id=?1 AND task_id=?2"
                },
                params![sid, id],
            )?;
            Ok(())
        })
    }
    pub fn task_intents(&self) -> Result<Vec<TaskIntent>> {
        self.read(|db| {
            rows(
                db,
                "SELECT * FROM host_task_intent ORDER BY session_id,rowid",
                [],
                |r| {
                    Ok(TaskIntent {
                        session_id: r.get("session_id")?,
                        task_id: r.get("task_id")?,
                        owner_pid: r.get("owner_pid")?,
                        owner_started_at: r.get("owner_started_at")?,
                        started: r.get("started")?,
                        ended: r.get("ended")?,
                        payload: blob_json(r, "payload")?.unwrap_or(Value::Null),
                    })
                },
            )
        })
    }
}
