use crate::{Error, SqliteStore, one};
use rusqlite::params;

impl SqliteStore {
    pub(crate) fn next_task_number(&self, sid: &str) -> vis_store::Result<i64> {
        self.write(|db| {
            one(db, crate::sql::NEXT_TASK_NUMBER, params![sid, 1], |r| {
                r.get(0)
            })?
            .ok_or(Error::Invalid("Unknown session."))
        })
    }
}
