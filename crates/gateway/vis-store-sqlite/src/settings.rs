use crate::sql;
use crate::types::*;
use crate::{Result, SqliteStore, columns::Cells, rows};
use rusqlite::{Connection, params};
use serde_json::Value;

pub(crate) fn read(db: &Connection, id: &str) -> Result<Settings> {
    let pairs = rows(db, sql::SCOPED_READ, [id], |r| {
        let mut cells = Cells::new(r);
        Ok((cells.get()?, cells.json()?.unwrap_or(Value::Null)))
    })?;
    Ok(pairs.into_iter().collect())
}

pub(crate) fn write(db: &Connection, id: &str, key: &str, value: Option<&Value>) -> Result<()> {
    if let Some(value) = value {
        crate::execute_cached(
            db,
            sql::SCOPED_UPSERT,
            params![id, key, vis_codec::json::to_string(value)?],
        )?;
    } else {
        crate::execute_cached(db, sql::SCOPED_REMOVE, params![id, key])?;
    }
    Ok(())
}

impl SettingStore for SqliteStore {
    fn session_settings(&self, id: &str) -> vis_store::Result<Settings> {
        self.read(|db| read(db, id))
    }

    fn set_session_setting(
        &self,
        id: &str,
        key: &str,
        value: Option<&Value>,
    ) -> vis_store::Result<Option<Value>> {
        self.write(|db| {
            write(db, id, key, value)?;
            Ok(value.cloned())
        })
    }

    /// The edit can run again if SQLite reports a busy write. Do not send events from it.
    fn edit_session_settings(
        &self,
        id: &str,
        edit: &mut dyn FnMut(&Settings) -> vis_store::Result<Settings>,
    ) -> vis_store::Result<Settings> {
        self.write(|db| {
            let before = read(db, id)?;
            let after = edit(&before)?;
            for key in before.keys().filter(|key| !after.contains_key(*key)) {
                write(db, id, key, None)?;
            }
            for (key, value) in &after {
                if before.get(key) != Some(value) {
                    write(db, id, key, Some(value))?;
                }
            }
            Ok(after)
        })
    }
}
