use crate::sql;
use crate::{Result, SqliteStore, json_col, rows};
use rusqlite::{Connection, params};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::collections::BTreeMap;

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum SettingScope {
    Session,
    Group,
}

pub type Settings = BTreeMap<String, Value>;

impl SettingScope {
    fn read(self, db: &Connection, id: &str) -> Result<Settings> {
        let pairs = rows(db, &sql::scoped_read(self == Self::Group), [id], |r| {
            Ok((r.get(0)?, json_col(r, "value")?.unwrap_or(Value::Null)))
        })?;
        Ok(pairs.into_iter().collect())
    }

    fn write(self, db: &Connection, id: &str, key: &str, value: Option<&Value>) -> Result<()> {
        if let Some(value) = value {
            db.execute(
                &sql::scoped_upsert(self == Self::Group),
                params![id, key, serde_json::to_string(value)?],
            )?;
        } else {
            db.execute(&sql::scoped_remove(self == Self::Group), params![id, key])?;
        }
        Ok(())
    }
}

impl SqliteStore {
    pub fn scoped_settings(&self, scope: SettingScope, id: &str) -> Result<Settings> {
        self.read(|db| scope.read(db, id))
    }

    pub fn set_scoped_setting(
        &self,
        scope: SettingScope,
        id: &str,
        key: &str,
        value: Option<&Value>,
    ) -> Result<Option<Value>> {
        self.write(|db| {
            scope.write(db, id, key, value)?;
            Ok(value.cloned())
        })
    }

    /// The edit can run again if SQLite reports a busy write. Do not send events from it.
    pub fn edit_scoped_settings(
        &self,
        scope: SettingScope,
        id: &str,
        mut edit: impl FnMut(&Settings) -> Result<Settings>,
    ) -> Result<Settings> {
        self.write(|db| {
            let before = scope.read(db, id)?;
            let after = edit(&before)?;
            for key in before.keys().filter(|key| !after.contains_key(*key)) {
                scope.write(db, id, key, None)?;
            }
            for (key, value) in &after {
                if before.get(key) != Some(value) {
                    scope.write(db, id, key, Some(value))?;
                }
            }
            Ok(after)
        })
    }
}
