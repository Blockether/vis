//! Resolve private settings and their ancestry under one owner pin.
use super::{Binding, Connection, Error, SqliteStore, browse::VISIBLE, params};
use crate::settings::ScopeRows;
use vis_store::{SettingScope, Settings};

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Resource<'a> {
    Project(&'a str),
    PrivateSpace(&'a str),
    Session(&'a str),
}

/// IDs come from the verified rows, not from caller-supplied parent IDs.
pub struct Layers {
    pub project: Option<String>,
    pub space: Option<String>,
    pub inherited: Settings,
    pub own: Settings,
}

impl std::fmt::Debug for Layers {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Layers(..)")
    }
}

impl<'a> Resource<'a> {
    fn scope(self) -> Option<(SettingScope, &'a str)> {
        match self {
            Self::Project(_) => None,
            Self::PrivateSpace(id) => Some((SettingScope::Group, id)),
            Self::Session(id) => Some((SettingScope::Session, id)),
        }
    }

    fn resolve(self, db: &Connection, owner: &str) -> crate::Result<Layers> {
        let row = |r: &rusqlite::Row<'_>| -> rusqlite::Result<(Option<String>, Option<String>)> {
            Ok((r.get(0)?, r.get(1)?))
        };
        let (project, space) = match self {
            Self::Project(id) => db.query_row(
                "SELECT id,NULL FROM project WHERE owner_id=?1 AND id=?2",
                params![owner, id],
                row,
            )?,
            Self::PrivateSpace(id) => db.query_row(
                "SELECT p.id,g.id FROM session_group g JOIN project p ON p.id=g.project_id
                 WHERE p.owner_id=?1 AND g.id=?2",
                params![owner, id],
                row,
            )?,
            Self::Session(id) => db.query_row(
                &format!("{VISIBLE} SELECT project_id,group_id FROM visible"),
                params![owner, None::<&str>, None::<&str>, id],
                row,
            )?,
        };
        // The root index is unique per owner, not across the gateway.
        if let Some(id) = &project
            && db.query_row(
                "SELECT EXISTS(SELECT 1 FROM project p JOIN project other
                 ON other.root=p.root AND other.id<>p.id WHERE p.id=?1)",
                [id],
                |r| r.get::<_, bool>(0),
            )?
        {
            return Err(Error::Invalid("shared project root"));
        }
        let inherited = match (self, space.as_deref()) {
            (Self::Session(_), Some(id)) => SettingScope::Group.read(db, id)?,
            _ => Settings::new(),
        };
        let own = match self.scope() {
            Some((scope, id)) => scope.read(db, id)?,
            None => Settings::new(),
        };
        Ok(Layers {
            project,
            space,
            inherited,
            own,
        })
    }
}

#[cfg(test)]
mod tests;

pub type Delta = Vec<(String, Option<serde_json::Value>)>;

impl Binding {
    /// No retries. The host edits a separately pinned overlay for a project,
    /// or returns a delta for the SQLite scope, never both.
    pub fn private_settings<T>(
        &self,
        store: &SqliteStore,
        resource: Resource<'_>,
        operation: impl FnOnce(&Layers) -> vis_store::Result<(T, Delta)>,
    ) -> vis_store::Result<T> {
        store
            .try_write_maintenance(|db| {
                self.check(db)?;
                let layers = resource.resolve(db, &self.row)?;
                let (result, changes) =
                    operation(&layers).map_err(|_| Error::Invalid("private settings denied"))?;
                for (key, value) in changes {
                    let (scope, id) = resource
                        .scope()
                        .ok_or(Error::Invalid("not a SQLite scope"))?;
                    scope.write(db, id, &key, value.as_ref())?;
                }
                Ok(result)
            })?
            .ok_or(vis_store::Error::Invalid("session writer unavailable"))
    }
}
