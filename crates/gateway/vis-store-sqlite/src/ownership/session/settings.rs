//! Resolve private settings and their ancestry under one owner pin.
use super::{Binding, Connection, Error, SqliteStore, browse::VISIBLE, params};
use crate::settings;
use vis_store::Settings;

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Resource<'a> {
    Project(&'a str),
    Session(&'a str),
}

/// IDs come from the verified rows, not from caller-supplied parent IDs.
pub struct Layers {
    pub project: Option<String>,
    pub own: Settings,
}

impl std::fmt::Debug for Layers {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Layers(..)")
    }
}

impl Resource<'_> {
    fn resolve(self, db: &Connection, owner: &str) -> crate::Result<Layers> {
        let project: Option<String> = match self {
            Self::Project(id) => db.query_row(
                "SELECT id FROM project WHERE owner_id=?1 AND id=?2",
                params![owner, id],
                |r| r.get(0),
            )?,
            Self::Session(id) => db.query_row(
                &format!("{VISIBLE} SELECT project_id FROM visible"),
                params![owner, None::<&str>, None::<&str>, id],
                |r| r.get(0),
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
        let own = match self {
            Self::Project(_) => Settings::new(),
            Self::Session(id) => settings::read(db, id)?,
        };
        Ok(Layers { project, own })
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
                    let Resource::Session(id) = resource else {
                        return Err(Error::Invalid("not a SQLite scope"));
                    };
                    settings::write(db, id, &key, value.as_ref())?;
                }
                Ok(result)
            })?
            .ok_or(vis_store::Error::Invalid("session writer unavailable"))
    }
}
