//! Private sessions. Never resolve a legacy row by name.
pub mod browse;
pub mod settings;
use crate::{
    Error, SqliteStore, new_id, now_ms,
    sessions::get_session,
    sql::{CREATE_SOUL, CREATE_STATE},
};
use rusqlite::{Connection, params};
use vis_store::{NewSession, Session};

/// The host pins the returned random row ID to the verified subject outside
/// the session DB. Never discover a binding by scanning existing owner names.
pub fn provision(store: &SqliteStore, subject: &str) -> vis_store::Result<String> {
    store.write(|db| {
        let id = new_id(db)?;
        db.execute(
            "INSERT INTO owner(id,name,created_at) VALUES(?1,?2,?3)",
            params![id, subject, now_ms()],
        )?;
        Ok(id)
    })
}

/// Host-pinned row and independently derived gateway/human label.
pub struct Binding {
    pub row: String,
    pub subject: String,
}
impl std::fmt::Debug for Binding {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Binding(..)")
    }
}
impl Binding {
    pub fn verify(&self, store: &SqliteStore) -> vis_store::Result<()> {
        store.read(|db| self.check(db))
    }
    fn check(&self, db: &Connection) -> crate::Result<()> {
        if !vis_codec::id::is_uuid(&self.row)
            || !db.query_row(
                "SELECT EXISTS(SELECT 1 FROM owner WHERE id=?1 AND name=?2 AND created_at>0)",
                params![self.row, self.subject],
                |r| r.get::<_, bool>(0),
            )?
        {
            return Err(Error::Invalid("unbound session owner"));
        }
        Ok(())
    }

    pub fn create(&self, store: &SqliteStore, input: &NewSession) -> vis_store::Result<String> {
        if input.root.is_empty()
            || input.owner_id.is_some()
            || input.id.is_some()
            || input.parent_session_id.is_some()
            || input.parent_state_id.is_some()
            || input.external_id.is_some()
            || input.origin.is_some()
            || input.claimed == Some(false)
        {
            return Err(vis_store::Error::Invalid("invalid private session"));
        }
        store.write(|db| {
            self.check(db)?;
            let id = new_id(db)?;
            let now = now_ms();
            db.execute(
                CREATE_SOUL,
                params![
                    id,
                    input.channel,
                    input.runtime_id,
                    rusqlite::types::Null,
                    self.row,
                    rusqlite::types::Null,
                    now,
                    now,
                    rusqlite::types::Null
                ],
            )?;
            let root = crate::roots::insert_root(db, &input.root)?;
            db.execute(
                CREATE_STATE,
                params![
                    new_id(db)?,
                    id,
                    root,
                    input.title,
                    input.model,
                    input.provider,
                    now
                ],
            )?;
            Ok(id)
        })
    }

    /// Recheck ownership under the writer lock. No retry may repeat a provider call.
    pub fn with_active_session<T>(
        &self,
        store: &SqliteStore,
        id: &str,
        current: impl FnOnce() -> bool,
        operation: impl FnOnce() -> vis_store::Result<T>,
    ) -> vis_store::Result<T> {
        store
            .try_write_maintenance(|db| {
                self.require_active(db, id)?;
                if !current() {
                    return Err(Error::Invalid("expired session request"));
                }
                Ok(operation())
            })?
            .ok_or(Error::Invalid("session writer unavailable"))?
    }

    fn require_active(&self, db: &Connection, id: &str) -> crate::Result<()> {
        if self
            .resume_in(db, id)?
            .is_none_or(|s| s.archived_at.is_some())
        {
            return Err(Error::Invalid("inactive private session"));
        }
        Ok(())
    }

    /// The host has authorized this exact route. Account selection stays with the gateway.
    pub fn select_model(
        &self,
        store: &SqliteStore,
        id: &str,
        provider: &str,
        model: &str,
        current: impl Fn() -> bool,
    ) -> vis_store::Result<()> {
        store.write_session_metadata(id, |db| {
            self.require_active(db, id)?;
            if !current() {
                return Err(Error::Invalid("expired session request"));
            }
            db.execute(
                "UPDATE session_soul SET llm_pref_provider=?2,llm_pref_model=?3,llm_pref_at=?4,llm_pref_account=NULL WHERE id=?1",
                params![id, provider, model, now_ms()],
            )?;
            Ok(())
        })
    }

    /// Check the owner and load the session in the same read transaction.
    pub fn resume(&self, store: &SqliteStore, id: &str) -> vis_store::Result<Option<Session>> {
        store.read(|db| self.resume_in(db, id))
    }

    fn resume_in(&self, db: &Connection, id: &str) -> crate::Result<Option<Session>> {
        self.check(db)?;
        if !db.query_row(
            "SELECT EXISTS(SELECT 1 FROM session_soul WHERE id=?1 AND owner_id=?2
                AND parent_state_id IS NULL AND forked_from_session_id IS NULL
                AND project_id IS NULL AND group_id IS NULL AND imported_from IS NULL
                AND external_id IS NULL AND claimed_at IS NOT NULL)",
            params![id, self.row],
            |r| r.get::<_, bool>(0),
        )? {
            return Ok(None);
        }
        get_session(db, id)
    }
}

/// Hold the session writer through one synchronous operation on separate stores.
/// Never retry the callback: it may already have delivered content.
pub fn with_pinned<T>(
    store: &SqliteStore,
    pins: &[(Binding, &str)],
    operation: impl FnOnce() -> vis_store::Result<T>,
) -> vis_store::Result<T> {
    store
        .try_write_maintenance(|db| {
            for (binding, id) in pins {
                if binding.resume_in(db, id)?.is_none() {
                    return Err(Error::Invalid("unbound session owner"));
                }
            }
            Ok(operation())
        })?
        .ok_or(vis_store::Error::Invalid("session writer unavailable"))?
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn expired_model_request_cannot_write_or_start() {
        let store = SqliteStore::memory().unwrap();
        let binding = Binding {
            row: provision(&store, "owner").unwrap(),
            subject: "owner".into(),
        };
        let id = binding
            .create(
                &store,
                &NewSession {
                    root: "/private".into(),
                    ..Default::default()
                },
            )
            .unwrap();
        binding
            .select_model(&store, &id, "first", "same", || true)
            .unwrap();
        assert!(
            binding
                .select_model(&store, &id, "other", "same", || false)
                .is_err()
        );
        let pref = binding
            .resume(&store, &id)
            .unwrap()
            .unwrap()
            .model_pref
            .unwrap();
        assert_eq!(pref.provider.as_deref(), Some("first"));
        assert!(
            binding
                .with_active_session::<()>(&store, &id, || false, || panic!("expired call started"))
                .is_err()
        );
        binding
            .with_active_session(&store, &id, || true, || Ok(()))
            .unwrap();
    }

    #[test]
    fn pinned_session_cannot_be_deleted_by_another_connection() {
        let dir = crate::private::tests::Directory::new();
        let store = SqliteStore::open(&dir.0).unwrap();
        let binding = Binding {
            row: provision(&store, "owner").unwrap(),
            subject: "owner".into(),
        };
        let id = binding
            .create(
                &store,
                &NewSession {
                    root: "/private".into(),
                    ..Default::default()
                },
            )
            .unwrap();
        let other = Connection::open(store.path().unwrap()).unwrap();
        other.busy_timeout(std::time::Duration::ZERO).unwrap();
        let delete = || other.execute("DELETE FROM session_soul WHERE id=?1", [&id]);
        let pins = [(binding, id.as_str())];
        with_pinned(&store, &pins, || {
            assert_eq!(
                delete().unwrap_err().sqlite_error_code(),
                Some(rusqlite::ErrorCode::DatabaseBusy)
            );
            Ok(())
        })
        .unwrap();
        assert_eq!(delete().unwrap(), 1);
        assert!(
            with_pinned(&store, &pins, || -> vis_store::Result<()> {
                panic!("deleted session")
            })
            .is_err()
        );
    }
}
