//! Private host inventory. Only explicit owner provisioning grants initial membership.
//! Do not expose this inventory to sessions or derive it from their groups.
pub mod chat;
#[cfg(feature = "authority")]
pub mod council;
#[cfg(feature = "authority")]
pub mod membership;

use crate::{Error, Result};
use ring::rand::{SecureRandom, SystemRandom};
use rusqlite::Connection;
use std::path::Path;
use vis_codec::id::SharedSpaceId;

#[derive(Debug)]
pub struct Spaces {
    db: Connection,
    gateway: String,
}

#[cfg(feature = "test-space-opens")]
static OPENS: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);

impl Spaces {
    /// Process-wide attempts, including calls rejected before SQLite opens.
    #[cfg(feature = "test-space-opens")]
    pub fn open_attempts() -> usize {
        OPENS.load(std::sync::atomic::Ordering::Relaxed)
    }

    /// Both arguments come from the host, never from a Council request.
    pub fn open(directory: &Path, gateway: &str) -> Result<Self> {
        #[cfg(feature = "test-space-opens")]
        OPENS.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        if gateway.is_empty() || gateway.trim() != gateway || gateway.chars().any(char::is_control)
        {
            return Err(Error::Invalid("Invalid Council gateway"));
        }
        let db = crate::private::open(directory, "council-spaces.sqlite")?;
        db.execute_batch(
            "CREATE TABLE IF NOT EXISTS space (
            id BLOB PRIMARY KEY CHECK(length(id)=16), gateway TEXT NOT NULL
        ) STRICT;
         PRAGMA secure_delete=ON;",
        )?;
        db.execute_batch(chat::SCHEMA)?;
        #[cfg(feature = "authority")]
        {
            db.execute_batch(membership::SCHEMA)?;
            db.execute_batch(membership::history::SCHEMA)?;
            db.execute_batch(council::SCHEMA)?;
        }
        Ok(Self {
            db,
            gateway: gateway.into(),
        })
    }

    /// Only return the address after the insert commits. Never adopt an existing ID.
    pub fn create(&self) -> Result<SharedSpaceId> {
        Self::insert(&self.db, &self.gateway)
    }

    fn insert(db: &Connection, gateway: &str) -> Result<SharedSpaceId> {
        let mut bytes = [0; 16];
        SystemRandom::new()
            .fill(&mut bytes)
            .map_err(|_| Error::Invalid("Council randomness unavailable"))?;
        db.execute(
            "INSERT INTO space(id,gateway) VALUES (?1,?2)",
            rusqlite::params![bytes, gateway],
        )?;
        Ok(SharedSpaceId::from_bytes(bytes))
    }

    pub fn ids(&self) -> Result<Vec<SharedSpaceId>> {
        let mut query = self
            .db
            .prepare("SELECT id FROM space WHERE gateway=?1 ORDER BY id")?;
        let rows = query.query_map([&self.gateway], |row| {
            Ok(SharedSpaceId::from_bytes(row.get(0)?))
        })?;
        Ok(rows.collect::<rusqlite::Result<_>>()?)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::private::tests::Directory;

    #[test]
    fn spaces_survive_restart_and_stay_with_their_gateway() {
        let dir = Directory::new();
        let open = |gateway| Spaces::open(&dir.0, gateway).unwrap();
        let mut expected = {
            let home = open("home");
            [home.create().unwrap(), home.create().unwrap()]
        };
        assert_ne!(expected[0], expected[1]);
        expected.sort();
        for id in &expected {
            assert_eq!(SharedSpaceId::parse(id.as_str()).as_ref(), Some(id));
        }
        let other = open("other");
        assert!(other.ids().unwrap().is_empty());
        let separate = other.create().unwrap();
        drop(other);
        assert_eq!(open("home").ids().unwrap(), expected);
        assert_eq!(open("other").ids().unwrap(), [separate]);
        assert!(Spaces::open(&dir.0, " home").is_err());
    }
}
