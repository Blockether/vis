//! Private host inventory. Only explicit owner provisioning grants initial membership.
//! Do not expose this inventory to sessions or derive it from their groups.
pub mod chat;
#[cfg(feature = "authority")]
pub mod council;
pub mod direct;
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
        db.execute_batch(direct::SCHEMA)?;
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
    fn direct_rooms_are_durable_ordered_and_gateway_local() {
        let dir = Directory::new();
        let open = |gateway| Spaces::open(&dir.0, gateway).unwrap();
        let mut home = open("home");
        let mut other = open("other");
        let owner = [1; 32];
        let next_owner = [2; 32];
        let bob = [3; 32];
        let carol = [4; 32];
        let admission = [5; 32];

        home.direct_grant("z", &owner, &bob, &admission).unwrap();
        home.direct_grant("a", &next_owner, &bob, &admission)
            .unwrap();
        home.direct_grant("a", &owner, &carol, &admission).unwrap();
        home.direct_grant("a", &owner, &bob, &admission).unwrap();
        let rooms = home.direct_rooms().unwrap();
        assert_eq!(rooms.len(), 3);
        assert_eq!(
            rooms
                .iter()
                .map(|r| (r.local.as_str(), r.owner))
                .collect::<Vec<_>>(),
            [("a", owner), ("a", next_owner), ("z", owner)]
        );
        assert_eq!(
            rooms[0].grants.iter().map(|g| g.person).collect::<Vec<_>>(),
            [bob, carol]
        );
        assert_eq!(home.ids().unwrap().len(), 3);
        assert!(other.direct_rooms().unwrap().is_empty());
        other.direct_grant("a", &owner, &bob, &admission).unwrap();
        assert_ne!(other.direct_rooms().unwrap()[0].space, rooms[0].space);
        other.direct_revoke("a", &owner, &bob, &admission).unwrap();
        assert!(other.direct_rooms().unwrap().is_empty());
        drop(home);
        assert_eq!(open("home").direct_rooms().unwrap(), rooms);
    }

    #[test]
    fn direct_grant_retry_keeps_nonce_but_regrant_and_readmission_rotate_it() {
        let dir = Directory::new();
        let open = || Spaces::open(&dir.0, "home").unwrap();
        let mut home = open();
        let owner = [1; 32];
        let bob = [2; 32];
        let admission = [3; 32];
        let next = [4; 32];

        home.direct_grant("local", &owner, &bob, &admission)
            .unwrap();
        let original = home.direct_rooms().unwrap();
        let first = &original[0];
        home = open();
        home.direct_grant("local", &owner, &bob, &admission)
            .unwrap();
        assert_eq!(home.direct_rooms().unwrap(), original);

        home.direct_revoke("local", &owner, &bob, &admission)
            .unwrap();
        home.direct_revoke("local", &owner, &bob, &admission)
            .unwrap();
        assert!(home.direct_rooms().unwrap().is_empty());
        assert_eq!(home.ids().unwrap(), std::slice::from_ref(&first.space));
        home = open();
        home.direct_grant("local", &owner, &bob, &admission)
            .unwrap();
        let rejoined = &home.direct_rooms().unwrap()[0];
        assert_eq!(rejoined.space, first.space);
        assert_ne!(rejoined.grants[0].nonce, first.grants[0].nonce);

        home.direct_grant("local", &owner, &bob, &next).unwrap();
        home.direct_revoke("local", &owner, &bob, &admission)
            .unwrap();
        let current = &home.direct_rooms().unwrap()[0];
        assert_eq!(current.space, first.space);
        assert_eq!(current.grants.len(), 1);
        assert_eq!(current.grants[0].admission, next);
        assert_ne!(current.grants[0].nonce, rejoined.grants[0].nonce);
    }

    #[test]
    fn direct_grant_failure_does_not_leave_an_orphan_space() {
        let dir = Directory::new();
        let mut home = Spaces::open(&dir.0, "home").unwrap();
        home.db
            .execute_batch(
                "CREATE TEMP TRIGGER fail_direct_grant BEFORE INSERT ON space_direct_grant
             BEGIN SELECT RAISE(ABORT, 'fail grant'); END;",
            )
            .unwrap();
        assert!(
            home.direct_grant("local", &[1; 32], &[2; 32], &[3; 32])
                .is_err()
        );
        assert!(home.ids().unwrap().is_empty());
        assert!(home.direct_rooms().unwrap().is_empty());
    }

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
