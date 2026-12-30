//! Private host inventory. Only explicit owner provisioning grants initial membership.
//! Do not expose this inventory to sessions or derive it from their groups.
pub mod chat;
#[cfg(feature = "authority")]
pub mod council;
pub mod direct;
#[cfg(feature = "authority")]
pub mod membership;
#[cfg(feature = "authority")]
pub mod sharing;

use crate::{Error, Result, SchemaError, private, sql::EMPTY};
use ring::rand::{SecureRandom, SystemRandom};
use rusqlite::{Connection, OpenFlags, TransactionBehavior};
use std::path::Path;
use vis_codec::id::SharedSpaceId;

const FILE: &str = "council-spaces.sqlite";
/// Raise for any change of the stored Council Spaces shape.
const GENERATION: i64 = 1;
const USER_VERSION: &str = "user_version";

fn needs_install(db: &Connection) -> Result<bool> {
    let stored = db.pragma_query_value(None, USER_VERSION, |row| row.get::<_, i64>(0))?;
    if stored == GENERATION {
        return Ok(false);
    }
    if stored == 0 && db.query_row(EMPTY, [], |row| row.get(0))? {
        return Ok(true);
    }
    Err(SchemaError::mismatch(Some(stored), GENERATION))
}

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
        let path = private::path(directory, FILE)?;
        // An existing store is checked before a writable connection or journal pragma.
        match path.symlink_metadata() {
            Ok(_) => {
                let probe = private::open_path(&path, OpenFlags::SQLITE_OPEN_READ_ONLY)?;
                needs_install(&probe)?;
            }
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => {}
            Err(error) => return Err(error.into()),
        }
        let mut db = private::open_path(
            &path,
            OpenFlags::SQLITE_OPEN_READ_WRITE | OpenFlags::SQLITE_OPEN_CREATE,
        )?;
        private::configure(&db)?;
        db.pragma_update(None, "secure_delete", true)?;
        let tx = db.transaction_with_behavior(TransactionBehavior::Immediate)?;
        // Recheck under the write lock in case another opener initialized the file.
        let install = needs_install(&tx)?;
        tx.execute_batch(
            "CREATE TABLE IF NOT EXISTS space (
                id BLOB PRIMARY KEY CHECK(length(id)=16), gateway TEXT NOT NULL
            ) STRICT;",
        )?;
        tx.execute_batch(chat::SCHEMA)?;
        tx.execute_batch(direct::SCHEMA)?;
        #[cfg(feature = "authority")]
        {
            tx.execute_batch(membership::SCHEMA)?;
            tx.execute_batch(membership::history::SCHEMA)?;
            tx.execute_batch(council::SCHEMA)?;
        }
        if install {
            tx.pragma_update(None, USER_VERSION, GENERATION)?;
        }
        tx.commit()?;
        db.pragma_update(None, "journal_mode", "DELETE")?;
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

    /// The current local membership epoch, including departures. An epoch is not a grant.
    pub fn chat_membership_epoch(&self, space: &SharedSpaceId) -> Result<u64> {
        if let Some(epoch) = self.direct_membership_epoch(space)? {
            return Ok(epoch);
        }
        #[cfg(feature = "authority")]
        if let Some(epoch) = self.project_membership_epoch(space)? {
            return Ok(epoch);
        }
        Err(Error::Invalid("Unknown chat space"))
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
    fn fresh_database_records_its_generation_and_reopens() {
        let dir = Directory::new();
        let spaces = Spaces::open(&dir.0, "home").unwrap();
        let space = spaces.create().unwrap();
        assert_eq!(
            spaces
                .db
                .pragma_query_value(None, USER_VERSION, |row| row.get::<_, i64>(0))
                .unwrap(),
            GENERATION
        );
        drop(spaces);
        assert_eq!(
            Spaces::open(&dir.0, "home").unwrap().ids().unwrap(),
            [space]
        );
    }

    #[test]
    fn newer_database_is_not_initialized() {
        let dir = Directory::new();
        let path = dir.0.join(FILE);
        let db = Connection::open(&path).unwrap();
        db.pragma_update(None, USER_VERSION, GENERATION + 1)
            .unwrap();
        drop(db);
        let original = std::fs::read(&path).unwrap();
        assert!(matches!(
            Spaces::open(&dir.0, "home"),
            Err(Error::Schema(error)) if error.stored_generation == Some(GENERATION + 1)
                && error.generation == Some(GENERATION)
                && error.kind == "persistance/newer-schema"
        ));
        assert_eq!(std::fs::read(&path).unwrap(), original);
    }

    #[test]
    fn invalid_sqlite_is_not_a_generation_error() {
        let dir = Directory::new();
        let path = dir.0.join(FILE);
        let original = b"not a SQLite database";
        std::fs::write(&path, original).unwrap();
        assert!(matches!(
            Spaces::open(&dir.0, "home"),
            Err(Error::Sqlite(error)) if error.sqlite_error_code()
                == Some(rusqlite::ErrorCode::NotADatabase)
        ));
        assert_eq!(std::fs::read(&path).unwrap(), original);
    }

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
    fn direct_membership_epoch_tracks_changes_even_when_grants_return_to_the_same() {
        let dir = Directory::new();
        let open = || Spaces::open(&dir.0, "home").unwrap();
        let mut home = open();
        let (owner, bob, carol, admission, next) = ([1; 32], [2; 32], [3; 32], [4; 32], [5; 32]);
        home.direct_grant("local", &owner, &bob, &admission)
            .unwrap();
        let original = home.direct_rooms().unwrap();
        let space = &original.first().unwrap().space;
        let epoch = home.chat_membership_epoch(space).unwrap();
        assert_eq!(epoch, 1);

        home.direct_grant("local", &owner, &carol, &admission)
            .unwrap();
        home.direct_revoke("local", &owner, &carol, &admission)
            .unwrap();
        home = open();
        assert_eq!(home.direct_rooms().unwrap(), original);
        assert_eq!(home.chat_membership_epoch(space).unwrap(), epoch + 2);

        home.direct_grant("local", &owner, &bob, &admission)
            .unwrap();
        home.direct_revoke("local", &owner, &carol, &admission)
            .unwrap();
        assert_eq!(home.chat_membership_epoch(space).unwrap(), epoch + 2);

        home.direct_grant("local", &owner, &bob, &next).unwrap();
        home.direct_revoke("local", &owner, &bob, &admission)
            .unwrap();
        assert_eq!(home.chat_membership_epoch(space).unwrap(), epoch + 3);
        home.direct_revoke("local", &owner, &bob, &next).unwrap();
        assert!(home.direct_rooms().unwrap().is_empty());
        assert_eq!(home.chat_membership_epoch(space).unwrap(), epoch + 4);
        assert!(
            Spaces::open(&dir.0, "other")
                .unwrap()
                .chat_membership_epoch(space)
                .is_err()
        );
    }

    #[test]
    fn direct_membership_rolls_back_if_the_epoch_cannot_advance() {
        let dir = Directory::new();
        let mut home = Spaces::open(&dir.0, "home").unwrap();
        let (owner, bob, carol, admission) = ([1; 32], [2; 32], [3; 32], [4; 32]);
        home.direct_grant("local", &owner, &bob, &admission)
            .unwrap();
        let original = home.direct_rooms().unwrap();
        let space = &original.first().unwrap().space;
        let epoch = home.chat_membership_epoch(space).unwrap();
        home.db
            .execute_batch(
                "CREATE TEMP TRIGGER fail_epoch BEFORE INSERT ON space_direct_epoch
                 BEGIN SELECT RAISE(ABORT, 'fail epoch'); END;",
            )
            .unwrap();
        assert!(
            home.direct_grant("local", &owner, &carol, &admission)
                .is_err()
        );
        assert!(
            home.direct_revoke("local", &owner, &bob, &admission)
                .is_err()
        );
        assert_eq!(home.direct_rooms().unwrap(), original);
        assert_eq!(home.chat_membership_epoch(space).unwrap(), epoch);
    }

    #[test]
    fn direct_room_without_epoch_starts_at_zero() {
        let dir = Directory::new();
        let open = || Spaces::open(&dir.0, "home").unwrap();
        let mut home = open();
        let (owner, bob, admission) = ([1; 32], [2; 32], [3; 32]);
        home.direct_grant("local", &owner, &bob, &admission)
            .unwrap();
        let original = home.direct_rooms().unwrap();
        let space = &original.first().unwrap().space;
        home.db
            .execute_batch("DROP TABLE space_direct_epoch")
            .unwrap();
        home = open();
        assert_eq!(home.direct_rooms().unwrap(), original);
        assert_eq!(home.chat_membership_epoch(space).unwrap(), 0);
        home.direct_grant("local", &owner, &bob, &admission)
            .unwrap();
        assert_eq!(home.chat_membership_epoch(space).unwrap(), 0);
        home.direct_revoke("local", &owner, &bob, &admission)
            .unwrap();
        assert_eq!(home.chat_membership_epoch(space).unwrap(), 1);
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
