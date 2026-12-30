//! Direct share rooms are separate from Council links. The caller authenticates
//! the owner and the recipient's current admission before writing.

use super::Spaces;
use crate::{Error, Result};
use ring::rand::{SecureRandom, SystemRandom};
use rusqlite::{OptionalExtension, TransactionBehavior, params};
use vis_codec::id::SharedSpaceId;

pub(super) const SCHEMA: &str = "CREATE TABLE IF NOT EXISTS space_direct_room (
    gateway TEXT NOT NULL,
    local TEXT NOT NULL,
    owner BLOB NOT NULL CHECK(length(owner)=32),
    space BLOB NOT NULL UNIQUE REFERENCES space(id),
    PRIMARY KEY(gateway,local,owner)
) STRICT, WITHOUT ROWID;
CREATE TABLE IF NOT EXISTS space_direct_epoch (
    space BLOB PRIMARY KEY REFERENCES space_direct_room(space),
    epoch INTEGER NOT NULL CHECK(epoch>0)
) STRICT, WITHOUT ROWID;
CREATE TABLE IF NOT EXISTS space_direct_grant (
    space BLOB NOT NULL REFERENCES space_direct_room(space),
    person BLOB NOT NULL CHECK(length(person)=32),
    admission BLOB NOT NULL CHECK(length(admission)=32),
    nonce BLOB NOT NULL CHECK(length(nonce)=32),
    PRIMARY KEY(space,person)
) STRICT, WITHOUT ROWID;";

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct DirectRoom {
    pub local: String,
    pub space: SharedSpaceId,
    /// The owner's admission, not their stable person identifier.
    pub owner: [u8; 32],
    pub grants: Vec<DirectGrant>,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct DirectGrant {
    pub person: [u8; 32],
    pub admission: [u8; 32],
    pub nonce: [u8; 32],
}

struct ExistingRoom {
    space: [u8; 16],
    admission: Option<[u8; 32]>,
}

fn advance_epoch(tx: &rusqlite::Transaction<'_>, space: [u8; 16]) -> Result<()> {
    tx.execute(
        "INSERT INTO space_direct_epoch(space,epoch) VALUES (?1,1)
         ON CONFLICT(space) DO UPDATE SET epoch=space_direct_epoch.epoch+1",
        [space],
    )?;
    Ok(())
}

impl Spaces {
    // A room with no recorded epoch starts at zero.
    pub(super) fn direct_membership_epoch(&self, space: &SharedSpaceId) -> Result<Option<u64>> {
        Ok(self
            .db
            .query_row(
                "SELECT coalesce(e.epoch,0) FROM space_direct_room r
                 LEFT JOIN space_direct_epoch e ON e.space=r.space
                 WHERE r.space=?1 AND r.gateway=?2",
                params![space.to_bytes(), self.gateway],
                |row| row.get(0),
            )
            .optional()?)
    }

    /// Return rooms with grants, ordered by local ID and owner admission.
    pub fn direct_rooms(&self) -> Result<Vec<DirectRoom>> {
        let mut query = self.db.prepare(
            "SELECT r.local,r.space,r.owner,g.person,g.admission,g.nonce
             FROM space_direct_room r JOIN space_direct_grant g ON g.space=r.space
             WHERE r.gateway=?1 ORDER BY r.local,r.owner,g.person",
        )?;
        let mut rows = query.query([&self.gateway])?;
        let mut rooms: Vec<DirectRoom> = Vec::new();
        while let Some(row) = rows.next()? {
            let local: String = row.get(0)?;
            let owner: [u8; 32] = row.get(2)?;
            let grant = DirectGrant {
                person: row.get(3)?,
                admission: row.get(4)?,
                nonce: row.get(5)?,
            };
            if let Some(room) = rooms
                .last_mut()
                .filter(|r| r.local == local && r.owner == owner)
            {
                room.grants.push(grant);
            } else {
                rooms.push(DirectRoom {
                    local,
                    space: SharedSpaceId::from_bytes(row.get(1)?),
                    owner,
                    grants: vec![grant],
                });
            }
        }
        Ok(rooms)
    }

    /// Create the room and first grant together. An unchanged admission keeps its nonce.
    pub fn direct_grant(
        &mut self,
        local: &str,
        owner: &[u8; 32],
        person: &[u8; 32],
        admission: &[u8; 32],
    ) -> Result<()> {
        let tx = self
            .db
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let room = tx
            .query_row(
                "SELECT r.space,g.admission FROM space_direct_room r
             LEFT JOIN space_direct_grant g ON g.space=r.space AND g.person=?4
             WHERE r.gateway=?1 AND r.local=?2 AND r.owner=?3",
                params![self.gateway, local, owner, person],
                |row| {
                    Ok(ExistingRoom {
                        space: row.get(0)?,
                        admission: row.get(1)?,
                    })
                },
            )
            .optional()?;
        let space = match room {
            Some(room) if room.admission.as_ref() == Some(admission) => {
                tx.commit()?;
                return Ok(());
            }
            Some(room) => room.space,
            None => {
                let space = Self::insert(&tx, &self.gateway)?.to_bytes();
                tx.execute(
                    "INSERT INTO space_direct_room(gateway,local,owner,space) VALUES (?1,?2,?3,?4)",
                    params![self.gateway, local, owner, space],
                )?;
                space
            }
        };
        let mut nonce = [0; 32];
        SystemRandom::new()
            .fill(&mut nonce)
            .map_err(|_| Error::Invalid("Space grant randomness unavailable"))?;
        tx.execute(
            "INSERT INTO space_direct_grant(space,person,admission,nonce) VALUES (?1,?2,?3,?4)
             ON CONFLICT(space,person) DO UPDATE SET admission=excluded.admission,nonce=excluded.nonce",
            params![space, person, admission, nonce],
        )?;
        advance_epoch(&tx, space)?;
        tx.commit()?;
        Ok(())
    }

    /// Revoke exactly this admission, retaining the room even if it is now empty.
    pub fn direct_revoke(
        &mut self,
        local: &str,
        owner: &[u8; 32],
        person: &[u8; 32],
        admission: &[u8; 32],
    ) -> Result<()> {
        let tx = self
            .db
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let deleted = tx
            .query_row(
                "DELETE FROM space_direct_grant WHERE person=?4 AND admission=?5 AND space=(
                    SELECT space FROM space_direct_room WHERE gateway=?1 AND local=?2 AND owner=?3
                 ) RETURNING space",
                params![self.gateway, local, owner, person, admission],
                |row| row.get(0),
            )
            .optional()?;
        if let Some(space) = deleted {
            advance_epoch(&tx, space)?;
        }
        tx.commit()?;
        Ok(())
    }
}
