//! Explicit spaces only. Never copy a local Council log or expand a quote,
//! attachment or link on the reader's behalf. The host authenticates the reader
//! and serializes identity revocation with each synchronous handoff.
use super::*;
use ring::rand::{SecureRandom, SystemRandom};

// The entry sequence and membership changes share one SQLite writer. A role
// change keeps the join boundary. Rejoining always replaces it. Members from
// before history existed start at the current end, never an implicit backlog.
pub(in crate::spaces) const SCHEMA: &str = "BEGIN IMMEDIATE;
CREATE TABLE IF NOT EXISTS space_entry (
    seq INTEGER PRIMARY KEY AUTOINCREMENT,
    space BLOB NOT NULL REFERENCES space(id),
    id BLOB NOT NULL UNIQUE CHECK(length(id)=16),
    root BLOB NOT NULL, author BLOB NOT NULL, body TEXT NOT NULL,
    UNIQUE(space,id), FOREIGN KEY(space,root) REFERENCES space_entry(space,id)
) STRICT;
CREATE INDEX IF NOT EXISTS space_order ON space_entry(space,seq);
CREATE TABLE IF NOT EXISTS space_window (
    space BLOB NOT NULL, participant BLOB NOT NULL, after_seq INTEGER NOT NULL CHECK(after_seq>=0),
    PRIMARY KEY(space,participant),
    FOREIGN KEY(space,participant) REFERENCES space_member(space,participant)
) STRICT;
CREATE TABLE IF NOT EXISTS invite_backlog (
    invite BLOB PRIMARY KEY REFERENCES space_invite(id),
    after_seq INTEGER NOT NULL CHECK(after_seq>=0)
) STRICT;
CREATE TRIGGER IF NOT EXISTS space_initial_window AFTER INSERT ON space_member BEGIN
    INSERT INTO space_window VALUES (NEW.space,NEW.participant,
        (SELECT coalesce(max(seq),0) FROM space_entry WHERE space=NEW.space));
END;
CREATE TRIGGER IF NOT EXISTS space_rejoin_window AFTER UPDATE ON space_member
WHEN OLD.role IS NULL AND NEW.role IS NOT NULL BEGIN
    UPDATE space_window SET after_seq=(SELECT coalesce(max(seq),0) FROM space_entry WHERE space=NEW.space)
    WHERE space=NEW.space AND participant=NEW.participant;
END;
INSERT OR IGNORE INTO space_window
    SELECT m.space,m.participant,(SELECT coalesce(max(seq),0) FROM space_entry WHERE space=m.space)
    FROM space_member m;
COMMIT;";

/// Random, not a sequence number or a grant.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct EntryId([u8; 16]);

#[derive(Clone, Copy, Debug, Default)]
pub enum Backlog {
    #[default]
    FromJoin,
    /// Inclusive, and only for an existing entry in this space.
    From(EntryId),
    All,
}

impl Backlog {
    pub(super) fn bind(self, tx: &Connection, actor: &Membership, invite: &[u8; 32]) -> Result<()> {
        let after = match self {
            Self::FromJoin => return Ok(()),
            _ if actor.role != Role::Owner => return Err(denied()),
            Self::All => 0,
            Self::From(id) => tx
                .query_row(
                    "SELECT seq-1 FROM space_entry WHERE space=?1 AND id=?2",
                    params![actor.space.to_bytes(), id.0],
                    |r| r.get::<_, i64>(0),
                )
                .optional()?
                .ok_or_else(denied)?,
        };
        tx.execute(
            "INSERT INTO invite_backlog(invite,after_seq) VALUES(?1,?2)",
            params![invite, after],
        )?;
        Ok(())
    }
}

pub(super) fn disclose(
    tx: &Connection,
    issuer: &Membership,
    recipient: &Address,
    invite: &[u8; 32],
) -> Result<()> {
    let after = tx
        .query_row(
            "SELECT after_seq FROM invite_backlog WHERE invite=?1",
            [invite],
            |r| r.get::<_, i64>(0),
        )
        .optional()?;
    let Some(after) = after else { return Ok(()) };
    if issuer.role != Role::Owner
        || tx.execute(
            "UPDATE space_window SET after_seq=?1 WHERE space=?2 AND participant=?3",
            params![after, issuer.space.to_bytes(), recipient.0],
        )? != 1
    {
        return Err(denied());
    }
    Ok(())
}

#[derive(Clone, Eq, PartialEq)]
pub struct Cursor {
    space: SharedSpaceId,
    generation: i64,
    participant: Address,
    after: i64,
}

impl std::fmt::Debug for Cursor {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Cursor").finish_non_exhaustive()
    }
}

pub struct Entry {
    pub id: EntryId,
    pub author: Address,
    pub body: String,
    /// Missing for a root or a reply whose root is not visible.
    pub root: Option<EntryId>,
}

impl std::fmt::Debug for Entry {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Entry").finish_non_exhaustive()
    }
}

#[derive(Clone, Copy, Debug)]
pub enum View<'a> {
    Timeline,
    Entry(EntryId),
    /// Any visible entry can anchor the thread. Grouping visible replies can
    /// imply a shared hidden root, but never returns that root's ID or text.
    Thread(EntryId),
    Search(&'a str),
    /// One event per handoff. Reconnect uses the last delivered cursor.
    Events,
}

fn boundary(db: &Connection, gateway: &str, reader: &Membership) -> Result<i64> {
    db.query_row("SELECT w.after_seq FROM space_window w JOIN space s ON s.id=w.space
        JOIN space_member m ON m.space=w.space AND m.participant=w.participant
        WHERE s.gateway=?1 AND w.space=?2 AND w.participant=?3 AND m.generation=?4 AND m.role IS NOT NULL",
        params![gateway, reader.space.to_bytes(), reader.actor.0, reader.generation], |row| row.get(0))
        .optional()?.ok_or_else(denied)
}

fn thread(db: &Connection, space: &[u8; 16], floor: i64, id: EntryId) -> Result<Option<[u8; 16]>> {
    Ok(db
        .query_row(
            "SELECT root FROM space_entry WHERE space=?1 AND seq>?2 AND id=?3",
            params![space, floor, id.0],
            |row| row.get(0),
        )
        .optional()?)
}

impl Spaces {
    /// Host-only append of already reviewed text. A reply must address a visible entry.
    pub fn append_entry(
        &mut self,
        author: &Membership,
        reply: Option<EntryId>,
        body: &str,
    ) -> Result<EntryId> {
        if body.is_empty() || body.len() > 65536 || author.role == Role::Guest {
            return Err(denied());
        }
        let tx = self
            .db
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let floor = boundary(&tx, &self.gateway, author)?;
        let space = author.space.to_bytes();
        let mut id = [0; 16];
        SystemRandom::new().fill(&mut id).map_err(|_| denied())?;
        let root = match reply {
            Some(anchor) => thread(&tx, &space, floor, anchor)?.ok_or_else(denied)?,
            None => id,
        };
        tx.execute(
            "INSERT INTO space_entry(space,id,root,author,body) VALUES(?1,?2,?3,?4,?5)",
            params![space, id, root, author.actor.0, body],
        )?;
        tx.commit()?;
        Ok(EntryId(id))
    }

    /// Deliver one bounded page under the writer lock. The callback must not
    /// block, reenter the store or enqueue unchecked payloads for later delivery.
    pub fn history(
        &mut self,
        reader: &Membership,
        view: View<'_>,
        cursor: Option<&Cursor>,
        deliver: impl FnOnce(Vec<Entry>, Option<Cursor>),
    ) -> Result<()> {
        let tx = self
            .db
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let floor = boundary(&tx, &self.gateway, reader)?;
        let space = reader.space.to_bytes();
        let after = match cursor {
            None => floor,
            Some(c)
                if c.space == reader.space
                    && c.participant == reader.actor
                    && c.generation == reader.generation =>
            {
                floor.max(c.after)
            }
            Some(_) => return Err(denied()),
        };
        let mut root = None;
        let mut id = None;
        let mut text = None;
        let mut limit = 32;
        match view {
            View::Thread(anchor) => {
                root = thread(&tx, &space, floor, anchor)?;
                if root.is_none() {
                    deliver(vec![], None);
                    return Ok(());
                }
            }
            View::Entry(entry) => id = Some(entry.0),
            View::Search(query) if query.is_empty() || query.len() > 1024 => return Err(denied()),
            View::Search(query) => text = Some(query),
            View::Events => limit = 1,
            View::Timeline => (),
        }
        let mut stmt = tx.prepare(
            "SELECT e.seq,e.id,e.author,e.body,r.id FROM space_entry e
            LEFT JOIN space_entry r ON r.space=e.space AND r.id=e.root AND r.seq>?1 AND e.id!=e.root
            WHERE e.space=?2 AND e.seq>?3 AND (?4 IS NULL OR e.root=?4)
              AND (?5 IS NULL OR e.id=?5) AND (?6 IS NULL OR instr(e.body,?6)>0)
            ORDER BY e.seq LIMIT ?7",
        )?;
        let mut rows = stmt.query(params![floor, space, after, root, id, text, limit])?;
        let mut entries = Vec::new();
        let mut next = None;
        while let Some(row) = rows.next()? {
            entries.push(Entry {
                id: EntryId(row.get(1)?),
                author: Address(row.get(2)?),
                body: row.get(3)?,
                root: row.get::<_, Option<_>>(4)?.map(EntryId),
            });
            next = Some(Cursor {
                space: reader.space.clone(),
                participant: reader.actor.clone(),
                generation: reader.generation,
                after: row.get(0)?,
            });
        }
        deliver(entries, next);
        Ok(())
    }
}
