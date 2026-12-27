//! Host-private federation spool. No transport, policy decisions or execution.
//! Use trusted, persistent storage. Rollback and replacement are out of scope.
//! The host authenticates the hop, checks attribution and grants before admission,
//! and must check current authority again before dispatch. Never replay a signature
//! as authorization. Serialize consumers per queue; reads do not lease work.
use crate::{Error, Result};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};
use serde::{Deserialize, Serialize};
use std::path::Path;
use vis_codec::etag::Sha256;

#[cfg(test)]
mod tests;

const SCHEMA: &str = "
CREATE TABLE IF NOT EXISTS delivery (
    seq INTEGER PRIMARY KEY,
    local BLOB NOT NULL CHECK(length(local)=32),
    peer BLOB NOT NULL CHECK(length(peer)=32 AND peer<>local),
    incoming INTEGER NOT NULL CHECK(incoming IN (0,1)),
    operation BLOB NOT NULL CHECK(length(operation)=16),
    space BLOB NOT NULL CHECK(length(space)=16),
    digest BLOB NOT NULL CHECK(length(digest)=32),
    intent BLOB CHECK(length(intent) BETWEEN 1 AND 65536),
    evidence BLOB CHECK(length(evidence) BETWEEN 1 AND 196608),
    CHECK(intent IS NOT NULL OR evidence IS NULL),
    CHECK(incoming=0 OR intent IS NULL OR evidence IS NOT NULL),
    UNIQUE(local, peer, incoming, operation)
) STRICT;
CREATE INDEX IF NOT EXISTS pending_delivery ON delivery(local, peer, incoming, seq)
    WHERE intent IS NOT NULL;";

/// Per local gateway, peer and direction. Each pending row holds at most 256 KiB.
const WINDOW: usize = 64;

#[must_use]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Admission<T> {
    Stored(T),
    Backpressure,
}

/// The fields to bind in a signed receipt. Not proof of authentication or execution.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Receipt {
    pub sender: [u8; 32],
    pub audience: [u8; 32],
    pub space: [u8; 16],
    pub received: [u8; 16],
}

/// Stable gateway identities, never transport addresses. A queue is host-selected.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Queue {
    Inbox([u8; 32]),
    Outbox([u8; 32]),
}
impl Queue {
    fn peer(self) -> [u8; 32] {
        match self {
            Self::Inbox(peer) | Self::Outbox(peer) => peer,
        }
    }
    fn incoming(self) -> bool {
        matches!(self, Self::Inbox(_))
    }
}

/// Storage intent, not a wire envelope. No live request, status, withdrawal or ACK.
#[derive(Serialize, Deserialize, PartialEq, Eq)]
#[serde(deny_unknown_fields)]
#[derive(Debug)]
pub enum Content {
    Chat,
    Result { task: [u8; 16] },
}

#[derive(Serialize, Deserialize, PartialEq, Eq)]
#[serde(deny_unknown_fields)]
pub struct Intent {
    pub host: [u8; 32],
    pub actor: [u8; 32],
    pub message: [u8; 16],
    pub conversation: [u8; 16],
    pub content: Content,
    pub parts: Vec<String>,
}

/// Only an authenticated host adapter may supply evidence. For an inbox this
/// contains the verified signed hop and any required origin proof. For an outbox
/// retain original evidence for relays, not a stale outbound signature.
pub struct Record {
    pub operation: [u8; 16],
    pub space: [u8; 16],
    pub intent: Intent,
    pub evidence: Option<Vec<u8>>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Committed {
    Pending,
    Finished,
}

#[derive(Debug)]
pub struct Spool {
    db: Connection,
    local: [u8; 32],
}

impl std::fmt::Debug for Record {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Record").finish_non_exhaustive()
    }
}
impl std::fmt::Debug for Intent {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Intent")
            .field("parts", &self.parts.len())
            .finish_non_exhaustive()
    }
}

fn invalid() -> Error {
    Error::Invalid("Invalid federation delivery")
}

impl Record {
    fn encode(&self, local: [u8; 32], queue: Queue) -> Result<Vec<u8>> {
        let peer = queue.peer();
        let host = self.intent.host;
        let destination = if queue.incoming() { local } else { peer };
        let parts = &self.intent.parts;
        if peer == local
            || (host != local && host != peer)
            || (matches!(self.intent.content, Content::Result { .. }) && host != destination)
            || !(1..=16).contains(&parts.len())
            || parts.iter().any(String::is_empty)
            || parts.iter().map(String::len).sum::<usize>() > 32768
            || (queue.incoming() && self.evidence.is_none())
            || self
                .evidence
                .as_ref()
                .is_some_and(|p| !(1..=196608).contains(&p.len()))
        {
            return Err(invalid());
        }
        let bytes = serde_json::to_vec(&self.intent)?;
        if bytes.len() > 65536 {
            return Err(invalid());
        }
        Ok(bytes)
    }
}

impl Spool {
    pub fn open(directory: &Path, local: [u8; 32]) -> Result<Self> {
        let db = crate::private::open(directory, "federation.sqlite")?;
        // DELETE journals: sync the directory after removing the journal, before receipt.
        db.pragma_update(None, "synchronous", "EXTRA")?;
        db.execute_batch(SCHEMA)?;
        Ok(Self { db, local })
    }

    /// On backpressure keep the same operation ID and retry later. Never evict.
    pub fn enqueue(&mut self, peer: [u8; 32], record: &Record) -> Result<Admission<Committed>> {
        self.persist(Queue::Outbox(peer), record)
    }

    /// Only return a receipt after commit. An authorized duplicate can recover
    /// a lost receipt even after local application or when the window is full.
    pub fn receive(&mut self, peer: [u8; 32], record: &Record) -> Result<Admission<Receipt>> {
        match self.persist(Queue::Inbox(peer), record)? {
            Admission::Backpressure => Ok(Admission::Backpressure),
            Admission::Stored(_) => Ok(Admission::Stored(Receipt {
                sender: self.local,
                audience: peer,
                space: record.space,
                received: record.operation,
            })),
        }
    }

    /// The caller verifies the signed receipt and supplies the authenticated
    /// peer independently. An ACK closes only the corresponding outbound row.
    pub fn acknowledge(&mut self, peer: [u8; 32], receipt: Receipt) -> Result<bool> {
        if receipt.sender != peer || receipt.audience != self.local || peer == self.local {
            return Err(invalid());
        }
        self.finish(Queue::Outbox(peer), receipt.space, receipt.received)
    }

    /// Host only, after durable local application. This never emits a receipt.
    pub fn applied(
        &mut self,
        peer: [u8; 32],
        space: [u8; 16],
        operation: [u8; 16],
    ) -> Result<bool> {
        self.finish(Queue::Inbox(peer), space, operation)
    }

    fn persist(&mut self, queue: Queue, record: &Record) -> Result<Admission<Committed>> {
        let bytes = record.encode(self.local, queue)?;
        let digest = Sha256::new().chain_update(&bytes).finalize();
        let tx = self
            .db
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        // The immediate transaction serializes capacity checks with all writers.
        let existing = tx
            .query_row(
                "SELECT space,digest,intent IS NOT NULL FROM delivery
             WHERE local=?1 AND peer=?2 AND incoming=?3 AND operation=?4",
                params![self.local, queue.peer(), queue.incoming(), record.operation],
                |r| {
                    Ok((
                        r.get::<_, [u8; 16]>(0)?,
                        r.get::<_, [u8; 32]>(1)?,
                        r.get::<_, bool>(2)?,
                    ))
                },
            )
            .optional()?;
        let state = if let Some((space, stored, pending)) = existing {
            if space != record.space || stored != digest {
                return Err(Error::Invalid("Conflicting federation operation"));
            }
            if pending {
                Committed::Pending
            } else {
                Committed::Finished
            }
        } else {
            let full=tx.query_row("SELECT EXISTS(SELECT 1 FROM delivery
                WHERE local=?1 AND peer=?2 AND incoming=?3 AND intent IS NOT NULL LIMIT 1 OFFSET ?4)",
                params![self.local,queue.peer(),queue.incoming(),WINDOW-1], |r|r.get::<_,bool>(0))?;
            if full {
                return Ok(Admission::Backpressure);
            }
            let changed = tx.execute(
                "INSERT INTO delivery(local,peer,incoming,operation,space,digest,intent,evidence)
                 VALUES(?1,?2,?3,?4,?5,?6,?7,?8)",
                params![
                    self.local,
                    queue.peer(),
                    queue.incoming(),
                    record.operation,
                    record.space,
                    digest,
                    bytes,
                    record.evidence
                ],
            )?;
            if changed != 1 {
                return Err(invalid());
            }
            Committed::Pending
        };
        tx.commit()?;
        Ok(Admission::Stored(state))
    }

    /// Oldest pending intent. Reading does not change it, even across a restart.
    pub fn next_pending(&self, queue: Queue) -> Result<Option<Record>> {
        let mut stmt = self.db.prepare(
            "SELECT operation,space,digest,intent,evidence FROM delivery
            WHERE local=?1 AND peer=?2 AND incoming=?3 AND intent IS NOT NULL ORDER BY seq LIMIT 1",
        )?;
        let mut rows = stmt.query(params![self.local, queue.peer(), queue.incoming()])?;
        let Some(row) = rows.next()? else {
            return Ok(None);
        };
        let bytes: Vec<u8> = row.get(3)?;
        let digest: [u8; 32] = row.get(2)?;
        if Sha256::new().chain_update(&bytes).finalize() != digest {
            return Err(invalid());
        }
        let record = Record {
            operation: row.get(0)?,
            space: row.get(1)?,
            intent: serde_json::from_slice(&bytes)?,
            evidence: row.get(4)?,
        };
        if record.encode(self.local, queue)? != bytes {
            return Err(invalid());
        }
        Ok(Some(record))
    }

    /// Keep a tombstone so a late retry cannot make the intent pending again.
    fn finish(&mut self, queue: Queue, space: [u8; 16], operation: [u8; 16]) -> Result<bool> {
        let tx = self
            .db
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let changed=tx.execute("UPDATE delivery SET intent=NULL,evidence=NULL
            WHERE local=?1 AND peer=?2 AND incoming=?3 AND operation=?4 AND space=?5 AND intent IS NOT NULL",
            params![self.local,queue.peer(),queue.incoming(),operation,space])?;
        tx.commit()?;
        Ok(changed == 1)
    }
}
