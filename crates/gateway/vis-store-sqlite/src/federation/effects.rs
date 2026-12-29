//! The committed reservation precedes the effect. Never release it on an error:
//! the caller might have lost the response after starting work or charging.
use super::{Error, Queue, Record, Result, Sha256, Spool, invalid};
use rusqlite::{OptionalExtension, Transaction, TransactionBehavior, params};
use serde::Serialize;

pub(super) const SCHEMA: &str = "
CREATE TABLE IF NOT EXISTS incoming_effect (
    delivery_id INTEGER PRIMARY KEY REFERENCES delivery(seq),
    outcome TEXT CHECK(outcome IN ('applied','refused'))
) STRICT;";

/// Live requests are never queued. Only the identity, fingerprint and decision persist.
#[derive(Serialize)]
pub struct Request {
    pub operation: [u8; 16],
    pub space: [u8; 16],
    pub host: [u8; 32],
    pub actor: [u8; 32],
    pub message: [u8; 16],
    pub conversation: [u8; 16],
    pub task: [u8; 16],
    pub agent: [u8; 16],
    pub parts: Vec<String>,
}
impl std::fmt::Debug for Request {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Request").finish_non_exhaustive()
    }
}

/// Local application or admission decision. Not the result of an agent turn.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Decision {
    Applied,
    Refused,
}

#[must_use]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Outcome {
    Recorded(Decision),
    /// A concurrent call or uncertain outcome. Never repeat the effect.
    Unknown,
}

struct Key {
    peer: [u8; 32],
    operation: [u8; 16],
    space: [u8; 16],
    digest: [u8; 32],
}

enum Reservation {
    New(i64),
    Previous(Outcome),
}

impl Spool {
    /// Call only after current authentication and authorization, including retries.
    /// Recheck authority before the first effect inside `admit`. Do not dispatch
    /// again based on the return value: it can be a previous decision.
    pub fn admit_once(
        &mut self,
        peer: [u8; 32],
        request: &Request,
        admit: impl FnOnce(&Request) -> Result<Decision>,
    ) -> Result<Outcome> {
        if peer == self.local
            || (request.host != self.local && request.host != peer)
            || !super::valid_parts(&request.parts)
        {
            return Err(invalid());
        }
        let bytes = vis_codec::json::to_vec(request)?;
        if bytes.len() > 65536 {
            return Err(invalid());
        }
        let key = Key {
            peer,
            operation: request.operation,
            space: request.space,
            digest: Sha256::new()
                .chain_update(b"vis:live-request\0")
                .chain_update(bytes)
                .finalize(),
        };
        self.once(key, true, || admit(request))
    }

    /// Apply a committed inbox item, not an arbitrary supplied payload. Only the
    /// first consumer enters `apply`. Chat and results never authorize a turn.
    pub fn apply_once(
        &mut self,
        peer: [u8; 32],
        record: &Record,
        apply: impl FnOnce(&super::Intent) -> Result<Decision>,
    ) -> Result<Outcome> {
        let bytes = record.encode(self.local, Queue::Inbox(peer))?;
        let key = Key {
            peer,
            operation: record.operation,
            space: record.space,
            digest: Sha256::digest(bytes),
        };
        self.once(key, false, || apply(&record.intent))
    }

    fn once(
        &mut self,
        key: Key,
        live: bool,
        action: impl FnOnce() -> Result<Decision>,
    ) -> Result<Outcome> {
        let tx = self
            .db
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let reservation = reserve(&tx, self.local, &key, live)?;
        tx.commit()?;
        let seq = match reservation {
            Reservation::Previous(outcome) => return Ok(outcome),
            Reservation::New(seq) => seq,
        };
        let decision = action()?;
        let value = match decision {
            Decision::Applied => "applied",
            Decision::Refused => "refused",
        };
        let tx = self
            .db
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        if tx.execute(
            "UPDATE incoming_effect SET outcome=?1 WHERE delivery_id=?2 AND outcome IS NULL",
            params![value, seq],
        )? != 1
        {
            return Err(invalid());
        }
        if !live && tx.execute("UPDATE delivery SET intent=NULL,evidence=NULL WHERE seq=?1 AND incoming=1 AND intent IS NOT NULL",[seq])?!=1{return Err(invalid())}
        tx.commit()?;
        Ok(Outcome::Recorded(decision))
    }
}

fn reserve(tx: &Transaction<'_>, local: [u8; 32], key: &Key, live: bool) -> Result<Reservation> {
    // The existing unique delivery key spans both live and durable operations.
    // A live tombstone never contains executable work and never enters a queue.
    let created = live
        && tx.execute(
            "INSERT INTO delivery(local,peer,incoming,operation,space,digest)
        VALUES(?1,?2,1,?3,?4,?5) ON CONFLICT(local,peer,incoming,operation) DO NOTHING",
            params![local, key.peer, key.operation, key.space, key.digest],
        )? == 1;
    let (seq, pending) = tx
        .query_row(
            "SELECT seq,intent IS NOT NULL FROM delivery
        WHERE local=?1 AND peer=?2 AND incoming=1 AND operation=?3 AND space=?4 AND digest=?5",
            params![local, key.peer, key.operation, key.space, key.digest],
            |r| Ok((r.get::<_, i64>(0)?, r.get::<_, bool>(1)?)),
        )
        .optional()?
        .ok_or(Error::Invalid(
            "Missing or conflicting federation operation",
        ))?;
    let previous = tx
        .query_row(
            "SELECT outcome FROM incoming_effect WHERE delivery_id=?1",
            [seq],
            |r| r.get::<_, Option<String>>(0),
        )
        .optional()?;
    if let Some(value) = previous {
        return Ok(Reservation::Previous(match value.as_deref() {
            Some("applied") => Outcome::Recorded(Decision::Applied),
            Some("refused") => Outcome::Recorded(Decision::Refused),
            None => Outcome::Unknown,
            Some(_) => return Err(invalid()),
        }));
    }
    if !created && !pending {
        return Ok(Reservation::Previous(Outcome::Unknown));
    }
    if tx.execute("INSERT INTO incoming_effect(delivery_id) VALUES(?1)", [seq])? != 1 {
        return Err(invalid());
    }
    Ok(Reservation::New(seq))
}
