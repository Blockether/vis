//! Private steering state. Use one directory and one independent, durable
//! anchor per session. The host supplies the bound scope and holds its authority
//! lock through the operation and any dispatch based on the result.

#[cfg(test)]
mod tests;

use crate::{Error, Result, credentials::Anchor};
use rusqlite::{Connection, TransactionBehavior, params};
use serde::{Deserialize, Serialize};
use std::{collections::BTreeMap, io, num::NonZeroU64, path::Path};
use vis_codec::etag::Sha256;

const FILE: &str = "steering.sqlite";
const SCHEMA: &str = "CREATE TABLE steering (
    id INTEGER PRIMARY KEY CHECK(id=1),
    scope BLOB NOT NULL CHECK(length(scope)=32),
    previous BLOB NOT NULL CHECK(length(previous)=32),
    snapshot BLOB NOT NULL
) STRICT, WITHOUT ROWID";
const MAX_SNAPSHOT: usize = 8 * 1024 * 1024;
const INITIAL: &[u8] = br#"{"revision":0,"grants":[],"receipts":[]}"#;
const ROOT: [u8; 32] = [0; 32];

#[derive(Clone, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct State {
    pub revision: u64,
    pub grants: Vec<Grant>,
    #[serde(with = "receipt_rows")]
    pub receipts: BTreeMap<[u8; 32], Receipt>,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct Grant {
    pub person: [u8; 32],
    pub space: Option<String>,
    pub rights: Vec<Right>,
    pub epoch: NonZeroU64,
    pub revision: u64,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct Receipt {
    pub person: [u8; 32],
    pub revision: u64,
    pub digest: [u8; 32],
    pub phase: Phase,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub enum Right {
    Send,
    Read,
    Observe,
    Interrupt,
    Approve,
}

impl Right {
    pub const SHARED: [Self; 3] = [Self::Send, Self::Read, Self::Observe];
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub enum Phase {
    Pending,
    Started,
    Released,
    Withdrawn,
}

// Array keys are encoded as a sorted list, not as JSON object keys.
mod receipt_rows {
    use super::Receipt;
    use serde::{Deserialize, Deserializer, Serializer, de::Error, ser::SerializeSeq};
    use std::collections::BTreeMap;

    pub(super) fn serialize<S: Serializer>(
        rows: &BTreeMap<[u8; 32], Receipt>,
        serializer: S,
    ) -> Result<S::Ok, S::Error> {
        let mut seq = serializer.serialize_seq(Some(rows.len()))?;
        for entry in rows {
            seq.serialize_element(&entry)?;
        }
        seq.end()
    }

    pub(super) fn deserialize<'de, D: Deserializer<'de>>(
        deserializer: D,
    ) -> Result<BTreeMap<[u8; 32], Receipt>, D::Error> {
        let mut receipts = BTreeMap::new();
        for (id, receipt) in Vec::<([u8; 32], Receipt)>::deserialize(deserializer)? {
            if receipts
                .last_key_value()
                .is_some_and(|(last, _)| *last >= id)
            {
                return Err(D::Error::custom(
                    "Steering receipt keys are not strictly ordered",
                ));
            }
            receipts.insert(id, receipt);
        }
        Ok(receipts)
    }
}

#[derive(Default)]
struct Snapshot(Vec<u8>);

impl io::Write for Snapshot {
    fn write(&mut self, data: &[u8]) -> io::Result<usize> {
        if data.len() > MAX_SNAPSHOT - self.0.len() {
            return Err(io::Error::other("Steering snapshot limit exceeded"));
        }
        self.0.extend_from_slice(data);
        Ok(data.len())
    }

    fn flush(&mut self) -> io::Result<()> {
        Ok(())
    }
}

fn denied() -> Error {
    Error::Invalid("Steering unavailable")
}

fn seal(scope: [u8; 32], previous: [u8; 32], snapshot: &[u8]) -> [u8; 32] {
    Sha256::new()
        .chain_update(b"vis:steering\0")
        .chain_update(scope)
        .chain_update(previous)
        .chain_update(snapshot)
        .finalize()
}

/// Provision the independent anchor only at installation, never on a failed open.
pub fn empty_seal(scope: [u8; 32]) -> [u8; 32] {
    seal(scope, ROOT, INITIAL)
}

// Run inside the same transaction that uses the snapshot. Reject any additional
// object, including triggers or indexes, and do not infer a schema from the file.
fn check_schema(db: &Connection) -> Result<()> {
    let mut query = db.prepare("SELECT type,name,tbl_name,sql FROM main.sqlite_schema")?;
    let mut rows = query.query([])?;
    let row = rows.next()?.ok_or_else(denied)?;
    if row.get_ref(0)?.as_str().ok() != Some("table")
        || row.get_ref(1)?.as_str().ok() != Some("steering")
        || row.get_ref(2)?.as_str().ok() != Some("steering")
        || row.get_ref(3)?.as_str().ok() != Some(SCHEMA)
        || rows.next()?.is_some()
    {
        return Err(denied());
    }
    Ok(())
}

fn load(
    db: &Connection,
    scope: [u8; 32],
    anchor: &dyn Anchor,
) -> Result<([u8; 32], Vec<u8>, State)> {
    check_schema(db)?;
    let mut query = db.prepare(
        "SELECT id,scope,previous,CASE WHEN length(snapshot)<=?1 THEN snapshot END FROM main.steering",
    )?;
    let mut rows = query.query([MAX_SNAPSHOT])?;
    let row = rows.next()?.ok_or_else(denied)?;
    if row.get::<_, i64>(0)? != 1 || row.get::<_, [u8; 32]>(1)? != scope {
        return Err(denied());
    }
    let previous = row.get(2)?;
    let snapshot = row.get_ref(3)?.as_blob().map_err(|_| denied())?;
    let head = seal(scope, previous, snapshot);
    if !anchor.current(head) {
        return Err(denied());
    }
    let state = serde_json::from_slice(snapshot)?;
    let snapshot = snapshot.to_vec();
    if rows.next()?.is_some() {
        return Err(denied());
    }
    Ok((head, snapshot, state))
}

pub struct Ledger {
    db: Connection,
    scope: [u8; 32],
    anchor: Box<dyn Anchor>,
}

impl std::fmt::Debug for Ledger {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Ledger(..)")
    }
}

impl Ledger {
    pub fn open(dir: &Path, scope: [u8; 32], anchor: impl Anchor + 'static) -> Result<Self> {
        let mut db = crate::private::open(dir, FILE)?;
        let tx = db.transaction_with_behavior(TransactionBehavior::Immediate)?;
        if !tx.query_row(
            "SELECT EXISTS(SELECT 1 FROM main.sqlite_schema)",
            [],
            |row| row.get::<_, bool>(0),
        )? {
            if !anchor.current(empty_seal(scope)) {
                return Err(denied());
            }
            tx.execute_batch(SCHEMA)?;
            tx.execute(
                "INSERT INTO main.steering VALUES (1,?1,?2,?3)",
                params![scope, ROOT, INITIAL],
            )?;
        }
        load(&tx, scope, &anchor)?;
        tx.commit()?;
        Ok(Self {
            db,
            scope,
            anchor: Box::new(anchor),
        })
    }

    pub fn scope(&self) -> [u8; 32] {
        self.scope
    }

    /// Run `change` only against verified state. `None` denies and rolls back.
    /// A failed transaction after anchor advance fences the old state; never
    /// reset the anchor to make an older SQLite snapshot usable again.
    pub fn update<T>(
        &mut self,
        current: impl Fn() -> bool,
        change: impl FnOnce(&mut State) -> Option<T>,
    ) -> Result<T> {
        let tx = self
            .db
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let (prior, before, mut state) = load(&tx, self.scope, self.anchor.as_ref())?;
        if !current() {
            return Err(denied());
        }
        let output = change(&mut state).ok_or_else(denied)?;
        let mut after = Snapshot::default();
        serde_json::to_writer(&mut after, &state)?;
        if before == after.0 {
            if !current() || !self.anchor.current(prior) {
                return Err(denied());
            }
            tx.rollback()?;
            return Ok(output);
        }
        // Chain each write to the previous seal, even if a later mutation
        // returns the logical state to an earlier value.
        let next = seal(self.scope, prior, &after.0);
        if tx.execute(
            "UPDATE main.steering SET previous=?1,snapshot=?2 WHERE id=1",
            params![prior, after.0],
        )? != 1
            || !current()
            || !self.anchor.advance(prior, next)
            || !current()
        {
            return Err(denied());
        }
        tx.commit()?;
        Ok(output)
    }
}
