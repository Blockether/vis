//! Private, per-client credential state. Never store bearer values. The host
//! serializes this store with enrollment and identity changes. A mismatch
//! requires trusted host reconciliation, never automatic recovery.
use crate::{Error, Result};
use rusqlite::{Connection, TransactionBehavior, params};
use sha2::{Digest, Sha256};
use std::{collections::BTreeMap, path::Path};
use vis_crypto::genesis::{
    Kind,
    history::{History, Record},
};

/// One trusted slot per ledger, outside the backup domain. Provision with
/// `empty_seal` only at installation. Missing or uncertain state must deny.
/// Hold the host lock through the operation and dispatch. Advance must compare
/// and swap durably before returning true. Never reset from the database.
pub trait Anchor: Send {
    fn current(&self, expected: [u8; 32]) -> bool;
    fn advance(&mut self, expected: [u8; 32], next: [u8; 32]) -> bool;
}

const SCHEMA: &str = "CREATE TABLE credential (
            gateway BLOB NOT NULL, client BLOB NOT NULL, approval BLOB NOT NULL,
            generation INTEGER NOT NULL DEFAULT 1 CHECK(generation>0),
            digest BLOB CHECK(length(digest)=32), revoked INTEGER NOT NULL DEFAULT 0 CHECK(revoked IN (0,1)),
            PRIMARY KEY(gateway,client)
        ) STRICT;
        CREATE TABLE credential_epoch (
            gateway BLOB NOT NULL, client BLOB NOT NULL,
            gateway_epoch INTEGER NOT NULL, human_epoch INTEGER NOT NULL, client_epoch INTEGER NOT NULL, client_head BLOB NOT NULL,
            PRIMARY KEY(gateway,client), FOREIGN KEY(gateway,client) REFERENCES credential(gateway,client)
        ) STRICT;
        CREATE TABLE credential_key (
            gateway BLOB NOT NULL, client BLOB NOT NULL, fingerprint BLOB NOT NULL, owner BLOB NOT NULL,
            rotated INTEGER NOT NULL DEFAULT 0 CHECK(rotated IN (0,1)),
            PRIMARY KEY(gateway,client,fingerprint), FOREIGN KEY(gateway,client) REFERENCES credential(gateway,client)
        ) STRICT;
        CREATE TABLE credential_rotation (
            gateway BLOB NOT NULL, client BLOB NOT NULL, epoch INTEGER NOT NULL,
            head BLOB NOT NULL, record BLOB NOT NULL, PRIMARY KEY(gateway,client,epoch),
            FOREIGN KEY(gateway,client) REFERENCES credential(gateway,client)
        ) STRICT;
        CREATE INDEX credential_reservation ON credential_key(gateway,fingerprint);";

// Compare all objects, including implicit indexes, with a pristine database
// built by the same SQLite library. Never learn the schema from the ledger.
type Object = (String, String, String, Option<String>);
fn schema(db: &Connection) -> Result<Vec<Object>> {
    let mut query =
        db.prepare("SELECT type,name,tbl_name,sql FROM main.sqlite_schema ORDER BY type,name")?;
    Ok(query
        .query_map([], |r| Ok((r.get(0)?, r.get(1)?, r.get(2)?, r.get(3)?)))?
        .collect::<rusqlite::Result<_>>()?)
}

fn check_schema(db: &Connection) -> Result<()> {
    static EXPECTED: std::sync::OnceLock<Vec<Object>> = std::sync::OnceLock::new();
    if EXPECTED.get().is_none() {
        let reference = Connection::open_in_memory()?;
        reference.execute_batch(SCHEMA)?;
        let _ = EXPECTED.set(schema(&reference)?);
    }
    if EXPECTED.get() != Some(&schema(db)?) {
        return Err(denied());
    }
    Ok(())
}

const DOMAIN: &[u8] = b"vis:client-credentials\0";

pub fn empty_seal() -> [u8; 32] {
    Sha256::digest(DOMAIN).into()
}

// Fixed-width records, including tombstones. Read in the same transaction
// as the operation so another connection cannot swap in stale state.
fn seal(db: &Connection) -> Result<[u8; 32]> {
    let mut hash = Sha256::new();
    hash.update(DOMAIN);
    let mut query = db.prepare(
        "SELECT gateway,client,approval,generation,digest,revoked
        FROM credential ORDER BY gateway,client",
    )?;
    let mut rows = query.query([])?;
    while let Some(row) = rows.next()? {
        hash.update([0]);
        for col in 0..3 {
            hash.update(row.get::<_, [u8; 32]>(col)?);
        }
        hash.update(row.get::<_, u64>(3)?.to_be_bytes());
        let digest = row.get::<_, Option<[u8; 32]>>(4)?;
        hash.update([u8::from(digest.is_some()), row.get::<_, u8>(5)?]);
        hash.update(digest.unwrap_or_default());
    }
    let mut query = db.prepare(
        "SELECT gateway,client,gateway_epoch,human_epoch,client_epoch,client_head
        FROM credential_epoch ORDER BY gateway,client",
    )?;
    let mut rows = query.query([])?;
    while let Some(row) = rows.next()? {
        hash.update([1]);
        for col in 0..2 {
            hash.update(row.get::<_, [u8; 32]>(col)?);
        }
        hash.update(row.get::<_, [u8; 32]>(5)?);
        for col in 2..5 {
            hash.update(row.get::<_, u64>(col)?.to_be_bytes());
        }
    }
    let mut query = db.prepare(
        "SELECT gateway,client,fingerprint,owner,rotated
        FROM credential_key ORDER BY gateway,client,fingerprint",
    )?;
    let mut rows = query.query([])?;
    while let Some(row) = rows.next()? {
        hash.update([2, row.get::<_, u8>(4)?]);
        for col in 0..4 {
            hash.update(row.get::<_, [u8; 32]>(col)?);
        }
    }
    let mut query = db.prepare("SELECT gateway,client,epoch,head,record FROM credential_rotation ORDER BY gateway,client,epoch")?;
    let mut rows = query.query([])?;
    while let Some(row) = rows.next()? {
        hash.update([3]);
        for col in [0, 1, 3] {
            hash.update(row.get::<_, [u8; 32]>(col)?);
        }
        hash.update(row.get::<_, u64>(2)?.to_be_bytes());
        hash.update(Sha256::digest(row.get::<_, Vec<u8>>(4)?));
    }
    Ok(hash.finalize().into())
}

fn verify(db: &Connection, anchor: &dyn Anchor) -> Result<[u8; 32]> {
    check_schema(db)?;
    let head = seal(db)?;
    anchor.current(head).then_some(head).ok_or_else(denied)
}

pub struct Credentials(Connection, Box<dyn Anchor>);

impl std::fmt::Debug for Credentials {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Credentials(..)")
    }
}

/// Pin the approved human and surface, not just the client ID.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct Client {
    pub gateway: [u8; 32],
    pub client: [u8; 32],
    pub approval: [u8; 32],
}

#[derive(Debug, PartialEq, Eq)]
pub struct Approval {
    pub client_head: [u8; 32],
    pub epochs: [u64; 3],
    pub components: BTreeMap<[u8; 32], [u8; 32]>,
}

fn denied() -> Error {
    Error::Invalid("Credential unavailable")
}

fn current_head(db: &Connection, c: Client) -> rusqlite::Result<[u8; 32]> {
    db.query_row(
        "SELECT COALESCE((SELECT head FROM credential_rotation
        WHERE gateway=?1 AND client=?2 ORDER BY epoch DESC LIMIT 1),client_head)
        FROM credential_epoch JOIN credential USING(gateway,client)
        WHERE gateway=?1 AND client=?2 AND approval=?3",
        params![c.gateway, c.client, c.approval],
        |r| r.get(0),
    )
}

impl Credentials {
    pub fn open(dir: &Path, anchor: impl Anchor + 'static) -> Result<Self> {
        let mut db = crate::private::open(dir, "client-credentials.sqlite")?;
        let tx = db.transaction_with_behavior(TransactionBehavior::Immediate)?;
        if schema(&tx)?.is_empty() {
            tx.execute_batch(SCHEMA)?;
        }
        verify(&tx, &anchor)?;
        tx.commit()?;
        Ok(Self(db, Box::new(anchor)))
    }

    fn write(
        &mut self,
        change: impl FnOnce(&Connection) -> rusqlite::Result<usize>,
        fresh: impl Fn() -> bool,
    ) -> Result<()> {
        let tx = self
            .0
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let prior = verify(&tx, self.1.as_ref())?;
        if change(&tx)? != 1 {
            return Err(denied());
        }
        let next = seal(&tx)?;
        // A crash or expiry between commits fences the old ledger. Never
        // roll the trusted slot back, even when the SQLite commit fails.
        if !fresh() || !self.1.advance(prior, next) || !fresh() {
            return Err(denied());
        }
        tx.commit()?;
        // Both stores may have advanced, but never return a late credential.
        fresh().then_some(()).ok_or_else(denied)
    }

    /// Only after new enrollment. Revocation never releases a reservation.
    pub fn provision(&mut self, c: Client, record: &Approval) -> Result<()> {
        if record.components.is_empty() {
            return Err(denied());
        }
        self.write(
            |tx| {
                tx.execute(
                    "INSERT INTO credential(gateway,client,approval) VALUES(?,?,?)",
                    params![c.gateway, c.client, c.approval],
                )?;
                for (key, owner) in &record.components {
                    if tx.execute("INSERT INTO credential_key(gateway,client,fingerprint,owner)
                        SELECT ?1,?2,?3,?4 WHERE NOT EXISTS (
                            SELECT 1 FROM credential_key WHERE gateway=?1 AND fingerprint=?3 AND owner<>?4
                        )", params![c.gateway, c.client, key, owner])? != 1 {
                        return Ok(0);
                    }
                }
                let [gateway,human,client] = record.epochs;
                tx.execute("INSERT INTO credential_epoch VALUES(?,?,?,?,?,?)",
                    params![c.gateway,c.client,gateway,human,client,record.client_head])
            },
            || true,
        )
    }

    /// Includes revoked clients. Never infer access from this snapshot.
    pub fn approval(&self, c: Client) -> Result<Approval> {
        let tx = self.0.unchecked_transaction()?;
        verify(&tx, self.1.as_ref())?;
        let (epochs, client_head) = tx.query_row(
            "SELECT gateway_epoch,human_epoch,client_epoch,client_head
            FROM credential_epoch JOIN credential USING(gateway,client)
            WHERE gateway=? AND client=? AND approval=?",
            params![c.gateway, c.client, c.approval],
            |r| Ok(([r.get(0)?, r.get(1)?, r.get(2)?], r.get(3)?)),
        )?;
        let mut query = tx
            .prepare("SELECT fingerprint,owner FROM credential_key WHERE gateway=? AND client=? AND rotated=0")?;
        let components = query
            .query_map(params![c.gateway, c.client], |r| Ok((r.get(0)?, r.get(1)?)))?
            .collect::<rusqlite::Result<BTreeMap<_, _>>>()?;
        if components.is_empty() {
            return Err(denied());
        }
        Ok(Approval {
            epochs,
            components,
            client_head,
        })
    }

    pub fn client_head(&self, c: Client) -> Result<[u8; 32]> {
        let tx = self.0.unchecked_transaction()?;
        verify(&tx, self.1.as_ref())?;
        Ok(current_head(&tx, c)?)
    }

    /// Project a host-verified linear client rotation under the authority lock.
    /// A failed projection requires reconciliation before further dispatch.
    pub fn rotate(&mut self, c: Client, history: &History, record: &Record) -> Result<()> {
        if history.kind() != Kind::Client || *history.id().as_bytes() != c.client {
            return Err(denied());
        }
        let bytes = history.encode_rotation(record).map_err(|_| denied())?;
        let [head]: [_; 1] = history.heads().try_into().map_err(|_| denied())?;
        let change = &record.change;
        let keys = [
            *change.identity.ed.fingerprint().as_bytes(),
            *change.identity.ml.fingerprint().as_bytes(),
        ];
        self.write(
            |tx| {
                if change.parents != [current_head(tx, c)?] {
                    return Ok(0);
                }
                for key in keys {
                    if tx.execute(
                        "INSERT INTO credential_key(gateway,client,fingerprint,owner,rotated)
                    SELECT ?1,?2,?3,?2,1 WHERE NOT EXISTS (
                        SELECT 1 FROM credential_key WHERE gateway=?1 AND fingerprint=?3
                    )",
                        params![c.gateway, c.client, key],
                    )? != 1
                    {
                        return Ok(0);
                    }
                }
                tx.execute(
                    "INSERT INTO credential_rotation VALUES(?,?,?,?,?)",
                    params![c.gateway, c.client, change.epoch, head, bytes],
                )?;
                tx.execute(
                    "UPDATE credential SET generation=generation+1,digest=NULL
                WHERE gateway=? AND client=? AND approval=? AND revoked=0",
                    params![c.gateway, c.client, c.approval],
                )
            },
            || true,
        )
    }

    /// Replay through History and compare the final head before dispatch.
    pub fn rotations(&self, c: Client) -> Result<Vec<Record>> {
        let tx = self.0.unchecked_transaction()?;
        verify(&tx, self.1.as_ref())?;
        current_head(&tx, c)?;
        let mut query = tx.prepare(
            "SELECT record FROM credential_rotation
            WHERE gateway=? AND client=? ORDER BY epoch",
        )?;
        let mut rows = query.query(params![c.gateway, c.client])?;
        let mut records = Vec::new();
        while let Some(row) = rows.next()? {
            let bytes: Vec<u8> = row.get(0)?;
            records.push(Record::decode_rotation(&bytes).map_err(|_| denied())?);
        }
        Ok(records)
    }

    /// A missing digest selects the generation for a fresh proof, not access.
    pub fn generation(&self, c: Client, digest: Option<[u8; 32]>) -> Result<u64> {
        let tx = self.0.unchecked_transaction()?;
        verify(&tx, self.1.as_ref())?;
        Ok(tx.query_row(
            "SELECT generation FROM credential WHERE gateway=?1 AND client=?2
            AND approval=?3 AND revoked=0 AND (?4 IS NULL OR digest=?4)",
            params![c.gateway, c.client, c.approval, digest],
            |r| r.get(0),
        )?)
    }

    /// A logout or competing exchange also invalidates pending challenges.
    pub fn replace(
        &mut self,
        c: Client,
        expected: u64,
        digest: Option<[u8; 32]>,
        fresh: impl Fn() -> bool,
    ) -> Result<()> {
        self.write(
            |tx| {
                tx.execute(
                    "UPDATE credential SET generation=generation+1,digest=?
                     WHERE gateway=? AND client=? AND approval=? AND generation=? AND revoked=0",
                    params![digest, c.gateway, c.client, c.approval, expected],
                )
            },
            fresh,
        )
    }

    /// Host-authorized revocation does not require the lost key to be live.
    pub fn revoke(&mut self, c: Client) -> Result<()> {
        self.write(
            |tx| {
                tx.execute(
                    "UPDATE credential SET revoked=1,digest=NULL
             WHERE gateway=? AND client=? AND approval=?",
                    params![c.gateway, c.client, c.approval],
                )
            },
            || true,
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::private::tests::Directory;
    use std::sync::{Arc, Mutex};

    struct TestSlot(Arc<Mutex<[u8; 32]>>, bool);

    impl Anchor for TestSlot {
        fn current(&self, expected: [u8; 32]) -> bool {
            *self.0.lock().unwrap() == expected
        }
        fn advance(&mut self, expected: [u8; 32], next: [u8; 32]) -> bool {
            assert!(self.current(expected));
            *self.0.lock().unwrap() = next;
            self.1
        }
    }

    fn approval() -> Approval {
        Approval {
            client_head: [7; 32],
            epochs: [1, 2, 3],
            components: BTreeMap::from([([5; 32], [2; 32])]),
        }
    }

    #[test]
    fn altered_schema_denies_reads_and_writes_without_advancing_anchor() {
        let dir = Directory::new();
        let slot = Arc::new(Mutex::new(empty_seal()));
        let open = || Credentials::open(&dir.0, TestSlot(slot.clone(), true));
        let mut db = open().unwrap();
        let client = Client {
            gateway: [1; 32],
            client: [2; 32],
            approval: [3; 32],
        };
        db.provision(client, &approval()).unwrap();
        let before = *slot.lock().unwrap();
        db.0.execute_batch("CREATE TABLE unexpected (extra INTEGER)")
            .unwrap();
        assert!(db.approval(client).is_err());
        assert!(db.revoke(client).is_err());
        assert_eq!(before, *slot.lock().unwrap());
        drop(db);
        assert!(open().is_err());
    }

    #[test]
    fn revoked_keys_stay_reserved_and_conflicts_roll_back_all_rows() {
        let dir = Directory::new();
        let slot = Arc::new(Mutex::new(empty_seal()));
        let open = || Credentials::open(&dir.0, TestSlot(slot.clone(), true));
        let first = Client {
            gateway: [1; 32],
            client: [2; 32],
            approval: [3; 32],
        };
        let other = Client {
            client: [6; 32],
            ..first
        };
        let mut db = open().unwrap();
        db.provision(first, &approval()).unwrap();
        db.revoke(first).unwrap();
        drop(db);
        let mut db = open().unwrap();
        assert_eq!(db.approval(first).unwrap(), approval());
        assert!(db.generation(first, None).is_err());
        let mut conflict = approval();
        conflict.components.insert([4; 32], other.client);
        conflict.components.insert([5; 32], other.client);
        assert!(db.provision(other, &conflict).is_err());
        assert!(db.approval(other).is_err());
        assert!(db.generation(other, None).is_err());
        conflict.components.remove(&[5; 32]);
        db.provision(other, &conflict).unwrap();
        db.0.execute("UPDATE credential_key SET owner=zeroblob(32)", [])
            .unwrap();
        assert!(db.approval(first).is_err());
        drop(db);
        assert!(open().is_err());
    }

    #[test]
    fn expiry_during_host_commit_fences_the_uncommitted_ledger() {
        let dir = Directory::new();
        let slot = Arc::new(Mutex::new(empty_seal()));
        let open = || Credentials::open(&dir.0, TestSlot(slot.clone(), true));
        let mut db = open().unwrap();
        let client = Client {
            gateway: [1; 32],
            client: [2; 32],
            approval: [3; 32],
        };
        db.provision(client, &approval()).unwrap();
        let before = *slot.lock().unwrap();
        assert!(
            db.replace(client, 1, Some([4; 32]), || *slot.lock().unwrap() == before)
                .is_err()
        );
        assert_ne!(before, *slot.lock().unwrap());
        assert_eq!(seal(&db.0).unwrap(), before);
        assert!(db.generation(client, None).is_err());
        drop(db);
        assert!(open().is_err());
    }

    #[test]
    fn uncertain_host_commit_fences_live_and_reopened_store() {
        let dir = Directory::new();
        let slot = Arc::new(Mutex::new(empty_seal()));
        let open = || Credentials::open(&dir.0, TestSlot(slot.clone(), false));
        let mut db = open().unwrap();
        let client = Client {
            gateway: [1; 32],
            client: [2; 32],
            approval: [3; 32],
        };
        assert!(db.provision(client, &approval()).is_err());
        assert_ne!(*slot.lock().unwrap(), empty_seal());
        assert!(db.provision(client, &approval()).is_err());
        drop(db);
        assert!(open().is_err());
    }
}
