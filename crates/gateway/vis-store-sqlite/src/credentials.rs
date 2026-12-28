//! Private, per-client credential state. Never store bearer values. The host
//! serializes this store with enrollment and identity changes. A mismatch
//! requires trusted host reconciliation, never automatic recovery.
use crate::{Error, Result};
use rusqlite::{Connection, TransactionBehavior, params};
use std::{collections::BTreeMap, path::Path};
use vis_codec::etag::Sha256;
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

const REMOVALS: &str = "CREATE TABLE removed_member (
            gateway BLOB NOT NULL, human BLOB NOT NULL,
            PRIMARY KEY(gateway,human)
        ) STRICT;";

const READMISSIONS: &str = "CREATE TABLE credential_readmission (
            gateway BLOB NOT NULL, client BLOB NOT NULL, invitation BLOB NOT NULL,
            PRIMARY KEY(gateway,client), FOREIGN KEY(gateway,client) REFERENCES credential(gateway,client)
        ) STRICT;";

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
        reference.execute_batch(REMOVALS)?;
        reference.execute_batch(READMISSIONS)?;
        let _ = EXPECTED.set(schema(&reference)?);
    }
    if EXPECTED.get() != Some(&schema(db)?) {
        return Err(denied());
    }
    Ok(())
}

const DOMAIN: &[u8] = b"vis:client-credentials\0";

pub fn empty_seal() -> [u8; 32] {
    Sha256::digest(DOMAIN)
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
    // An empty removal list leaves all pre-migration anchors unchanged.
    let mut query =
        db.prepare("SELECT gateway,human FROM removed_member ORDER BY gateway,human")?;
    let mut rows = query.query([])?;
    while let Some(row) = rows.next()? {
        hash.update([4]);
        hash.update(row.get::<_, [u8; 32]>(0)?);
        hash.update(row.get::<_, [u8; 32]>(1)?);
    }
    let mut query = db.prepare(
        "SELECT gateway,client,invitation FROM credential_readmission ORDER BY gateway,client",
    )?;
    let mut rows = query.query([])?;
    while let Some(row) = rows.next()? {
        hash.update([5]);
        for col in 0..3 {
            hash.update(row.get::<_, [u8; 32]>(col)?);
        }
    }
    Ok(hash.finalize())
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

fn original_approval(db: &Connection, c: Client) -> rusqlite::Result<Approval> {
    let (epochs, client_head) = db.query_row(
        "SELECT gateway_epoch,human_epoch,client_epoch,client_head
        FROM credential_epoch JOIN credential USING(gateway,client)
        WHERE gateway=? AND client=? AND approval=?",
        params![c.gateway, c.client, c.approval],
        |r| Ok(([r.get(0)?, r.get(1)?, r.get(2)?], r.get(3)?)),
    )?;
    let mut query = db.prepare(
        "SELECT fingerprint,owner FROM credential_key WHERE gateway=? AND client=? AND rotated=0",
    )?;
    let components = query
        .query_map(params![c.gateway, c.client], |r| Ok((r.get(0)?, r.get(1)?)))?
        .collect::<rusqlite::Result<BTreeMap<_, _>>>()?;
    if components.is_empty() {
        return Err(rusqlite::Error::QueryReturnedNoRows);
    }
    Ok(Approval {
        epochs,
        components,
        client_head,
    })
}

fn insert_approval(tx: &Connection, c: Client, record: &Approval) -> rusqlite::Result<usize> {
    if record.components.is_empty() {
        return Ok(0);
    }
    tx.execute(
        "INSERT INTO credential(gateway,client,approval) VALUES(?,?,?)",
        params![c.gateway, c.client, c.approval],
    )?;
    for (key, owner) in &record.components {
        if tx.execute(
            "INSERT INTO credential_key(gateway,client,fingerprint,owner)
             SELECT ?1,?2,?3,?4 WHERE NOT EXISTS (
                 SELECT 1 FROM credential_key WHERE gateway=?1 AND fingerprint=?3 AND owner<>?4
             ) AND NOT EXISTS (
                 SELECT 1 FROM removed_member WHERE gateway=?1 AND human=?4
             )",
            params![c.gateway, c.client, key, owner],
        )? != 1
        {
            return Ok(0);
        }
    }
    let [gateway, human, client] = record.epochs;
    tx.execute(
        "INSERT INTO credential_epoch VALUES(?,?,?,?,?,?)",
        params![
            c.gateway,
            c.client,
            gateway,
            human,
            client,
            record.client_head
        ],
    )
}

impl Credentials {
    pub fn open(dir: &Path, anchor: impl Anchor + 'static) -> Result<Self> {
        let mut db = crate::private::open(dir, "client-credentials.sqlite")?;
        let tx = db.transaction_with_behavior(TransactionBehavior::Immediate)?;
        let objects = schema(&tx)?;
        if objects.is_empty() {
            tx.execute_batch(SCHEMA)?;
            tx.execute_batch(REMOVALS)?;
        } else if !objects
            .iter()
            .any(|(_, name, _, _)| name == "removed_member")
        {
            let previous = Connection::open_in_memory()?;
            previous.execute_batch(SCHEMA)?;
            if objects != schema(&previous)? {
                return Err(denied());
            }
            tx.execute_batch(REMOVALS)?;
        }
        if !objects
            .iter()
            .any(|(_, name, _, _)| name == "credential_readmission")
        {
            // No rows means the previous anchor remains valid across this schema upgrade.
            tx.execute_batch(READMISSIONS)?;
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
        // A crash between commits fences the old ledger. Never roll the trusted
        // slot back, even when the SQLite commit fails. Once the slot moved,
        // always commit: a refusal here would close every login for good.
        if !fresh() || !self.1.advance(prior, next) {
            return Err(denied());
        }
        tx.commit()?;
        Ok(())
    }

    /// Only after new enrollment. Revocation never releases a reservation.
    pub fn provision(&mut self, c: Client, record: &Approval) -> Result<()> {
        self.write(|tx| insert_approval(tx, c, record), || true)
    }

    /// Every device ever approved here, in one anchored snapshot. Includes
    /// revoked ones, so a caller can tell an unknown device from a closed one.
    pub fn clients(&self, gateway: [u8; 32]) -> Result<Vec<Client>> {
        let tx = self.0.unchecked_transaction()?;
        verify(&tx, self.1.as_ref())?;
        let mut query =
            tx.prepare("SELECT client,approval FROM credential WHERE gateway=?1 ORDER BY client")?;
        let rows = query.query_map([gateway], |r| {
            Ok(Client {
                gateway,
                client: r.get(0)?,
                approval: r.get(1)?,
            })
        })?;
        Ok(rows.collect::<rusqlite::Result<_>>()?)
    }

    /// Includes revoked clients. Never infer access from this snapshot.
    pub fn approval(&self, c: Client) -> Result<Approval> {
        let tx = self.0.unchecked_transaction()?;
        verify(&tx, self.1.as_ref())?;
        Ok(original_approval(&tx, c)?)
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
            &fresh,
        )?;
        // Never return a late credential. A committed removal, in contrast,
        // must always notify the host to close active connections.
        fresh().then_some(()).ok_or_else(denied)
    }

    /// Open only the original browser after a newly committed owner approval.
    /// Keep all other devices revoked and invalidate every older exchange.
    pub fn readmit(
        &mut self,
        c: Client,
        record: &Approval,
        decision: &crate::admission::Decision,
        fresh: impl Fn() -> bool,
    ) -> Result<()> {
        use crate::admission::Outcome;
        let human = decision.human;
        if decision.scope.gateway != c.gateway
            || decision.client != c.client
            || !matches!(decision.outcome, Outcome::Guest | Outcome::Member)
            || human == c.gateway
            || human == c.client
            || human == decision.scope.owner
            || !record.components.values().any(|owner| *owner == human)
        {
            return Err(denied());
        }
        self.write(
            |tx| {
                let exists = tx.query_row(
                    "SELECT EXISTS(SELECT 1 FROM credential WHERE gateway=? AND client=?)",
                    params![c.gateway, c.client],
                    |r| r.get::<_, bool>(0),
                )?;
                if exists {
                    if original_approval(tx, c)? != *record
                        || current_head(tx, c)? != record.client_head
                        || tx.execute(
                            "DELETE FROM removed_member WHERE gateway=? AND human=?",
                            params![c.gateway, human],
                        )? != 1
                        || tx.execute(
                            "UPDATE credential SET revoked=0,generation=generation+1,digest=NULL
                            WHERE gateway=? AND client=? AND approval=? AND revoked=1",
                            params![c.gateway, c.client, c.approval],
                        )? != 1
                    {
                        return Ok(0);
                    }
                } else if insert_approval(tx, c, record)? != 1 {
                    // There was an admission decision but never a credential.
                    // Provision only under this fresh, exact approval binding.
                    return Ok(0);
                }
                tx.execute(
                    "INSERT INTO credential_readmission VALUES(?1,?2,?3)
                ON CONFLICT(gateway,client) DO UPDATE SET invitation=?3 WHERE invitation<>?3",
                    params![c.gateway, c.client, decision.invitation],
                )
            },
            fresh,
        )
    }

    /// The exact invitation that opened the repeat membership. A decision in
    /// the admission ledger alone cannot reopen a removed membership.
    pub fn readmission(&self, c: Client) -> Result<Option<[u8; 32]>> {
        use rusqlite::OptionalExtension;
        let tx = self.0.unchecked_transaction()?;
        verify(&tx, self.1.as_ref())?;
        Ok(tx.query_row(
            "SELECT invitation FROM credential_readmission JOIN credential USING(gateway,client)
            WHERE gateway=? AND client=? AND approval=?",
            params![c.gateway, c.client, c.approval],
            |r| r.get(0),
        ).optional()?)
    }

    /// Withdraw every device and keep the human barred from ordinary enrollments.
    /// Original approval keys name the gateway, the human and the device.
    pub fn remove_member(
        &mut self,
        gateway: [u8; 32],
        human: [u8; 32],
        fresh: impl Fn() -> bool,
    ) -> Result<()> {
        self.write(
            |tx| {
                let count = tx.execute(
                    "UPDATE credential SET revoked=1,digest=NULL
                     WHERE gateway=?1 AND client IN (
                        SELECT client FROM credential_key
                        WHERE gateway=?1 AND owner=?2 AND rotated=0
                        AND owner<>gateway AND owner<>client
                     )",
                    params![gateway, human],
                )?;
                if count == 0 {
                    return Ok(0);
                }
                tx.execute(
                    "INSERT INTO removed_member(gateway,human) VALUES(?,?)",
                    params![gateway, human],
                )
            },
            fresh,
        )
    }

    /// Survives restart. An error is never proof that the person may enter.
    pub fn removed(&self, gateway: [u8; 32], human: [u8; 32]) -> Result<bool> {
        let tx = self.0.unchecked_transaction()?;
        verify(&tx, self.1.as_ref())?;
        Ok(tx.query_row(
            "SELECT EXISTS(SELECT 1 FROM removed_member WHERE gateway=? AND human=?)",
            params![gateway, human],
            |r| r.get(0),
        )?)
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

    fn member(gateway: u8, human: u8, device: u8) -> (Client, Approval) {
        let client = Client {
            gateway: [gateway; 32],
            client: [device; 32],
            approval: [human; 32],
        };
        let mut record = approval();
        record.components = [gateway, human, device]
            .into_iter()
            .map(|id| ([id; 32], [id; 32]))
            .collect();
        (client, record)
    }

    #[test]
    fn member_removal_blocks_every_device_and_pending_enrollment_after_restart() {
        let dir = Directory::new();
        let slot = Arc::new(Mutex::new(empty_seal()));
        let open = || Credentials::open(&dir.0, TestSlot(slot.clone(), true));
        let mut db = open().unwrap();
        let (first, record) = member(1, 2, 3);
        db.provision(first, &record).unwrap();
        db.replace(first, 1, Some([9; 32]), || true).unwrap();
        for (c, a) in [member(1, 2, 4), member(1, 5, 6), member(7, 2, 3)] {
            db.provision(c, &a).unwrap();
        }
        let (pending, pins) = member(1, 2, 8);
        let before = *slot.lock().unwrap();
        for id in [1, 3, 99] {
            assert!(db.remove_member(first.gateway, [id; 32], || true).is_err());
        }
        assert!(db.remove_member(first.gateway, [2; 32], || false).is_err());
        assert_eq!(*slot.lock().unwrap(), before);
        assert_eq!(db.generation(first, Some([9; 32])).unwrap(), 2);
        assert!(!db.removed(first.gateway, [2; 32]).unwrap());
        db.remove_member(first.gateway, [2; 32], || true).unwrap();
        assert!(db.generation(first, Some([9; 32])).is_err());
        drop(db);
        let mut db = open().unwrap();
        assert!(db.removed(first.gateway, [2; 32]).unwrap());
        assert!(!db.removed(first.gateway, [5; 32]).unwrap());
        assert!(!db.removed([7; 32], [2; 32]).unwrap());
        assert!(db.replace(first, 2, None, || true).is_err());
        assert!(db.generation(member(1, 2, 4).0, None).is_err());
        assert_eq!(db.generation(member(1, 5, 6).0, None).unwrap(), 1);
        assert_eq!(db.generation(member(7, 2, 3).0, None).unwrap(), 1);
        assert!(db.provision(pending, &pins).is_err());
        assert!(db.approval(pending).is_err());
        assert_eq!(db.approval(first).unwrap(), record);
        db.0.execute_batch("DROP TABLE removed_member").unwrap();
        assert!(db.removed(first.gateway, [5; 32]).is_err());
        drop(db);
        assert!(open().is_err());
    }

    #[test]
    fn readmission_atomically_binds_the_invitation_and_opens_only_the_approved_device() {
        use crate::admission::{Decision, Outcome, Scope};
        let dir = Directory::new();
        let slot = Arc::new(Mutex::new(empty_seal()));
        let open = || Credentials::open(&dir.0, TestSlot(slot.clone(), true));
        let mut db = open().unwrap();
        let (c, record) = member(1, 2, 3);
        let (other, other_record) = member(1, 2, 4);
        db.provision(c, &record).unwrap();
        db.provision(other, &other_record).unwrap();
        db.replace(c, 1, Some([42; 32]), || true).unwrap();
        db.revoke(c).unwrap();
        let decision = Decision {
            scope: Scope {
                gateway: c.gateway,
                owner: [7; 32],
            },
            human: [2; 32],
            client: c.client,
            invitation: [81; 32],
            request: [15; 32],
            outcome: Outcome::Member,
        };
        assert!(db.readmit(c, &record, &decision, || true).is_err());
        assert!(db.generation(c, None).is_err());
        db.remove_member(c.gateway, [2; 32], || true).unwrap();
        let before = *slot.lock().unwrap();
        assert!(
            db.readmit(other, &other_record, &decision, || true)
                .is_err()
        );
        assert!(db.readmit(c, &record, &decision, || false).is_err());
        assert!(db.removed(c.gateway, decision.human).unwrap());
        assert_eq!(db.readmission(c).unwrap(), None);
        assert_eq!(*slot.lock().unwrap(), before);
        db.readmit(c, &record, &decision, || true).unwrap();
        drop(db);
        let mut db = open().unwrap();
        assert!(!db.removed(c.gateway, decision.human).unwrap());
        assert_eq!(db.readmission(c).unwrap(), Some(decision.invitation));
        assert_eq!(db.generation(c, None).unwrap(), 3);
        assert!(db.generation(c, Some([42; 32])).is_err());
        assert!(db.replace(c, 2, None, || true).is_err());
        assert!(db.generation(other, None).is_err());
        assert_eq!(db.approval(c).unwrap(), record);
        db.0.execute_batch("DELETE FROM credential_readmission")
            .unwrap();
        assert!(db.readmission(c).is_err());
        drop(db);
        assert!(open().is_err());
    }

    #[test]
    fn only_open_upgrades_the_exact_previous_schema_and_keeps_its_anchor() {
        let dir = Directory::new();
        let slot = Arc::new(Mutex::new(empty_seal()));
        let open = || Credentials::open(&dir.0, TestSlot(slot.clone(), true));
        let mut db = open().unwrap();
        let (client, record) = member(1, 2, 3);
        db.provision(client, &record).unwrap();
        let before = *slot.lock().unwrap();
        db.0.execute_batch("DROP TABLE removed_member; DROP TABLE credential_readmission")
            .unwrap();
        assert!(db.generation(client, None).is_err());
        drop(db);
        let db = open().unwrap();
        assert_eq!(db.generation(client, None).unwrap(), 1);
        assert_eq!(*slot.lock().unwrap(), before);
        db.0.execute_batch("DROP TABLE removed_member; DROP TABLE credential_readmission; DROP INDEX credential_reservation")
            .unwrap();
        drop(db);
        assert!(open().is_err());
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
    fn committed_removal_still_reports_success_when_the_login_expires() {
        let dir = Directory::new();
        let slot = Arc::new(Mutex::new(empty_seal()));
        let mut db = Credentials::open(&dir.0, TestSlot(slot, true)).unwrap();
        let (device, record) = member(1, 2, 3);
        db.provision(device, &record).unwrap();
        let checks = std::cell::Cell::new(0);
        db.remove_member(device.gateway, [2; 32], || {
            checks.set(checks.get() + 1);
            checks.get() <= 1
        })
        .unwrap();
        assert_eq!(checks.get(), 1);
        assert!(db.generation(device, None).is_err());
    }

    #[test]
    fn expiry_during_host_commit_refuses_the_login_but_keeps_the_ledger() {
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
        assert_eq!(seal(&db.0).unwrap(), *slot.lock().unwrap());
        // Every later login still works, also after a restart.
        drop(db);
        let mut db = open().unwrap();
        let next = db.generation(client, None).unwrap();
        assert_eq!(next, 2);
        db.replace(client, next, Some([5; 32]), || true).unwrap();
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
