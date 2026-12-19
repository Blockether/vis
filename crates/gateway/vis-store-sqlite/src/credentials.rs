//! Private, per-client credential state. Never store bearer values. The host
//! serializes this store with enrollment and identity changes. A mismatch
//! requires trusted host reconciliation, never automatic recovery.
use crate::{Error, Result};
use rusqlite::{Connection, TransactionBehavior, params};
use sha2::{Digest, Sha256};
use std::path::Path;

/// One trusted slot per ledger, outside the backup domain. Provision with
/// `empty_seal` only at installation. Missing or uncertain state must deny.
/// Hold the host lock through the operation and dispatch. Advance must compare
/// and swap durably before returning true. Never reset from the database.
pub trait Anchor {
    fn current(&self, expected: [u8; 32]) -> bool;
    fn advance(&mut self, expected: [u8; 32], next: [u8; 32]) -> bool;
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
        for col in 0..3 {
            hash.update(row.get::<_, [u8; 32]>(col)?);
        }
        hash.update(row.get::<_, u64>(3)?.to_be_bytes());
        let digest = row.get::<_, Option<[u8; 32]>>(4)?;
        hash.update([u8::from(digest.is_some()), row.get::<_, u8>(5)?]);
        hash.update(digest.unwrap_or_default());
    }
    Ok(hash.finalize().into())
}

fn verify(db: &Connection, anchor: &dyn Anchor) -> Result<[u8; 32]> {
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

fn denied() -> Error {
    Error::Invalid("Credential unavailable")
}

impl Credentials {
    pub fn open(dir: &Path, anchor: impl Anchor + 'static) -> Result<Self> {
        let db = crate::private::open(dir, "client-credentials.sqlite")?;
        db.execute_batch("CREATE TABLE IF NOT EXISTS credential (
            gateway BLOB NOT NULL, client BLOB NOT NULL, approval BLOB NOT NULL,
            generation INTEGER NOT NULL DEFAULT 1 CHECK(generation>0),
            digest BLOB CHECK(length(digest)=32), revoked INTEGER NOT NULL DEFAULT 0 CHECK(revoked IN (0,1)),
            PRIMARY KEY(gateway,client)
        ) STRICT;")?;
        verify(&db, &anchor)?;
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

    /// Only after new enrollment. Never auto-provision on login or restart.
    pub fn provision(&mut self, c: Client) -> Result<()> {
        self.write(
            |tx| {
                tx.execute(
                    "INSERT INTO credential(gateway,client,approval) VALUES(?,?,?)",
                    params![c.gateway, c.client, c.approval],
                )
            },
            || true,
        )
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
    use std::{cell::Cell, rc::Rc};

    struct TestSlot(Rc<Cell<[u8; 32]>>, bool);

    impl Anchor for TestSlot {
        fn current(&self, expected: [u8; 32]) -> bool {
            self.0.get() == expected
        }
        fn advance(&mut self, expected: [u8; 32], next: [u8; 32]) -> bool {
            assert!(self.current(expected));
            self.0.set(next);
            self.1
        }
    }

    #[test]
    fn expiry_during_host_commit_fences_the_uncommitted_ledger() {
        let dir = Directory::new();
        let slot = Rc::new(Cell::new(empty_seal()));
        let open = || Credentials::open(&dir.0, TestSlot(slot.clone(), true));
        let mut db = open().unwrap();
        let client = Client {
            gateway: [1; 32],
            client: [2; 32],
            approval: [3; 32],
        };
        db.provision(client).unwrap();
        let before = slot.get();
        assert!(
            db.replace(client, 1, Some([4; 32]), || slot.get() == before)
                .is_err()
        );
        assert_ne!(before, slot.get());
        assert_eq!(seal(&db.0).unwrap(), before);
        assert!(db.generation(client, None).is_err());
        drop(db);
        assert!(open().is_err());
    }

    #[test]
    fn uncertain_host_commit_fences_live_and_reopened_store() {
        let dir = Directory::new();
        let slot = Rc::new(Cell::new(empty_seal()));
        let open = || Credentials::open(&dir.0, TestSlot(slot.clone(), false));
        let mut db = open().unwrap();
        let client = Client {
            gateway: [1; 32],
            client: [2; 32],
            approval: [3; 32],
        };
        assert!(db.provision(client).is_err());
        assert_ne!(slot.get(), empty_seal());
        assert!(db.provision(client).is_err());
        drop(db);
        assert!(open().is_err());
    }
}
