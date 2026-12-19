//! Private, per-client credential state. Never store bearer values. The host
//! serializes this store with enrollment and identity changes. Do not recover
//! this file from backups without invalidating the old credentials first.
use crate::{Error, Result};
use rusqlite::{Connection, TransactionBehavior, params};
use std::path::Path;

pub struct Credentials(Connection);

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
    pub fn open(dir: &Path) -> Result<Self> {
        let db = crate::private::open(dir, "client-credentials.sqlite")?;
        db.execute_batch("CREATE TABLE IF NOT EXISTS credential (
            gateway BLOB NOT NULL, client BLOB NOT NULL, approval BLOB NOT NULL,
            generation INTEGER NOT NULL DEFAULT 1 CHECK(generation>0),
            digest BLOB CHECK(length(digest)=32), revoked INTEGER NOT NULL DEFAULT 0 CHECK(revoked IN (0,1)),
            PRIMARY KEY(gateway,client)
        ) STRICT;")?;
        Ok(Self(db))
    }

    /// Only after new enrollment. Never auto-provision on login or restart.
    pub fn provision(&mut self, c: Client) -> Result<()> {
        self.0.execute(
            "INSERT INTO credential(gateway,client,approval) VALUES(?,?,?)",
            params![c.gateway, c.client, c.approval],
        )?;
        Ok(())
    }

    /// A missing digest selects the generation for a fresh proof, not access.
    pub fn generation(&self, c: Client, digest: Option<[u8; 32]>) -> Result<u64> {
        Ok(self.0.query_row(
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
        fresh: impl FnOnce() -> bool,
    ) -> Result<()> {
        let tx = self
            .0
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        if tx.execute(
            "UPDATE credential SET generation=generation+1,digest=?
            WHERE gateway=? AND client=? AND approval=? AND generation=? AND revoked=0",
            params![digest, c.gateway, c.client, c.approval, expected],
        )? != 1
            || !fresh()
        {
            return Err(denied());
        }
        tx.commit()?;
        Ok(())
    }

    /// Host-authorized revocation does not require the lost key to be live.
    pub fn revoke(&mut self, c: Client) -> Result<()> {
        if self.0.execute(
            "UPDATE credential SET revoked=1,digest=NULL WHERE gateway=? AND client=? AND approval=?",
            params![c.gateway,c.client,c.approval],
        )? != 1 {
            return Err(denied());
        }
        Ok(())
    }
}
