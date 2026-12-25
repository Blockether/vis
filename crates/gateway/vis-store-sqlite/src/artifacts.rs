//! Private Council snapshots, independent of session and turn lifetimes.
//! Only the host supplies the database directory and the complete reviewed key.
//! A digest alone neither identifies a publication nor authorizes a read.
use crate::{Error, Result};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};
use std::{num::NonZeroU64, path::Path};
use vis_codec::etag::sha256;

pub const MAX_BYTES: usize = 32 * 1024 * 1024;

/// Canonical scope IDs must include their namespace. Use the same verified
/// publisher and scope on ingest and read. Never take these from a file name.
#[derive(Clone, Copy)]
pub struct Revision<'a> {
    pub gateway: &'a str,
    pub publisher: &'a str,
    pub scope: &'a str,
    pub name: &'a str,
    pub revision: NonZeroU64,
    pub media_type: &'a str,
    pub digest: &'a [u8; 32],
    pub size: usize,
}

impl Revision<'_> {
    fn validate(self) -> Result<()> {
        if self.size > MAX_BYTES
            || i64::try_from(self.revision.get()).is_err()
            || [
                self.gateway,
                self.publisher,
                self.scope,
                self.name,
                self.media_type,
            ]
            .iter()
            .any(|id| {
                id.is_empty()
                    || id.len() > 256
                    || id.trim() != *id
                    || id.chars().any(char::is_control)
            })
        {
            return Err(Error::Invalid("Invalid artifact revision"));
        }
        Ok(())
    }

    fn verify(self, bytes: &[u8]) -> Result<()> {
        if bytes.len() != self.size || sha256(bytes) != *self.digest {
            return Err(Error::Invalid("Artifact content mismatch"));
        }
        Ok(())
    }
}

/// A verified host assignment. Incarnations increase per gateway, scope and
/// session ID. This ledger rejects rollback; it never grants access by itself.
#[derive(Clone, Copy)]
pub struct Assignment<'a> {
    pub scope: &'a str,
    pub session: &'a str,
    pub subject: &'a str,
    pub membership: NonZeroU64,
    pub incarnation: NonZeroU64,
}

impl std::fmt::Debug for Assignment<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Assignment").finish_non_exhaustive()
    }
}

pub struct Artifacts(Connection);

impl std::fmt::Debug for Artifacts {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Artifacts").finish_non_exhaustive()
    }
}

impl std::fmt::Debug for Revision<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Revision").finish_non_exhaustive()
    }
}

impl Artifacts {
    /// Use a host-owned private directory, not an upload or a session path.
    pub fn open(directory: &Path) -> Result<Self> {
        let db = crate::private::open(directory, "council-artifacts.sqlite")?;
        db.execute_batch("BEGIN IMMEDIATE;
            CREATE TABLE IF NOT EXISTS content (
                gateway TEXT NOT NULL, publisher TEXT NOT NULL, scope TEXT NOT NULL,
                digest BLOB NOT NULL CHECK(length(digest)=32), bytes BLOB NOT NULL,
                PRIMARY KEY(gateway,publisher,scope,digest)
            ) STRICT;
            CREATE TABLE IF NOT EXISTS revision (
                gateway TEXT NOT NULL, publisher TEXT NOT NULL, scope TEXT NOT NULL,
                name TEXT NOT NULL, revision INTEGER NOT NULL CHECK(revision>0),
                media_type TEXT NOT NULL, digest BLOB NOT NULL, size INTEGER NOT NULL CHECK(size>=0),
                PRIMARY KEY(gateway,publisher,scope,name,revision),
                FOREIGN KEY(gateway,publisher,scope,digest) REFERENCES content(gateway,publisher,scope,digest)
            ) STRICT;
            CREATE TABLE IF NOT EXISTS session_binding (
                gateway TEXT NOT NULL, scope TEXT NOT NULL, session_id TEXT NOT NULL,
                subject TEXT NOT NULL, membership INTEGER NOT NULL CHECK(membership>0),
                incarnation INTEGER NOT NULL CHECK(incarnation>0),
                active INTEGER NOT NULL CHECK(active IN (0,1)),
                PRIMARY KEY(gateway,scope,session_id)
            ) STRICT;
            COMMIT;")?;
        Ok(Self(db))
    }

    /// Record one complete gateway snapshot under the host's authority lock.
    /// Absence retires an assignment permanently, even across a restart.
    pub fn reconcile(&mut self, gateway: &str, assignments: &[Assignment<'_>]) -> Result<()> {
        let invalid = || Error::Invalid("Invalid artifact session assignment");
        let tx = self
            .0
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let mut seen = std::collections::BTreeSet::new();
        for row in assignments {
            if [gateway, row.scope, row.session, row.subject]
                .iter()
                .any(|id| {
                    id.is_empty()
                        || id.len() > 256
                        || id.trim() != *id
                        || id.chars().any(char::is_control)
                })
                || !seen.insert((row.scope, row.session))
            {
                return Err(invalid());
            }
            let changed = tx.execute("INSERT INTO session_binding
                (gateway,scope,session_id,subject,membership,incarnation,active) VALUES(?,?,?,?,?,?,1)
                ON CONFLICT(gateway,scope,session_id) DO UPDATE SET
                    subject=excluded.subject, membership=excluded.membership,
                    incarnation=excluded.incarnation, active=1
                WHERE excluded.incarnation>incarnation OR
                    (excluded.incarnation=incarnation AND active=1
                     AND excluded.subject=subject AND excluded.membership>=membership)",
                params![gateway,row.scope,row.session,row.subject,row.membership.get(),row.incarnation.get()])?;
            if changed != 1 {
                return Err(invalid());
            }
        }
        let mut retired = Vec::new();
        {
            let mut query = tx.prepare(
                "SELECT scope,session_id FROM session_binding WHERE gateway=? AND active=1",
            )?;
            let mut rows = query.query([gateway])?;
            while let Some(row) = rows.next()? {
                let scope: String = row.get(0)?;
                let session: String = row.get(1)?;
                if !seen.contains(&(scope.as_str(), session.as_str())) {
                    retired.push((scope, session));
                }
            }
        }
        for (scope, session) in retired {
            tx.execute(
                "UPDATE session_binding SET active=0 WHERE gateway=? AND scope=? AND session_id=?",
                params![gateway, scope, session],
            )?;
        }
        tx.commit()?;
        Ok(())
    }

    /// Only the immediate successor can commit. Do not expose whether a blob
    /// already existed. A failed insert rolls back both rows.
    pub fn insert(
        &mut self,
        r: Revision<'_>,
        bytes: &[u8],
        still_allowed: impl FnOnce() -> bool,
    ) -> Result<()> {
        r.validate()?;
        r.verify(bytes)?;
        let tx = self
            .0
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let head: u64 = tx.query_row(
            "SELECT coalesce(max(revision),0) FROM revision
            WHERE gateway=? AND publisher=? AND scope=? AND name=?",
            params![r.gateway, r.publisher, r.scope, r.name],
            |row| row.get(0),
        )?;
        if head.checked_add(1) != Some(r.revision.get()) {
            return Err(Error::Invalid("Artifact revision conflict"));
        }
        tx.execute(
            "INSERT INTO content(gateway,publisher,scope,digest,bytes) VALUES(?,?,?,?,?)
            ON CONFLICT(gateway,publisher,scope,digest) DO NOTHING",
            params![r.gateway, r.publisher, r.scope, r.digest, bytes],
        )?;
        // Check the stored bytes even on a dedup hit. Never repair an older
        // publication implicitly by replacing its content.
        let matches: bool = tx.query_row(
            "SELECT bytes=? FROM content WHERE gateway=? AND publisher=? AND scope=? AND digest=?",
            params![bytes, r.gateway, r.publisher, r.scope, r.digest],
            |row| row.get(0),
        )?;
        if !matches {
            return Err(Error::Invalid("Artifact content mismatch"));
        }
        let inserted = tx.execute("INSERT INTO revision(gateway,publisher,scope,name,revision,media_type,digest,size) VALUES(?,?,?,?,?,?,?,?)",
            params![r.gateway,r.publisher,r.scope,r.name,r.revision.get(),r.media_type,r.digest,r.size])?;
        if inserted != 1 {
            return Err(Error::Invalid("Artifact revision not stored"));
        }
        // Hashing and waiting for SQLite may outlast a grant.
        if !still_allowed() {
            return Err(Error::Invalid("Artifact access denied"));
        }
        tx.commit()?;
        Ok(())
    }

    /// Confirm only a pre-authorized list entry. Do not load its content.
    pub fn contains(&self, r: Revision<'_>) -> Result<bool> {
        r.validate()?;
        Ok(self.0.query_row(
            "SELECT EXISTS(SELECT 1 FROM revision WHERE gateway=? AND publisher=? AND scope=?
             AND name=? AND revision=? AND media_type=? AND digest=? AND size=?)",
            params![
                r.gateway,
                r.publisher,
                r.scope,
                r.name,
                r.revision.get(),
                r.media_type,
                r.digest,
                r.size
            ],
            |row| row.get(0),
        )?)
    }

    /// Require the full trusted descriptor, not a lookup by content hash.
    pub fn read(&self, r: Revision<'_>) -> Result<Option<Vec<u8>>> {
        r.validate()?;
        let bytes:Option<Vec<u8>>=self.0.query_row("SELECT c.bytes FROM revision r
            JOIN content c USING(gateway,publisher,scope,digest)
            WHERE r.gateway=? AND r.publisher=? AND r.scope=? AND r.name=?
            AND r.revision=? AND r.media_type=? AND r.digest=? AND r.size=? AND length(c.bytes)=r.size",
            params![r.gateway,r.publisher,r.scope,r.name,r.revision.get(),r.media_type,r.digest,r.size],|row|row.get(0)).optional()?;
        if let Some(data) = &bytes {
            r.verify(data)?;
        }
        Ok(bytes)
    }
}

#[cfg(test)]
mod tests;
