//! Pull the latest signed view on reconnect. No positive access cache.
//! Use private, trusted storage. Serialize dispatch and commit with access and
//! history changes. After backup restore, resync revision floors before use.
use rusqlite::{Connection, OptionalExtension, Result};
use std::path::Path;
use vis_crypto::{
    IdentityId,
    genesis::{
        history::{History, Journal},
        profile::View,
    },
};

/// Pin these from host state, never from a transport envelope. Access must
/// check current membership and revocation for this exact recipient and view.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct Scope {
    pub subject: IdentityId,
    pub recipient: IdentityId,
    pub view: [u8; 32],
}

/// Only these display fields and the proof cross the connection.
#[derive(Debug)]
pub struct Update {
    pub revision: u64,
    pub name: Option<String>,
    pub proof: Vec<u8>,
}

impl Update {
    fn valid(&self, scope: Scope, history: &History, journal: &impl Journal) -> bool {
        let view = View {
            id: scope.view,
            revision: self.revision,
            name: self.name.as_deref(),
        };
        scope.subject == history.id() && view.verify(history, journal, &self.proof).is_ok()
    }
}

/// Local address book. The owner is the authenticated local principal.
#[derive(Debug)]
pub struct Profiles {
    db: Connection,
    owner: IdentityId,
}

impl Profiles {
    pub fn open(path: &Path, owner: IdentityId) -> Result<Self> {
        if !path.is_absolute() {
            return Err(rusqlite::Error::InvalidPath(path.into()));
        }
        let db = Connection::open(path)?;
        db.execute_batch(
            "PRAGMA synchronous=FULL;
            CREATE TABLE IF NOT EXISTS profile_views(
                owner BLOB NOT NULL, subject BLOB NOT NULL, view BLOB NOT NULL,
                revision INTEGER NOT NULL, name TEXT, proof BLOB NOT NULL,
                PRIMARY KEY(owner,subject,view));
            CREATE TABLE IF NOT EXISTS profile_aliases(
                owner BLOB NOT NULL, subject BLOB NOT NULL, alias TEXT NOT NULL,
                PRIMARY KEY(owner,subject));",
        )?;
        Ok(Self { db, owner })
    }

    pub fn set_alias(&self, subject: IdentityId, alias: Option<&str>) -> Result<()> {
        let owner = self.owner.as_bytes().as_slice();
        let id = subject.as_bytes().as_slice();
        if let Some(text) = alias {
            self.db.execute(
                "INSERT OR REPLACE INTO profile_aliases VALUES(?1,?2,?3)",
                (owner, id, text),
            )?;
        } else {
            self.db.execute(
                "DELETE FROM profile_aliases WHERE owner=?1 AND subject=?2",
                (owner, id),
            )?;
        }
        Ok(())
    }

    pub fn alias(&self, subject: IdentityId) -> Result<Option<String>> {
        self.db
            .query_row(
                "SELECT alias FROM profile_aliases WHERE owner=?1 AND subject=?2",
                [
                    self.owner.as_bytes().as_slice(),
                    subject.as_bytes().as_slice(),
                ],
                |r| r.get(0),
            )
            .optional()
    }

    /// Publish locally or accept an incoming update. A signed clear retains
    /// the revision floor. Duplicate and conflicting revisions cannot replace it.
    pub fn accept(
        &self,
        scope: Scope,
        history: &History,
        journal: &impl Journal,
        update: &Update,
        mut allowed: impl FnMut(Scope) -> bool,
    ) -> Result<bool> {
        if self.owner != scope.recipient
            || !allowed(scope)
            || !update.valid(scope, history, journal)
            || !allowed(scope)
            || history.active(journal).is_none()
        {
            return Ok(false);
        }
        Ok(self.db.execute("INSERT INTO profile_views VALUES(?1,?2,?3,?4,?5,?6)
            ON CONFLICT(owner,subject,view) DO UPDATE SET revision=excluded.revision,name=excluded.name,proof=excluded.proof
            WHERE excluded.revision>profile_views.revision",
            (self.owner.as_bytes().as_slice(),scope.subject.as_bytes().as_slice(),scope.view.as_slice(),update.revision,&update.name,&update.proof))?==1)
    }

    /// Direct publication only. Re-run at dispatch rather than queuing a
    /// previously authorized response. A missing profile never blocks pairing.
    pub fn pull(
        &self,
        scope: Scope,
        history: &History,
        journal: &impl Journal,
        after: u64,
        allowed: impl FnMut(Scope) -> bool,
    ) -> Result<Option<Update>> {
        if self.owner != scope.subject {
            return Ok(None);
        }
        self.read(scope, history, journal, after, allowed)
    }

    /// Display a received view only while the recipient still has access.
    pub fn cached(
        &self,
        scope: Scope,
        history: &History,
        journal: &impl Journal,
        allowed: impl FnMut(Scope) -> bool,
    ) -> Result<Option<Update>> {
        if self.owner != scope.recipient {
            return Ok(None);
        }
        self.read(scope, history, journal, 0, allowed)
    }

    fn read(
        &self,
        scope: Scope,
        history: &History,
        journal: &impl Journal,
        after: u64,
        mut allowed: impl FnMut(Scope) -> bool,
    ) -> Result<Option<Update>> {
        if !allowed(scope) {
            return Ok(None);
        }
        let row=self.db.query_row("SELECT revision,name,proof FROM profile_views WHERE owner=?1 AND subject=?2 AND view=?3",
            [self.owner.as_bytes().as_slice(),scope.subject.as_bytes().as_slice(),scope.view.as_slice()],
            |r|Ok(Update{revision:r.get(0)?,name:r.get(1)?,proof:r.get(2)?})).optional()?;
        Ok(row.filter(|u| {
            u.revision > after
                && u.valid(scope, history, journal)
                && allowed(scope)
                && history.active(journal).is_some()
        }))
    }
}
