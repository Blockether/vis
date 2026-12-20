//! Private, append-only admission decisions. A positive row is the initial
//! membership grant, not proof of current access. Revocation is separate.
//! Use a dedicated, independently protected Anchor for this gateway only.
#[cfg(test)]
mod tests;

use crate::{Error, Result, credentials::Anchor};
use rusqlite::{Connection, TransactionBehavior, params};
use sha2::{Digest, Sha256};
use std::path::Path;

type Id = [u8; 32];
const SCHEMA: &str = "CREATE TABLE admission(
    invitation BLOB PRIMARY KEY, request BLOB NOT NULL, human BLOB NOT NULL,
    client BLOB NOT NULL, outcome INTEGER NOT NULL CHECK(outcome BETWEEN 0 AND 2)
) STRICT, WITHOUT ROWID";

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct Scope {
    pub gateway: Id,
    pub owner: Id,
}

impl Scope {
    fn digest(self) -> Sha256 {
        Sha256::new()
            .chain_update(b"vis:admission\0")
            .chain_update(self.gateway)
            .chain_update(self.owner)
    }

    /// Provision once, never on a missing ledger or failed open.
    pub fn empty_seal(self) -> Id {
        self.digest().finalize().into()
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Outcome {
    Declined,
    Guest,
    Member,
}

impl Outcome {
    fn code(self) -> u8 {
        match self {
            Self::Declined => 0,
            Self::Guest => 1,
            Self::Member => 2,
        }
    }
}

#[derive(Debug)]
pub struct Decision {
    pub scope: Scope,
    pub invitation: Id,
    pub request: Id,
    pub human: Id,
    pub client: Id,
    pub outcome: Outcome,
}

fn denied() -> Error {
    Error::Invalid("Admission unavailable")
}

fn seal(db: &Connection, scope: Scope) -> Result<Id> {
    let schema = db.query_row("SELECT count(*),sql FROM main.sqlite_schema", [], |r| {
        Ok((r.get::<_, usize>(0)?, r.get::<_, String>(1)?))
    })?;
    if schema.0 != 1 || schema.1 != SCHEMA {
        return Err(denied());
    }
    let mut digest = scope.digest();
    let mut query = db.prepare(
        "SELECT invitation,request,human,client,outcome FROM admission ORDER BY invitation",
    )?;
    let mut rows = query.query([])?;
    while let Some(row) = rows.next()? {
        for col in 0..4 {
            digest.update(row.get::<_, Id>(col)?);
        }
        digest.update([row.get::<_, u8>(4)?]);
    }
    Ok(digest.finalize().into())
}

pub struct Ledger {
    db: Connection,
    scope: Scope,
    anchor: Box<dyn Anchor>,
}

impl std::fmt::Debug for Ledger {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Ledger(..)")
    }
}

fn available(db: &Connection, decision: &Decision) -> Result<bool> {
    Ok(!db.query_row(
        "SELECT EXISTS(SELECT 1 FROM admission WHERE invitation=?1
         OR (outcome<>0 AND (human=?2 OR client=?3)))",
        params![decision.invitation, decision.human, decision.client],
        |r| r.get::<_, bool>(0),
    )?)
}

impl Ledger {
    pub fn open(dir: &Path, scope: Scope, anchor: impl Anchor + 'static) -> Result<Self> {
        let mut db = crate::private::open(dir, "admission.sqlite")?;
        let tx = db.transaction_with_behavior(TransactionBehavior::Immediate)?;
        if !tx.query_row("SELECT EXISTS(SELECT 1 FROM main.sqlite_schema)", [], |r| {
            r.get::<_, bool>(0)
        })? {
            tx.execute_batch(SCHEMA)?;
        }
        if !anchor.current(seal(&tx, scope)?) {
            return Err(denied());
        }
        tx.commit()?;
        Ok(Self {
            db,
            scope,
            anchor: Box::new(anchor),
        })
    }

    /// Advisory only. Never authorize from a preflight result.
    pub fn available(&self, decision: &Decision) -> Result<bool> {
        let tx = self.db.unchecked_transaction()?;
        if decision.scope != self.scope || !self.anchor.current(seal(&tx, self.scope)?) {
            return Err(denied());
        }
        available(&tx, decision)
    }

    pub fn decision(&self, invitation: Id) -> Result<Decision> {
        let tx = self.db.unchecked_transaction()?;
        if !self.anchor.current(seal(&tx, self.scope)?) {
            return Err(denied());
        }
        let (request, human, client, code) = tx.query_row(
            "SELECT request,human,client,outcome FROM admission WHERE invitation=?",
            [invitation],
            |r| Ok((r.get(0)?, r.get(1)?, r.get(2)?, r.get::<_, u8>(3)?)),
        )?;
        let outcome = match code {
            0 => Outcome::Declined,
            1 => Outcome::Guest,
            2 => Outcome::Member,
            _ => return Err(denied()),
        };
        Ok(Decision {
            scope: self.scope,
            invitation,
            request,
            human,
            client,
            outcome,
        })
    }

    /// Serialize the authority check with consumption. The host holds the
    /// membership and journal lock throughout. A crash after CAS fences the
    /// previous SQLite state, never restore its old anchor.
    pub fn decide(&mut self, d: &Decision, current: impl Fn() -> bool) -> Result<()> {
        let tx = self
            .db
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let prior = seal(&tx, self.scope)?;
        if d.scope != self.scope
            || d.human == self.scope.owner
            || !self.anchor.current(prior)
            || !available(&tx, d)?
            || !current()
        {
            return Err(denied());
        }
        if tx.execute(
            "INSERT INTO admission VALUES(?,?,?,?,?)",
            params![d.invitation, d.request, d.human, d.client, d.outcome.code()],
        )? != 1
        {
            return Err(denied());
        }
        let next = seal(&tx, self.scope)?;
        if !current() || !self.anchor.advance(prior, next) || !current() {
            return Err(denied());
        }
        tx.commit()?;
        Ok(())
    }
}
