//! Private, append-only admission decisions. A positive row records owner
//! approval, not proof of current access. Revocation is separate.
//! Use a dedicated, independently protected Anchor for this gateway only.
mod pins;
#[cfg(test)]
mod tests;
pub use pins::{Pins, Purpose, Surface};

use crate::{Error, Result, credentials::Anchor};
use rusqlite::{Connection, TransactionBehavior, params};
use std::path::Path;
use vis_codec::etag::Sha256;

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
        self.digest().finalize()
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

#[derive(Debug, Eq, PartialEq)]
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
    let mut schema = db.prepare("SELECT sql FROM main.sqlite_schema ORDER BY name")?;
    let mut schemas = schema.query_map([], |r| r.get::<_, String>(0))?;
    if schemas.next().transpose()?.as_deref() != Some(SCHEMA)
        || schemas.next().transpose()?.as_deref() != Some(pins::SCHEMA)
        || schemas.next().is_some()
    {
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
    pins::seal(db, digest.finalize())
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

fn available(db: &Connection, decision: &Decision, returning: bool) -> Result<bool> {
    Ok(!db.query_row(
        "SELECT EXISTS(SELECT 1 FROM admission WHERE invitation=?1 OR request=?4
         OR (outcome<>0 AND (human IN (?2,?3) OR client IN (?2,?3))
             AND NOT (?5 AND human=?2 AND client=?3)))
         OR (?5 AND NOT EXISTS(SELECT 1 FROM admission WHERE outcome<>0 AND human=?2 AND client=?3))",
        params![
            decision.invitation,
            decision.human,
            decision.client,
            decision.request,
            returning,
        ],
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
        // Preserve old decisions and their anchor. Never infer client pins from them.
        if tx.query_row("SELECT count(*) FROM main.sqlite_schema", [], |r| {
            r.get::<_, usize>(0)
        })? == 1
        {
            tx.execute_batch(pins::SCHEMA)?;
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

    /// Advisory only. The host can consider an exact historical pair only
    /// after confirming removal. Never authorize from a preflight result.
    pub fn available(&self, decision: &Decision, returning: bool) -> Result<bool> {
        let tx = self.db.unchecked_transaction()?;
        if decision.scope != self.scope || !self.anchor.current(seal(&tx, self.scope)?) {
            return Err(denied());
        }
        available(&tx, decision, returning)
    }

    pub fn decision(&self, invitation: Id) -> Result<Decision> {
        let tx = self.db.unchecked_transaction()?;
        if !self.anchor.current(seal(&tx, self.scope)?) {
            return Err(denied());
        }
        self.read_decision(&tx, invitation)
    }

    fn read_decision(&self, tx: &Connection, invitation: Id) -> Result<Decision> {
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
    pub fn decide(
        &mut self,
        d: &Decision,
        pins: Option<&Pins>,
        returning: bool,
        current: impl Fn() -> bool,
    ) -> Result<()> {
        let tx = self
            .db
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let prior = seal(&tx, self.scope)?;
        if d.scope != self.scope
            || d.human == self.scope.owner
            || !self.anchor.current(prior)
            || !available(&tx, d, returning)?
            || !current()
        {
            return Err(denied());
        }
        match (d.outcome, pins) {
            (Outcome::Declined, None) => {}
            (Outcome::Guest | Outcome::Member, Some(pins)) => pins.insert(&tx, d)?,
            _ => return Err(denied()),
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
