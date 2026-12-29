//! Immutable registration snapshots. Not a credential or a live grant.
use super::{Connection, Decision, Id, Ledger, Result, Sha256, denied, params};
use rusqlite::OptionalExtension;
use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;

pub(super) const SCHEMA: &str = "CREATE TABLE registration(
    invitation BLOB PRIMARY KEY, pins BLOB NOT NULL
) STRICT, WITHOUT ROWID";

#[derive(Debug, Eq, PartialEq, Serialize, Deserialize)]
pub enum Surface {
    Browser,
    Native,
    Tui,
}
#[derive(Debug, Eq, PartialEq, Serialize, Deserialize)]
pub enum Purpose {
    Interactive,
    Automation,
    Service,
}

#[derive(Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct Pins {
    pub surface: Surface,
    pub purpose: Purpose,
    pub gateway_epoch: u64,
    pub human_epoch: u64,
    pub client_epoch: u64,
    pub client_head: Id,
    pub components: Vec<(Id, Id)>,
}

// A separate domain keeps an empty registration set compatible with old anchors.
pub(super) fn seal(db: &Connection, decisions: Id) -> Result<Id> {
    let mut query = db.prepare("SELECT invitation,pins FROM registration ORDER BY invitation")?;
    let mut rows = query.query([])?;
    let mut state = None;
    while let Some(row) = rows.next()? {
        let digest = state.get_or_insert_with(|| {
            Sha256::new()
                .chain_update(b"vis:admission:registrations\0")
                .chain_update(decisions)
        });
        digest.update(row.get::<_, Id>(0)?);
        digest.update(Sha256::digest(
            row.get_ref(1)?.as_blob().map_err(|_| denied())?,
        ));
    }
    Ok(state.map_or(decisions, |digest| digest.finalize()))
}

impl Pins {
    fn decode(bytes: &[u8]) -> Result<Self> {
        serde_json::from_slice(bytes).map_err(|_| denied())
    }

    pub(super) fn insert(&self, tx: &Connection, d: &Decision) -> Result<()> {
        let identities = [d.scope.gateway, d.human, d.client];
        let keys: BTreeMap<_, _> = self.components.iter().copied().collect();
        if identities.contains(&d.scope.owner)
            || d.human == d.client
            || d.scope.gateway == d.human
            || d.scope.gateway == d.client
            || keys.len() != self.components.len()
            || keys.values().any(|id| !identities.contains(id))
            || identities
                .iter()
                .any(|id| keys.values().filter(|v| *v == id).count() < 4)
        {
            return Err(denied());
        }
        // Missing historical ownership is not permission to reuse a component.
        let mut query = tx.prepare(
            "SELECT pins,human,client FROM admission LEFT JOIN registration USING(invitation) WHERE outcome<>0",
        )?;
        let mut rows = query.query([])?;
        while let Some(row) = rows.next()? {
            let prior = Self::decode(row.get_ref(0)?.as_blob().map_err(|_| denied())?)?;
            let same_pair = row.get::<_, Id>(1)? == d.human && row.get::<_, Id>(2)? == d.client;
            if same_pair && prior != *self {
                return Err(denied());
            }
            if prior
                .components
                .iter()
                .any(|(key, owner)| keys.get(key).is_some_and(|id| id != owner))
            {
                return Err(denied());
            }
        }
        let bytes = vis_codec::json::to_vec(self).map_err(|_| denied())?;
        if tx.execute(
            "INSERT INTO registration VALUES(?,?)",
            params![d.invitation, bytes],
        )? != 1
        {
            return Err(denied());
        }
        Ok(())
    }
}

impl Ledger {
    /// A legacy approval without pins is an error, never a new or trusted client.
    pub fn registration(&self, invitation: Id) -> Result<Option<(Decision, Pins)>> {
        let tx = self.db.unchecked_transaction()?;
        if !self.anchor.current(super::seal(&tx, self.scope)?) {
            return Err(denied());
        }
        let row = tx
            .query_row(
                "SELECT invitation,pins FROM admission LEFT JOIN registration USING(invitation)
            WHERE invitation=? AND outcome<>0",
                [invitation],
                |r| Ok((r.get::<_, Id>(0)?, r.get::<_, Vec<u8>>(1)?)),
            )
            .optional()?;
        row.map(|(id, bytes)| Ok((self.read_decision(&tx, id)?, Pins::decode(&bytes)?)))
            .transpose()
    }

    /// Every approval in one anchored snapshot. One approval without pins fails
    /// the whole read. An approval is not proof of current membership.
    pub fn registrations(&self) -> Result<Vec<(Decision, Pins)>> {
        let tx = self.db.unchecked_transaction()?;
        if !self.anchor.current(super::seal(&tx, self.scope)?) {
            return Err(denied());
        }
        let mut query = tx.prepare(
            "SELECT invitation,pins FROM admission LEFT JOIN registration USING(invitation)
            WHERE outcome<>0 ORDER BY invitation",
        )?;
        let mut rows = query.query([])?;
        let mut all = Vec::new();
        while let Some(row) = rows.next()? {
            let pins = Pins::decode(row.get_ref(1)?.as_blob().map_err(|_| denied())?)?;
            all.push((self.read_decision(&tx, row.get(0)?)?, pins));
        }
        Ok(all)
    }
}
