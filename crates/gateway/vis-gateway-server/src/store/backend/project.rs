//! Host-owned project assignments. Keep them under the authority lock and
//! replace rights on every policy change. No path, session or history access.
use crate::client_proof::authority::Interactive;
use std::{
    collections::{BTreeMap, HashMap},
    sync::Arc,
};
use vis_crypto::{IdentityId, genesis::HumanId};
use vis_store::{Error, Result};

#[derive(Clone, Copy, Eq, Ord, PartialEq, PartialOrd)]
pub(crate) enum Right {
    Read,
    Write,
    Execute,
    Manage,
    Share,
}

/// A review pins this assignment generation, never a reusable authorization.
#[derive(Clone)]
pub(crate) struct Pin(Arc<()>);

/// Owned by the single store worker, never supplied by a publication caller.
/// Only trusted host decisions may replace rows. Restart starts empty.
pub(in crate::store) struct Projects {
    gateway: String,
    rows: HashMap<(IdentityId, String), Project>,
}

impl Projects {
    pub(in crate::store) fn new(gateway: &str) -> Self {
        Self {
            gateway: gateway.into(),
            rows: HashMap::new(),
        }
    }

    /// Remove first: a duplicate right or empty replacement revokes the old pin.
    pub(in crate::store) fn replace(
        &mut self,
        human: HumanId,
        project: &str,
        rights: &[(Right, u64)],
    ) -> Result<Pin> {
        if !vis_codec::id::is_uuid(project) {
            return Err(denied());
        }
        // Revoke across UUID spellings. Only canonical IDs may grant access:
        // never translate a grant to another case-sensitive store key.
        let key = (human.id(), project.to_ascii_lowercase());
        // Delegation is one level deep. Rotate all grants from this mandate,
        // including on a failed replacement or a same-rights renewal.
        if self
            .rows
            .remove(&key)
            .is_some_and(|row| row.rights.contains_key(&Right::Manage))
        {
            self.rows
                .retain(|(_, id), row| id != &key.1 || row.issuer != Some(human.id()));
        }
        if !rights.is_empty() && key.1 != project {
            return Err(denied());
        }
        let mut next = BTreeMap::new();
        for &(right, until) in rights {
            if next.insert(right, until).is_some() {
                return Err(denied());
            }
        }
        let generation = Pin(Arc::new(()));
        if !next.is_empty() {
            self.rows.insert(
                key,
                Project {
                    pending: next.contains_key(&Right::Manage),
                    issuer: None,
                    generation: generation.clone(),
                    rights: next,
                },
            );
        }
        Ok(generation)
    }

    /// Only the designated human can activate this exact host decision.
    /// Rotate the pin so reviews made before acceptance cannot authorize use.
    pub(in crate::store) fn accept(
        &mut self,
        proof: &Interactive<'_>,
        project: &str,
        offer: &Pin,
    ) -> Result<Pin> {
        let target = proof.target();
        if super::council::identity(target.gateway) != self.gateway {
            return Err(denied());
        }
        let row = self
            .rows
            .get_mut(&(target.human, project.to_owned()))
            .ok_or_else(denied)?;
        let now = crate::server::wall_ms();
        if !row.pending
            || !Arc::ptr_eq(&row.generation.0, &offer.0)
            || now == 0
            || !row.rights.get(&Right::Manage).is_some_and(|&end| now < end)
            || !proof.current()
        {
            return Err(denied());
        }
        row.generation = Pin(Arc::new(()));
        row.pending = false;
        Ok(row.generation.clone())
    }

    /// Only direct host assignments can delegate. A manager may withdraw an
    /// existing grant even after Share expires, but cannot edit a peer's row.
    pub(in crate::store) fn manage(
        &mut self,
        proof: &Interactive<'_>,
        target: HumanId,
        project: &str,
        pin: &Pin,
        rights: &[(Right, u64)],
    ) -> Result<Pin> {
        let actor = proof.target().human;
        let key = (target.id(), project.to_ascii_lowercase());
        if actor == target.id()
            || (!rights.is_empty() && key.1 != project)
            || self
                .rows
                .get(&key)
                .is_some_and(|row| row.issuer != Some(actor))
        {
            return Err(denied());
        }
        let manager = self.resolve(proof, &key.1)?;
        // A queued decision cannot borrow a later mandate, even on renewal.
        let mut limit = manager.deadline(pin, Right::Manage)?;
        let mut next = BTreeMap::new();
        if !rights.is_empty() {
            limit = limit.min(manager.deadline(pin, Right::Share)?);
            for &(right, until) in rights {
                if right == Right::Manage
                    || until > limit.min(manager.deadline(pin, right)?)
                    || next.insert(right, until).is_some()
                {
                    return Err(denied());
                }
            }
        }
        // Validate the entire proposal before changing the recipient's row.
        let now = crate::server::wall_ms();
        if !proof.current() || now == 0 || now >= limit || next.values().any(|&end| end <= now) {
            return Err(denied());
        }
        let generation = Pin(Arc::new(()));
        if next.is_empty() {
            self.rows.remove(&key);
        } else {
            self.rows.insert(
                key,
                Project {
                    pending: false,
                    issuer: Some(actor),
                    generation: generation.clone(),
                    rights: next,
                },
            );
        }
        Ok(generation)
    }

    pub(in crate::store) fn resolve<'a>(
        &'a self,
        proof: &'a Interactive<'_>,
        project: &str,
    ) -> Result<Assignment<'a>> {
        let target = proof.target();
        if !proof.current()
            || super::council::identity(target.gateway) != self.gateway
            || !vis_codec::id::is_uuid(project)
            || project.bytes().any(|b| b.is_ascii_uppercase())
        {
            return Err(denied());
        }
        let row = self
            .rows
            .get(&(target.human, project.to_owned()))
            .filter(|row| !row.pending)
            .ok_or_else(denied)?;
        Ok(Assignment { proof, row })
    }
}

struct Project {
    pending: bool,
    issuer: Option<IdentityId>,
    generation: Pin,
    rights: BTreeMap<Right, u64>,
}

/// The borrow prevents a grant replacement until commit or delivery.
pub(in crate::store) struct Assignment<'a> {
    proof: &'a Interactive<'a>,
    row: &'a Project,
}

fn denied() -> Error {
    Error::Invalid("Project access denied")
}

impl Assignment<'_> {
    pub(in crate::store) fn current(&self, pin: &Pin) -> bool {
        Arc::ptr_eq(&pin.0, &self.row.generation.0)
    }

    pub(in crate::store) fn deadline(&self, pin: &Pin, right: Right) -> Result<u64> {
        let now = crate::server::wall_ms();
        let until = self.row.rights.get(&right).copied().ok_or_else(denied)?;
        if !self.proof.current() || !self.current(pin) || now == 0 || now >= until {
            return Err(denied());
        }
        Ok(until)
    }

    pub(in crate::store) fn publication(&self, pin: &Pin) -> Result<u64> {
        Ok(self
            .deadline(pin, Right::Read)?
            .min(self.deadline(pin, Right::Share)?))
    }
}
