//! Host-owned project assignments. Keep them under the authority lock and
//! replace rights on every policy change. No path, session or history access.
#[cfg(any(target_os = "macos", target_os = "linux"))]
pub(in crate::store) mod execution;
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

impl Pin {
    fn fresh() -> Self {
        Self(Arc::new(()))
    }
}

/// Owned by the single store worker, never supplied by a publication caller.
/// Only trusted host decisions may replace rows. Restart starts empty.
pub(in crate::store) struct Projects {
    gateway: String,
    rows: HashMap<(IdentityId, String), Project>,
    /// Recipient revision, kept after a row is removed. A manager decision
    /// names the revision it was prepared against; any host or peer change
    /// to that recipient makes it stale.
    revisions: HashMap<(IdentityId, String), u64>,
}

impl Projects {
    pub(in crate::store) fn new(gateway: &str) -> Self {
        Self {
            gateway: gateway.into(),
            rows: HashMap::new(),
            revisions: HashMap::new(),
        }
    }

    fn revision(&self, key: &(IdentityId, String)) -> u64 {
        self.revisions.get(key).copied().unwrap_or(0)
    }

    fn bump(&mut self, key: (IdentityId, String)) -> Result<()> {
        let revision = self.revisions.entry(key).or_default();
        *revision = revision.checked_add(1).ok_or_else(denied)?;
        Ok(())
    }

    /// The revision a manager must name for a decision on this recipient.
    /// Only a live Manage holder may read it; it grants nothing by itself.
    pub(in crate::store) fn recipient_revision(
        &self,
        proof: &Interactive<'_>,
        target: HumanId,
        project: &str,
    ) -> Result<u64> {
        let manager = self.resolve(proof, project)?;
        manager.deadline(&manager.row.generation, Right::Manage)?;
        Ok(self.revision(&(target.id(), project.to_owned())))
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
        // Every host decision changes this recipient's revision, so decisions
        // prepared against the old recipient become stale.
        self.bump(key.clone())?;
        // Delegation is one level deep. Rotate all grants from this mandate,
        // including on a failed replacement or a same-rights renewal. A new
        // pin already rejects this manager's queued edits. Removed delegated
        // rows change revision too, so peer decisions on them are stale.
        let removed = self.rows.remove(&key);
        if removed
            .as_ref()
            .is_some_and(|row| row.rights.contains_key(&Right::Manage))
        {
            let mut stale = Vec::new();
            self.rows.retain(|(id, project), row| {
                let drop = project == &key.1 && row.issuer == Some(human.id());
                if drop {
                    stale.push((*id, project.clone()));
                }
                !drop
            });
            for key in stale {
                self.bump(key)?;
            }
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
        let generation = Pin::fresh();
        if !next.is_empty() {
            self.rows.insert(
                key,
                Project {
                    #[cfg(any(target_os = "macos", target_os = "linux"))]
                    lifetime: execution::Lifetime::new(),
                    pending: next.contains_key(&Right::Manage),
                    issuer: None,
                    generation: generation.clone(),
                    rights: next,
                },
            );
        }
        Ok(generation)
    }

    /// Capture the recipient revision under the same lock as acceptance.
    pub(in crate::store) fn accept_for(
        &mut self,
        proof: &Interactive<'_>,
        project: &str,
        offer: &Pin,
        recipient: HumanId,
    ) -> Result<(Pin, u64)> {
        if recipient.id() == proof.target().human {
            return Err(denied());
        }
        let revision = self.revision(&(recipient.id(), project.to_owned()));
        let mandate = self.accept(proof, project, offer)?;
        Ok((mandate, revision))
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
        if !row.pending
            || !Arc::ptr_eq(&row.generation.0, &offer.0)
            || !row
                .rights
                .get(&Right::Manage)
                .is_some_and(|&end| row.current(end))
            || !proof.current()
        {
            return Err(denied());
        }
        row.generation = Pin::fresh();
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
        revision: u64,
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
        let earliest = next.values().copied().fold(limit, u64::min);
        if !manager.row.current(earliest) || !proof.current() {
            return Err(denied());
        }
        // Bind the decision to the recipient revision it was prepared against.
        // Any earlier host or peer edit, including a withdrawal that left no
        // row, makes it stale. A failed proposal consumes nothing.
        if self.revision(&key) != revision {
            return Err(denied());
        }
        #[cfg(any(target_os = "macos", target_os = "linux"))]
        let lifetime = manager.row.lifetime.delegated();
        self.bump(key.clone())?;
        let generation = Pin::fresh();
        if next.is_empty() {
            self.rows.remove(&key);
        } else {
            self.rows.insert(
                key,
                Project {
                    #[cfg(any(target_os = "macos", target_os = "linux"))]
                    lifetime,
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
    #[cfg(any(target_os = "macos", target_os = "linux"))]
    lifetime: execution::Lifetime,
    pending: bool,
    issuer: Option<IdentityId>,
    generation: Pin,
    rights: BTreeMap<Right, u64>,
}

impl Project {
    fn current(&self, until: u64) -> bool {
        #[cfg(any(target_os = "macos", target_os = "linux"))]
        {
            self.lifetime.current(until)
        }
        #[cfg(not(any(target_os = "macos", target_os = "linux")))]
        {
            let now = crate::server::wall_ms();
            now != 0 && now < until
        }
    }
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
    pub(in crate::store) fn read_pin(&self) -> Result<Pin> {
        self.deadline(&self.row.generation, Right::Read)?;
        Ok(self.row.generation.clone())
    }

    pub(in crate::store) fn current(&self, pin: &Pin) -> bool {
        Arc::ptr_eq(&pin.0, &self.row.generation.0)
    }

    pub(in crate::store) fn deadline(&self, pin: &Pin, right: Right) -> Result<u64> {
        let until = self.row.rights.get(&right).copied().ok_or_else(denied)?;
        if !self.current(pin) || !self.row.current(until) || !self.proof.current() {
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
