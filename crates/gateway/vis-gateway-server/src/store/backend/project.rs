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
pub(in crate::store) enum Right {
    Read,
    Write,
    Execute,
    Manage,
    Share,
}

/// A review pins this assignment generation, never a reusable authorization.
#[derive(Clone)]
pub(in crate::store) struct Pin(Arc<()>);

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
        self.rows.remove(&key);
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
            .ok_or_else(denied)?;
        Ok(Assignment { proof, row })
    }
}

struct Project {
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
