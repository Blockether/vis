//! One host-owned project assignment. Keep it under the authority lock and
//! replace rights on every policy change. No path, session or history access.
use crate::client_proof::authority::Interactive;
use std::{collections::BTreeMap, sync::Arc};
use vis_crypto::{
    IdentityId,
    genesis::{Genesis, HumanId, Kind},
};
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

pub(in crate::store) struct Project {
    gateway: IdentityId,
    human: HumanId,
    project: String,
    generation: Pin,
    rights: BTreeMap<Right, u64>,
}

fn denied() -> Error {
    Error::Invalid("Project access denied")
}

impl Project {
    pub(in crate::store) fn new(host: &Genesis, human: HumanId, project: &str) -> Result<Self> {
        if host.kind() != Kind::Gateway || !vis_codec::id::is_uuid(project) {
            return Err(denied());
        }
        Ok(Self {
            gateway: host.id(),
            human,
            project: project.into(),
            generation: Pin(Arc::new(())),
            rights: BTreeMap::new(),
        })
    }

    /// Empty or malformed replacement leaves no prior authority.
    pub(in crate::store) fn replace(&mut self, rights: &[(Right, u64)]) -> Result<()> {
        self.generation = Pin(Arc::new(()));
        self.rights.clear();
        for &(right, until) in rights {
            if self.rights.insert(right, until).is_some() {
                self.rights.clear();
                return Err(denied());
            }
        }
        Ok(())
    }

    pub(in crate::store) fn pin(&self) -> Pin {
        self.generation.clone()
    }

    pub(in crate::store) fn current(&self, pin: &Pin) -> bool {
        Arc::ptr_eq(&pin.0, &self.generation.0)
    }

    /// The caller holds this borrow through the operation and checks the deadline
    /// at delivery or commit. A project ID or a pin alone grants nothing.
    pub(in crate::store) fn deadline(
        &self,
        proof: &Interactive<'_>,
        project: &str,
        pin: &Pin,
        right: Right,
    ) -> Result<u64> {
        let target = proof.target();
        let now = crate::server::wall_ms();
        let until = self.rights.get(&right).copied().ok_or_else(denied)?;
        if !proof.current()
            || target.gateway != self.gateway
            || target.human != self.human.id()
            || self.project != project
            || !self.current(pin)
            || now == 0
            || now >= until
        {
            return Err(denied());
        }
        Ok(until)
    }

    pub(in crate::store) fn publication(&self, proof: &Interactive<'_>, pin: &Pin) -> Result<u64> {
        let read = self.deadline(proof, &self.project, pin, Right::Read)?;
        let share = self.deadline(proof, &self.project, pin, Right::Share)?;
        Ok(read.min(share))
    }
}
