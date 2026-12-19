//! Host-only rehearsal against a frozen home. Never issue a runtime grant.
use super::super::{ActivationHost, Startup, StoragePlan};
use super::{Activation, Conflict, Installation, Migration, StoreError};
use crate::client_proof::{
    authority::Authority,
    credentials::Approved,
    enrollment::{ClientPurpose, Parties, Target},
};
use vis_crypto::jws::Invalid;
use vis_store_sqlite::ownership::Owner;

struct Probe<'a> {
    source: &'a Migration<'a>,
    target: Target,
    session: &'a str,
    title: std::cell::OnceCell<Option<String>>,
}

impl ActivationHost for Probe<'_> {
    fn authorize(&mut self, _: &StoragePlan<'_>) -> Result<(), StoreError> {
        Err(Conflict)
    }
    fn stage(&mut self, _: Installation) -> Result<[u8; 32], StoreError> {
        Err(Conflict)
    }
    fn verify(&self, activation: &Activation) -> Result<(), StoreError> {
        let pair = activation.installation;
        if pair.gateway != self.target.gateway || pair.owner != Some(self.target.human) {
            return Err(Conflict);
        }
        // Use the very inventory whose bytes matched the committed digest.
        let (_, snapshot) =
            self.source
                .load(pair, Some(activation.migration), Some(self.session))?;
        let data = snapshot.inventory;
        let owner = Owner::Installation(*self.target.human.as_bytes());
        let row = data
            .sessions
            .iter()
            .find(|r| r.id == self.session && r.owner == owner)
            .ok_or(Conflict)?;
        if let Some(project) = &row.project
            && !data
                .projects
                .iter()
                .any(|p| &p.id == project && p.owner == owner)
        {
            return Err(Conflict);
        }
        if let Some(group) = &row.group
            && !data
                .groups
                .iter()
                .any(|(g, p)| g == group && Some(p) == row.project.as_ref())
        {
            return Err(Conflict);
        }
        self.title.set(snapshot.title).map_err(|_| Conflict)
    }
}

impl Migration<'_> {
    /// Read only the title of a migrated local session. The host pins the enrollment and
    /// freezes the home and roots through this call. No shared-token fallback.
    pub fn rehearse_session(
        &self,
        startup: &Startup<'_>,
        authority: &Authority<impl Approved>,
        target: Target,
        parties: &Parties<'_>,
        ticket: &[u8],
        session: &str,
    ) -> Result<Option<String>, Invalid> {
        if target.client_purpose != ClientPurpose::Interactive {
            return Err(Invalid);
        }
        let credential =
            authority.resume(target, parties, ticket.try_into().map_err(|_| Invalid)?)?;
        authority.dispatch(&credential, target, parties, || {
            let probe = Probe {
                source: self,
                target,
                session,
                title: std::cell::OnceCell::new(),
            };
            startup.activated(self.home, &probe).map_err(|_| Invalid)?;
            Ok(move || probe.title.into_inner().ok_or(Invalid))
        })
    }
}
