//! Host-only rehearsal against a frozen home. Never issue a runtime grant.
use super::super::{ActivationHost, Startup, StoragePlan};
use super::{Activation, Conflict, Installation, Migration, StoreError};
use crate::client_proof::{
    credentials::Approved,
    enrollment::{Parties, Target},
    session::Sessions,
};
use vis_crypto::jws::Invalid;
use vis_store_sqlite::ownership::Owner;

/// Verified metadata only, never a runtime grant or a rewrite of the source.
#[derive(Debug)]
pub struct MigratedSession {
    pub owner: vis_crypto::IdentityId,
    pub project: Option<String>,
    /// The Spaces of the session.
    pub spaces: Vec<String>,
    pub title: Option<String>,
}

struct Probe<'a> {
    source: &'a Migration<'a>,
    target: Target,
    session: &'a str,
    result: std::cell::OnceCell<MigratedSession>,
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
        let spaces: Vec<_> = data
            .spaces
            .iter()
            .filter(|space| space.sessions.contains(&row.id))
            .collect();
        if spaces.iter().any(|space| space.owner != owner) {
            return Err(Conflict);
        }
        self.result
            .set(MigratedSession {
                owner: self.target.human,
                project: row.project.clone(),
                spaces: spaces.iter().map(|space| space.id.clone()).collect(),
                title: snapshot.title,
            })
            .map_err(|_| Conflict)
    }
}

impl Migration<'_> {
    /// Resume metadata from an explicitly activated local session. The host pins the enrollment and
    /// freezes the home and roots through this call. No shared-token fallback.
    pub fn resume_session(
        &self,
        startup: &Startup<'_>,
        sessions: &Sessions<'_, impl Approved>,
        target: Target,
        parties: &Parties<'_>,
        ticket: &[u8],
        session: &str,
    ) -> Result<MigratedSession, Invalid> {
        let authority = sessions.authority;
        let credential =
            authority.resume(target, parties, ticket.try_into().map_err(|_| Invalid)?)?;
        authority.dispatch(&credential, target, parties, || {
            sessions
                .binding(target)?
                .verify(sessions.store)
                .map_err(|_| Invalid)?;
            let probe = Probe {
                source: self,
                target,
                session,
                result: std::cell::OnceCell::new(),
            };
            startup.activated(self.home, &probe).map_err(|_| Invalid)?;
            Ok(move || probe.result.into_inner().ok_or(Invalid))
        })
    }
}
