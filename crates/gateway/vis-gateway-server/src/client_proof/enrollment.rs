//! Enrollment records a client of the signing human. No inviter,
//! membership, session, installation role or secret is part of the result.
use super::{
    Action, Audience, Challenge, Context, History, IdentityId, Invalid, Journal, Kind, Purpose,
};
use std::collections::BTreeMap;

use vis_contract::identity::proof::Enrollment as EnrollmentTerms;
pub use vis_contract::identity::proof::{ClientPurpose, Surface};
pub use vis_identity_client::Target;

#[derive(Debug)]
pub struct Parties<'a> {
    pub gateway: &'a History,
    pub human: &'a History,
    pub client: &'a History,
}

/// One serialized, rollback-protected host transaction per gateway. Keep
/// reservations even after revocation. Include rotations in the same index.
/// Missing or uncertain state is an error, never an empty registry.
pub trait Registry: Journal {
    fn gateway(&self) -> IdentityId;
    fn registered(&self, client: IdentityId) -> Result<bool, Invalid>;
    fn key_owner(&self, fingerprint: [u8; 32]) -> Result<Option<IdentityId>, Invalid>;
    /// Atomically insert once and reserve every component for its identity.
    /// Recheck uniqueness at commit. Never replace or silently adopt a row.
    fn insert(&mut self, record: &Registration) -> Result<(), Invalid>;
}

/// Public identifiers only. The epochs pin the approval snapshot, not live rights.
#[derive(Debug)]
pub struct Registration {
    pub target: Target,
    pub gateway_epoch: u64,
    pub human_epoch: u64,
    pub client_epoch: u64,
    pub client_head: [u8; 32],
    pub components: BTreeMap<[u8; 32], IdentityId>,
}

fn audience(target: Target) -> Audience {
    Audience {
        gateway: target.gateway,
        action: Action::Enroll,
    }
}

pub(super) fn check(
    target: Target,
    parties: &Parties<'_>,
    registry: &impl Registry,
) -> Result<Registration, Invalid> {
    if target.gateway != registry.gateway() || registry.registered(target.client)? {
        return Err(Invalid);
    }
    let mut components = BTreeMap::new();
    let mut pin = |history: &History, id, kind| {
        if history.kind() != kind || history.id() != id {
            return Err(Invalid);
        }
        let (epoch, _) = history.active(registry).ok_or(Invalid)?;
        for key in history.key_fingerprints() {
            if components.insert(key, id).is_some()
                || registry.key_owner(key)?.is_some_and(|owner| owner != id)
            {
                return Err(Invalid);
            }
        }
        Ok(epoch)
    };
    Ok(Registration {
        target,
        gateway_epoch: pin(parties.gateway, target.gateway, Kind::Gateway)?,
        human_epoch: pin(parties.human, target.human, Kind::Human)?,
        client_epoch: pin(parties.client, target.client, Kind::Client)?,
        client_head: parties
            .client
            .heads()
            .try_into()
            .map(|[head]: [_; 1]| head)
            .map_err(|_| Invalid)?,
        components,
    })
}

#[derive(Debug)]
pub struct Enrollment {
    challenge: Challenge,
    target: Target,
    gateway_epoch: u64,
    human_epoch: u64,
}

impl Enrollment {
    /// The client generates a fresh nonce and checks it and all pins before signing.
    pub fn issue(
        target: Target,
        client_nonce: [u8; 32],
        parties: &Parties<'_>,
        registry: &impl Registry,
    ) -> Result<Self, Invalid> {
        Self::issue_bound(
            target,
            client_nonce,
            parties,
            registry,
            super::Terms::Enrollment,
        )
    }

    pub(super) fn issue_bound(
        target: Target,
        client_nonce: [u8; 32],
        parties: &Parties<'_>,
        registry: &impl Registry,
        bind: impl FnOnce(EnrollmentTerms) -> super::Terms,
    ) -> Result<Self, Invalid> {
        let Registration {
            gateway_epoch,
            human_epoch,
            ..
        } = check(target, parties, registry)?;
        let terms = target.enrollment(client_nonce, gateway_epoch, human_epoch);
        let challenge = Challenge::issue_bound(
            audience(target),
            parties.client,
            registry,
            Some(bind(terms)),
        )?;
        Ok(Self {
            challenge,
            target,
            gateway_epoch,
            human_epoch,
        })
    }

    /// Sign the same bytes with ClientEnrollment (human) and ClientProof (client).
    pub fn document(&self) -> Result<&[u8], Invalid> {
        self.challenge.document().ok_or(Invalid)
    }

    /// Consume on every path. Serialize policy and journal changes through insert.
    pub fn finish(
        self,
        expected: Target,
        parties: &Parties<'_>,
        registry: &mut impl Registry,
        human_proof: &[u8],
        client_proof: &[u8],
    ) -> Result<(), Invalid> {
        let record = self.verify(expected, parties, registry, human_proof, client_proof)?;
        registry.insert(&record)
    }

    /// The proof of the person alone. It consumes nothing.
    pub(super) fn check_human(
        &self,
        parties: &Parties<'_>,
        registry: &impl Registry,
        proof: &[u8],
    ) -> Result<(), Invalid> {
        if parties.human.id() != self.target.human {
            return Err(Invalid);
        }
        let (epoch, keys) = parties.human.active(registry).ok_or(Invalid)?;
        let context = Context {
            signer: self.target.human,
            epoch,
            purpose: Purpose::ClientEnrollment,
        };
        keys.verify(context, self.document()?, proof)?;
        Ok(())
    }

    /// The proof of the new client alone. It consumes nothing.
    pub(super) fn check_client(
        &self,
        parties: &Parties<'_>,
        registry: &impl Registry,
        proof: &[u8],
    ) -> Result<(), Invalid> {
        self.challenge
            .check(audience(self.target), parties.client, registry, proof)
    }

    pub(super) fn verify(
        mut self,
        expected: Target,
        parties: &Parties<'_>,
        registry: &impl Registry,
        human_proof: &[u8],
        client_proof: &[u8],
    ) -> Result<Registration, Invalid> {
        if expected != self.target {
            return Err(Invalid);
        }
        let record = check(expected, parties, registry)?;
        if record.gateway_epoch != self.gateway_epoch || record.human_epoch != self.human_epoch {
            return Err(Invalid);
        }
        self.check_human(parties, registry, human_proof)?;
        self.challenge
            .verify(audience(expected), parties.client, registry, client_proof)?;
        Ok(record)
    }
}
