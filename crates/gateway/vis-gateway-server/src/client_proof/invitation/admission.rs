//! Private, in-process admission. No login, Personal,
//! project or machine grants. Hold the host policy and journal lock through
//! each operation. Restart invalidates every outstanding offer and review.
mod reconnect;
use super::{
    Applicant, ClientPurpose, IdentityId, Invalid, Invitation, Mode, PairingRegistry, Parties,
    Surface, Target,
};
pub(in crate::client_proof) use reconnect::restore_browser;
use std::{collections::BTreeMap, sync::Mutex};
use vis_codec::etag::{sha256, sha256_hex};
use vis_gateway_core::membership::{Action, Actor, Role, allows};
use vis_store_sqlite::admission::{self, Decision, Ledger, Outcome, Scope};

/// Live, authenticated interactive Owner from the host, never a request field.
/// The host denies stale credentials and uncertain or inactive membership.
pub trait Policy: PairingRegistry {
    fn current_owner(&self) -> Result<IdentityId, Invalid>;
    fn active(&self, human: IdentityId) -> Result<bool, Invalid>;

    /// True only for the original browser of a prior, inactive admission.
    fn may_return(&self, _target: Target) -> bool {
        false
    }
}

/// Bob computes this locally over the exact bytes he sent. Only show it
/// after the gateway acknowledges the pending request. Never accept a code
/// supplied by the other party as a substitute for this computation.
pub fn return_qr(document: &[u8], human_proof: &[u8], client_proof: &[u8]) -> String {
    let mut bytes = b"vis:admission:return\0".to_vec();
    for input in [document, human_proof, client_proof] {
        bytes.extend_from_slice(&sha256(input));
    }
    format!("vis://applicant#{}", sha256_hex(&bytes))
}

/// One private host record per issued invitation. Never derive the ceiling
/// or the owner from a scan. Only Member and Guest are offered on this path.
#[derive(Debug)]
pub struct Offer {
    scope: Scope,
    invitation: [u8; 32],
    role: Role,
}

impl Offer {
    pub fn issue(
        gateway: &super::History,
        policy: &impl Policy,
        person: Option<IdentityId>,
        surface: Surface,
        role: Role,
    ) -> Result<(Self, Invitation), Invalid> {
        let owner = policy.current_owner()?;
        if !matches!(role, Role::Member | Role::Guest) || person == Some(owner) {
            return Err(Invalid);
        }
        if let Some(id) = person
            && policy.active(id)?
        {
            return Err(Invalid);
        }
        let slot = Invitation::issue(gateway, policy, Mode::Person(person), surface)?;
        let offer = Self {
            scope: Scope {
                gateway: *gateway.id().as_bytes(),
                owner: *owner.as_bytes(),
            },
            invitation: sha256(slot.link()?.as_bytes()),
            role,
        };
        Ok((offer, slot))
    }

    /// Alice scans once. This does not consume a membership grant or make
    /// the applicant a client. A failed scan requires a fresh invitation.
    pub fn scan(
        self,
        applicant: Applicant,
        scan: &str,
        policy: &impl Policy,
    ) -> Result<Review, Invalid> {
        if scan != applicant.qr
            || self.invitation != sha256(applicant.link().as_bytes())
            || self.scope.gateway != *applicant.target().gateway.as_bytes()
            || self.scope.gateway != *policy.gateway().as_bytes()
            || self.scope.owner != *policy.current_owner()?.as_bytes()
        {
            return Err(Invalid);
        }
        applicant.offer.fresh()?;
        Ok(Review {
            offer: self,
            applicant,
            unprojected: Mutex::new(None),
        })
    }
}

#[derive(Debug)]
pub struct Review {
    offer: Offer,
    applicant: Applicant,
    unprojected: Mutex<Option<ApprovalKind>>,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(in crate::client_proof) enum ApprovalKind {
    First,
    Repeat,
}

/// The exact prompt shown to the authenticated owner, including a request
/// fingerprint so that even a later request for the same client is distinct.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct Prompt {
    pub target: Target,
    pub role: Role,
    pub request: [u8; 32],
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Choice {
    Approve(Prompt),
    Decline(Prompt),
}

fn pins(record: &super::enrollment::Registration) -> admission::Pins {
    admission::Pins {
        surface: match record.target.surface {
            Surface::Browser => admission::Surface::Browser,
            Surface::Native => admission::Surface::Native,
            Surface::Tui => admission::Surface::Tui,
        },
        purpose: match record.target.client_purpose {
            ClientPurpose::Interactive => admission::Purpose::Interactive,
            ClientPurpose::Automation => admission::Purpose::Automation,
            ClientPurpose::Service => admission::Purpose::Service,
        },
        gateway_epoch: record.gateway_epoch,
        human_epoch: record.human_epoch,
        client_epoch: record.client_epoch,
        client_head: record.client_head,
        components: record
            .components
            .iter()
            .map(|(key, owner)| (*key, *owner.as_bytes()))
            .collect(),
    }
}

impl Review {
    #[cfg(test)]
    pub(crate) fn expire(&mut self) {
        self.applicant.expire();
    }

    fn prompt(&self) -> Prompt {
        Prompt {
            target: self.applicant.target(),
            role: self.offer.role,
            request: sha256(self.applicant.qr.as_bytes()),
        }
    }

    fn decision(&self, outcome: Outcome) -> Decision {
        let prompt = self.prompt();
        Decision {
            scope: self.offer.scope,
            invitation: self.offer.invitation,
            request: prompt.request,
            human: *prompt.target.human.as_bytes(),
            client: *prompt.target.client.as_bytes(),
            outcome,
        }
    }

    fn check(&self, parties: &Parties<'_>, policy: &impl Policy) -> Result<(), Invalid> {
        let owner = policy.current_owner()?;
        let t = self.applicant.target();
        if *owner.as_bytes() != self.offer.scope.owner || policy.active(t.human)? {
            return Err(Invalid);
        }
        let record = crate::client_proof::enrollment::check(t, parties, policy)?;
        let prior = &self.applicant.record;
        if record.gateway_epoch != prior.gateway_epoch
            || record.human_epoch != prior.human_epoch
            || record.client_epoch != prior.client_epoch
            || record.client_head != prior.client_head
            || record.components != prior.components
        {
            return Err(Invalid);
        }
        let gateway = sha256_hex(t.gateway.as_bytes());
        let actor = sha256_hex(owner.as_bytes());
        let applicant = sha256_hex(t.human.as_bytes());
        if !allows(
            &gateway,
            &BTreeMap::from([(actor.as_str(), Role::Owner)]),
            Actor::User {
                audience: &gateway,
                subject: &actor,
            },
            Action::Invite {
                subject: &applicant,
                role: self.offer.role,
            },
        ) {
            return Err(Invalid);
        }
        self.applicant.offer.fresh()
    }

    pub fn preview(
        &self,
        parties: &Parties<'_>,
        policy: &impl Policy,
        ledger: &Ledger,
    ) -> Result<Prompt, Invalid> {
        self.check(parties, policy)?;
        ledger
            .available(
                &self.decision(Outcome::Declined),
                policy.may_return(self.prompt().target),
            )
            .map_err(|_| Invalid)?
            .then(|| self.prompt())
            .ok_or(Invalid)
    }

    /// Only call on an explicit response to the displayed prompt. The ledger
    /// rechecks inside BEGIN IMMEDIATE; even two eligible replies race once.
    pub fn decide(
        &self,
        parties: &Parties<'_>,
        policy: &impl Policy,
        ledger: &mut Ledger,
        choice: Choice,
    ) -> Result<(), Invalid> {
        let (shown, outcome) = match choice {
            Choice::Approve(p) => (
                p,
                match self.offer.role {
                    Role::Member => Outcome::Member,
                    Role::Guest => Outcome::Guest,
                    Role::Owner | Role::Admin => return Err(Invalid),
                },
            ),
            Choice::Decline(p) => (p, Outcome::Declined),
        };
        if shown != self.prompt() {
            return Err(Invalid);
        }
        let pins = (outcome != Outcome::Declined).then(|| pins(&self.applicant.record));
        let repeat = policy.may_return(shown.target);
        let mut unprojected = self.unprojected.lock().map_err(|_| Invalid)?;
        ledger
            .decide(&self.decision(outcome), pins.as_ref(), repeat, || {
                self.check(parties, policy).is_ok()
            })
            .map_err(|_| Invalid)?;
        *unprojected = pins.map(|_| {
            if repeat {
                ApprovalKind::Repeat
            } else {
                ApprovalKind::First
            }
        });
        Ok(())
    }
}
