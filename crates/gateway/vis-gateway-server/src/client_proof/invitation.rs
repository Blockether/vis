//! Private QR payload, not a transport or a login. Route separately over an
//! authenticated connection pinned to the gateway fingerprint. Never rebuild
//! host state from a scan. Restart drops all outstanding invitations.
pub mod admission;
pub mod browser;
use super::{
    History, IdentityId, Invalid, Kind, LIFETIME, Pending,
    enrollment::{self, ClientPurpose, Enrollment, Parties, Registry, Surface, Target},
    millis,
};
use std::time::{Instant, SystemTime};
use vis_codec::etag::sha256_hex;

/// The host chooses the mode and any human pin, never the scanner.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Mode {
    Person(Option<IdentityId>),
    Device(IdentityId),
}

impl Mode {
    fn name(self) -> &'static str {
        match self {
            Self::Person(_) => "person",
            Self::Device(_) => "device",
        }
    }

    fn human(self) -> Option<IdentityId> {
        match self {
            Self::Person(id) => id,
            Self::Device(id) => Some(id),
        }
    }
}

#[derive(serde::Serialize)]
pub(super) struct Terms {
    enrollment: enrollment::Terms,
    expires_at: u64,
    link: String,
    pinned_human: Option<[u8; 32]>,
}

struct Offer {
    gateway: IdentityId,
    epoch: u64,
    mode: Mode,
    surface: Surface,
    link: String,
    started: Instant,
    issued: SystemTime,
}

impl std::fmt::Debug for Offer {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Offer(..)")
    }
}

impl Offer {
    fn fresh(&self) -> Result<(), Invalid> {
        Pending::check_window(self.started, self.issued, Instant::now(), SystemTime::now())
    }
}

/// Live membership policy in the same serialized host transaction as Registry.
/// Missing, revoked or uncertain membership must deny. No default adapter.
pub trait PairingRegistry: Registry {
    fn require_member(&self, human: IdentityId) -> Result<(), Invalid>;

    /// Atomically recheck membership of record.target.human and insert under
    /// the same uniqueness and key reservation rules as Registry::insert.
    fn insert_member_client(&mut self, record: &enrollment::Registration) -> Result<(), Invalid>;
}

/// One exclusive slot per offer. The host authorizes issuance, including
/// membership of the named human for device pairing. No service pairing.
pub struct Invitation(Option<Offer>);

impl std::fmt::Debug for Invitation {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Invitation(..)")
    }
}

impl Invitation {
    pub fn issue(
        gateway: &History,
        registry: &impl PairingRegistry,
        mode: Mode,
        surface: Surface,
    ) -> Result<Self, Invalid> {
        if gateway.kind() != Kind::Gateway || gateway.id() != registry.gateway() {
            return Err(Invalid);
        }
        let (epoch, _) = gateway.active(registry).ok_or(Invalid)?;
        if let Mode::Device(human) = mode {
            registry.require_member(human)?;
        }
        let mut nonce = [0; 32];
        getrandom::fill(&mut nonce).map_err(|_| Invalid)?;
        let link = format!(
            "vis://invite/{}/{}#{}",
            mode.name(),
            sha256_hex(gateway.id().as_bytes()),
            sha256_hex(&nonce),
        );
        Ok(Self(Some(Offer {
            gateway: gateway.id(),
            epoch,
            mode,
            surface,
            link,
            started: Instant::now(),
            issued: SystemTime::now(),
        })))
    }

    pub fn link(&self) -> Result<&str, Invalid> {
        let offer = self.0.as_ref().ok_or(Invalid)?;
        offer.fresh()?;
        Ok(&offer.link)
    }

    /// First matching scan consumes the slot, even if proof later fails.
    /// A disclosed link can cause denial of service, not grant access.
    pub fn begin(
        &mut self,
        scan: &str,
        expected: Mode,
        parties: &Parties<'_>,
        registry: &impl Registry,
        client_nonce: [u8; 32],
    ) -> Result<Claim, Invalid> {
        if scan != self.link()? {
            return Err(Invalid);
        }
        let offer = self.0.take().ok_or(Invalid)?;
        let target = Target {
            gateway: offer.gateway,
            human: parties.human.id(),
            client: parties.client.id(),
            surface: offer.surface,
            client_purpose: ClientPurpose::Interactive,
        };
        if expected != offer.mode
            || expected.human().is_some_and(|id| id != target.human)
            || parties.gateway.active(registry).ok_or(Invalid)?.0 != offer.epoch
        {
            return Err(Invalid);
        }
        let expires_at = millis(offer.issued.checked_add(LIFETIME).ok_or(Invalid)?)?;
        let enrollment =
            Enrollment::issue_bound(target, client_nonce, parties, registry, |enrollment| {
                super::Terms::Invitation(Terms {
                    enrollment,
                    expires_at,
                    link: offer.link.clone(),
                    pinned_human: expected.human().map(|id| *id.as_bytes()),
                })
            })?;
        Ok(Claim {
            offer,
            target,
            enrollment,
        })
    }
}

#[derive(Debug)]
pub struct Claim {
    offer: Offer,
    target: Target,
    enrollment: Enrollment,
}

/// Not membership or host authority. Admission must bind owner approval to
/// this exact applicant and enforce its own deadline and durable consumption.
pub struct Applicant {
    record: enrollment::Registration,
    offer: Offer,
    qr: String,
}

impl std::fmt::Debug for Applicant {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Applicant(..)")
    }
}

impl Applicant {
    #[cfg(test)]
    pub(crate) fn expire(&mut self) {
        self.offer.issued -= LIFETIME;
    }

    pub fn target(&self) -> Target {
        self.record.target
    }
    pub fn link(&self) -> &str {
        &self.offer.link
    }
}

impl Claim {
    #[cfg(test)]
    pub(super) fn expire(&mut self, wall: bool) {
        if wall {
            self.offer.issued -= LIFETIME;
        } else {
            self.offer.started -= LIFETIME;
        }
    }

    /// Both signers check the exact link, pins, client nonce and deadlines.
    pub fn document(&self) -> Result<&[u8], Invalid> {
        self.offer.fresh()?;
        self.enrollment.document()
    }

    pub fn apply(
        self,
        parties: &Parties<'_>,
        registry: &impl Registry,
        human_proof: &[u8],
        client_proof: &[u8],
    ) -> Result<Applicant, Invalid> {
        if !matches!(self.offer.mode, Mode::Person(_)) {
            return Err(Invalid);
        }
        let qr = admission::return_qr(self.document()?, human_proof, client_proof);
        let record =
            self.enrollment
                .verify(self.target, parties, registry, human_proof, client_proof)?;
        self.offer.fresh()?;
        Ok(Applicant {
            record,
            offer: self.offer,
            qr,
        })
    }

    /// Recheck membership and policy under the host lock through insertion.
    pub fn pair(
        self,
        parties: &Parties<'_>,
        registry: &mut impl PairingRegistry,
        human_proof: &[u8],
        client_proof: &[u8],
    ) -> Result<(), Invalid> {
        if self.offer.mode != Mode::Device(self.target.human) {
            return Err(Invalid);
        }
        let record =
            self.enrollment
                .verify(self.target, parties, registry, human_proof, client_proof)?;
        registry.require_member(record.target.human)?;
        self.offer.fresh()?;
        registry.insert_member_client(&record)
    }
}
