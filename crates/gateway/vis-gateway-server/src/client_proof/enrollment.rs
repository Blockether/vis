//! Enrollment records a client of the signing human. No inviter,
//! membership, session, installation role or secret is part of the result.
use super::{
    Action, Audience, Challenge, Context, History, IdentityId, Invalid, Journal, Kind, Purpose,
};
use std::collections::BTreeMap;

#[derive(Clone, Copy, Debug, PartialEq, Eq, serde::Deserialize, serde::Serialize)]
#[serde(rename_all = "lowercase")]
pub enum Surface {
    Browser,
    Tui,
    Native,
}

/// Approved use, not a signature domain, a grant or an identity kind.
#[derive(Clone, Copy, Debug, PartialEq, Eq, serde::Deserialize, serde::Serialize)]
#[serde(rename_all = "lowercase")]
pub enum ClientPurpose {
    Interactive,
    Automation,
    Service,
}

/// The host pins both axes independently of the peer and submitted proofs.
/// Neither attests the runtime. A different use requires a new enrollment.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Target {
    pub gateway: IdentityId,
    pub human: IdentityId,
    pub client: IdentityId,
    pub surface: Surface,
    pub client_purpose: ClientPurpose,
}

#[derive(Debug)]
pub struct Parties<'a> {
    pub gateway: &'a History,
    pub human: &'a History,
    pub client: &'a History,
}

#[derive(serde::Deserialize, serde::Serialize)]
#[serde(deny_unknown_fields)]
pub(super) struct Terms {
    client_nonce: [u8; 32],
    client_purpose: ClientPurpose,
    gateway_epoch: u64,
    human: [u8; 32],
    human_epoch: u64,
    surface: Surface,
}

impl Terms {
    pub(super) fn new(
        target: Target,
        client_nonce: [u8; 32],
        gateway_epoch: u64,
        human_epoch: u64,
    ) -> Self {
        Self {
            client_nonce,
            client_purpose: target.client_purpose,
            gateway_epoch,
            human: *target.human.as_bytes(),
            human_epoch,
            surface: target.surface,
        }
    }
}

/// Accept only timing, nonce and peer epoch metadata from the reply. Rebuild the
/// same signed document the site issues, with every identity and intent pinned.
pub(super) fn validate_native_document(
    target: Target,
    client_nonce: [u8; 32],
    document: &[u8],
    now_ms: u64,
) -> Result<(), Invalid> {
    #[derive(serde::Deserialize)]
    struct Input {
        enrollment: Terms,
        issued_at: u64,
        nonce: [u8; 32],
    }

    if document.len() > 2048
        || target.surface != Surface::Native
        || target.client_purpose != ClientPurpose::Interactive
    {
        return Err(Invalid);
    }
    let Input {
        enrollment,
        issued_at,
        nonce,
    } = serde_json::from_slice(document).map_err(|_| Invalid)?;
    let expires_at = issued_at
        .checked_add(u64::try_from(super::LIFETIME.as_millis()).map_err(|_| Invalid)?)
        .ok_or(Invalid)?;
    if !(issued_at..expires_at).contains(&now_ms) {
        return Err(Invalid);
    }
    let terms = Terms::new(
        target,
        client_nonce,
        enrollment.gateway_epoch,
        enrollment.human_epoch,
    );
    let expected = super::Body {
        action: Action::Enroll,
        client: target.client.as_bytes(),
        terms: Some(super::Terms::Enrollment(terms)),
        epoch: 0,
        expires_at,
        gateway: target.gateway.as_bytes(),
        issued_at,
        nonce,
    };
    if vis_codec::json::to_vec(&expected).map_err(|_| Invalid)? != document {
        return Err(Invalid);
    }
    Ok(())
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

impl Target {
    fn audience(self) -> Audience {
        Audience {
            gateway: self.gateway,
            action: Action::Enroll,
        }
    }

    pub(super) fn check(
        self,
        parties: &Parties<'_>,
        registry: &impl Registry,
    ) -> Result<Registration, Invalid> {
        if self.gateway != registry.gateway() || registry.registered(self.client)? {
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
            target: self,
            gateway_epoch: pin(parties.gateway, self.gateway, Kind::Gateway)?,
            human_epoch: pin(parties.human, self.human, Kind::Human)?,
            client_epoch: pin(parties.client, self.client, Kind::Client)?,
            client_head: parties
                .client
                .heads()
                .try_into()
                .map(|[head]: [_; 1]| head)
                .map_err(|_| Invalid)?,
            components,
        })
    }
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
        bind: impl FnOnce(Terms) -> super::Terms,
    ) -> Result<Self, Invalid> {
        let Registration {
            gateway_epoch,
            human_epoch,
            ..
        } = target.check(parties, registry)?;
        let terms = Terms::new(target, client_nonce, gateway_epoch, human_epoch);
        let challenge = Challenge::issue_bound(
            target.audience(),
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
            .check(self.target.audience(), parties.client, registry, proof)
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
        let record = expected.check(parties, registry)?;
        if record.gateway_epoch != self.gateway_epoch || record.human_epoch != self.human_epoch {
            return Err(Invalid);
        }
        self.check_human(parties, registry, human_proof)?;
        self.challenge
            .verify(expected.audience(), parties.client, registry, client_proof)?;
        Ok(record)
    }
}
