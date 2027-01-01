//! One pending device of the owner at a time. The code lives in memory only and
//! names no token. The new device never gets the key of the person.
use super::{History, IdentityId, Installation, Invalid, Site, State, original};
use crate::client_proof::{
    Context, Purpose,
    credentials::{Credential, ticks},
    enrollment::{Enrollment, Parties, Surface, Target},
    roster::browser,
};
use crate::identity_files::bootstrap::verify_genesis;
use vis_codec::etag::sha256_hex;
use vis_crypto::genesis::Kind;

/// How long a code and its request count, in milliseconds.
const LIFETIME: u64 = 5 * 60 * 1000;

/// It belongs to the device that made the code. A login is renewed meanwhile.
pub(super) struct Desk {
    owner: Approver,
    ends: u64,
    phase: Phase,
    surface: Surface,
}

#[derive(Clone, Copy, Eq, PartialEq)]
enum Approver {
    Browser(Target),
    Terminal(IdentityId),
}

impl Approver {
    fn parties<'a>(self, state: &'a State, client: &'a History) -> Result<Parties<'a>, Invalid> {
        match self {
            Self::Browser(owner) => Ok(Parties {
                client,
                ..state.people.parties(owner)?
            }),
            Self::Terminal(owner) => Ok(Parties {
                gateway: state.people.gateway(),
                human: state.people.human(owner).ok_or(Invalid)?,
                client,
            }),
        }
    }
}

enum Phase {
    Offered([u8; 32]),
    Asked(Box<Request>),
}

struct Request {
    attempt: [u8; 32],
    enrollment: Enrollment,
    client: History,
    evidence: Vec<u8>,
    document: Vec<u8>,
    proof: Option<Vec<u8>>,
}

impl Request {
    fn id(&self) -> String {
        sha256_hex(&self.attempt)
    }

    /// The host picks the attempt last, so a device cannot search for a number.
    fn number(&self) -> Result<String, Invalid> {
        let hash = sha256_hex(&[self.attempt.as_slice(), &self.document].concat());
        let value = hash
            .get(..15)
            .and_then(|part| u64::from_str_radix(part, 16).ok())
            .ok_or(Invalid)?;
        Ok(format!("{:06}", value % 1_000_000))
    }
}

/// What the owner compares before the approval.
pub(crate) struct Shown {
    pub request: String,
    pub number: String,
    pub document: Vec<u8>,
    pub client: IdentityId,
    pub surface: Surface,
}

fn random() -> Result<[u8; 32], Invalid> {
    let mut bytes = [0; 32];
    getrandom::fill(&mut bytes).map_err(|_| Invalid)?;
    Ok(bytes)
}

/// The key of the person signs this text to end one device. A removed device
/// never comes back, so an old signature is worth nothing.
fn ending(target: Target, client: IdentityId) -> String {
    let [client, gateway] = [client, target.gateway].map(|id| {
        let bytes = id.as_bytes().iter();
        bytes.map(|byte| format!("{byte:02x}")).collect::<String>()
    });
    format!(r#"{{"action":"remove-device","client":"{client}","gateway":"{gateway}"}}"#)
}

/// A restart takes a device with an admission decision for a device of a member.
fn check_unknown(state: &State, client: IdentityId) -> Result<(), Invalid> {
    let decisions = state.ledger.registrations().map_err(|_| Invalid)?;
    if decisions
        .iter()
        .any(|(decision, _)| decision.client == *client.as_bytes())
    {
        return Err(Invalid);
    }
    Ok(())
}

impl<I: Installation> Site<I> {
    /// Each owner step checks the live owner under the lock of the logins.
    fn check_owner(&self, target: Target, credential: &Credential) -> Result<(), Invalid> {
        let state = self.state.as_ref().ok_or(Invalid)?;
        let parties = state.people.parties(target)?;
        state
            .authority
            .administer(credential, target, &parties, |_, _| Ok(()))
    }

    fn live_desk(&mut self) -> Result<&mut Desk, Invalid> {
        let now = ticks()?;
        self.device = self.device.take().filter(|desk| now < desk.ends);
        self.device.as_mut().ok_or(Invalid)
    }

    fn asked(&mut self, target: Target) -> Result<(&Request, Surface), Invalid> {
        match self.live_desk()? {
            Desk {
                owner,
                phase: Phase::Asked(request),
                surface,
                ..
            } if *owner == Approver::Browser(target) && request.proof.is_some() => {
                Ok((request, *surface))
            }
            _ => Err(Invalid),
        }
    }

    pub(crate) fn can_offer_native(&self, target: Target) -> bool {
        self.installation.allows_native_device_offer() && target.surface == Surface::Browser
    }

    /// A new code ends the last one and its request.
    pub(crate) fn offer_device(
        &mut self,
        target: Target,
        credential: &Credential,
        surface: Surface,
    ) -> Result<[u8; 32], Invalid> {
        self.check_owner(target, credential)?;
        match surface {
            Surface::Browser => (),
            Surface::Native if self.can_offer_native(target) => (),
            _ => return Err(Invalid),
        }
        self.offer(Approver::Browser(target), surface)
    }

    fn offer(&mut self, owner: Approver, surface: Surface) -> Result<[u8; 32], Invalid> {
        let secret = random()?;
        self.device = Some(Desk {
            owner,
            ends: ticks()?.checked_add(LIFETIME).ok_or(Invalid)?,
            phase: Phase::Offered(secret),
            surface,
        });
        Ok(secret)
    }

    /// The new device asks. A wrong secret changes nothing, the right one works once.
    pub(crate) fn begin_device(
        &mut self,
        secret: &[u8; 32],
        evidence: Vec<u8>,
        nonce: [u8; 32],
    ) -> Result<([u8; 32], Vec<u8>), Invalid> {
        let desk = self.live_desk()?;
        let Phase::Offered(known) = &desk.phase else {
            return Err(Invalid);
        };
        if sha256_hex(known) != sha256_hex(secret) {
            return Err(Invalid);
        }
        let (owner, surface) = (desk.owner, desk.surface);
        let client = original(verify_genesis(Kind::Client, &evidence).map_err(|_| Invalid)?)?;
        let state = self.state.as_ref().ok_or(Invalid)?;
        check_unknown(state, client.id())?;
        let parties = owner.parties(state, &client)?;
        let target = Target {
            surface,
            ..browser(&parties)
        };
        let enrollment = state
            .authority
            .registry(|roster| Enrollment::issue(target, nonce, &parties, roster))?;
        let document = enrollment.document()?.to_vec();
        let attempt = random()?;
        let desk = self.live_desk()?;
        if surface == Surface::Native || matches!(desk.owner, Approver::Terminal(_)) {
            desk.ends = desk.ends.min(ticks()?.checked_add(60_000).ok_or(Invalid)?);
        }
        desk.phase = Phase::Asked(Box::new(Request {
            attempt,
            enrollment,
            client,
            evidence,
            document: document.clone(),
            proof: None,
        }));
        Ok((attempt, document))
    }

    /// Returns the number that both screens show. It grants nothing. A wrong
    /// proof keeps the request.
    pub(crate) fn finish_device(
        &mut self,
        attempt: &[u8; 32],
        proof: Vec<u8>,
    ) -> Result<String, Invalid> {
        self.live_desk()?;
        let state = self.state.as_ref().ok_or(Invalid)?;
        let Some(Desk {
            owner,
            phase: Phase::Asked(request),
            ..
        }) = &mut self.device
        else {
            return Err(Invalid);
        };
        if request.attempt != *attempt || request.proof.is_some() {
            return Err(Invalid);
        }
        let parties = owner.parties(state, &request.client)?;
        state
            .authority
            .registry(|roster| request.enrollment.check_client(&parties, roster, &proof))?;
        request.proof = Some(proof);
        request.number()
    }

    pub(crate) fn review_device(
        &mut self,
        target: Target,
        credential: &Credential,
    ) -> Result<Shown, Invalid> {
        self.check_owner(target, credential)?;
        let (request, surface) = self.asked(target)?;
        Ok(Shown {
            request: request.id(),
            number: request.number()?,
            document: request.document.clone(),
            client: request.client.id(),
            surface,
        })
    }

    /// Only the key of the person approves. A wrong proof keeps the request.
    pub(crate) fn approve_device(
        &mut self,
        target: Target,
        credential: &Credential,
        shown: &str,
        proof: &[u8],
    ) -> Result<(), Invalid> {
        self.check_owner(target, credential)?;
        if self.asked(target)?.0.id() != shown {
            return Err(Invalid);
        }
        let desk = self.device.take().ok_or(Invalid)?;
        let Phase::Asked(request) = &desk.phase else {
            return Err(Invalid);
        };
        let state = self.state.as_ref().ok_or(Invalid)?;
        check_unknown(state, request.client.id())?;
        let parties = Parties {
            client: &request.client,
            ..state.people.parties(target)?
        };
        let checked = state
            .authority
            .registry(|roster| request.enrollment.check_human(&parties, roster, proof));
        if checked.is_err() {
            self.device = Some(desk);
            return Err(Invalid);
        }
        let Desk {
            phase: Phase::Asked(request),
            surface,
            ..
        } = desk
        else {
            return Err(Invalid);
        };
        let Request {
            enrollment,
            client,
            evidence,
            proof: Some(client_proof),
            ..
        } = *request
        else {
            return Err(Invalid);
        };
        let State {
            authority,
            people,
            evidence: saved,
            ..
        } = self.state.as_mut().ok_or(Invalid)?;
        let human = saved
            .load(Kind::Human, target.human.as_bytes())
            .map_err(|_| Invalid)?;
        let human = original(human)?;
        saved.save(Kind::Client, &evidence).map_err(|_| Invalid)?;
        let own = people.parties(target)?;
        let parties = Parties {
            client: &client,
            ..own
        };
        authority.administer(credential, target, &own, |roster, db| {
            roster.enroll_owner_on(surface, enrollment, &parties, db, [proof, &client_proof])
        })?;
        people.insert(human, client);
        Ok(())
    }

    /// The devices of the owner, not of members, each with the text that ends it.
    pub(crate) fn devices(
        &self,
        target: Target,
        credential: &Credential,
    ) -> Result<Vec<(Target, String)>, Invalid> {
        let state = self.state.as_ref().ok_or(Invalid)?;
        let parties = state.people.parties(target)?;
        state
            .authority
            .administer(credential, target, &parties, |roster, _| {
                let rows = roster.devices().into_iter();
                Ok(rows
                    .map(|device| (device, ending(target, device.client)))
                    .collect())
            })
    }

    /// Only the key of the person ends a device, so an added device cannot shut
    /// out the one that holds this key. A device cannot remove itself.
    pub(crate) fn remove_device(
        &mut self,
        target: Target,
        credential: &Credential,
        client: &[u8; 32],
        proof: &[u8],
    ) -> Result<(), Invalid> {
        let state = self.state.as_ref().ok_or(Invalid)?;
        let device = state.people.client(client)?;
        if device == target.client {
            return Err(Invalid);
        }
        let parties = state.people.parties(target)?;
        state
            .authority
            .administer(credential, target, &parties, |roster, db| {
                let (epoch, keys) = parties.human.active(roster).ok_or(Invalid)?;
                let context = Context {
                    signer: target.human,
                    epoch,
                    purpose: Purpose::Revocation,
                };
                keys.verify(context, ending(target, device).as_bytes(), proof)?;
                roster.drop_device(device, db)
            })?;
        // A code of the removed device ends too.
        self.device = self.device.take().filter(
            |desk| !matches!(desk.owner, Approver::Browser(owner) if owner.client == device),
        );
        Ok(())
    }
}

impl Site<crate::identity_files::bootstrap::LocalOwner<'_>> {
    pub(crate) fn offer_browser(&mut self) -> Result<[u8; 32], Invalid> {
        let owner = self
            .state
            .as_ref()
            .ok_or(Invalid)?
            .authority
            .registry(|roster| {
                use crate::client_proof::invitation::admission::Policy;
                roster.current_owner()
            })?;
        self.offer(Approver::Terminal(owner), Surface::Browser)
    }

    /// Only the foreground operator can consume this request. A refusal burns it.
    pub(crate) fn confirm_browser(
        &mut self,
        confirm: impl FnOnce(Target, &str, std::time::Instant) -> Result<(), Invalid>,
    ) -> Result<bool, Invalid> {
        let desk = self.live_desk()?;
        if !matches!(&desk.phase, Phase::Asked(request) if request.proof.is_some()) {
            return Ok(false);
        }
        let Desk {
            owner: owner @ Approver::Terminal(_),
            ends,
            phase: Phase::Asked(request),
            surface: Surface::Browser,
        } = self.device.take().ok_or(Invalid)?
        else {
            return Err(Invalid);
        };
        let state = self.state.as_mut().ok_or(Invalid)?;
        let parties = owner.parties(state, &request.client)?;
        let target = browser(&parties);
        let remaining = ends.checked_sub(ticks()?).ok_or(Invalid)?;
        let deadline = std::time::Instant::now() + std::time::Duration::from_millis(remaining);
        confirm(target, &request.number()?, deadline)?;
        if ticks()? >= ends {
            return Err(Invalid);
        }
        check_unknown(state, target.client)?;
        let approval = self
            .installation
            .approve_browser(target, &request.enrollment)?;
        let human = original(
            state
                .evidence
                .load(Kind::Human, target.human.as_bytes())
                .map_err(|_| Invalid)?,
        )?;
        state
            .evidence
            .save(Kind::Client, &request.evidence)
            .map_err(|_| Invalid)?;
        if ticks()? >= ends {
            return Err(Invalid);
        }
        state.authority.enroll_browser(
            request.enrollment,
            &parties,
            [&approval, request.proof.as_deref().ok_or(Invalid)?],
        )?;
        state.people.insert(human, request.client);
        Ok(true)
    }

    #[cfg(test)]
    pub(crate) fn expire_browser(&mut self) {
        self.device.as_mut().unwrap().ends = 0;
    }
}
