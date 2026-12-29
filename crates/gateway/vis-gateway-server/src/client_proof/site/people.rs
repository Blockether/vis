//! One pending invitation at a time. It belongs to one owner login, lives for
//! one minute and never survives a restart. Every step consumes its phase.
use super::{History, IdentityId, Installation, Invalid, Site, State};
use crate::client_proof::{
    authority::Client,
    credentials::{Credential, Login},
    enrollment::{Surface, Target},
    invitation::{
        Applicant, Invitation,
        admission::{Choice, Offer, Prompt, Review},
        browser::{Candidates, Challenge},
    },
};
use vis_crypto::genesis::{Kind, profile::View};
use vis_gateway_core::membership::Role;

pub(super) struct Desk {
    owner: Login,
    /// Known only to the browser that opened the link.
    attempt: [u8; 32],
    evidence: [Vec<u8>; 2],
    name: Option<String>,
    profile: Vec<u8>,
    phase: Phase,
}

enum Phase {
    Offered(Offer, Invitation),
    Issued(Offer, Challenge),
    Submitted(Offer, Candidates, Applicant),
    Shown(Review, Candidates, Prompt),
}

pub(crate) struct Issued {
    pub link: String,
    pub expires_at: u64,
}

/// The fresh application of one browser.
pub(crate) struct Joining {
    pub attempt: [u8; 32],
    pub document: Vec<u8>,
    pub epoch: u64,
    pub expires_at: u64,
}

pub(crate) struct Shown {
    pub prompt: Prompt,
    pub name: Option<String>,
}

pub(crate) struct Person {
    pub admission: Option<[u8; 32]>,
    pub id: IdentityId,
    pub role: Role,
    pub name: Option<String>,
}

/// The signed name of one admission. Only for display, never a selector.
#[derive(serde::Serialize, serde::Deserialize)]
#[serde(deny_unknown_fields)]
struct Profile {
    receipt: [u8; 32],
    name: Option<String>,
    proof: String,
}

impl Profile {
    fn verify(&self, human: &History) -> Result<(), Invalid> {
        if self.proof.len() > 65536 || self.name.as_deref().is_some_and(|s| !display_allowed(s)) {
            return Err(Invalid);
        }
        View {
            id: self.receipt,
            revision: 1,
            name: self.name.as_deref(),
        }
        .verify(human, &super::Original, self.proof.as_bytes())
        .map(|_| ())
    }
}

pub(crate) fn display_allowed(name: &str) -> bool {
    // Use general categories, not Alphabetic (which includes combining marks).
    let visible = vis_schema::FindRegex::new(r"[\p{L}\p{N}]", true).is_some_and(|pattern| {
        pattern.find_iter(name).iter().any(|range| {
            name.get(range.clone()).is_some_and(|part| {
                !matches!(part, "\u{115f}" | "\u{1160}" | "\u{3164}" | "\u{ffa0}")
            })
        })
    });
    visible && name.len() <= 256 && name.trim() == name && !name.chars().any(|c| {
        c.is_control() || matches!(c, '\u{061c}' | '\u{200e}'..='\u{200f}' | '\u{2028}'..='\u{202e}' | '\u{2066}'..='\u{2069}')
    })
}

impl State {
    pub(crate) fn name(&self, person: IdentityId) -> Option<String> {
        self.profile_name(person, self.people.human(person)?)
    }

    fn profile_name(&self, person: IdentityId, human: &History) -> Option<String> {
        let bytes = self.evidence.profile(person.as_bytes()).ok()??;
        let profile: Profile = serde_json::from_slice(&bytes).ok()?;
        profile.verify(human).ok()?;
        profile.name
    }
}

impl<I: Installation> Site<I> {
    /// The owner sees everyone. No other role reads this list.
    pub(crate) fn people(
        &self,
        target: Target,
        credential: &Credential,
    ) -> Result<Vec<Person>, Invalid> {
        let state = self.state.as_ref().ok_or(Invalid)?;
        let parties = state.people.parties(target)?;
        let rows = state
            .authority
            .administer(credential, target, &parties, |roster, _| {
                roster
                    .people()
                    .into_iter()
                    .map(|(id, role)| {
                        let admission =
                            (role == Role::Member).then_some(roster.person(id)?.admission);
                        Ok((id, role, admission))
                    })
                    .collect::<Result<Vec<_>, Invalid>>()
            })?;
        Ok(rows
            .into_iter()
            .map(|(id, role, admission)| Person {
                admission,
                id,
                role,
                name: state.name(id),
            })
            .collect())
    }

    /// Closes every current login and access grant at once. The data stays
    /// until a separate deletion.
    pub(crate) fn remove(
        &mut self,
        target: Target,
        credential: &Credential,
        shown: &[u8; 32],
    ) -> Result<(), Invalid> {
        let state = self.state.as_ref().ok_or(Invalid)?;
        let person = state
            .evidence
            .load(Kind::Human, shown)
            .map_err(|_| Invalid)?
            .human_id()?;
        let owner = Client {
            authority: &state.authority,
            credential,
            target,
            parties: &state.people.parties(target)?,
        };
        owner.confirm_removal(owner.review_removal(person)?, shown)
    }

    /// A new invitation cancels the previous one.
    pub(crate) fn invite(
        &mut self,
        target: Target,
        credential: &Credential,
        role: Role,
    ) -> Result<Issued, Invalid> {
        let state = self.state.as_ref().ok_or(Invalid)?;
        let parties = state.people.parties(target)?;
        let (offer, slot) =
            state
                .authority
                .administer(credential, target, &parties, |roster, _| {
                    Offer::issue(parties.gateway, roster, None, Surface::Browser, role)
                })?;
        let (_, expires_at) = slot.browser_window()?;
        let link = slot.link()?.to_owned();
        let mut attempt = [0; 32];
        getrandom::fill(&mut attempt).map_err(|_| Invalid)?;
        self.desk = Some(Desk {
            owner: credential.login(),
            attempt,
            evidence: Default::default(),
            name: None,
            profile: Vec::new(),
            phase: Phase::Offered(offer, slot),
        });
        Ok(Issued { link, expires_at })
    }

    /// A wrong link changes nothing. The right one admits a single browser.
    pub(crate) fn begin_join(
        &mut self,
        scan: &str,
        evidence: [Vec<u8>; 2],
        nonce: [u8; 32],
    ) -> Result<Joining, Invalid> {
        let known = self.desk.as_ref().is_some_and(|desk| {
            matches!(&desk.phase, Phase::Offered(_, slot) if slot.link().is_ok_and(|link| *link == *scan))
        });
        if !known {
            return Err(Invalid);
        }
        let mut desk = self.desk.take().ok_or(Invalid)?;
        let Phase::Offered(offer, slot) = desk.phase else {
            return Err(Invalid);
        };
        let state = self.state.as_ref().ok_or(Invalid)?;
        let (epoch, expires_at) = slot.browser_window()?;
        let [human, client] = &evidence;
        let challenge = state.authority.registry(|roster| {
            slot.browser(state.people.gateway(), roster, scan, human, client, nonce)
        })?;
        let joining = Joining {
            attempt: desk.attempt,
            document: challenge.document()?.to_vec(),
            epoch,
            expires_at,
        };
        desk.evidence = evidence;
        desk.phase = Phase::Issued(offer, challenge);
        self.desk = Some(desk);
        Ok(joining)
    }

    /// Returns the receipt of the retained application.
    pub(crate) fn finish_join(
        &mut self,
        attempt: &[u8; 32],
        [human, client]: [&[u8]; 2],
        name: Option<String>,
        proof: String,
    ) -> Result<[u8; 32], Invalid> {
        let known = self.desk.as_ref().is_some_and(|desk| {
            desk.attempt == *attempt && matches!(desk.phase, Phase::Issued(..))
        });
        if !known {
            return Err(Invalid);
        }
        let mut desk = self.desk.take().ok_or(Invalid)?;
        let Phase::Issued(offer, challenge) = desk.phase else {
            return Err(Invalid);
        };
        let state = self.state.as_ref().ok_or(Invalid)?;
        let gateway = state.people.gateway();
        let (pair, applicant, receipt) = state
            .authority
            .registry(|roster| challenge.submit(gateway, roster, human, client))?;
        let profile = Profile {
            receipt,
            name,
            proof,
        };
        profile.verify(pair.parties(gateway).human)?;
        desk.profile = serde_json::to_vec(&profile).map_err(|_| Invalid)?;
        desk.name = profile.name;
        desk.phase = Phase::Submitted(offer, pair, applicant);
        self.desk = Some(desk);
        Ok(receipt)
    }

    fn owned_desk(&mut self, credential: &Credential) -> Result<Desk, Invalid> {
        let known = |desk: &Desk| desk.owner.matches(credential);
        if !self.desk.as_ref().is_some_and(known) {
            return Err(Invalid);
        }
        self.desk.take().ok_or(Invalid)
    }

    /// The owner scans the return code from the screen of the other person.
    pub(crate) fn scan_applicant(
        &mut self,
        target: Target,
        credential: &Credential,
        scan: &str,
    ) -> Result<Shown, Invalid> {
        let mut desk = self.owned_desk(credential)?;
        let Phase::Submitted(offer, pair, applicant) = desk.phase else {
            return Err(Invalid);
        };
        let state = self.state.as_ref().ok_or(Invalid)?;
        let parties = state.people.parties(target)?;
        let applicants = pair.parties(state.people.gateway());
        let (review, prompt) =
            state
                .authority
                .administer(credential, target, &parties, |roster, _| {
                    let review = offer.scan(applicant, scan, roster)?;
                    let prompt = review.preview(&applicants, roster, &state.ledger)?;
                    Ok((review, prompt))
                })?;
        use crate::client_proof::invitation::admission::Policy;
        let returning = state
            .authority
            .registry(|roster| Ok(roster.may_return(prompt.target)))?;
        let name = if returning {
            state.profile_name(prompt.target.human, applicants.human)
        } else {
            desk.name.clone()
        };
        let shown = Shown { prompt, name };
        desk.phase = Phase::Shown(review, pair, prompt);
        self.desk = Some(desk);
        Ok(shown)
    }

    /// Records exactly the request that the owner saw. Save identity evidence
    /// first; a repeat admission stays closed until its credential commit.
    pub(crate) fn decide(
        &mut self,
        target: Target,
        credential: &Credential,
        request: &[u8; 32],
        allow: bool,
    ) -> Result<(), Invalid> {
        let desk = self.owned_desk(credential)?;
        let Phase::Shown(review, pair, prompt) = desk.phase else {
            return Err(Invalid);
        };
        if prompt.request != *request {
            return Err(Invalid);
        }
        use crate::client_proof::invitation::admission::Policy;
        let returning = allow
            && self
                .state
                .as_ref()
                .ok_or(Invalid)?
                .authority
                .registry(|roster| Ok(roster.may_return(prompt.target)))?;
        if returning {
            self.ready_to_admit(prompt.target.human)?;
        }
        let State {
            authority,
            people,
            ledger,
            evidence,
            ..
        } = self.state.as_mut().ok_or(Invalid)?;
        let parties = people.parties(target)?;
        let applicants = pair.parties(people.gateway());
        authority.administer(credential, target, &parties, |roster, db| {
            if !allow {
                return roster.decide(&review, &applicants, ledger, Choice::Decline(prompt));
            }
            for (kind, bytes) in [Kind::Human, Kind::Client].into_iter().zip(&desk.evidence) {
                evidence.save(kind, bytes).map_err(|_| Invalid)?;
            }
            roster.decide(&review, &applicants, ledger, Choice::Approve(prompt))?;
            roster.accept(&review, &applicants, ledger, db).map(|_| ())
        })?;
        if allow {
            let id = prompt.target.human;
            let (human, client) = pair.into_parts();
            people.insert(human, client);
            // The approval holds without a name. The list then shows none.
            if !returning {
                let _ = evidence.save_profile(id.as_bytes(), &desk.profile);
            }
        }
        Ok(())
    }
}
