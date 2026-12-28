//! Personal of the person behind one login. The browser never names a person,
//! a path or an owner row: the host derives them from the approved device.
use super::{IdentityId, Installation, Invalid, Site, State};
use crate::{
    client_proof::{
        authority::Client,
        credentials::Credential,
        enrollment::{Parties, Target},
        roster::Roster,
    },
    identity_files::bootstrap::personal::{Membership, Personal, Policy},
};
use std::path::Path;
use vis_gateway_core::membership::Role;
use vis_store_sqlite::ownership::session::{HistoryMessage, browse::Page};

/// Limits the disk that one person can fill with empty sessions.
const SESSIONS: u64 = 1000;

/// The admission of one person, read for one operation. Every roster change
/// goes through the same `Site`, so it cannot change during the operation.
/// Do not read the authority here: its lock is already held.
struct Admitted<'a> {
    target: Target,
    member: Membership,
    base: &'a Path,
}

impl Policy for Admitted<'_> {
    fn active(&self, gateway: IdentityId, human: IdentityId) -> Result<Membership, Invalid> {
        (gateway == self.target.gateway && human == self.target.human)
            .then_some(self.member)
            .ok_or(Invalid)
    }

    fn reserve(
        &self,
        gateway: IdentityId,
        human: IdentityId,
        admission: [u8; 32],
    ) -> Result<(), Invalid> {
        (self.active(gateway, human)?.admission == admission)
            .then_some(())
            .ok_or(Invalid)
    }

    /// Nothing runs in this directory yet, so only its exact place matters.
    fn isolated(&self, gateway: IdentityId, human: IdentityId, root: &Path) -> Result<(), Invalid> {
        let member = self.active(gateway, human)?;
        (root == self.base.join(member.label(gateway, human)))
            .then_some(())
            .ok_or(Invalid)
    }
}

pub(crate) struct History {
    pub title: Option<String>,
    pub messages: Vec<HistoryMessage>,
}

/// One checked entry. Each call below checks the login again.
struct Entry<'a> {
    state: &'a State,
    credential: &'a Credential,
    parties: Parties<'a>,
    policy: Admitted<'a>,
}

impl Entry<'_> {
    fn client(&self) -> Client<'_, Roster> {
        Client {
            authority: &self.state.authority,
            credential: self.credential,
            target: self.policy.target,
            parties: &self.parties,
        }
    }
}

pub(super) fn membership(roster: &Roster, human: IdentityId) -> Result<Membership, Invalid> {
    let person = roster.person(human)?;
    Ok(Membership {
        role: person.role,
        admission: person.admission,
        returning: roster.returning(human),
    })
}

impl<I: Installation> Site<I> {
    /// Capture the seat key and runtime folder label before removing membership.
    pub(crate) fn personal_removal(
        &self,
        human: IdentityId,
    ) -> Result<([u8; 32], String), Invalid> {
        let state = self.state.as_ref().ok_or(Invalid)?;
        let member = state
            .authority
            .registry(|roster| membership(roster, human))?;
        Ok((member.admission, member.label(self.gateway(), human)))
    }

    fn entry<'a>(
        &'a self,
        target: Target,
        credential: &'a Credential,
    ) -> Result<Entry<'a>, Invalid> {
        let state = self.state.as_ref().ok_or(Invalid)?;
        let member = state
            .authority
            .registry(|roster| membership(roster, target.human))?;
        Ok(Entry {
            state,
            credential,
            parties: state.people.parties(target)?,
            policy: Admitted {
                target,
                member,
                base: &state.personal,
            },
        })
    }

    /// Personal of a member for one Council operation.
    pub(crate) fn council_entry(
        &self,
        target: Target,
        credential: &Credential,
    ) -> Result<super::council::Entered, Invalid> {
        let entry = self.entry(target, credential)?;
        let (state, policy) = (entry.state, &entry.policy);
        let files = Personal::enter_files(
            &state.authority,
            credential,
            target,
            &entry.parties,
            policy.base,
            policy,
        )?;
        let person = state
            .evidence
            .load(super::Kind::Human, target.human.as_bytes())
            .map_err(|_| Invalid)?;
        Ok(super::council::Entered {
            person: person.human_id()?,
            files,
            place: policy
                .base
                .join(policy.member.label(target.gateway, target.human)),
            base: policy.base.to_owned(),
        })
    }

    /// The row of a member in the main store. The first entry creates Personal too.
    pub(crate) fn seat(
        &self,
        target: Target,
        credential: &Credential,
    ) -> Result<super::seats::Taking, Invalid> {
        let entry = self.entry(target, credential)?;
        let policy = &entry.policy;
        if policy.member.role == Role::Owner {
            return Err(Invalid);
        }
        let seats = self.seats.as_ref().ok_or(Invalid)?;
        if let Some(row) = seats.held(&policy.member.admission) {
            return Ok(Box::pin(std::future::ready(Ok(row))));
        }
        let files = Personal::enter_files(
            &entry.state.authority,
            credential,
            target,
            &entry.parties,
            policy.base,
            policy,
        )?;
        Ok(seats.take(files.main_pin(policy.base)))
    }

    /// The first entry creates Personal. Later entries return the same one.
    pub(crate) fn personal(
        &self,
        target: Target,
        credential: &Credential,
        offset: u32,
    ) -> Result<(Personal, Page), Invalid> {
        let entry = self.entry(target, credential)?;
        let policy = &entry.policy;
        let personal = Personal::enter(
            &entry.state.authority,
            credential,
            target,
            &entry.parties,
            policy.base,
            policy,
        )?;
        let page = Personal::sessions(entry.client(), policy.base, policy, &personal.id, offset)?;
        Ok((personal, page))
    }

    pub(crate) fn personal_session(
        &self,
        target: Target,
        credential: &Credential,
        project: &str,
    ) -> Result<String, Invalid> {
        let entry = self.entry(target, credential)?;
        let policy = &entry.policy;
        let page = Personal::sessions(entry.client(), policy.base, policy, project, 0)?;
        if page.total >= SESSIONS {
            return Err(Invalid);
        }
        Personal::create_session(entry.client(), entry.policy.base, &entry.policy, project)
    }

    pub(crate) fn personal_history(
        &self,
        target: Target,
        credential: &Credential,
        project: &str,
        id: &str,
    ) -> Result<History, Invalid> {
        let entry = self.entry(target, credential)?;
        let mut read = None;
        Personal::history(
            entry.client(),
            entry.policy.base,
            &entry.policy,
            project,
            id,
            |title, messages| {
                let read = &mut read;
                move || *read = Some(History { title, messages })
            },
        )?;
        read.ok_or(Invalid)
    }
}
