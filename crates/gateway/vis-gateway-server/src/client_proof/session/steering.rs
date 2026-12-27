//! One private, host-owned admission ledger per live session. Drop on restart.
//! No worker, model, event or transcript access is granted by this module.
use super::{Approved, IdentityId, Invalid, Sessions, Target, session};
use crate::client_proof::authority::Client;
use std::{collections::HashMap, num::NonZeroU64};
use vis_codec::id::SharedSpaceId;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Right {
    Send,
    Read,
    Observe,
    Interrupt,
    Approve,
}
impl Right {
    pub(crate) const SHARED: [Self; 3] = [Self::Send, Self::Read, Self::Observe];
}

/// The host derives this from the verified delivery channel, not message text.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) enum Origin {
    Direct,
    Space(SharedSpaceId),
}

#[derive(Clone, Copy)]
pub(crate) struct Send<'a> {
    pub session: &'a str,
    pub origin: &'a Origin,
    pub operation: [u8; 32],
    pub text: &'a str,
}

/// The host must pin active memberships, Space assignment and isolation for
/// the entire synchronous call. Never reuse an epoch after removal or rebind.
pub(crate) struct Scope<'a> {
    pub owner: IdentityId,
    pub sender: IdentityId,
    pub session: &'a str,
    pub origin: &'a Origin,
}
/// Approval for one exact text result in the current grant scope.
#[derive(PartialEq, Eq)]
pub(crate) struct Publication {
    operation: [u8; 32],
    digest: String,
}
impl Publication {
    pub(crate) fn new(operation: [u8; 32], text: &str) -> Self {
        Self {
            operation,
            digest: vis_codec::etag::sha256_hex(text.as_bytes()),
        }
    }
}

pub(crate) struct Current {
    pub epoch: NonZeroU64,
    pub publish: Option<Publication>,
}
type Policy<'a> = dyn Fn(Scope<'_>) -> Option<Current> + 'a;
struct Grant {
    person: IdentityId,
    origin: Origin,
    rights: Vec<Right>,
    epoch: NonZeroU64,
    revision: u64,
}
#[derive(PartialEq, Eq)]
enum Phase {
    Pending,
    Started,
    Released,
    Withdrawn,
}
struct Receipt {
    person: IdentityId,
    revision: u64,
    digest: String,
    phase: Phase,
}

pub(crate) struct Desk<'a, R> {
    sessions: &'a Sessions<'a, R>,
    owner: Target,
    id: String,
    personal: Option<session::PersonalPin<'a>>,
    policy: &'a Policy<'a>,
    revision: u64,
    grants: Vec<Grant>,
    receipts: HashMap<[u8; 32], Receipt>,
}

impl<'a, R: Approved> Desk<'a, R> {
    pub(crate) fn open(
        sessions: &'a Sessions<'a, R>,
        owner: &Client<'_, R>,
        id: &str,
        personal: Option<session::PersonalPin<'a>>,
        policy: &'a Policy<'a>,
    ) -> Result<Self, Invalid> {
        let mut desk = Self {
            sessions,
            owner: owner.target,
            id: id.into(),
            personal,
            policy,
            revision: 0,
            grants: Vec::new(),
            receipts: HashMap::new(),
        };
        desk.live(owner, |_, _| Ok(()))?;
        Ok(desk)
    }

    fn live<T>(
        &mut self,
        client: &Client<'_, R>,
        commit: impl FnOnce(&mut Self, IdentityId) -> Result<T, Invalid>,
    ) -> Result<T, Invalid> {
        let sessions = self.sessions;
        let target = client.target;
        if !std::ptr::eq(sessions.authority, client.authority)
            || target.gateway != self.owner.gateway
        {
            return Err(Invalid);
        }
        sessions
            .authority
            .interactive(client.credential, target, client.parties, |proof| {
                sessions.binding(target)?;
                let binding = sessions.binding(self.owner)?;
                if let Some(pin) = self.personal {
                    binding
                        .personal_title(sessions.store, pin.project, pin.root, &self.id)
                        .map_err(|_| Invalid)?;
                } else if binding
                    .resume(sessions.store, &self.id)
                    .map_err(|_| Invalid)?
                    .is_none_or(|s| s.archived_at.is_some())
                {
                    return Err(Invalid);
                }
                if !proof.current() {
                    return Err(Invalid);
                }
                commit(self, target.human)
            })?
    }

    fn current(&self, person: IdentityId, origin: &Origin) -> Result<Current, Invalid> {
        (self.policy)(Scope {
            owner: self.owner.human,
            sender: person,
            session: &self.id,
            origin,
        })
        .ok_or(Invalid)
    }
    pub(crate) fn grant(
        &mut self,
        client: &Client<'_, R>,
        person: IdentityId,
        origin: Origin,
        rights: &[Right],
    ) -> Result<(), Invalid> {
        self.live(client, |desk, actor| {
            if actor != desk.owner.human
                || actor == person
                || rights.is_empty()
                || rights.len() > 5
                || rights
                    .iter()
                    .enumerate()
                    .any(|(i, r)| rights[..i].contains(r))
                || matches!(origin, Origin::Space(_)) && rights != [Right::Send]
            {
                return Err(Invalid);
            }
            desk.sessions.members.owner(desk.owner.gateway, person)?;
            let epoch = desk.current(person, &origin)?.epoch;
            desk.revision = desk.revision.checked_add(1).ok_or(Invalid)?;
            desk.remove(person, &origin);
            desk.grants.push(Grant {
                person,
                origin,
                rights: rights.to_vec(),
                epoch,
                revision: desk.revision,
            });
            Ok(())
        })
    }
    fn remove(&mut self, person: IdentityId, origin: &Origin) {
        self.grants
            .retain(|g| g.person != person || g.origin != *origin);
    }
    pub(crate) fn revoke(
        &mut self,
        client: &Client<'_, R>,
        person: IdentityId,
        origin: &Origin,
    ) -> Result<(), Invalid> {
        self.live(client, |desk, actor| {
            if actor != desk.owner.human {
                return Err(Invalid);
            }
            desk.remove(person, origin);
            Ok(())
        })
    }
    fn require(
        &self,
        person: IdentityId,
        id: &str,
        origin: &Origin,
        right: Right,
    ) -> Result<(u64, Current), Invalid> {
        if self.id != id {
            return Err(Invalid);
        }
        let grant = self
            .grants
            .iter()
            .find(|g| g.person == person && g.origin == *origin && g.rights.contains(&right))
            .ok_or(Invalid)?;
        let current = self.current(person, origin)?;
        if grant.epoch != current.epoch {
            return Err(Invalid);
        }
        Ok((grant.revision, current))
    }
    pub(crate) fn check(
        &mut self,
        client: &Client<'_, R>,
        id: &str,
        origin: &Origin,
        right: Right,
    ) -> Result<(), Invalid> {
        self.live(client, |desk, person| {
            desk.require(person, id, origin, right).map(|_| ())
        })
    }
    pub(crate) fn accept(
        &mut self,
        client: &Client<'_, R>,
        request: Send<'_>,
    ) -> Result<(), Invalid> {
        self.live(client, |desk, person| {
            let (revision, _) =
                desk.require(person, request.session, request.origin, Right::Send)?;
            if request.operation == [0; 32] || request.text.trim().is_empty() {
                return Err(Invalid);
            }
            let digest = vis_codec::etag::sha256_hex(request.text.as_bytes());
            if let Some(saved) = desk.receipts.get(&request.operation) {
                return (saved.person == person
                    && saved.revision == revision
                    && saved.digest == digest
                    && saved.phase != Phase::Withdrawn)
                    .then_some(())
                    .ok_or(Invalid);
            }
            // Never evict a live deduplication key to admit another operation.
            if desk.receipts.len() >= 4096 {
                return Err(Invalid);
            }
            desk.receipts.insert(
                request.operation,
                Receipt {
                    person,
                    revision,
                    digest,
                    phase: Phase::Pending,
                },
            );
            Ok(())
        })
    }
    fn advance(
        &mut self,
        client: &Client<'_, R>,
        request: Send<'_>,
        from: Phase,
        to: Phase,
        reply: Option<&str>,
    ) -> Result<(), Invalid> {
        self.live(client, |desk, person| {
            let (revision, current) =
                desk.require(person, request.session, request.origin, Right::Send)?;
            let saved = desk.receipts.get_mut(&request.operation).ok_or(Invalid)?;
            if saved.person != person
                || saved.revision != revision
                || saved.digest != vis_codec::etag::sha256_hex(request.text.as_bytes())
                || saved.phase != from
            {
                return Err(Invalid);
            }
            if to == Phase::Released
                && matches!(request.origin, Origin::Space(_))
                && current.publish
                    != Some(Publication::new(request.operation, reply.ok_or(Invalid)?))
            {
                return Err(Invalid);
            }
            saved.phase = to;
            Ok(())
        })
    }
    pub(crate) fn start(
        &mut self,
        client: &Client<'_, R>,
        request: Send<'_>,
    ) -> Result<(), Invalid> {
        self.advance(client, request, Phase::Pending, Phase::Started, None)
    }
    pub(crate) fn withdraw(
        &mut self,
        client: &Client<'_, R>,
        request: Send<'_>,
    ) -> Result<(), Invalid> {
        self.advance(client, request, Phase::Pending, Phase::Withdrawn, None)
    }
    pub(crate) fn release<'r>(
        &mut self,
        client: &Client<'_, R>,
        request: Send<'_>,
        reply: &'r str,
    ) -> Result<(Origin, &'r str), Invalid> {
        self.advance(
            client,
            request,
            Phase::Started,
            Phase::Released,
            Some(reply),
        )?;
        Ok((request.origin.clone(), reply))
    }
}
