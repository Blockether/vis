//! One private, host-owned admission ledger per session. Never replay a send on open.
//! No worker, model, event or transcript access is granted by this module.
use super::{Approved, IdentityId, Invalid, Sessions, Target, session};
use crate::client_proof::authority::Client;
use std::num::NonZeroU64;
use vis_codec::{etag::Sha256, id::SharedSpaceId};
pub(crate) use vis_store_sqlite::steering::Right;
use vis_store_sqlite::steering::{Grant, Ledger, Phase, Receipt, State};

// Only in-flight work consumes capacity. Terminal retries do not.
const ACTIVE_SESSION: usize = 4096;
const ACTIVE_PERSON: usize = 256;
const PENDING_LIMIT: usize = 16;
const GRANT_LIMIT: usize = 1024;

/// Private host state, not a delivery receipt for a peer. Only a fresh start
/// transition can claim work, even after an interrupted release.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum Admission {
    New,
    Retry(Phase),
}

/// One private directory and independent host anchor for this exact assignment.
/// Never provision a missing anchor during a reopen.
pub(crate) fn scope_key(
    owner: Target,
    id: &str,
    personal: Option<session::PersonalPin<'_>>,
) -> [u8; 32] {
    let mut hash = Sha256::new()
        .chain_update(b"vis:steering-session\0")
        .chain_update(owner.gateway.as_bytes())
        .chain_update(owner.human.as_bytes());
    let mut field = |value: &str| {
        hash.update((value.len() as u64).to_be_bytes());
        hash.update(value.as_bytes());
    };
    field(id);
    if let Some(pin) = personal {
        field(pin.project);
        field(pin.root);
    }
    hash.finalize()
}

/// The host derives this from the verified delivery channel, not message text.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) enum Origin {
    Direct,
    Space(SharedSpaceId),
}

#[derive(Clone, Copy)]
pub(crate) enum Revocation<'a> {
    Session,
    Origin(&'a Origin),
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
/// A host policy may retain or withdraw this owner decision. Never reconstruct
/// it from a peer's operation ID, or from the request being released.
#[derive(Clone, PartialEq, Eq)]
pub(crate) struct Publication {
    session_scope: [u8; 32],
    space: SharedSpaceId,
    epoch: NonZeroU64,
    operation: [u8; 32],
    started: Receipt,
    reply: [u8; 32],
}

pub(crate) struct Current {
    pub epoch: NonZeroU64,
    pub publish: Option<Publication>,
}
type Policy<'a> = dyn Fn(Scope<'_>) -> Option<Current> + 'a;
impl Origin {
    fn space(&self) -> Option<&str> {
        match self {
            Self::Direct => None,
            Self::Space(id) => Some(id.as_str()),
        }
    }
}

struct Access<'a, R> {
    sessions: &'a Sessions<'a, R>,
    owner: Target,
    id: String,
    personal: Option<session::PersonalPin<'a>>,
    policy: &'a Policy<'a>,
}

pub(crate) struct Desk<'a, R> {
    access: Access<'a, R>,
    ledger: Ledger,
    executor: NonZeroU64,
}

impl<'a, R: Approved> Desk<'a, R> {
    /// Reuse the trusted host generation across handles. Advance it only after
    /// fencing the old executor, before accepting any new worker traffic.
    pub(crate) fn open(
        sessions: &'a Sessions<'a, R>,
        owner: &Client<'_, R>,
        id: &str,
        personal: Option<session::PersonalPin<'a>>,
        policy: &'a Policy<'a>,
        ledger: Ledger,
        executor: NonZeroU64,
    ) -> Result<Self, Invalid> {
        if ledger.scope() != scope_key(owner.target, id, personal) {
            return Err(Invalid);
        }
        let mut desk = Self {
            access: Access {
                sessions,
                owner: owner.target,
                id: id.into(),
                personal,
                policy,
            },
            ledger,
            executor,
        };
        desk.live(owner, |_, _, _| Ok(()))?;
        Ok(desk)
    }

    fn live<T>(
        &mut self,
        client: &Client<'_, R>,
        commit: impl FnOnce(&Access<'a, R>, &mut State, IdentityId) -> Result<T, Invalid>,
    ) -> Result<T, Invalid> {
        let access = &self.access;
        let sessions = access.sessions;
        let target = client.target;
        if !std::ptr::eq(sessions.authority, client.authority)
            || target.gateway != access.owner.gateway
        {
            return Err(Invalid);
        }
        sessions
            .authority
            .interactive(client.credential, target, client.parties, |proof| {
                sessions.binding(target)?;
                let binding = sessions.binding(access.owner)?;
                if let Some(pin) = access.personal {
                    binding
                        .personal_title(sessions.store, pin.project, pin.root, &access.id)
                        .map_err(|_| Invalid)?;
                } else if binding
                    .resume(sessions.store, &access.id)
                    .map_err(|_| Invalid)?
                    .is_none_or(|s| s.archived_at.is_some())
                {
                    return Err(Invalid);
                }
                if !proof.current() {
                    return Err(Invalid);
                }
                self.ledger
                    .update(
                        || proof.current(),
                        |state| {
                            state.enter_executor(self.executor)?;
                            commit(access, state, target.human).ok()
                        },
                    )
                    .map_err(|_| Invalid)
            })?
    }

    pub(crate) fn grant(
        &mut self,
        client: &Client<'_, R>,
        person: IdentityId,
        origin: Origin,
        rights: &[Right],
    ) -> Result<(), Invalid> {
        self.live(client, |desk, state, actor| {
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
            state.revision = state.revision.checked_add(1).ok_or(Invalid)?;
            Self::remove(state, person, Revocation::Origin(&origin));
            if state.grants.len() >= GRANT_LIMIT {
                return Err(Invalid);
            }
            state.grants.push(Grant {
                person: *person.as_bytes(),
                space: origin.space().map(str::to_owned),
                rights: rights.to_vec(),
                epoch,
                revision: state.revision,
            });
            Ok(())
        })
    }
    fn remove(state: &mut State, person: IdentityId, scope: Revocation<'_>) {
        let mut removed = std::collections::BTreeSet::new();
        state.grants.retain(|grant| {
            let matches = grant.person == *person.as_bytes()
                && match scope {
                    Revocation::Session => true,
                    Revocation::Origin(origin) => grant.space.as_deref() == origin.space(),
                };
            if matches {
                removed.insert(grant.revision);
            }
            !matches
        });
        // Revocation denies later release. It never interrupts a running turn.
        for receipt in state.receipts.values_mut() {
            if receipt.person == *person.as_bytes()
                && receipt.phase == Phase::Pending
                && removed.contains(&receipt.revision)
            {
                receipt.phase = Phase::Withdrawn;
            }
        }
    }
    pub(crate) fn revoke(
        &mut self,
        client: &Client<'_, R>,
        person: IdentityId,
        scope: Revocation<'_>,
    ) -> Result<(), Invalid> {
        self.live(client, |desk, state, actor| {
            if actor != desk.owner.human {
                return Err(Invalid);
            }
            Self::remove(state, person, scope);
            Ok(())
        })
    }
    /// A reconnect can inspect only its own operation, not the transcript or
    /// worker activity. Unknown and inaccessible IDs both deny. Never enqueue.
    pub(crate) fn status(
        &mut self,
        client: &Client<'_, R>,
        origin: &Origin,
        operation: [u8; 32],
    ) -> Result<Phase, Invalid> {
        self.live(client, |desk, state, person| {
            let (revision, _) = desk.require(state, person, &desk.id, origin, Right::Send)?;
            let receipt = state.receipts.get(&operation).ok_or(Invalid)?;
            (receipt.person == *person.as_bytes() && receipt.revision == revision)
                .then_some(receipt.phase)
                .ok_or(Invalid)
        })
    }
    pub(crate) fn check(
        &mut self,
        client: &Client<'_, R>,
        id: &str,
        origin: &Origin,
        right: Right,
    ) -> Result<(), Invalid> {
        self.live(client, |desk, state, person| {
            desk.require(state, person, id, origin, right).map(|_| ())
        })
    }
    /// Only for a new send. Retrying or reconnecting must use the original ID.
    pub(crate) fn operation(
        &mut self,
        client: &Client<'_, R>,
        origin: &Origin,
        nonce: [u8; 16],
    ) -> Result<[u8; 32], Invalid> {
        self.live(client, |desk, state, person| {
            desk.require(state, person, &desk.id, origin, Right::Send)?;
            state.operation(nonce).ok_or(Invalid)
        })
    }
    pub(crate) fn accept(
        &mut self,
        client: &Client<'_, R>,
        request: Send<'_>,
    ) -> Result<Admission, Invalid> {
        self.live(client, |desk, state, person| {
            let (revision, _) =
                desk.require(state, person, request.session, request.origin, Right::Send)?;
            if request.operation == [0; 32] || request.text.trim().is_empty() {
                return Err(Invalid);
            }
            let digest = Sha256::digest(request.text.as_bytes());
            if let Some(saved) = state.receipts.get(&request.operation) {
                return (saved.person == *person.as_bytes()
                    && saved.revision == revision
                    && saved.digest == digest
                    && saved.phase != Phase::Withdrawn)
                    .then_some(Admission::Retry(saved.phase))
                    .ok_or(Invalid);
            }
            // Bound concurrent work, never lifetime throughput. Revoked starts
            // cannot be released and must not consume the next grant's slots.
            let mut pending = 0;
            let mut active = 0;
            let mut own = 0;
            let revisions: std::collections::BTreeSet<_> =
                state.grants.iter().map(|g| g.revision).collect();
            for receipt in state.receipts.values() {
                if matches!(receipt.phase, Phase::Pending | Phase::Started)
                    && revisions.contains(&receipt.revision)
                {
                    active += 1;
                    if receipt.person == *person.as_bytes() {
                        own += 1;
                        pending += usize::from(receipt.phase == Phase::Pending);
                    }
                }
            }
            if active >= ACTIVE_SESSION || own >= ACTIVE_PERSON || pending >= PENDING_LIMIT {
                return Err(Invalid);
            }
            state
                .admit(
                    request.operation,
                    Receipt {
                        person: *person.as_bytes(),
                        revision,
                        digest,
                        phase: Phase::Pending,
                    },
                )
                .ok_or(Invalid)?;
            Ok(Admission::New)
        })
    }
    /// Only the session owner can authorize publication. A tool approval or
    /// send grant does not confer this right. This does not release the text.
    pub(crate) fn approve_publication(
        &mut self,
        client: &Client<'_, R>,
        sender: IdentityId,
        request: Send<'_>,
        reply: &str,
    ) -> Result<Publication, Invalid> {
        self.live(client, |desk, state, actor| {
            if actor != desk.owner.human {
                return Err(Invalid);
            }
            desk.sessions.members.owner(desk.owner.gateway, sender)?;
            let (saved, current) = desk.receipt(state, sender, request, Phase::Started)?;
            desk.publication(request, *saved, current.epoch, reply)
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
        self.live(client, |desk, state, person| {
            let (saved, current) = desk.receipt(state, person, request, from)?;
            if to == Phase::Released
                && matches!(request.origin, Origin::Space(_))
                && current.publish
                    != Some(desk.publication(
                        request,
                        *saved,
                        current.epoch,
                        reply.ok_or(Invalid)?,
                    )?)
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
impl<R> Access<'_, R> {
    fn receipt<'s>(
        &self,
        state: &'s mut State,
        person: IdentityId,
        request: Send<'_>,
        from: Phase,
    ) -> Result<(&'s mut Receipt, Current), Invalid> {
        let (revision, current) =
            self.require(state, person, request.session, request.origin, Right::Send)?;
        let saved = state.receipts.get_mut(&request.operation).ok_or(Invalid)?;
        if saved.person != *person.as_bytes()
            || saved.revision != revision
            || saved.digest != Sha256::digest(request.text.as_bytes())
            || saved.phase != from
        {
            return Err(Invalid);
        }
        Ok((saved, current))
    }
    fn publication(
        &self,
        request: Send<'_>,
        started: Receipt,
        epoch: NonZeroU64,
        reply: &str,
    ) -> Result<Publication, Invalid> {
        let Origin::Space(space) = request.origin else {
            return Err(Invalid);
        };
        Ok(Publication {
            session_scope: scope_key(self.owner, &self.id, self.personal),
            space: space.clone(),
            epoch,
            operation: request.operation,
            started,
            reply: Sha256::digest(reply.as_bytes()),
        })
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
    fn require(
        &self,
        state: &State,
        person: IdentityId,
        id: &str,
        origin: &Origin,
        right: Right,
    ) -> Result<(u64, Current), Invalid> {
        if self.id != id {
            return Err(Invalid);
        }
        let grant = state
            .grants
            .iter()
            .find(|g| {
                g.person == *person.as_bytes()
                    && g.space.as_deref() == origin.space()
                    && g.rights.contains(&right)
            })
            .ok_or(Invalid)?;
        let current = self.current(person, origin)?;
        if grant.epoch != current.epoch {
            return Err(Invalid);
        }
        Ok((grant.revision, current))
    }
}
