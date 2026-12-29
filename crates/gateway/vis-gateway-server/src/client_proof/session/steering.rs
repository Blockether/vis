//! One private, host-owned admission ledger per session. Never replay a send on open.
//! No runtime wiring, worker, event or transcript access.
pub(crate) mod delivery;
pub(crate) mod executor;
pub(crate) mod invitations;
mod membership;
pub(crate) mod mention;
use super::{IdentityId, Invalid, Sessions, Target, session};
use crate::client_proof::authority::Client;
use crate::host::project_work;
use crate::identity_files::bootstrap::{SteeringRoots, SteeringStorage};
pub(crate) use membership::Admissions;
use membership::Live;
use std::num::NonZeroU64;
use vis_codec::{etag::Sha256, id::SharedSpaceId};
pub(crate) use vis_store_sqlite::steering::Right;
use vis_store_sqlite::steering::{Grant, Ledger, Phase, Receipt, SeatPins, State};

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

impl Revocation<'_> {
    fn includes(self, person: IdentityId, grant: &Grant) -> bool {
        grant.person == *person.as_bytes()
            && match self {
                Self::Session => true,
                Self::Origin(origin) => grant.space.as_deref() == origin.space(),
            }
    }
}
#[derive(Clone, Copy)]
pub(crate) struct Send<'a> {
    pub session: &'a str,
    pub origin: &'a Origin,
    pub operation: [u8; 32],
    pub text: &'a str,
    pub mention: Option<&'a mention::Mention>,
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

/// Freeze ordered copies, not paths. Bind the entire owner preview to the
/// publication decision, including filenames, media types and exact bytes.
fn result_digest(text: &str, files: &[vis_store_sqlite::spaces::chat::File]) -> [u8; 32] {
    let mut hash = Sha256::new()
        .chain_update(b"vis:approved-result\0")
        .chain_update(Sha256::digest(text.as_bytes()));
    for file in files {
        hash.update(Sha256::digest(file.name.as_bytes()));
        hash.update(Sha256::digest(file.media_type.as_bytes()));
        hash.update(Sha256::digest(&file.bytes));
    }
    hash.finalize()
}
pub(crate) struct Current {
    pub epoch: NonZeroU64,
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
    host: &'a delivery::Host<'a>,
    protected: Option<SteeringRoots>,
    root: std::sync::OnceLock<membership::Root>,
}

/// Held by the executor, never reconstructed from an operation ID.
pub(crate) struct Run {
    scope: [u8; 32],
    executor: NonZeroU64,
    operation: [u8; 32],
}

pub(crate) enum Stop {
    Failed,
    Canceled,
    /// Work completed but policy bars disclosure, including after revocation.
    Unpublished,
}

/// Supplied only by the trusted host for this exact grant.
pub(crate) enum Validity {
    Current(NonZeroU64),
    Removed,
    Unknown,
}

pub(crate) struct Desk<'a, R> {
    access: Access<'a, R>,
    ledger: Ledger,
    project_epoch: u64,
    executor: NonZeroU64,
}

impl<'a, R: Admissions> Desk<'a, R> {
    // A restart resets the in-memory project counters. Never interpret a
    // matching number from another process as continued consent.
    fn boot() -> Result<[u8; 32], Invalid> {
        static BOOT: std::sync::OnceLock<Option<[u8; 32]>> = std::sync::OnceLock::new();
        BOOT.get_or_init(|| {
            let mut bytes = [0; 32];
            getrandom::fill(&mut bytes).ok()?;
            Some(bytes)
        })
        .ok_or(Invalid)
    }

    /// Reuse the trusted host generation across handles. Advance it only after
    /// fencing the old executor, before accepting any new worker traffic.
    /// A reboot or change of clock domain always requires a fresh generation.
    pub(crate) fn open(
        sessions: &'a Sessions<'a, R>,
        owner: &Client<'_, R>,
        id: &str,
        personal: Option<session::PersonalPin<'a>>,
        host: &'a delivery::Host<'a>,
        storage: SteeringStorage,
        executor: NonZeroU64,
    ) -> Result<Self, Invalid> {
        let (ledger, protected) = storage.into_parts();
        if ledger.scope() != scope_key(owner.target, id, personal) {
            return Err(Invalid);
        }
        let mut desk = Self {
            access: Access {
                sessions,
                owner: owner.target,
                id: id.into(),
                personal,
                host,
                protected,
                root: Default::default(),
            },
            ledger,
            project_epoch: project_work::generation(id),
            executor,
        };
        desk.live(owner, |_, _, _| Ok(()))?;
        Ok(desk)
    }

    fn live<T>(
        &mut self,
        client: &Client<'_, R>,
        commit: impl FnOnce(&Live<'_, 'a, R>, &mut State, IdentityId) -> Result<T, Invalid>,
    ) -> Result<T, Invalid> {
        self.guarded(client, || None, commit)
    }
    fn guarded<'i, T>(
        &mut self,
        client: &Client<'_, R>,
        expired: impl FnOnce() -> Option<&'i vis_store_sqlite::steering::Invitation>,
        commit: impl FnOnce(&Live<'_, 'a, R>, &mut State, IdentityId) -> Result<T, Invalid>,
    ) -> Result<T, Invalid> {
        self.pinned(
            client,
            expired,
            |access, state, person, _| commit(access, state, person),
            |result, _, _| Ok(result),
        )
    }
    fn pinned<'i, T, U>(
        &mut self,
        client: &Client<'_, R>,
        expired: impl FnOnce() -> Option<&'i vis_store_sqlite::steering::Invitation>,
        commit: impl FnOnce(
            &Live<'_, 'a, R>,
            &mut State,
            IdentityId,
            &dyn Fn() -> bool,
        ) -> Result<T, Invalid>,
        finish: impl FnOnce(T, &Live<'_, 'a, R>, &dyn Fn() -> bool) -> Result<U, Invalid>,
    ) -> Result<U, Invalid> {
        self.pinned_with(client, None, expired, commit, finish)
    }
    fn pinned_with<'i, T, U>(
        &mut self,
        client: &Client<'_, R>,
        sender: Option<&Client<'_, R>>,
        expired: impl FnOnce() -> Option<&'i vis_store_sqlite::steering::Invitation>,
        commit: impl FnOnce(
            &Live<'_, 'a, R>,
            &mut State,
            IdentityId,
            &dyn Fn() -> bool,
        ) -> Result<T, Invalid>,
        finish: impl FnOnce(T, &Live<'_, 'a, R>, &dyn Fn() -> bool) -> Result<U, Invalid>,
    ) -> Result<U, Invalid> {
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
            .steering_clients(client, sender, |valid, registry| {
                let boot = Self::boot()?;
                project_work::hand_over(|| {
                    if !project_work::accepts(&access.id, self.project_epoch) {
                        return Err(Invalid);
                    }
                    let live = Live::new(access, registry, target)?;
                    let current = || access.root_current() && valid();
                    if !current() {
                        return Err(Invalid);
                    }
                    let (committed, remaining) = self
                        .ledger
                        .update_guarded(current, expired, |state, leased| {
                            state.enter_project(self.executor, boot, self.project_epoch)?;
                            let result = commit(&live, state, target.human, leased).ok()?;
                            Some((result, mention::Pending::remaining(state)))
                        })
                        .map_err(|_| Invalid)?;
                    access
                        .host
                        .pending
                        .retain(self.ledger.scope(), &remaining)?;
                    finish(committed, &live, &|| {
                        current() && self.ledger.still_attached()
                    })
                })
            })
    }

    fn remove(state: &mut State, person: IdentityId, scope: Revocation<'_>) {
        state
            .invitations
            .retain(|i| !scope.includes(person, &i.proposed));
        let mut removed = std::collections::BTreeSet::new();
        state.grants.retain(|grant| {
            let matches = scope.includes(person, grant);
            if matches {
                removed.insert((grant.person, grant.revision));
            }
            !matches
        });
        state.withdraw_revoked(&removed);
    }
    pub(crate) fn revoke(
        &mut self,
        client: &Client<'_, R>,
        version: invitations::Version,
        person: IdentityId,
        scope: Revocation<'_>,
    ) -> Result<(), Invalid> {
        let key = self.ledger.scope();
        let executor = self.executor;
        self.live(client, |desk, state, actor| {
            version.check(state, key, executor)?;
            if actor != desk.owner.human {
                return Err(Invalid);
            }
            state.revision = state.revision.checked_add(1).ok_or(Invalid)?;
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
            desk.host
                .pending
                .prune(scope_key(desk.owner, &desk.id, desk.personal), state)?;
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
    /// Read gates every history page and every live handoff, not just subscribe.
    /// A synchronous callback must not reenter the authority or retain a permit.
    pub(crate) fn read_session<T>(
        &mut self,
        client: &Client<'_, R>,
        id: &str,
        deliver: impl FnOnce() -> T,
    ) -> Result<T, Invalid> {
        self.pinned(
            client,
            || None,
            |live, state, person, _| {
                live.require(state, person, id, &Origin::Direct, Right::Read)
                    .map(|(_, policy)| policy.epoch)
            },
            |epoch, live, current| {
                if live.current(client.target.human, &Origin::Direct)?.epoch != epoch || !current()
                {
                    return Err(Invalid);
                }
                Ok(deliver())
            },
        )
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
    /// Both direct input and a structured Space mention require an explicit
    /// Send grant for this exact origin. Pending means queued for execution,
    /// not awaiting owner approval. Publication is a separate decision.
    pub(crate) fn accept(
        &mut self,
        client: &Client<'_, R>,
        request: Send<'_>,
    ) -> Result<Admission, Invalid> {
        let _window = request.pin()?;
        self.pinned(
            client,
            || None,
            |desk, state, person, _| {
                let (revision, _) =
                    desk.require(state, person, request.session, request.origin, Right::Send)?;
                if request.operation == [0; 32] || request.text.trim().is_empty() {
                    return Err(Invalid);
                }
                let digest = request.digest(
                    scope_key(desk.owner, &desk.id, desk.personal),
                    person,
                    revision,
                )?;
                desk.host
                    .pending
                    .prune(scope_key(desk.owner, &desk.id, desk.personal), state)?;
                let _chat = request.chat(desk, Some(client))?;
                if let Some(saved) = state.receipts.get(&request.operation) {
                    return (saved.person == *person.as_bytes()
                        && saved.revision == revision
                        && saved.digest == digest
                        && saved.phase != Phase::Withdrawn)
                        .then_some(Admission::Retry(saved.phase))
                        .ok_or(Invalid);
                }
                // Bound concurrent work, never lifetime throughput. A revoked
                // start holds the execution slot but not a fresh grant's quota.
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
            },
            |admission, desk, _| {
                if admission == Admission::New
                    && let Some(mention) = request.mention
                {
                    desk.host.pending.track(mention)?;
                }
                Ok(admission)
            },
        )
    }
    /// Only the session owner can authorize publication. A tool approval or
    /// send grant does not confer this right. This does not release the text.
    #[cfg(test)]
    pub(crate) fn approve_publication(
        &mut self,
        client: &Client<'_, R>,
        sender: IdentityId,
        request: Send<'_>,
        reply: &str,
    ) -> Result<Publication, Invalid> {
        let _window = request.pin()?;
        self.live(client, |desk, state, actor| {
            if actor != desk.owner.human {
                return Err(Invalid);
            }
            let (saved, current) = desk.receipt(state, sender, request, Phase::Started)?;
            let _chat = request.chat(desk, None)?;
            desk.publication(request, *saved, current.epoch, result_digest(reply, &[]))
        })
    }
    pub(crate) fn start(
        &mut self,
        client: &Client<'_, R>,
        request: Send<'_>,
    ) -> Result<Run, Invalid> {
        let _window = request.pin()?;
        let scope = self.ledger.scope();
        let executor = self.executor;
        self.live(client, |desk, state, person| {
            desk.receipt(state, person, request, Phase::Pending)?;
            desk.host
                .pending
                .prune(scope_key(desk.owner, &desk.id, desk.personal), state)?;
            let _chat = request.chat(desk, Some(client))?;
            state.claim(request.operation).ok_or(Invalid)?;
            Ok(Run {
                scope,
                executor,
                operation: request.operation,
            })
        })
    }

    /// Host-only maintenance before dispatch and on policy changes. Hold the
    /// membership and policy snapshot through commit. This can only withdraw
    /// pending work, never grant access, publish or interrupt a running turn.
    pub(crate) fn retire_stale(
        &mut self,
        lookup: impl Fn(&Grant) -> Validity,
    ) -> Result<(), Invalid> {
        let boot = Self::boot()?;
        self.access.sessions.authority.registry(|registry| {
            project_work::hand_over(|| {
                let live = Live::new(&self.access, registry, self.access.owner)?;
                let people: std::collections::BTreeMap<_, _> = registry
                    .active_people()?
                    .into_iter()
                    .map(|(id, role)| (*id.as_bytes(), (id, role)))
                    .collect();
                if !project_work::accepts(&self.access.id, self.project_epoch) {
                    return Err(Invalid);
                }
                let scope = self.ledger.scope();
                let remaining = self
                    .ledger
                    .update(
                        || self.access.root_current(),
                        |state| {
                            state.enter_project(self.executor, boot, self.project_epoch)?;
                            live.host.pending.prune(scope, state).ok()?;
                            let stale = state
                                .grants
                                .iter()
                                .filter(|grant| {
                                    let Some((person, role)) = people.get(&grant.person) else {
                                        return true;
                                    };
                                    let Some(saved) = grant.admissions else {
                                        return true;
                                    };
                                    if *role == vis_gateway_core::membership::Role::Guest
                                        || live.stale(*person, saved).unwrap_or(false)
                                    {
                                        return true;
                                    }
                                    match lookup(grant) {
                                        Validity::Removed => true,
                                        Validity::Current(epoch) => epoch != grant.epoch,
                                        Validity::Unknown => false,
                                    }
                                })
                                .map(|grant| (grant.person, grant.revision))
                                .collect();
                            state.withdraw_revoked(&stale);
                            Some(mention::Pending::remaining(state))
                        },
                    )
                    .map_err(|_| Invalid)?;
                live.host.pending.retain(scope, &remaining)
            })
        })
    }

    /// Private executor acknowledgement only, never a client cancellation request.
    /// A revoked sender cannot release text, but a confirmed stop still frees the slot.
    pub(crate) fn stopped(&mut self, run: &Run, reason: Stop) -> Result<(), Invalid> {
        if self.ledger.scope() != run.scope || self.executor != run.executor {
            return Err(Invalid);
        }
        self.ledger
            .update(
                || true,
                |state| {
                    state.enter_executor(run.executor)?;
                    state.settle(
                        run.operation,
                        match reason {
                            Stop::Failed => Phase::Failed,
                            Stop::Canceled => Phase::Canceled,
                            Stop::Unpublished => Phase::PublicationDenied,
                        },
                    )
                },
            )
            .map_err(|_| Invalid)
    }

    /// An explicit owner decision on a completed Space result. A missing or
    /// mismatched approval alone must not terminate anything.
    #[cfg(test)]
    pub(crate) fn deny_publication(
        &mut self,
        client: &Client<'_, R>,
        sender: IdentityId,
        request: Send<'_>,
        completed: &Run,
    ) -> Result<(), Invalid> {
        if completed.operation != request.operation
            || completed.scope != self.ledger.scope()
            || completed.executor != self.executor
        {
            return Err(Invalid);
        }
        self.live(client, |desk, state, actor| {
            if actor != desk.owner.human || !matches!(request.origin, Origin::Space(_)) {
                return Err(Invalid);
            }
            desk.receipt(state, sender, request, Phase::Started)?;
            state
                .settle(request.operation, Phase::PublicationDenied)
                .ok_or(Invalid)
        })
    }

    pub(crate) fn withdraw(
        &mut self,
        client: &Client<'_, R>,
        request: Send<'_>,
    ) -> Result<(), Invalid> {
        self.live(client, |desk, state, person| {
            desk.receipt(state, person, request, Phase::Pending)?;
            state.withdraw(request.operation).ok_or(Invalid)
        })
    }
    #[cfg(test)]
    pub(crate) fn release<'r>(
        &mut self,
        client: &Client<'_, R>,
        request: Send<'_>,
        reply: &'r str,
    ) -> Result<(Origin, &'r str), Invalid> {
        self.release_checked(
            client,
            request,
            result_digest(reply, &[]),
            || Ok(()),
            |_| delivery::Delivery::Accepted,
        )?;
        Ok((request.origin.clone(), reply))
    }
    fn release_checked<T>(
        &mut self,
        client: &Client<'_, R>,
        request: Send<'_>,
        reply: [u8; 32],
        pin: impl FnOnce() -> Result<T, Invalid>,
        deliver: impl FnOnce(&dyn Fn() -> bool) -> delivery::Delivery,
    ) -> Result<delivery::Delivery, Invalid> {
        let _window = request.pin()?;
        self.pinned(
            client,
            || None,
            |desk, state, person, _| {
                let (saved, current) = desk.receipt(state, person, request, Phase::Started)?;
                let consent = match request.origin {
                    Origin::Space(_) => Some(desk.host.consent.pin(desk.publication(
                        request,
                        *saved,
                        current.epoch,
                        reply,
                    )?)?),
                    Origin::Direct => None,
                };
                let guard = pin()?;
                let chat = request.chat(desk, Some(client))?;
                state
                    .settle(request.operation, Phase::Released)
                    .ok_or(Invalid)?;
                Ok((guard, consent, chat, current))
            },
            |(_guard, _consent, _chat, expected), access, current| {
                // Commit before crossing the boundary. An expired proof or a lost
                // acknowledgement cannot make this operation replayable.
                let policy = access.current(client.target.human, request.origin);
                if !policy.is_ok_and(|now| now.epoch == expected.epoch) || !current() {
                    return Ok(delivery::Delivery::Unconfirmed);
                }
                Ok(deliver(current))
            },
        )
    }
}
impl<R: Admissions> Live<'_, '_, R> {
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
            || saved.digest
                != request.digest(
                    scope_key(self.owner, &self.id, self.personal),
                    person,
                    revision,
                )?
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
        reply: [u8; 32],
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
            reply,
        })
    }
    fn current(&self, person: IdentityId, origin: &Origin) -> Result<Current, Invalid> {
        (self.host.policy)(Scope {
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
        if grant.epoch != current.epoch || grant.admissions != Some(self.admissions(person)?) {
            return Err(Invalid);
        }
        Ok((grant.revision, current))
    }
}
