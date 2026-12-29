//! Trusted bootstrap owns the policy and issues one-operation execution permits.
//! No address, provider or delivery callback comes from the requesting client.
use super::{
    Admissions, Client, Desk, IdentityId, Invalid, Origin, Phase, Policy, Send, Target,
    executor::Model,
};
use std::{
    num::NonZeroU64,
    sync::{RwLock, RwLockReadGuard},
};

pub(crate) struct Host<'a> {
    pub(crate) base: &'a std::path::Path,
    pub(super) policy: &'a Policy<'a>,
    pub(super) pending: super::mention::Pending,
    generation: RwLock<u64>,
}

/// The receiver is a trusted, synchronous local handoff. Never block, reenter
/// gateway locks or queue deferred authority. Space transport is not installed.
pub(crate) trait Receiver {
    fn accept(&self, reply: Reply<'_>) -> Delivery;
}

pub(crate) struct Reply<'a> {
    pub gateway: IdentityId,
    pub owner: IdentityId,
    pub sender: IdentityId,
    pub session: &'a str,
    pub origin: &'a Origin,
    pub operation: [u8; 32],
    pub text: &'a str,
    pub audience: Option<&'a [[u8; 32]]>,
}

/// Released is durable before handoff. Neither outcome permits a retry.
#[derive(Debug, PartialEq, Eq)]
pub(crate) enum Delivery {
    Accepted,
    Unconfirmed,
}

#[derive(Clone, Copy)]
pub(crate) enum Destination<'a> {
    Local(&'a dyn Receiver),
    History,
}

pub(crate) struct Permit<'a> {
    issuer: &'a RwLock<u64>,
    generation: u64,
    scope: [u8; 32],
    executor: NonZeroU64,
    session: vis_store_sqlite::steering::SessionEpoch,
    sender: Target,
    pub(super) request: Send<'a>,
    pub(super) model: Model<'a>,
    pub(super) destination: Destination<'a>,
    pub(super) labels: Vec<&'static str>,
    pub(super) outputs: Vec<vis_store_sqlite::spaces::chat::File>,
}

impl<'p> Host<'p> {
    pub(crate) fn new(policy: &'p Policy<'p>, base: &'p std::path::Path) -> Self {
        Self {
            policy,
            base,
            pending: Default::default(),
            generation: RwLock::new(0),
        }
    }

    /// Drain synchronous handoffs and invalidate every outstanding permit.
    /// Membership, isolation and assignment changes must also rotate policy epochs.
    #[cfg(test)]
    pub(crate) fn pending_count(&self) -> usize {
        self.pending.count()
    }
    pub(crate) fn fence(&self) -> Result<(), Invalid> {
        let mut generation = self.generation.write().map_err(|_| Invalid)?;
        *generation = generation.checked_add(1).ok_or(Invalid)?;
        Ok(())
    }

    /// Install one complete routing table for this desk. Only the trusted host
    /// chooses the model and the synchronous receiver. No fallback between origins.
    pub(crate) fn configure<'a, R: Admissions>(
        &'a self,
        desk: &mut Desk<'_, R>,
        owner: &Client<'_, R>,
        routes: Vec<Route<'a>>,
    ) -> Result<Routes<'a>, Invalid> {
        if !std::ptr::eq(&self.generation, &desk.access.host.generation) {
            return Err(Invalid);
        }
        let mut generation = self.generation.write().map_err(|_| Invalid)?;
        let (session, bound) = desk.live(owner, |access, state, actor| {
            if actor != access.owner.human {
                return Err(Invalid);
            }
            let mut seen = std::collections::BTreeSet::new();
            let mut bound = Vec::new();
            for route in routes {
                route.model.matches(access)?;
                if matches!(
                    (route.destination, &route.origin),
                    (Destination::History, Origin::Direct)
                ) || route.model.name.trim().is_empty()
                    || !seen.insert((
                        *route.sender.as_bytes(),
                        route.origin.space().map(str::to_owned),
                    ))
                {
                    return Err(Invalid);
                }
                let (revision, current) = access.require(
                    state,
                    route.sender,
                    &access.id,
                    &route.origin,
                    super::Right::Send,
                )?;
                if current.epoch != route.epoch {
                    return Err(Invalid);
                }
                bound.push(BoundRoute { route, revision });
            }
            Ok((access.gate.capture(&access.pin), bound))
        })?;
        *generation = generation.checked_add(1).ok_or(Invalid)?;
        Ok(Routes {
            issuer: &self.generation,
            generation: *generation,
            scope: desk.ledger.scope(),
            executor: desk.executor,
            session,
            bound,
        })
    }
}

pub(crate) struct Route<'a> {
    pub sender: IdentityId,
    pub origin: Origin,
    pub epoch: NonZeroU64,
    pub model: Model<'a>,
    pub destination: Destination<'a>,
}
struct BoundRoute<'a> {
    route: Route<'a>,
    revision: u64,
}
pub(crate) struct Routes<'a> {
    issuer: &'a RwLock<u64>,
    generation: u64,
    scope: [u8; 32],
    executor: NonZeroU64,
    session: vis_store_sqlite::steering::SessionEpoch,
    bound: Vec<BoundRoute<'a>>,
}
impl Model<'_> {
    // Only an explicit session preference can select the host transport.
    // Never inherit a default account, a previous turn or a client model.
    fn matches<R>(&self, live: &super::Live<'_, '_, R>) -> Result<(), Invalid> {
        use vis_store::SessionStore;
        let session = live
            .sessions
            .store
            .session_get(&live.id)
            .map_err(|_| Invalid)?
            .ok_or(Invalid)?;
        let pref = session.model_pref.ok_or(Invalid)?;
        if session.archived_at.is_some()
            || session.runtime_id != self.runtime
            || pref.provider != self.provider_id
            || pref.model != self.name
            || pref.account.as_deref() != self.account
        {
            return Err(Invalid);
        }
        Ok(())
    }
}
impl Permit<'_> {
    pub(super) fn validate<R>(&self, live: &super::Live<'_, '_, R>) -> Result<(), Invalid> {
        if !live.gate.current(&live.pin, &self.session) {
            return Err(Invalid);
        }
        self.model.matches(live)
    }
    /// A trusted host freezes receipts from the original iteration save.
    /// No client IDs, arbitrary byte copies or session-wide attachment listing.
    pub(crate) fn with_outputs<R: Admissions>(
        mut self,
        desk: &mut Desk<'_, R>,
        sender: &Client<'_, R>,
        receipts: &[vis_store_sqlite::steering::outputs::Receipt],
    ) -> Result<Self, Invalid> {
        if !matches!(self.destination, Destination::History)
            || self.request.mention.and_then(|m| m.chat.as_ref()).is_none()
            || !self.outputs.is_empty()
        {
            return Err(Invalid);
        }
        let files = {
            let _guard = self.pin(desk, sender)?;
            let _window = self.request.pin()?;
            desk.live(sender, |live, state, person| {
                self.validate(live)?;
                live.receipt(state, person, self.request, Phase::Pending)?;
                let _chat = self.request.chat(live, Some(sender))?;
                vis_store_sqlite::steering::outputs::load(
                    live.sessions.store,
                    &live.id,
                    self.request.operation,
                    receipts,
                )
                .map_err(|_| Invalid)
            })?
        };
        self.labels = receipts.iter().map(|r| r.label()).collect();
        self.outputs = files;
        Ok(self)
    }
}
impl<'model> Routes<'model> {
    /// Bind an operator-selected model only to a currently granted revision.
    pub(super) fn bind_space<R: Admissions>(
        &mut self,
        desk: &mut Desk<'_, R>,
        client: &Client<'_, R>,
        space: &vis_codec::id::SharedSpaceId,
        model: Model<'model>,
    ) -> Result<(), Invalid> {
        let generation = self.issuer.read().map_err(|_| Invalid)?;
        if *generation != self.generation
            || !std::ptr::eq(self.issuer, &desk.access.host.generation)
            || self.scope != desk.ledger.scope()
            || self.executor != desk.executor
        {
            return Err(Invalid);
        }
        let origin = Origin::Space(space.clone());
        let (revision, current) = desk.live(client, |live, state, actor| {
            if !live.gate.current(&live.pin, &self.session) {
                return Err(Invalid);
            }
            model.matches(live)?;
            live.require(state, actor, &live.id, &origin, super::Right::Send)
        })?;
        let sender = client.target.human;
        self.bound
            .retain(|b| b.route.sender != sender || b.route.origin != origin);
        self.bound.push(BoundRoute {
            revision,
            route: Route {
                sender,
                origin,
                model,
                epoch: current.epoch,
                destination: Destination::History,
            },
        });
        Ok(())
    }

    /// Only a live Space history route can admit a new HTTP job.
    pub(super) fn ready<R: Admissions>(
        &self,
        desk: &mut Desk<'_, R>,
        sender: &Client<'_, R>,
        space: &vis_codec::id::SharedSpaceId,
    ) -> Result<RwLockReadGuard<'_, u64>, Invalid> {
        let generation = self.issuer.read().map_err(|_| Invalid)?;
        if *generation != self.generation
            || !std::ptr::eq(self.issuer, &desk.access.host.generation)
            || self.scope != desk.ledger.scope()
            || self.executor != desk.executor
        {
            return Err(Invalid);
        }
        let origin = Origin::Space(space.clone());
        let bound = self
            .bound
            .iter()
            .find(|b| {
                b.route.sender == sender.target.human
                    && b.route.origin == origin
                    && matches!(b.route.destination, Destination::History)
            })
            .ok_or(Invalid)?;
        desk.live(sender, |live, state, person| {
            if !live.gate.current(&live.pin, &self.session) {
                return Err(Invalid);
            }
            bound.route.model.matches(live)?;
            let (revision, current) =
                live.require(state, person, &live.id, &origin, super::Right::Send)?;
            if revision != bound.revision || current.epoch != bound.route.epoch {
                return Err(Invalid);
            }
            Ok(())
        })?;
        Ok(generation)
    }

    /// Match an already queued send against standing host routes, not a
    /// per-request owner decision.
    pub(crate) fn authorize<'a, R: Admissions>(
        &'a self,
        desk: &mut Desk<'_, R>,
        sender: &Client<'_, R>,
        request: Send<'a>,
    ) -> Result<Permit<'a>, Invalid> {
        if matches!(request.origin, Origin::Space(_)) != request.mention.is_some() {
            return Err(Invalid);
        }
        if !std::ptr::eq(self.issuer, &desk.access.host.generation)
            || self.scope != desk.ledger.scope()
            || self.executor != desk.executor
        {
            return Err(Invalid);
        }
        let generation = self.issuer.read().map_err(|_| Invalid)?;
        if *generation != self.generation {
            return Err(Invalid);
        }
        let _window = request.pin()?;
        let bound = self
            .bound
            .iter()
            .find(|b| b.route.sender == sender.target.human && b.route.origin == *request.origin)
            .ok_or(Invalid)?;
        desk.live(sender, |access, state, person| {
            if !access.gate.current(&access.pin, &self.session) {
                return Err(Invalid);
            }
            bound.route.model.matches(access)?;
            let (saved, current) = access.receipt(state, person, request, Phase::Pending)?;
            let _chat = request.chat(access, Some(sender))?;
            if saved.revision != bound.revision || current.epoch != bound.route.epoch {
                return Err(Invalid);
            }
            Ok(())
        })?;
        Ok(Permit {
            issuer: self.issuer,
            generation: self.generation,
            scope: self.scope,
            executor: self.executor,
            session: self.session.clone(),
            sender: sender.target,
            request,
            model: bound.route.model,
            destination: bound.route.destination,
            labels: Vec::new(),
            outputs: Vec::new(),
        })
    }
}

impl Permit<'_> {
    pub(super) fn pin<R>(
        &self,
        desk: &Desk<'_, R>,
        sender: &Client<'_, R>,
    ) -> Result<RwLockReadGuard<'_, u64>, Invalid> {
        if !std::ptr::eq(self.issuer, &desk.access.host.generation)
            || self.scope != desk.ledger.scope()
            || self.executor != desk.executor
            || self.sender != sender.target
        {
            return Err(Invalid);
        }
        let guard = self.issuer.read().map_err(|_| Invalid)?;
        if *guard != self.generation {
            return Err(Invalid);
        }
        Ok(guard)
    }
    pub(super) fn reply<'s>(&'s self, owner: IdentityId, text: &'s str) -> Reply<'s> {
        Reply {
            gateway: self.sender.gateway,
            owner,
            sender: self.sender.human,
            session: self.request.session,
            origin: self.request.origin,
            operation: self.request.operation,
            text,
            audience: self.request.mention.map(|m| m.audience.as_slice()),
        }
    }
}
