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
        let bound = desk.live(owner, |access, state, actor| {
            if actor != access.owner.human {
                return Err(Invalid);
            }
            let mut seen = std::collections::BTreeSet::new();
            let mut bound = Vec::new();
            for route in routes {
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
            Ok(bound)
        })?;
        *generation = generation.checked_add(1).ok_or(Invalid)?;
        Ok(Routes {
            issuer: &self.generation,
            generation: *generation,
            scope: desk.ledger.scope(),
            executor: desk.executor,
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
    bound: Vec<BoundRoute<'a>>,
}
impl Permit<'_> {
    /// A trusted host freezes authorized outputs of this exact task, never
    /// caller-supplied attachment IDs or a session-wide list.
    pub(crate) fn with_outputs(
        mut self,
        operation: [u8; 32],
        files: Vec<vis_store_sqlite::spaces::chat::File>,
        labels: Vec<&'static str>,
    ) -> Result<Self, Invalid> {
        let mut unique = std::collections::BTreeSet::new();
        if files.len() != labels.len()
            || labels.iter().any(|label| {
                label.trim().is_empty()
                    || label.len() > 96
                    || !label
                        .bytes()
                        .all(|b| b.is_ascii_alphanumeric() || b" -_".contains(&b))
                    || !unique.insert(*label)
            })
            || self.request.operation != operation
            || !matches!(self.destination, Destination::History)
            || self.request.mention.and_then(|m| m.chat.as_ref()).is_none()
        {
            return Err(Invalid);
        }
        vis_store_sqlite::spaces::chat::agent::validate_files(&files).map_err(|_| Invalid)?;
        self.labels = labels;
        self.outputs = files;
        Ok(self)
    }
}
impl Routes<'_> {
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
