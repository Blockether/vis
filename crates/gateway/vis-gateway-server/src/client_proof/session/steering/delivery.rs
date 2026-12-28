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

/// A host may only install a decision produced by owner authorization. Withdrawal
/// drains any synchronous Space delivery already using that exact decision.
#[derive(Default)]
pub(crate) struct Consent(RwLock<Option<super::Publication>>);
impl Consent {
    pub(crate) fn set(&self, decision: Option<super::Publication>) -> Result<(), Invalid> {
        *self.0.write().map_err(|_| Invalid)? = decision;
        Ok(())
    }
    pub(super) fn pin(
        &self,
        expected: super::Publication,
    ) -> Result<RwLockReadGuard<'_, Option<super::Publication>>, Invalid> {
        let guard = self.0.read().map_err(|_| Invalid)?;
        if guard.as_ref() != Some(&expected) {
            return Err(Invalid);
        }
        Ok(guard)
    }
    #[cfg(test)]
    pub(crate) fn writable(&self) -> bool {
        self.0.try_write().is_ok()
    }
}

pub(crate) struct Host<'a> {
    pub(crate) base: &'a std::path::Path,
    pub(super) consent: &'a Consent,
    pub(super) policy: &'a Policy<'a>,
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
}

/// Released is durable before handoff. Neither outcome permits a retry.
#[derive(Debug, PartialEq, Eq)]
pub(crate) enum Delivery {
    Accepted,
    Unconfirmed,
}

pub(crate) struct Permit<'a> {
    issuer: &'a RwLock<u64>,
    generation: u64,
    scope: [u8; 32],
    executor: NonZeroU64,
    sender: Target,
    pub(super) request: Send<'a>,
    pub(super) model: Model<'a>,
    receiver: &'a dyn Receiver,
}

impl<'p> Host<'p> {
    pub(crate) fn new(
        policy: &'p Policy<'p>,
        consent: &'p Consent,
        base: &'p std::path::Path,
    ) -> Self {
        Self {
            policy,
            base,
            consent,
            generation: RwLock::new(0),
        }
    }

    /// Drain synchronous handoffs and invalidate every outstanding permit.
    /// Membership, isolation and assignment changes must also rotate policy epochs.
    pub(crate) fn fence(&self) -> Result<(), Invalid> {
        let mut generation = self.generation.write().map_err(|_| Invalid)?;
        *generation = generation.checked_add(1).ok_or(Invalid)?;
        Ok(())
    }

    /// Only after the host has verified the isolation, provider and endpoint.
    pub(crate) fn authorize<'a, R: Admissions>(
        &'a self,
        desk: &mut Desk<'_, R>,
        sender: &Client<'_, R>,
        request: Send<'a>,
        model: Model<'a>,
        receiver: &'a dyn Receiver,
    ) -> Result<Permit<'a>, Invalid> {
        if !std::ptr::eq(&self.generation, &desk.access.host.generation)
            || model.name.trim().is_empty()
        {
            return Err(Invalid);
        }
        let generation = self.generation.read().map_err(|_| Invalid)?;
        desk.live(sender, |access, state, person| {
            access.receipt(state, person, request, Phase::Pending)?;
            Ok(())
        })?;
        Ok(Permit {
            issuer: &self.generation,
            generation: *generation,
            scope: desk.ledger.scope(),
            executor: desk.executor,
            sender: sender.target,
            request,
            model,
            receiver,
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
    pub(super) fn deliver(&self, owner: IdentityId, text: &str) -> Delivery {
        self.receiver.accept(Reply {
            gateway: self.sender.gateway,
            owner,
            sender: self.sender.human,
            session: self.request.session,
            origin: self.request.origin,
            operation: self.request.operation,
            text,
        })
    }
}
