//! One host-owned consent slot per approval. Installation receipts and delegated
//! grants cannot populate it. Never serialize it or keep it alive from a job.
use super::quota::{Budget, Reservation};
use super::{Boundary, Isolation, Key, Permit, denied};
use crate::store::backend::Handle;
use std::collections::BTreeMap;
use std::time::{Duration, Instant};
use std::{
    io,
    num::NonZeroU64,
    sync::{Arc, Mutex, MutexGuard},
};
use vis_gateway_core::membership::Actor;

#[derive(Clone, PartialEq, Eq)]
pub(in super::super) enum Resource {
    Session(String),
    Space(String),
}

/// One positive decision from each independent source, never a union of roles.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(in super::super) enum Layer {
    Caller,
    Council,
    Provider,
    Export,
    Resources,
    Policy,
}

impl Layer {
    pub(in super::super) const ALL: [Self; 6] = [
        Self::Caller,
        Self::Council,
        Self::Provider,
        Self::Export,
        Self::Resources,
        Self::Policy,
    ];
}

/// Resolve these rows from one trusted snapshot. Missing rights omit the row.
/// Each source advances its revision on every change, including revoke/regrant.
#[derive(PartialEq, Eq)]
pub(in super::super) struct Grant {
    pub origin: String,
    pub subject: String,
    pub resource: Resource,
    pub provider: (String, String),
    pub export: String,
    pub package: Key,
    pub manifest: [u8; 32],
    pub operation: String,
    pub require_jail: bool,
    pub revision: NonZeroU64,
    pub expires_at: u64,
}

/// One fence per trusted snapshot, shared across every cache that uses it.
/// Before changing any source, retire its snapshots outside row locks. A
/// replacement always gets a new fence, even if its rights are identical.
#[derive(Clone)]
pub(in super::super) struct Epoch(Arc<tokio::sync::watch::Sender<bool>>);

impl Epoch {
    pub(in super::super) fn new() -> Self {
        Self(Arc::new(tokio::sync::watch::channel(false).0))
    }

    pub(in super::super) fn retire(&self) {
        self.0.send_replace(true);
    }
}

impl PartialEq for Epoch {
    fn eq(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.0, &other.0)
    }
}
impl Eq for Epoch {}

pub(in super::super) struct Authority<'a> {
    pub epoch: Epoch,
    pub actor: Actor<'a>,
    pub origin: &'a str,
    pub target: &'a str,
    pub resource: Resource,
    pub handle: Option<Handle>,
    pub grants: BTreeMap<Layer, Grant>,
    /// Earliest credential, policy or grant deadline, in Unix milliseconds.
    pub expires_at: u64,
}

#[derive(PartialEq, Eq)]
struct Binding {
    epoch: Epoch,
    permit: Permit,
    origin: String,
    subject: String,
    resource: Resource,
    handle: Option<Handle>,
    grants: BTreeMap<Layer, Grant>,
    expires_at: u64,
}

pub(in super::super) struct Current {
    binding: Binding,
    now_at: u64,
}

impl Current {
    pub(in super::super) fn new(
        permit: Permit,
        authority: Authority<'_>,
        now_at: u64,
    ) -> io::Result<Self> {
        let Actor::User { audience, subject } = authority.actor else {
            return Err(denied());
        };
        let (Resource::Session(id) | Resource::Space(id)) = &authority.resource;
        let boundary = if authority.origin != authority.target {
            Boundary::Federated
        } else if subject == permit.provider.1 {
            Boundary::SameUserLocal
        } else {
            Boundary::OtherUserLocal
        };
        if [subject, authority.origin, authority.target, id]
            .iter()
            .any(|id| id.is_empty() || id.trim() != *id)
            || audience != authority.target
            || authority.target != permit.provider.0
            || permit.boundary != boundary
            || now_at >= authority.expires_at
        {
            return Err(denied());
        }
        let mut expires_at = authority.expires_at;
        for layer in Layer::ALL {
            let grant = authority.grants.get(&layer).ok_or_else(denied)?;
            if grant.origin != authority.origin
                || grant.subject != subject
                || grant.resource != authority.resource
                || grant.provider != permit.provider
                || grant.export != permit.export
                || grant.package != permit.package
                || grant.manifest != permit.manifest
                || grant.operation != permit.operation
                || now_at >= grant.expires_at
                || ((grant.require_jail
                    || boundary != Boundary::SameUserLocal
                    || permit.require_jail)
                    && permit.isolation != Isolation::Jailed)
            {
                return Err(denied());
            }
            expires_at = expires_at.min(grant.expires_at);
        }
        if let Some(handle) = &authority.handle {
            let kind = match &authority.resource {
                Resource::Session(_) => "session",
                Resource::Space(_) => "space",
            };
            if boundary == Boundary::Federated
                || !handle.matches(
                    authority.target,
                    subject,
                    &permit.provider.1,
                    &format!("{kind}:{id}"),
                )
            {
                return Err(denied());
            }
        }
        Ok(Self {
            now_at,
            binding: Binding {
                epoch: authority.epoch,
                permit,
                origin: authority.origin.into(),
                subject: subject.into(),
                resource: authority.resource,
                handle: authority.handle,
                grants: authority.grants,
                expires_at,
            },
        })
    }
}

pub(super) struct LocalSession<'a> {
    pub permit: &'a Permit,
    pub subject: &'a str,
    pub resource: &'a Resource,
    pub expires_at: u64,
}

impl Current {
    pub(super) fn local_session(&self) -> io::Result<LocalSession<'_>> {
        let binding = &self.binding;
        if !matches!(binding.resource, Resource::Session(_))
            || binding.permit.boundary == Boundary::Federated
            || binding.permit.isolation != Isolation::Jailed
        {
            return Err(denied());
        }
        Ok(LocalSession {
            permit: &binding.permit,
            subject: &binding.subject,
            resource: &binding.resource,
            expires_at: binding.expires_at,
        })
    }
}

/// Read the live principal, grant intersection, policy, export and clock again.
/// Reads run under the decision lock. They must not call back into the cache.
/// Serialize changes with dispatch; never revoke while holding a row lock.
pub(in super::super) type Review = Arc<dyn Fn() -> io::Result<Current> + Send + Sync>;

struct Decision {
    binding: Binding,
    expires_at: u64,
    last_at: Mutex<Option<u64>>,
    revoked: tokio::sync::watch::Sender<bool>,
}

pub(super) struct Guard<'a> {
    _running: Option<MutexGuard<'a, bool>>,
    _epoch: tokio::sync::watch::Ref<'a, bool>,
    _decision: MutexGuard<'a, Option<u64>>,
    _artifact: Option<MutexGuard<'a, bool>>,
}

impl Decision {
    fn guard(&self, review: &Review) -> io::Result<Guard<'_>> {
        let mut last = self.last_at.lock().map_err(|_| denied())?;
        // Consume the prior timestamp first. A failed live read (including
        // expired credentials) must not leave the old decision reusable.
        let previous = last.take().ok_or_else(denied)?;
        let current = review()?;
        if current.now_at >= self.expires_at
            || current.now_at < previous
            || current.binding != self.binding
        {
            return Err(denied());
        }
        // Retirement either wins after review or waits until the guarded
        // irreversible action finishes. Never retire inside that action.
        let epoch = self.binding.epoch.0.borrow();
        if *epoch {
            return Err(denied());
        }
        let artifact = match &self.binding.handle {
            Some(handle) => Some(handle.guard().ok_or_else(denied)?),
            None => None,
        };
        *last = Some(current.now_at);
        Ok(Guard {
            _running: None,
            _epoch: epoch,
            _decision: last,
            _artifact: artifact,
        })
    }
}

/// Dropping or replacing the slot invalidates all outstanding queue tickets,
/// even when a new approval covers exactly the same operation.
#[derive(Default)]
pub(in super::super) struct Cache(Option<Arc<Decision>>, #[cfg(test)] Option<Arc<Budget>>);

impl Drop for Cache {
    fn drop(&mut self) {
        self.revoke();
    }
}

impl Cache {
    #[cfg(test)]
    pub(super) fn isolated() -> Self {
        Self(None, Some(Arc::default()))
    }

    #[cfg(test)]
    pub(super) fn counts(&self) -> (u64, usize) {
        self.1.as_ref().unwrap().counts()
    }

    #[cfg(test)]
    fn budget(&self, permit: &Permit) -> io::Result<Arc<Budget>> {
        if let Some(budget) = &self.1 {
            return Ok(budget.clone());
        }
        super::quota::for_export(permit)
    }

    /// Only after explicit local consent to the displayed binding and deadline.
    pub(in super::super) fn approve(
        &mut self,
        displayed: Current,
        expires_at: u64,
        review: &Review,
    ) -> io::Result<()> {
        self.revoke();
        let decision = Decision {
            expires_at: expires_at.min(displayed.binding.expires_at),
            binding: displayed.binding,
            last_at: Mutex::new(Some(displayed.now_at)),
            revoked: tokio::sync::watch::channel(false).0,
        };
        drop(decision.guard(review)?);
        self.0 = Some(Arc::new(decision));
        Ok(())
    }

    pub(in super::super) fn revoke(&mut self) {
        // Wait for any committed spawn, write or delivery, never its response.
        if let Some(decision) = self.0.take() {
            *decision
                .last_at
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner) = None;
            decision.revoked.send_replace(true);
        }
    }

    pub(super) fn live(&self, review: &Review) -> bool {
        self.0
            .as_ref()
            .is_some_and(|decision| decision.guard(review).is_ok())
    }

    pub(in super::super) fn queue(&self, review: Review) -> io::Result<Queued> {
        let decision = self.0.as_ref().ok_or_else(denied)?;
        let timeout = Duration::from_millis(
            decision
                .binding
                .permit
                .limits
                .timeout_ms
                .get()
                .min(10_800_000),
        );
        let deadline = Instant::now() + timeout;
        drop(decision.guard(&review)?);
        Ok(Queued {
            deadline,
            #[cfg(test)]
            budget: self.budget(&decision.binding.permit)?,
            #[cfg(not(test))]
            budget: super::quota::for_export(&decision.binding.permit)?,
            running: Mutex::new(true),
            decision: decision.clone(),
            review,
        })
    }
}

pub(in super::super) struct Queued {
    pub(super) deadline: Instant,
    budget: Arc<Budget>,
    running: Mutex<bool>,
    decision: Arc<Decision>,
    review: Review,
}

impl Queued {
    pub(super) fn caller(&self) -> Actor<'_> {
        let binding = &self.decision.binding;
        Actor::User {
            audience: &binding.origin,
            subject: &binding.subject,
        }
    }

    /// Wake immediately on consent withdrawal. Recheck other live rows even
    /// when a silent worker never sends a frame. This is not a delivery fence.
    pub(super) async fn revoked(&self) {
        let mut signal = self.decision.revoked.subscribe();
        let mut grants = self.decision.binding.epoch.0.subscribe();
        loop {
            tokio::select! {
                _ = grants.wait_for(|retired| *retired) => return,
                _ = signal.wait_for(|revoked| *revoked) => return,
                () = tokio::time::sleep(Duration::from_millis(100)) => {
                    if self.check().is_err() {return;}
                }
            }
        }
    }

    pub(super) fn token(&self) -> Option<&str> {
        self.decision.binding.handle.as_ref().map(Handle::token)
    }
    pub(super) fn permit(&self) -> &Permit {
        &self.decision.binding.permit
    }
    pub(super) fn check(&self) -> io::Result<()> {
        self.guard().map(drop)
    }

    pub(super) fn guard(&self) -> io::Result<Guard<'_>> {
        let mut guard = self.decision.guard(&self.review)?;
        let running = self.running.lock().map_err(|_| denied())?;
        if !*running || Instant::now() >= self.deadline {
            return Err(denied());
        }
        guard._running = Some(running);
        Ok(guard)
    }

    pub(super) fn reserve(&self) -> io::Result<Reservation> {
        self.budget.reserve(self.permit().limits, self.deadline)
    }

    pub(super) fn stop(&self) {
        *self
            .running
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner) = false;
    }

    pub(super) fn delivery(&self) -> io::Result<Guard<'_>> {
        let guard = self.decision.guard(&self.review)?;
        if Instant::now() >= self.deadline {
            return Err(denied());
        }
        Ok(guard)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::host::extensions::package::session::direct::tests::approval::valid;

    #[test]
    fn separate_approvals_share_the_export_even_after_reapproval() {
        let review = valid(10);
        let mut a = Cache::default();
        let mut b = Cache::default();
        for cache in [&mut a, &mut b] {
            cache.approve(review().unwrap(), 50, &review).unwrap();
        }
        let ticket = a.queue(review.clone()).unwrap();
        let slot = ticket.reserve().unwrap();
        assert!(b.queue(review.clone()).unwrap().reserve().is_err());
        slot.start().unwrap();
        drop((slot, ticket, a, b));
        let mut fresh = Cache::default();
        fresh.approve(review().unwrap(), 50, &review).unwrap();
        assert!(fresh.queue(review).unwrap().reserve().is_err());
    }

    #[test]
    fn expired_completion_cannot_cross_the_host_boundary() {
        let review = valid(10);
        let mut cache = Cache::isolated();
        cache.approve(review().unwrap(), 50, &review).unwrap();
        let mut queued = cache.queue(review).unwrap();
        queued.deadline = Instant::now();
        assert!(queued.delivery().is_err());
    }

    #[test]
    fn retirement_between_review_and_write_denies_the_stale_snapshot() {
        use std::{
            io::Write,
            sync::atomic::{AtomicBool, Ordering},
        };
        let epoch = Epoch::new();
        let retire = Arc::new(AtomicBool::new(false));
        let switch = retire.clone();
        let review: Review = Arc::new(move || {
            let mut current = valid(10)()?;
            current.binding.epoch = epoch.clone();
            if switch.load(Ordering::SeqCst) {
                epoch.retire();
            }
            Ok(current)
        });
        let mut cache = Cache::default();
        cache.approve(review().unwrap(), 50, &review).unwrap();
        let queued = Arc::new(cache.queue(review).unwrap());
        let mut input = super::super::Input {
            pipe: Box::new(io::sink()),
            queued,
        };
        retire.store(true, Ordering::SeqCst);
        assert!(input.write_all(b"late").is_err());
    }

    #[test]
    fn the_decision_stays_locked_through_the_actual_pipe_write() {
        use std::io::Write;
        struct Probe(Arc<Decision>);
        impl Write for Probe {
            fn write(&mut self, data: &[u8]) -> io::Result<usize> {
                assert!(matches!(
                    self.0.last_at.try_lock(),
                    Err(std::sync::TryLockError::WouldBlock)
                ));
                Ok(data.len())
            }
            fn flush(&mut self) -> io::Result<()> {
                Ok(())
            }
        }
        let mut cache = Cache::default();
        cache.approve(valid(10)().unwrap(), 50, &valid(10)).unwrap();
        let queued = Arc::new(cache.queue(valid(11)).unwrap());
        let mut input = super::super::Input {
            pipe: Box::new(Probe(queued.decision.clone())),
            queued,
        };
        input.write_all(b"first").unwrap();
        cache.revoke();
        assert!(input.write_all(b"second").is_err());
    }

    #[test]
    fn revocation_fences_tickets_even_while_another_check_holds_the_decision() {
        for replace in [false, true] {
            let mut cache = Cache::default();
            cache.approve(valid(10)().unwrap(), 50, &valid(10)).unwrap();
            let queued = cache.queue(valid(11)).unwrap();
            let in_flight = queued.decision.clone();
            if replace {
                cache.approve(valid(12)().unwrap(), 50, &valid(12)).unwrap();
                assert!(cache.queue(valid(13)).is_ok());
            } else {
                drop(cache);
            }
            assert!(queued.check().is_err());
            assert!(in_flight.guard(&valid(14)).is_err());
        }
    }
}
