//! One instance per gateway. The host supplies the live journal and an
//! exclusively leased ledger. Never hold the gate while waiting for a peer.
use super::{
    History, Invalid, Kind,
    credentials::{Approved, Credential, Exchange, client},
    enrollment::{Parties, Target},
};
use std::sync::{Mutex, MutexGuard};
use vis_crypto::genesis::history::Record;
use vis_store_sqlite::credentials::Credentials;

#[cfg_attr(
    not(test),
    expect(
        dead_code,
        reason = "host picker approvals stay private until authenticated routing is active"
    )
)]
#[path = "picker.rs"]
pub(crate) mod picker;

// Counts refusals that came from a busy lock, not from a decision. A read may
// then start again from its first check. A change is never repeated. A process
// serves one authority. Growth from elsewhere costs a read one more full check.
static BUSY: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);

/// A refusal is final when this number did not grow during the attempt.
pub(crate) fn busy_refusals() -> u64 {
    BUSY.load(std::sync::atomic::Ordering::SeqCst)
}

pub(crate) enum RegistryAccess {
    Busy,
    Refused,
}

impl From<Invalid> for RegistryAccess {
    fn from(_: Invalid) -> Self {
        Self::Refused
    }
}

struct State<R> {
    db: Credentials,
    registry: R,
    clocks: super::credentials::Clocks,
    streams: std::collections::HashMap<vis_crypto::IdentityId, tokio::sync::watch::Sender<()>>,
}

pub(crate) struct Client<'a, R> {
    pub authority: &'a Authority<R>,
    pub credential: &'a Credential,
    pub target: Target,
    pub parties: &'a Parties<'a>,
}

/// Read current roles from the host under the same lock as credential changes.
pub(crate) trait Membership: Approved {
    fn forget(&mut self, person: vis_crypto::IdentityId);
    fn role(
        &self,
        person: vis_crypto::IdentityId,
    ) -> Result<vis_gateway_core::membership::Role, Invalid>;
}

/// A short-lived, single-use decision for one authenticated login. The UI
/// returns the subject it displayed. Names are never removal selectors.
pub(crate) struct Removal {
    person: vis_crypto::genesis::HumanId,
    operator: Target,
    login: super::credentials::Login,
    role: vis_gateway_core::membership::Role,
    started: std::time::Instant,
}

impl<R: Membership> Client<'_, R> {
    pub(crate) fn review_removal(
        &self,
        person: vis_crypto::genesis::HumanId,
    ) -> Result<Removal, Invalid> {
        let state = self.authority.lock()?;
        let role = self.removal_role(&state, person)?;
        Ok(Removal {
            person,
            operator: self.target,
            login: self.credential.login(),
            role,
            started: std::time::Instant::now(),
        })
    }

    fn removal_role(
        &self,
        state: &State<R>,
        person: vis_crypto::genesis::HumanId,
    ) -> Result<vis_gateway_core::membership::Role, Invalid> {
        use vis_codec::etag::sha256_hex;
        use vis_gateway_core::membership::{Action, Actor, allows};
        let target = self.target;
        if target.client_purpose != super::enrollment::ClientPurpose::Interactive
            || target.human == person.id()
        {
            return Err(Invalid);
        }
        self.credential
            .validate(&state.db, target, self.parties, &state.registry)?;
        let gateway = sha256_hex(target.gateway.as_bytes());
        let actor = sha256_hex(target.human.as_bytes());
        let subject = sha256_hex(person.id().as_bytes());
        let role = state.registry.role(person.id())?;
        let roles = std::collections::BTreeMap::from([
            (actor.as_str(), state.registry.role(target.human)?),
            (subject.as_str(), role),
        ]);
        if !allows(
            &gateway,
            &roles,
            Actor::User {
                audience: &gateway,
                subject: &actor,
            },
            Action::Remove { subject: &subject },
        ) {
            return Err(Invalid);
        }
        Ok(role)
    }

    pub(crate) fn confirm_removal(&self, review: Removal, shown: &[u8; 32]) -> Result<(), Invalid> {
        let target = self.target;
        let person = review.person;
        let mut state = self.authority.lock()?;
        if target != review.operator
            || !review.login.matches(self.credential)
            || person.id().as_bytes() != shown
            || self.removal_role(&state, person)? != review.role
        {
            return Err(Invalid);
        }
        let proof = Interactive {
            target,
            credential: self.credential,
        };
        state
            .db
            .remove_member(*target.gateway.as_bytes(), *person.id().as_bytes(), || {
                proof.current() && review.started.elapsed() < std::time::Duration::from_secs(60)
            })
            .map_err(|_| Invalid)?;
        state.registry.forget(person.id());
        let streams = state.streams.remove(&person.id());
        drop(state);
        drop(streams);
        Ok(())
    }
}

/// Borrowed only for one synchronous operation under the authority lock.
#[must_use]
pub(crate) struct Interactive<'a> {
    target: Target,
    credential: &'a Credential,
}

impl Interactive<'_> {
    pub(crate) fn target(&self) -> Target {
        self.target
    }

    pub(crate) fn current(&self) -> bool {
        self.credential.access_current()
    }
}

pub struct Authority<R>(
    Mutex<State<R>>,
    /// Which coming use of the lock finds it busy. Below zero means none.
    #[cfg(test)]
    std::sync::atomic::AtomicI64,
);

impl<R> std::fmt::Debug for Authority<R> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Authority(..)")
    }
}

impl Authority<super::roster::Roster> {
    /// A signed LOCAL owner approval, never an invitation or a host grant.
    pub(super) fn enroll_browser(
        &self,
        enrollment: super::enrollment::Enrollment,
        parties: &Parties<'_>,
        proofs: [&[u8]; 2],
    ) -> Result<(), Invalid> {
        let State { db, registry, .. } = &mut *self.lock()?;
        registry
            .enroll_owner(enrollment, parties, db, proofs)
            .map(|_| ())
    }
}

impl<R: Approved> Authority<R> {
    pub fn new(db: Credentials, registry: R) -> Self {
        Self(
            Mutex::new(State {
                db,
                registry,
                clocks: Default::default(),
                streams: Default::default(),
            }),
            #[cfg(test)]
            std::sync::atomic::AtomicI64::new(-1),
        )
    }

    fn lock(&self) -> Result<MutexGuard<'_, State<R>>, Invalid> {
        self.try_lock().map_err(|_| Invalid)
    }

    // Contention, re-entry and poison never bypass serialization.
    fn try_lock(&self) -> Result<MutexGuard<'_, State<R>>, RegistryAccess> {
        let busy = || {
            BUSY.fetch_add(1, std::sync::atomic::Ordering::SeqCst);
            RegistryAccess::Busy
        };
        #[cfg(test)]
        if self.1.fetch_sub(1, std::sync::atomic::Ordering::SeqCst) == 0 {
            return Err(busy());
        }
        self.0.try_lock().map_err(|error| match error {
            std::sync::TryLockError::WouldBlock => busy(),
            std::sync::TryLockError::Poisoned(_) => RegistryAccess::Refused,
        })
    }

    /// The approved binding of one device. Not a login.
    pub(crate) fn approved(&self, client: vis_crypto::IdentityId) -> Result<Target, Invalid> {
        self.lock()?.registry.approved(client)
    }

    // Subscribe before dispatch so a concurrent removal either fails validation
    // or closes this receiver. One sender per connected human.
    pub(crate) fn watch_member(
        &self,
        person: vis_crypto::IdentityId,
    ) -> Result<tokio::sync::watch::Receiver<()>, Invalid> {
        let mut state = self.lock()?;
        state
            .streams
            .retain(|_, sender| sender.receiver_count() > 0);
        Ok(state
            .streams
            .entry(person)
            .or_insert_with(|| tokio::sync::watch::channel(()).0)
            .subscribe())
    }

    /// End the access period of one ticket. Its refresh period goes on.
    #[cfg(test)]
    pub(crate) fn expire(&self, credential: &mut Credential) {
        credential.expire_access(&mut self.lock().unwrap().db);
    }

    #[cfg(test)]
    pub(crate) fn expire_refresh(&self, credential: &mut Credential) {
        credential.expire_refresh(&mut self.lock().unwrap().db);
    }

    /// Recheck the live pins and anchored ticket under the dispatch lock.
    pub fn resume(
        &self,
        target: Target,
        parties: &Parties<'_>,
        ticket: &[u8; 64],
    ) -> Result<Credential, Invalid> {
        let mut state = self.lock()?;
        let State {
            db,
            registry,
            clocks,
            ..
        } = &mut *state;
        Credential::resume(db, target, parties, registry, ticket, clocks)
    }

    // Wait only before entry. Never replay a credential operation or proof.
    fn login_lock(&self) -> Result<MutexGuard<'_, State<R>>, Invalid> {
        use std::time::{Duration, Instant};
        let start = Instant::now();
        loop {
            match self.try_lock() {
                Ok(state) => return Ok(state),
                Err(RegistryAccess::Busy) if start.elapsed() < Duration::from_millis(20) => {
                    std::thread::sleep(Duration::from_millis(1));
                }
                Err(_) => return Err(Invalid),
            }
        }
    }

    pub(super) fn challenge<'a>(
        &self,
        client: vis_crypto::IdentityId,
        parties: impl FnOnce(Target) -> Result<Parties<'a>, Invalid>,
        ticket: Option<&[u8; 64]>,
    ) -> Result<(Target, Exchange), Invalid> {
        let mut state = self.login_lock()?;
        let State {
            db,
            registry,
            clocks,
            ..
        } = &mut *state;
        let target = registry.approved(client)?;
        let parties = parties(target)?;
        let previous = ticket
            .map(|key| Credential::resume(db, target, &parties, registry, key, clocks))
            .transpose()?;
        let exchange = Exchange::issue(db, target, &parties, registry, previous.as_ref())?;
        Ok((target, exchange))
    }

    #[cfg(test)]
    pub fn issue(
        &self,
        target: Target,
        parties: &Parties<'_>,
        previous: Option<&Credential>,
    ) -> Result<Exchange, Invalid> {
        let state = self.lock()?;
        Exchange::issue(&state.db, target, parties, &state.registry, previous)
    }

    pub fn finish(
        &self,
        exchange: Exchange,
        target: Target,
        parties: &Parties<'_>,
        proof: &[u8],
    ) -> Result<Credential, Invalid> {
        let State {
            db,
            registry,
            clocks,
            ..
        } = &mut *self.login_lock()?;
        let credential = exchange.finish(db, target, parties, registry, proof)?;
        clocks.issued(&credential);
        Ok(credential)
    }

    /// Check operation policy in `prepare` without side effects. Return a
    /// synchronous commit, never a queued or deferred authorization.
    pub fn dispatch<T, F>(
        &self,
        credential: &Credential,
        target: Target,
        parties: &Parties<'_>,
        prepare: impl FnOnce() -> Result<F, Invalid>,
    ) -> Result<T, Invalid>
    where
        F: FnOnce() -> Result<T, Invalid>,
    {
        self.dispatch_with_clock(credential, target, parties, prepare, || {
            Ok((std::time::SystemTime::now(), super::credentials::ticks()?))
        })
    }

    pub(super) fn dispatch_with_clock<T, F>(
        &self,
        credential: &Credential,
        target: Target,
        parties: &Parties<'_>,
        prepare: impl FnOnce() -> Result<F, Invalid>,
        clock: impl FnOnce() -> Result<(std::time::SystemTime, u64), Invalid>,
    ) -> Result<T, Invalid>
    where
        F: FnOnce() -> Result<T, Invalid>,
    {
        let state = self.lock()?;
        credential.validate(&state.db, target, parties, &state.registry)?;
        let commit = prepare()?;
        let (wall, now) = clock()?;
        if !credential.current(false, super::millis(wall)?, now) {
            return Err(Invalid);
        }
        commit()
    }

    pub(crate) fn interactive<T>(
        &self,
        credential: &Credential,
        target: Target,
        parties: &Parties<'_>,
        operation: impl FnOnce(&Interactive<'_>) -> T,
    ) -> Result<T, Invalid> {
        self.dispatch(credential, target, parties, || {
            if target.client_purpose != super::enrollment::ClientPurpose::Interactive {
                return Err(Invalid);
            }
            Ok(|| Ok(operation(&Interactive { target, credential })))
        })
    }

    /// Read live admission state under the same lock as the login.
    pub(crate) fn interactive_registry<T>(
        &self,
        credential: &Credential,
        target: Target,
        parties: &Parties<'_>,
        operation: impl FnOnce(&Interactive<'_>, &R) -> Result<T, Invalid>,
    ) -> Result<T, Invalid> {
        self.try_interactive_registry(credential, target, parties, operation)
            .map_err(|_| Invalid)
    }

    /// Busy means the operation was never entered. Refusal is final.
    pub(crate) fn try_interactive_registry<T>(
        &self,
        credential: &Credential,
        target: Target,
        parties: &Parties<'_>,
        operation: impl FnOnce(&Interactive<'_>, &R) -> Result<T, Invalid>,
    ) -> Result<T, RegistryAccess> {
        let state = self.try_lock()?;
        credential.validate(&state.db, target, parties, &state.registry)?;
        let proof = Interactive { target, credential };
        if target.client_purpose != super::enrollment::ClientPurpose::Interactive
            || !proof.current()
        {
            return Err(RegistryAccess::Refused);
        }
        operation(&proof, &state.registry).map_err(RegistryAccess::from)
    }

    /// Read the live registry for a step that precedes any login.
    pub(crate) fn registry<T>(
        &self,
        operation: impl FnOnce(&R) -> Result<T, Invalid>,
    ) -> Result<T, Invalid> {
        self.try_registry(operation).map_err(|_| Invalid)
    }

    /// Distinguish an unopened registry read from a refusal.
    pub(crate) fn try_registry<T>(
        &self,
        operation: impl FnOnce(&R) -> Result<T, Invalid>,
    ) -> Result<T, RegistryAccess> {
        operation(&self.try_lock()?.registry).map_err(RegistryAccess::from)
    }

    /// Let one coming use of the lock find it busy. Returns whether the last
    /// planned one happened.
    #[cfg(test)]
    pub(crate) fn test_busy_at(&self, uses: i64) -> bool {
        self.1.swap(uses, std::sync::atomic::Ordering::SeqCst) < 0
    }

    #[cfg(test)]
    pub(crate) fn test_registry(&self, operation: impl FnOnce(&mut R)) {
        operation(&mut self.lock().unwrap().registry);
    }

    /// One operation of the live owner, under the lock of every login change.
    pub(crate) fn administer<T>(
        &self,
        credential: &Credential,
        target: Target,
        parties: &Parties<'_>,
        operation: impl FnOnce(&mut R, &mut Credentials) -> Result<T, Invalid>,
    ) -> Result<T, Invalid>
    where
        R: super::invitation::admission::Policy,
    {
        let State { db, registry, .. } = &mut *self.lock()?;
        credential.validate(db, target, parties, registry)?;
        if target.client_purpose != super::enrollment::ClientPurpose::Interactive
            || registry.current_owner()? != target.human
        {
            return Err(Invalid);
        }
        operation(registry, db)
    }

    pub fn logout(&self, credential: &Credential) -> Result<(), Invalid> {
        self.try_logout(credential).map_err(|_| Invalid)
    }

    pub(crate) fn try_logout(&self, credential: &Credential) -> Result<(), RegistryAccess> {
        credential
            .logout(&mut self.try_lock()?.db)
            .map_err(RegistryAccess::from)
    }

    /// Host-authorized revocation does not require the lost client key.
    pub fn revoke(&self, target: Target) -> Result<(), Invalid> {
        let mut state = self.lock()?;
        if state.registry.gateway() != target.gateway
            || state.registry.approved(target.client)? != target
        {
            return Err(Invalid);
        }
        state.db.revoke(client(target)?).map_err(|_| Invalid)
    }

    /// Host-only restart repair. Never adopt a log as an approval or walk a
    /// gap: SQLite accepts only the direct child of its anchored head.
    #[cfg(any(target_os = "macos", target_os = "linux"))]
    pub fn reconcile(
        &self,
        target: Target,
        log: &crate::identity_files::bootstrap::ClientLog,
    ) -> Result<(), Invalid> {
        let State { db, registry, .. } = &mut *self.lock()?;
        let history = log.history().map_err(|_| Invalid)?;
        if log.gateway() != target.gateway
            || registry.gateway() != target.gateway
            || registry.approved(target.client)? != target
            || history.id() != target.client
        {
            return Err(Invalid);
        }
        let c = client(target)?;
        db.generation(c, None).map_err(|_| Invalid)?;
        Self::check_reservations(registry, history)?;
        if history.heads() == [db.client_head(c).map_err(|_| Invalid)?] {
            return Ok(());
        }
        let record = log.last_rotation().map_err(|_| Invalid)?;
        db.rotate(c, history, &record).map_err(|_| Invalid)
    }

    /// The journal owns the decision and reserves new keys on append. If
    /// projection fails, the old history fails the journal check and the new
    /// one fails the ledger check until trusted reconciliation.
    pub fn rotate(
        &self,
        target: Target,
        history: &mut History,
        record: &Record,
    ) -> Result<(), Invalid> {
        let State { db, registry, .. } = &mut *self.lock()?;
        let c = client(target)?;
        if registry.gateway() != target.gateway
            || registry.approved(target.client)? != target
            || history.id() != target.client
            || history.kind() != Kind::Client
            || record.change.recovery.is_some()
            || history.heads() != [db.client_head(c).map_err(|_| Invalid)?]
        {
            return Err(Invalid);
        }
        db.generation(c, None).map_err(|_| Invalid)?;
        history.apply(registry, record)?;
        Self::check_reservations(registry, history)?;
        db.rotate(c, history, record).map_err(|_| Invalid)
    }

    fn check_reservations(registry: &R, history: &History) -> Result<(), Invalid> {
        if history.active(registry).is_none() {
            return Err(Invalid);
        }
        for key in history.key_fingerprints() {
            if registry.key_owner(key)? != Some(history.id()) {
                return Err(Invalid);
            }
        }
        Ok(())
    }
}
