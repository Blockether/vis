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

struct State<R> {
    db: Credentials,
    registry: R,
    clocks: super::credentials::Clocks,
}

pub(crate) struct Client<'a, R> {
    pub authority: &'a Authority<R>,
    pub credential: &'a Credential,
    pub target: Target,
    pub parties: &'a Parties<'a>,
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
        let Ok(wall) = super::millis(std::time::SystemTime::now()) else {
            return false;
        };
        super::credentials::ticks().is_ok_and(|now| self.credential.current(false, wall, now))
    }
}

pub struct Authority<R>(Mutex<State<R>>);

impl<R> std::fmt::Debug for Authority<R> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Authority(..)")
    }
}

impl<R: Approved> Authority<R> {
    pub fn new(db: Credentials, registry: R) -> Self {
        Self(Mutex::new(State {
            db,
            registry,
            clocks: Default::default(),
        }))
    }

    // Contention, re-entry and poison deny rather than bypass serialization.
    fn lock(&self) -> Result<MutexGuard<'_, State<R>>, Invalid> {
        self.0.try_lock().map_err(|_| Invalid)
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
        } = &mut *state;
        Credential::resume(db, target, parties, registry, ticket, clocks)
    }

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
        } = &mut *self.lock()?;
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

    pub fn logout(&self, credential: &Credential) -> Result<(), Invalid> {
        credential.logout(&mut self.lock()?.db)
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
