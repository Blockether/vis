//! A worker may outlive a store request, but not its Execute assignment.
//! Lock order: authority, host, then row. Never call the store or wait for a child
//! with the row locked. Removal waits only for the current synchronous commit.
use super::{Assignment, Pin, Right};
use crate::client_proof::enrollment::Target;
use std::sync::{Arc, Mutex, OnceLock, RwLock};
use vis_crypto::jws::Invalid;

pub(super) struct Lifetime {
    live: Arc<Mutex<bool>>,
    clock: Arc<Mutex<Clock>>,
    // The host registry starts empty on restart. A fresh assignment must
    // never inherit a checkpoint, even if the host reuses its own nonce.
    scope: OnceLock<Option<[u8; 32]>>,
}
impl Lifetime {
    pub(super) fn new() -> Self {
        Self {
            live: Arc::new(Mutex::new(true)),
            clock: Arc::new(Mutex::new(Clock::new())),
            scope: OnceLock::new(),
        }
    }
    pub(super) fn delegated(&self) -> Self {
        Self {
            clock: self.clock.clone(),
            live: Arc::new(Mutex::new(true)),
            scope: OnceLock::new(),
        }
    }
    pub(super) fn current(&self, until: u64) -> bool {
        checked_wall(&self.clock, until, |_| true).is_ok()
    }
}
impl Drop for Lifetime {
    fn drop(&mut self) {
        if let Ok(mut active) = self.live.lock() {
            *active = false;
        }
    }
}

#[derive(Clone)]
pub(crate) struct Execution {
    host: Arc<RwLock<bool>>,
    row: Arc<Mutex<bool>>,
    target: Target,
    project: String,
    until: u64,
    clock: Arc<Mutex<Clock>>,
    pub(crate) scope: [u8; 32],
}
impl PartialEq for Execution {
    fn eq(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.row, &other.row) && self.target == other.target
    }
}
impl Eq for Execution {}

impl Assignment<'_> {
    pub(in crate::store) fn execution(
        &self,
        pin: &Pin,
        project: &str,
        host: Arc<RwLock<bool>>,
    ) -> vis_store::Result<Execution> {
        let until = self.deadline(pin, Right::Execute)?;
        let lifetime = &self.row.lifetime;
        let scope = lifetime
            .scope
            .get_or_init(|| {
                let mut nonce = [0; 32];
                getrandom::fill(&mut nonce).ok().map(|()| nonce)
            })
            .ok_or(vis_store::Error::Closed)?;
        Ok(Execution {
            host,
            row: lifetime.live.clone(),
            clock: lifetime.clock.clone(),
            scope,
            target: self.proof.target(),
            project: project.to_owned(),
            until,
        })
    }
}
impl Execution {
    pub(crate) fn guard(&self, target: Target, project: &str) -> Result<impl Sized + '_, Invalid> {
        self.guard_with(target, project, |_| true)
    }
    pub(crate) fn guard_with(
        &self,
        target: Target,
        project: &str,
        credential: impl FnOnce(u64) -> bool,
    ) -> Result<impl Sized + '_, Invalid> {
        let host = self.host.read().map_err(|_| Invalid)?;
        if !*host {
            return Err(Invalid);
        }
        let active = self.row.lock().map_err(|_| Invalid)?;
        if !*active
            || self.target != target
            || self.project != project
            || self.check(credential).is_err()
        {
            return Err(Invalid);
        }
        Ok((active, host))
    }
    pub(crate) fn check(&self, credential: impl FnOnce(u64) -> bool) -> Result<(), Invalid> {
        checked_wall(&self.clock, self.until, credential)
    }
}

struct Clock {
    start: std::time::Instant,
    issued: u64,
    latest: u64,
}
impl Clock {
    fn new() -> Self {
        let start = std::time::Instant::now();
        let issued = crate::server::wall_ms();
        Self {
            start,
            issued,
            latest: issued,
        }
    }
    fn allows(&mut self, now: u64, until: u64, tick: std::time::Instant) -> bool {
        let valid = self.issued != 0
            && now >= self.latest
            && now < until
            && tick
                .checked_duration_since(self.start)
                .is_some_and(|elapsed| {
                    elapsed.as_millis() < u128::from(until.saturating_sub(self.issued))
                });
        // Rollback invalidates the whole mandate. A shorter delegated deadline
        // only advances the shared high-water mark; it cannot retire its issuer.
        self.latest = if now >= self.latest && now != 0 {
            now
        } else {
            u64::MAX
        };
        valid
    }
}
fn checked_wall(
    clock: &Mutex<Clock>,
    until: u64,
    credential: impl FnOnce(u64) -> bool,
) -> Result<(), Invalid> {
    let mut clock = clock.lock().map_err(|_| Invalid)?;
    let now = crate::server::wall_ms();
    // Record both observations even when both leases expired during preparation.
    let assigned = clock.allows(now, until, std::time::Instant::now());
    let authenticated = credential(now);
    (assigned && authenticated).then_some(()).ok_or(Invalid)
}

#[test]
fn execute_cannot_revive_after_expiry_or_clock_rollback() {
    let now = std::time::Instant::now();
    let clock = || Clock {
        start: now,
        issued: 100,
        latest: 100,
    };
    for right in [Right::Manage, Right::Share] {
        let row = super::Project {
            lifetime: Lifetime::new(),
            pending: false,
            issuer: None,
            generation: Pin::fresh(),
            rights: [(right, u64::MAX)].into(),
        };
        let child = row.lifetime.delegated();
        row.lifetime.clock.lock().unwrap().latest = u64::MAX - 1;
        assert!(!row.current(u64::MAX));
        assert!(!child.current(u64::MAX));
    }
    let observed = std::sync::atomic::AtomicU64::new(0);
    assert!(
        checked_wall(&Mutex::new(Clock::new()), 1, |wall| {
            observed.store(wall, std::sync::atomic::Ordering::SeqCst);
            false
        })
        .is_err()
    );
    assert!(observed.load(std::sync::atomic::Ordering::SeqCst) > 1);
    let parent = Lifetime::new();
    let child = parent.delegated();
    *parent.clock.lock().unwrap() = clock();
    *child.clock.lock().unwrap() = clock();
    assert!(!child.clock.lock().unwrap().allows(103, 103, now));
    assert!(parent.clock.lock().unwrap().allows(105, 110, now));
    assert!(!parent.clock.lock().unwrap().allows(104, 110, now));
    let sibling = parent.delegated();
    assert!(!sibling.current(u64::MAX));
    assert!(!child.current(u64::MAX));
    let mut wall = clock();
    assert!(wall.allows(100, 110, now));
    assert!(!wall.allows(110, 110, now));
    assert!(!wall.allows(105, 110, now));
    let mut rollback = clock();
    assert!(rollback.allows(105, 110, now));
    assert!(!rollback.allows(104, 110, now));
    assert!(!rollback.allows(106, 110, now));
    let later = now
        .checked_add(std::time::Duration::from_millis(10))
        .unwrap();
    assert!(!clock().allows(101, 110, later));
}
