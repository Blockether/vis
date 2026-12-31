//! Host only. Hold the authority lock through validation and dispatch. A
//! credential identifies an enrolled client, not membership or resource rights.
use super::{
    enrollment::{Parties, Registry, Target},
    *,
};
use std::sync::{
    Arc,
    atomic::{AtomicU64, Ordering},
};
use vis_codec::etag::sha256;
use vis_store_sqlite::credentials::{Approval, Client, Credentials};
use zeroize::Zeroizing;

#[derive(serde::Serialize)]
pub(super) struct Terms {
    pub(super) client_purpose: enrollment::ClientPurpose,
    pub(super) epochs: [u64; 3],
    pub(super) generation: u64,
    pub(super) human: [u8; 32],
    pub(super) refresh: bool,
    pub(super) surface: enrollment::Surface,
}

const ACCESS_MS: u64 = 5 * 60 * 1000;
const REFRESH_MS: u64 = 24 * 60 * 60 * 1000;

/// Consult the live, rollback-protected enrollment record on every use.
pub trait Approved: Registry {
    fn approved(&self, client: IdentityId) -> Result<Target, Invalid>;
}

fn approval(row: &enrollment::Registration) -> Approval {
    Approval {
        epochs: [row.gateway_epoch, row.human_epoch, row.client_epoch],
        client_head: row.client_head,
        components: row
            .components
            .iter()
            .map(|(key, owner)| (*key, *owner.as_bytes()))
            .collect(),
    }
}

/// Commit the verified enrollment under the host's authority lock.
pub fn provision(db: &mut Credentials, row: &enrollment::Registration) -> Result<(), Invalid> {
    db.provision(client(row.target)?, &approval(row))
        .map_err(|_| Invalid)
}

pub(super) fn readmit(
    db: &mut Credentials,
    row: &enrollment::Registration,
    decision: &vis_store_sqlite::admission::Decision,
    fresh: impl Fn() -> bool,
) -> Result<(), Invalid> {
    db.readmit(client(row.target)?, &approval(row), decision, fresh)
        .map_err(|_| Invalid)
}

/// Recover only the original approval against pinned enrollment histories.
/// Replay rotations separately. Tombstones retain ownership, not access.
pub fn restore_approval(
    db: &Credentials,
    target: Target,
    parties: &Parties<'_>,
    registry: &impl Registry,
) -> Result<enrollment::Registration, Invalid> {
    let saved = db.approval(client(target)?).map_err(|_| Invalid)?;
    let row = target.check(parties, registry)?;
    if approval(&row) != saved {
        return Err(Invalid);
    }
    Ok(row)
}

/// Prior approvals without a purpose remain reserved but cannot authenticate.
/// Never infer a purpose from the surface or rewrite an old approval in place.
pub fn client(target: Target) -> Result<Client, Invalid> {
    Ok(Client {
        gateway: *target.gateway.as_bytes(),
        client: *target.client.as_bytes(),
        approval: sha256(
            &serde_json::to_vec(&(
                target.human.as_bytes(),
                target.surface,
                target.client_purpose,
            ))
            .map_err(|_| Invalid)?,
        ),
    })
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct Pins {
    client: Client,
    epochs: [u64; 3],
}

fn pins(
    db: &Credentials,
    t: Target,
    p: &Parties<'_>,
    registry: &impl Approved,
) -> Result<Pins, Invalid> {
    if registry.gateway() != t.gateway || registry.approved(t.client)? != t {
        return Err(Invalid);
    }
    let epoch = |h: &History, id, kind| {
        if h.id() != id || h.kind() != kind {
            return Err(Invalid);
        }
        let (epoch, _) = h.active(registry).ok_or(Invalid)?;
        for key in h.key_fingerprints() {
            if registry.key_owner(key)? != Some(id) {
                return Err(Invalid);
            }
        }
        Ok(epoch)
    };
    let client = client(t)?;
    if p.client.heads() != [db.client_head(client).map_err(|_| Invalid)?] {
        return Err(Invalid);
    }
    Ok(Pins {
        client,
        epochs: [
            epoch(p.gateway, t.gateway, Kind::Gateway)?,
            epoch(p.human, t.human, Kind::Human)?,
            epoch(p.client, t.client, Kind::Client)?,
        ],
    })
}

// Only the client retains this value. The anchored digest covers the random
// bytes, both clock windows and all approval pins. Never serialize Instant.
const TICKET: usize = 64;

pub(super) fn ticks() -> Result<u64, Invalid> {
    let mut time = std::mem::MaybeUninit::uninit();
    // SAFETY: the OS writes a timespec on success.
    if unsafe { libc::clock_gettime(libc::CLOCK_MONOTONIC, time.as_mut_ptr()) } != 0 {
        return Err(Invalid);
    }
    // SAFETY: clock_gettime succeeded above.
    let time = unsafe { time.assume_init() };
    u64::try_from(time.tv_sec)
        .ok()
        .and_then(|s| s.checked_mul(1000))
        .and_then(|n| n.checked_add(u64::try_from(time.tv_nsec).ok()? / 1_000_000))
        .ok_or(Invalid)
}

// Compare monotonic ticks only within the issuing boot and clock domain.
#[cfg(target_os = "linux")]
fn boot() -> Result<[u8; 32], Invalid> {
    let id = std::fs::read("/proc/sys/kernel/random/boot_id").map_err(|_| Invalid)?;
    if id.len() != 37 {
        return Err(Invalid);
    }
    // A time namespace can offset CLOCK_MONOTONIC without a reboot. Require
    // the active thread to match the process namespace whose offsets we read.
    let namespace = std::fs::read_link("/proc/thread-self/ns/time").map_err(|_| Invalid)?;
    let children = std::fs::read_link("/proc/self/ns/time_for_children").map_err(|_| Invalid)?;
    if namespace != children {
        return Err(Invalid);
    }
    let offsets = std::fs::read("/proc/self/timens_offsets").map_err(|_| Invalid)?;
    if !offsets.starts_with(b"monotonic") {
        return Err(Invalid);
    }
    Ok(sha256(
        &[
            id.as_slice(),
            namespace.as_os_str().as_encoded_bytes(),
            &offsets,
        ]
        .concat(),
    ))
}

#[cfg(target_os = "macos")]
fn boot() -> Result<[u8; 32], Invalid> {
    let mut id = [0u8; 37];
    let mut size = id.len();
    // SAFETY: the name is terminated, the buffer has size bytes and no input is supplied.
    if unsafe {
        libc::sysctlbyname(
            c"kern.bootsessionuuid".as_ptr(),
            id.as_mut_ptr().cast(),
            &mut size,
            std::ptr::null_mut(),
            0,
        )
    } != 0
        || size != id.len()
    {
        return Err(Invalid);
    }
    Ok(sha256(&id))
}

fn digest(ticket: &[u8; TICKET], pins: Pins) -> Result<[u8; 32], Invalid> {
    let mut bytes = Zeroizing::new(Vec::with_capacity(TICKET + 152));
    bytes.extend_from_slice(&boot()?);
    bytes.extend_from_slice(&pins.client.gateway);
    bytes.extend_from_slice(&pins.client.client);
    bytes.extend_from_slice(&pins.client.approval);
    for epoch in pins.epochs {
        bytes.extend_from_slice(&epoch.to_be_bytes());
    }
    bytes.extend_from_slice(ticket);
    Ok(sha256(&bytes))
}

// One high-water mark per authenticated client of this Authority. Only a
// successful exchange replaces it. Restart still requires the host clock
// and rollback protections; these marks are not persistent.
#[derive(Default)]
pub(super) struct Clocks(std::collections::HashMap<[u8; 32], Arc<AtomicU64>>);
impl Clocks {
    pub(super) fn issued(&mut self, credential: &Credential) {
        self.0
            .insert(credential.pins.client.client, credential.latest.clone());
    }
}

/// Opaque. Neither logs nor the store receive the random value.
pub struct Credential {
    secret: Zeroizing<[u8; TICKET]>,
    latest: Arc<AtomicU64>,
    pins: Pins,
    started: u64,
    refresh_end: u64,
    issued_at: u64,
    expires_at: u64,
    refresh_until_at: u64,
}

impl std::fmt::Debug for Credential {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Credential(..)")
    }
}

/// Local identity of one ticket. Resuming the same ticket preserves its clock.
/// A refresh, new login or authority restart gets a different allocation.
#[derive(Clone)]
pub(crate) struct Login(std::sync::Weak<AtomicU64>);

impl Login {
    pub(crate) fn matches(&self, credential: &Credential) -> bool {
        self.0.ptr_eq(&Arc::downgrade(&credential.latest))
    }
}

impl Credential {
    pub(crate) fn login(&self) -> Login {
        Login(Arc::downgrade(&self.latest))
    }

    /// Private host transport only. Treat the whole ticket as a secret.
    pub fn ticket(&self) -> &[u8; TICKET] {
        &self.secret
    }

    #[cfg(test)]
    pub(super) fn expire_access(&mut self, db: &mut Credentials) {
        self.age_ticket(db, ACCESS_MS);
    }

    #[cfg(test)]
    pub(super) fn expire_refresh(&mut self, db: &mut Credentials) {
        self.age_ticket(db, REFRESH_MS);
    }

    #[cfg(test)]
    fn age_ticket(&mut self, db: &mut Credentials, elapsed: u64) {
        // Model elapsed wall time without sleeping or changing the host clock.
        let generation = self.generation(db, self.pins, false).unwrap();
        self.secret[32..40].copy_from_slice(&(self.issued_at - elapsed).to_be_bytes());
        self.secret[40..48].copy_from_slice(&(self.refresh_until_at - elapsed).to_be_bytes());
        let saved = digest(&self.secret, self.pins).unwrap();
        db.replace(self.pins.client, generation, Some(saved), || true)
            .unwrap();
    }

    /// Resume after a process restart on the same host boot. Every use still
    /// checks the live approval and digest. Refresh never resets either clock.
    pub(super) fn resume(
        db: &Credentials,
        target: Target,
        parties: &Parties<'_>,
        registry: &impl Approved,
        ticket: &[u8; TICKET],
        clocks: &mut Clocks,
    ) -> Result<Self, Invalid> {
        let pins = pins(db, target, parties, registry)?;
        db.generation(pins.client, Some(digest(ticket, pins)?))
            .map_err(|_| Invalid)?;
        let latest = clocks.0.entry(pins.client.client).or_default().clone();
        Self::restore(pins, ticket, millis(SystemTime::now())?, ticks()?, latest)
    }

    fn restore(
        pins: Pins,
        ticket: &[u8; TICKET],
        wall: u64,
        now: u64,
        latest: Arc<AtomicU64>,
    ) -> Result<Self, Invalid> {
        let read = |i: usize| {
            ticket
                .get(i..)
                .and_then(<[u8]>::first_chunk)
                .map(|field| u64::from_be_bytes(*field))
                .ok_or(Invalid)
        };
        let issued_at = read(32)?;
        let refresh_until_at = read(40)?;
        let credential = Self {
            secret: Zeroizing::new(*ticket),
            latest,
            pins,
            started: read(48)?,
            refresh_end: read(56)?,
            issued_at,
            expires_at: issued_at
                .checked_add(ACCESS_MS)
                .ok_or(Invalid)?
                .min(refresh_until_at),
            refresh_until_at,
        };
        credential
            .current(true, wall, now)
            .then_some(credential)
            .ok_or(Invalid)
    }

    #[cfg(test)]
    pub(crate) fn observe_access_expiry(&self) {
        // Advance the live clock without rotating the database generation.
        assert!(!self.current(false, self.expires_at, self.started));
    }

    #[cfg(test)]
    pub(crate) fn observe_refresh_expiry(&self) {
        assert!(!self.current(true, self.refresh_until_at, self.refresh_end - 1));
    }

    #[cfg(test)]
    pub(crate) fn refresh_deadlines(&self) -> (u64, u64) {
        (self.refresh_until_at, self.refresh_end)
    }

    pub(crate) fn access_current(&self) -> bool {
        let Ok(wall) = millis(SystemTime::now()) else {
            return false;
        };
        ticks().is_ok_and(|now| self.current(false, wall, now))
    }

    pub(super) fn current(&self, refresh: bool, wall: u64, now: u64) -> bool {
        let deadline = if refresh {
            self.refresh_until_at
        } else {
            self.expires_at
        };
        let observed = wall.max(self.latest.fetch_max(wall, Ordering::Relaxed));
        (self.issued_at..deadline).contains(&wall)
            && observed < deadline
            && now >= self.started
            && now < self.refresh_end
            && (refresh || now - self.started < ACCESS_MS)
    }

    fn generation(&self, db: &Credentials, pins: Pins, refresh: bool) -> Result<u64, Invalid> {
        if pins != self.pins {
            return Err(Invalid);
        }
        let generation = db
            .generation(pins.client, Some(digest(&self.secret, pins)?))
            .map_err(|_| Invalid)?;
        if !self.current(refresh, millis(SystemTime::now())?, ticks()?) {
            return Err(Invalid);
        }
        Ok(generation)
    }

    /// Return the exclusive deadline. The caller still checks operation policy.
    pub fn validate(
        &self,
        db: &Credentials,
        target: Target,
        parties: &Parties<'_>,
        registry: &impl Approved,
    ) -> Result<u64, Invalid> {
        self.generation(db, pins(db, target, parties, registry)?, false)?;
        Ok(self.expires_at)
    }

    pub fn logout(&self, db: &mut Credentials) -> Result<(), Invalid> {
        let generation = self.generation(db, self.pins, true)?;
        db.replace(self.pins.client, generation, None, || true)
            .map_err(|_| Invalid)
    }
}

/// Single-use proof, bound to the approved client, operation and generation.
#[derive(Debug)]
pub struct Exchange {
    challenge: Challenge,
    pins: Pins,
    generation: u64,
    refresh_until_at: Option<(u64, u64)>,
    previous_clock: Option<Arc<AtomicU64>>,
}

impl Exchange {
    /// A new login needs fresh key proof. Refresh also requires the current
    /// credential and never extends the original absolute refresh deadline.
    pub fn issue(
        db: &Credentials,
        target: Target,
        parties: &Parties<'_>,
        registry: &impl Approved,
        previous: Option<&Credential>,
    ) -> Result<Self, Invalid> {
        let pins = pins(db, target, parties, registry)?;
        let generation = match previous {
            Some(old) => old.generation(db, pins, true)?,
            None => db.generation(pins.client, None).map_err(|_| Invalid)?,
        };
        let audience = Audience {
            gateway: target.gateway,
            action: Action::Authenticate,
        };
        let terms = Terms {
            client_purpose: target.client_purpose,
            epochs: pins.epochs,
            generation,
            human: *target.human.as_bytes(),
            refresh: previous.is_some(),
            surface: target.surface,
        };
        let challenge = Challenge::issue_bound(
            audience,
            parties.client,
            registry,
            Some(super::Terms::Credential(terms)),
        )?;
        Ok(Self {
            challenge,
            pins,
            generation,
            refresh_until_at: previous.map(|c| (c.refresh_until_at, c.refresh_end)),
            previous_clock: previous.map(|c| c.latest.clone()),
        })
    }

    pub fn document(&self) -> Result<&[u8], Invalid> {
        self.challenge.document().ok_or(Invalid)
    }

    pub fn finish(
        mut self,
        db: &mut Credentials,
        target: Target,
        parties: &Parties<'_>,
        registry: &impl Approved,
        proof: &[u8],
    ) -> Result<Credential, Invalid> {
        let pins = pins(db, target, parties, registry)?;
        if self.pins != pins {
            return Err(Invalid);
        }
        let pending = self.challenge.0.as_ref().ok_or(Invalid)?;
        let (started, issued) = (pending.started, pending.issued);
        self.challenge.verify(
            Audience {
                gateway: target.gateway,
                action: Action::Authenticate,
            },
            parties.client,
            registry,
            proof,
        )?;
        let issued_at = millis(SystemTime::now())?;
        let start_tick = ticks()?;
        let (refresh_until_at, refresh_end) = self.refresh_until_at.unwrap_or((
            issued_at.checked_add(REFRESH_MS).ok_or(Invalid)?,
            start_tick.checked_add(REFRESH_MS).ok_or(Invalid)?,
        ));
        let expires_at = issued_at
            .checked_add(ACCESS_MS)
            .ok_or(Invalid)?
            .min(refresh_until_at);
        let mut secret = Zeroizing::new([0; TICKET]);
        getrandom::fill(&mut secret[..32]).map_err(|_| Invalid)?;
        for (field, value) in secret[32..].as_chunks_mut::<8>().0.iter_mut().zip([
            issued_at,
            refresh_until_at,
            start_tick,
            refresh_end,
        ]) {
            field.copy_from_slice(&value.to_be_bytes());
        }
        db.replace(
            pins.client,
            self.generation,
            Some(digest(&secret, pins)?),
            || {
                let now = SystemTime::now();
                let monotonic = Instant::now();
                ticks().is_ok_and(|tick| {
                    (start_tick..refresh_end).contains(&tick) && tick - start_tick < ACCESS_MS
                }) && Pending::check_window(started, issued, monotonic, now).is_ok()
                    && millis(now).is_ok_and(|time| {
                        // A pending refresh cannot outlive an observed absolute expiry.
                        self.previous_clock.as_ref().is_none_or(|clock| {
                            clock.fetch_max(time, Ordering::Relaxed) < refresh_until_at
                        }) && (issued_at..expires_at).contains(&time)
                    })
            },
        )
        .map_err(|_| Invalid)?;
        Ok(Credential {
            secret,
            latest: Arc::new(AtomicU64::new(issued_at)),
            pins,
            started: start_tick,
            refresh_end,
            issued_at,
            expires_at,
            refresh_until_at,
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn commit_stops_at_the_signed_millisecond() {
        let start = Instant::now();
        let issued = SystemTime::UNIX_EPOCH + Duration::from_micros(1500);
        let deadline = SystemTime::UNIX_EPOCH + LIFETIME + Duration::from_millis(1);
        let before = deadline.checked_sub(Duration::from_nanos(1)).unwrap();
        assert!(Pending::check_window(start, issued, start, before).is_ok());
        assert!(Pending::check_window(start, issued, start, deadline).is_err());
    }

    #[test]
    fn expiry_is_exclusive_on_both_clocks() {
        let start = 10u64;
        let tick = 1;
        let refresh_end = start + REFRESH_MS;
        let pins = Pins {
            client: Client {
                gateway: [1; 32],
                client: [2; 32],
                approval: [3; 32],
            },
            epochs: [0; 3],
        };
        let mut ticket = [0; TICKET];
        for (field, value) in ticket[32..].as_chunks_mut::<8>().0.iter_mut().zip([
            1,
            1 + REFRESH_MS,
            start,
            refresh_end,
        ]) {
            field.copy_from_slice(&value.to_be_bytes());
        }
        let restore = |wall, now| Credential::restore(pins, &ticket, wall, now, Default::default());
        assert!(restore(0, start).is_err());
        assert!(restore(1, start - 1).is_err());
        assert!(restore(1, refresh_end).is_err());
        assert!(restore(1 + REFRESH_MS, start).is_err());
        assert!(restore(1, refresh_end - 1).is_ok());
        let c = restore(1, start + ACCESS_MS).unwrap();
        let access_end = start + ACCESS_MS;
        assert!(c.current(false, ACCESS_MS, access_end.checked_sub(tick).unwrap()));
        assert!(!c.current(false, 1, access_end));
        assert!(!c.current(false, c.expires_at, start));
        assert!(c.current(true, c.expires_at, access_end));
        assert!(!c.current(true, c.refresh_until_at, start));
        assert!(!c.current(true, 1, refresh_end));
        assert!(!c.current(true, 0, start));
    }
}
