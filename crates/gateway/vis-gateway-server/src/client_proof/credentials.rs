//! Host only. Hold the authority lock through validation and dispatch. A
//! credential identifies an enrolled client, not membership or resource rights.
use super::{
    enrollment::{Parties, Registry, Target},
    *,
};
use vis_codec::etag::sha256;
use vis_store_sqlite::credentials::{Approval, Client, Credentials};
use zeroize::Zeroizing;

#[derive(serde::Serialize)]
pub(super) struct Terms {
    epochs: [u64; 3],
    generation: u64,
    human: [u8; 32],
    refresh: bool,
    surface: enrollment::Surface,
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

pub fn client(target: Target) -> Result<Client, Invalid> {
    Ok(Client {
        gateway: *target.gateway.as_bytes(),
        client: *target.client.as_bytes(),
        approval: sha256(
            &serde_json::to_vec(&(target.human.as_bytes(), target.surface)).map_err(|_| Invalid)?,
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

/// Opaque. Neither logs nor the store receive the random value.
pub struct Credential {
    secret: Zeroizing<[u8; 32]>,
    pins: Pins,
    started: Instant,
    refresh_end: Instant,
    issued_at: u64,
    expires_at: u64,
    refresh_until_at: u64,
}

impl std::fmt::Debug for Credential {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Credential(..)")
    }
}

impl Credential {
    pub(super) fn current(&self, refresh: bool, wall: u64, now: Instant) -> bool {
        let deadline = if refresh {
            self.refresh_until_at
        } else {
            self.expires_at
        };
        (self.issued_at..deadline).contains(&wall)
            && now >= self.started
            && now < self.refresh_end
            && (refresh || now.duration_since(self.started) < Duration::from_millis(ACCESS_MS))
    }

    fn generation(&self, db: &Credentials, pins: Pins, refresh: bool) -> Result<u64, Invalid> {
        if pins != self.pins {
            return Err(Invalid);
        }
        let generation = db
            .generation(pins.client, Some(sha256(&*self.secret)))
            .map_err(|_| Invalid)?;
        if !self.current(refresh, millis(SystemTime::now())?, Instant::now()) {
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
    refresh_until_at: Option<(u64, Instant)>,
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
        let begin = Instant::now();
        let (refresh_until_at, refresh_end) = self.refresh_until_at.unwrap_or((
            issued_at.checked_add(REFRESH_MS).ok_or(Invalid)?,
            begin
                .checked_add(Duration::from_millis(REFRESH_MS))
                .ok_or(Invalid)?,
        ));
        let expires_at = issued_at
            .checked_add(ACCESS_MS)
            .ok_or(Invalid)?
            .min(refresh_until_at);
        let mut secret = Zeroizing::new([0; 32]);
        getrandom::fill(&mut *secret).map_err(|_| Invalid)?;
        db.replace(pins.client, self.generation, Some(sha256(&*secret)), || {
            let now = SystemTime::now();
            let monotonic = Instant::now();
            monotonic < refresh_end
                && Pending::check_window(started, issued, monotonic, now).is_ok()
                && millis(now).is_ok_and(|time| (issued_at..expires_at).contains(&time))
        })
        .map_err(|_| Invalid)?;
        Ok(Credential {
            secret,
            pins,
            started: begin,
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
        let start = Instant::now();
        let tick = Duration::from_millis(1);
        let refresh_end = start + Duration::from_millis(REFRESH_MS);
        let c = Credential {
            secret: Zeroizing::new([0; 32]),
            pins: Pins {
                client: Client {
                    gateway: [1; 32],
                    client: [2; 32],
                    approval: [3; 32],
                },
                epochs: [0; 3],
            },
            started: start,
            refresh_end,
            issued_at: 1,
            expires_at: 1 + ACCESS_MS,
            refresh_until_at: 1 + REFRESH_MS,
        };
        let access_end = start + Duration::from_millis(ACCESS_MS);
        assert!(c.current(false, ACCESS_MS, access_end.checked_sub(tick).unwrap()));
        assert!(!c.current(false, 1, access_end));
        assert!(!c.current(false, c.expires_at, start));
        assert!(c.current(true, c.expires_at, access_end));
        assert!(!c.current(true, c.refresh_until_at, start));
        assert!(!c.current(true, 1, refresh_end));
        assert!(!c.current(true, 0, start));
    }
}
