//! Identity-bound offers. No bearer secret and no authority before acceptance.
use super::*;
use crate::client_proof::millis;
use std::{cell::Cell, time::SystemTime};
use vis_store_sqlite::steering::Invitation;

const TTL_MS: u64 = 15 * 60 * 1000;

#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) struct Version {
    scope: [u8; 32],
    executor: NonZeroU64,
    revision: u64,
}

/// The owner sees configured grants, not a proof of live access.
pub(crate) struct Review {
    pub version: Version,
    pub grants: Vec<Grant>,
    pub pending: Vec<Offer>,
}

#[derive(Clone, PartialEq, Eq)]
pub(crate) struct Offer {
    scope: [u8; 32],
    terms: Invitation,
}
impl Offer {
    pub(crate) fn terms(&self) -> &Grant {
        &self.terms.proposed
    }
    pub(crate) fn expires_at_ms(&self) -> u64 {
        self.terms.issued_at_ms.saturating_add(TTL_MS)
    }
}
#[derive(Clone, Copy)]
pub(crate) enum Decision {
    Accept,
    Decline,
}

// Only continuous elapsed time can authorize. Calendar timestamps are for
// display. The host must fence the executor on boot or clock-domain change.
#[cfg(target_os = "linux")]
pub(super) fn continuous_ms() -> Result<u64, Invalid> {
    let mut time = std::mem::MaybeUninit::uninit();
    // SAFETY: CLOCK_BOOTTIME writes a timespec on success, including suspend.
    if unsafe { libc::clock_gettime(libc::CLOCK_BOOTTIME, time.as_mut_ptr()) } != 0 {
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
#[cfg(target_os = "macos")]
pub(super) fn continuous_ms() -> Result<u64, Invalid> {
    // Darwin CLOCK_MONOTONIC includes time asleep.
    crate::client_proof::credentials::ticks()
}
#[cfg(not(any(target_os = "linux", target_os = "macos")))]
pub(super) fn continuous_ms() -> Result<u64, Invalid> {
    Err(Invalid)
}
#[derive(Clone, Copy)]
struct Time {
    wall: u64,
    ticks: u64,
}
impl Time {
    fn now() -> Result<Self, Invalid> {
        Ok(Self {
            wall: millis(SystemTime::now())?,
            ticks: continuous_ms()?,
        })
    }
    fn valid(self, offer: &Invitation) -> bool {
        self.ticks
            .checked_sub(offer.issued_ticks_ms)
            .is_some_and(|age| age < TTL_MS)
    }
}
fn bump(state: &mut State) -> Result<u64, Invalid> {
    state.revision = state.revision.checked_add(1).ok_or(Invalid)?;
    Ok(state.revision)
}
fn expire(state: &mut State, now: Time) -> Result<(), Invalid> {
    let before = state.invitations.len();
    state.invitations.retain(|i| now.valid(i));
    if before != state.invitations.len() {
        bump(state)?;
    }
    Ok(())
}
fn origin(grant: &Grant) -> Result<Origin, Invalid> {
    match &grant.space {
        None => Ok(Origin::Direct),
        Some(id) => Ok(Origin::Space(SharedSpaceId::parse(id).ok_or(Invalid)?)),
    }
}
impl Version {
    pub(super) fn check(
        self,
        state: &State,
        scope: [u8; 32],
        executor: NonZeroU64,
    ) -> Result<(), Invalid> {
        if self.scope != scope || self.executor != executor || self.revision != state.revision {
            return Err(Invalid);
        }
        Ok(())
    }
}
/// A participant sees configured rights, never another person's grants or
/// session-wide counters. This snapshot cannot authorize any session action.
pub(crate) struct Participation<'a> {
    scope: [u8; 32],
    executor: NonZeroU64,
    person: IdentityId,
    selection: Revocation<'a>,
    admissions: SeatPins,
    grants: Vec<Grant>,
    pending: Vec<Invitation>,
}
impl Participation<'_> {
    pub(crate) fn rights(&self) -> impl Iterator<Item = (Option<&str>, &[Right])> {
        self.grants
            .iter()
            .map(|g| (g.space.as_deref(), g.rights.as_slice()))
    }
    pub(crate) fn pending_count(&self) -> usize {
        self.pending.len()
    }
    fn matches(&self, state: &State) -> bool {
        let selected = |g: &Grant| {
            g.admissions == Some(self.admissions) && self.selection.includes(self.person, g)
        };
        // Unrelated changes may reorder rows through swap_remove.
        let mut grants: Vec<_> = state.grants.iter().filter(|g| selected(g)).collect();
        let mut pending: Vec<_> = state
            .invitations
            .iter()
            .filter(|i| selected(&i.proposed))
            .collect();
        grants.sort_by_key(|g| g.revision);
        pending.sort_by_key(|i| i.proposed.revision);
        grants.into_iter().eq(self.grants.iter()) && pending.into_iter().eq(self.pending.iter())
    }
}
impl<R: Admissions> Desk<'_, R> {
    pub(crate) fn participation<'a>(
        &mut self,
        client: &Client<'_, R>,
        selection: Revocation<'a>,
    ) -> Result<Participation<'a>, Invalid> {
        let scope = self.ledger.scope();
        let executor = self.executor;
        self.live(client, |desk, state, person| {
            if person == desk.owner.human {
                return Err(Invalid);
            }
            expire(state, Time::now()?)?;
            let admissions = desk.admissions(person)?;
            let mut grants: Vec<_> = state
                .grants
                .iter()
                .filter(|g| g.admissions == Some(admissions) && selection.includes(person, g))
                .cloned()
                .collect();
            let mut pending: Vec<_> = state
                .invitations
                .iter()
                .filter(|i| {
                    i.proposed.admissions == Some(admissions)
                        && selection.includes(person, &i.proposed)
                })
                .cloned()
                .collect();
            grants.sort_by_key(|g| g.revision);
            pending.sort_by_key(|i| i.proposed.revision);
            Ok(Participation {
                admissions,
                scope,
                executor,
                person,
                selection,
                grants,
                pending,
            })
        })
    }
    /// Leave exactly the reviewed routes. No send, read or interrupt needed.
    pub(crate) fn leave(
        &mut self,
        client: &Client<'_, R>,
        review: &Participation<'_>,
    ) -> Result<(), Invalid> {
        let scope = self.ledger.scope();
        let executor = self.executor;
        self.live(client, |desk, state, person| {
            if person == desk.owner.human
                || review.admissions != desk.admissions(person)?
                || review.person != person
                || scope != review.scope
                || executor != review.executor
                || (review.grants.is_empty() && review.pending.is_empty())
                || !review.matches(state)
            {
                return Err(Invalid);
            }
            bump(state)?;
            Self::remove(state, person, review.selection);
            Ok(())
        })
    }

    pub(crate) fn review(&mut self, client: &Client<'_, R>) -> Result<Review, Invalid> {
        let scope = self.ledger.scope();
        let executor = self.executor;
        self.live(client, |desk, state, actor| {
            if actor != desk.owner.human {
                return Err(Invalid);
            }
            expire(state, Time::now()?)?;
            Ok(Review {
                version: Version {
                    scope,
                    executor,
                    revision: state.revision,
                },
                grants: state.grants.clone(),
                pending: state
                    .invitations
                    .iter()
                    .map(|i| Offer {
                        scope,
                        terms: i.clone(),
                    })
                    .collect(),
            })
        })
    }
    pub(crate) fn inbox(&mut self, client: &Client<'_, R>) -> Result<Vec<Offer>, Invalid> {
        let scope = self.ledger.scope();
        self.live(client, |desk, state, actor| {
            expire(state, Time::now()?)?;
            let mut offers = Vec::new();
            for i in &state.invitations {
                let g = &i.proposed;
                if g.person == *actor.as_bytes()
                    && g.admissions == Some(desk.admissions(actor)?)
                    && desk
                        .current(actor, &origin(g)?)
                        .is_ok_and(|c| c.epoch == g.epoch)
                {
                    offers.push(Offer {
                        scope,
                        terms: i.clone(),
                    });
                }
            }
            Ok(offers)
        })
    }
    /// A replacement supersedes the pending offer only. Existing access is
    /// unchanged until acceptance. Revoke first for an immediate restriction.
    pub(crate) fn invite(
        &mut self,
        client: &Client<'_, R>,
        version: Version,
        person: IdentityId,
        origin: Origin,
        rights: &[Right],
    ) -> Result<Offer, Invalid> {
        let scope = self.ledger.scope();
        let executor = self.executor;
        self.live(client, |desk, state, actor| {
            version.check(state, scope, executor)?;
            if actor != desk.owner.human
                || actor == person
                || rights.is_empty()
                || rights.len() > 4
                || rights
                    .iter()
                    .enumerate()
                    .any(|(i, r)| rights[..i].contains(r))
                || matches!(origin, Origin::Space(_)) && rights != [Right::Send]
            {
                return Err(Invalid);
            }
            let admissions = Some(desk.admissions(person)?);
            let epoch = desk.current(person, &origin)?.epoch;
            let now = Time::now()?;
            expire(state, now)?;
            state.invitations.retain(|i| {
                i.proposed.person != *person.as_bytes()
                    || i.proposed.space.as_deref() != origin.space()
            });
            if state.invitations.len() >= GRANT_LIMIT {
                return Err(Invalid);
            }
            let terms = Invitation {
                issued_at_ms: now.wall,
                issued_ticks_ms: now.ticks,
                proposed: Grant {
                    admissions,
                    person: *person.as_bytes(),
                    space: origin.space().map(str::to_owned),
                    rights: rights.to_vec(),
                    epoch,
                    revision: bump(state)?,
                },
            };
            state.invitations.push(terms.clone());
            Ok(Offer { scope, terms })
        })
    }
    pub(crate) fn cancel(
        &mut self,
        client: &Client<'_, R>,
        version: Version,
        offer: &Offer,
    ) -> Result<(), Invalid> {
        let scope = self.ledger.scope();
        let executor = self.executor;
        self.live(client, |desk, state, actor| {
            version.check(state, scope, executor)?;
            if actor != desk.owner.human || scope != offer.scope {
                return Err(Invalid);
            }
            let pos = state
                .invitations
                .iter()
                .position(|i| i == &offer.terms)
                .ok_or(Invalid)?;
            state.invitations.swap_remove(pos);
            bump(state)?;
            Ok(())
        })
    }
    pub(crate) fn respond(
        &mut self,
        client: &Client<'_, R>,
        offer: &Offer,
        decision: Decision,
    ) -> Result<(), Invalid> {
        let scope = self.ledger.scope();
        let accepting = Cell::new(false);
        self.guarded(
            client,
            || {
                (accepting.get() && !Time::now().is_ok_and(|now| now.valid(&offer.terms)))
                    .then_some(&offer.terms)
            },
            |desk, state, actor| {
                if scope != offer.scope
                    || offer.terms.proposed.person != *actor.as_bytes()
                    || offer.terms.proposed.admissions != Some(desk.admissions(actor)?)
                {
                    return Err(Invalid);
                }
                let pos = state
                    .invitations
                    .iter()
                    .position(|i| i == &offer.terms)
                    .ok_or(Invalid)?;
                let terms = state.invitations.swap_remove(pos);
                let revision = bump(state)?;
                // Commit expiry even on a late answer. A rejected response cannot
                // restore a consumed offer by rolling back the transaction.
                if !Time::now()?.valid(&terms) {
                    return Ok(Err(Invalid));
                }
                if matches!(decision, Decision::Accept) {
                    let mut grant = terms.proposed;
                    let route = origin(&grant)?;
                    if desk.current(actor, &route)?.epoch != grant.epoch {
                        return Ok(Err(Invalid));
                    }
                    accepting.set(true);
                    Self::remove(state, actor, Revocation::Origin(&route));
                    if state.grants.len() >= GRANT_LIMIT {
                        return Err(Invalid);
                    }
                    grant.revision = revision;
                    state.grants.push(grant);
                }
                Ok(Ok(()))
            },
        )?
    }
}
#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn expiry_is_exclusive_and_wall_clock_rollback_cannot_revive_an_offer() {
        let i = Invitation {
            issued_at_ms: 100,
            issued_ticks_ms: 10,
            proposed: Grant {
                admissions: Some(SeatPins {
                    participant: [1; 32],
                    bindings: [4; 32],
                }),
                person: [3; 32],
                space: None,
                rights: Right::SHARED.to_vec(),
                epoch: NonZeroU64::MIN,
                revision: 1,
            },
        };
        let before = Time {
            wall: 100,
            ticks: 10 + TTL_MS - 1,
        };
        assert!(before.valid(&i));
        // Even if cleanup could not be persisted and the original row remains,
        // winding wall time back cannot restore eligibility.
        for now in [
            Time {
                wall: 100,
                ticks: 9,
            },
            Time {
                wall: 100 + TTL_MS,
                ticks: 10 + TTL_MS,
            },
            Time {
                wall: 99,
                ticks: 11 + TTL_MS,
            },
        ] {
            assert!(!now.valid(&i));
            let mut s = State::default();
            s.invitations.push(i.clone());
            expire(&mut s, now).unwrap();
            assert!(s.invitations.is_empty());
            expire(&mut s, before).unwrap();
            assert_eq!(s.revision, 1);
        }
    }
}
