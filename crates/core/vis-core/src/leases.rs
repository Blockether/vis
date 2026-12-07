//! The client's lease changes only in this reducer.

use crate::contract_data::{LEASE_TOUCH_MS, LEASE_TTL_MS};
use std::collections::BTreeMap;

#[derive(Debug)]
struct Lease {
    pid: Option<i64>,
    last_seen: u64,
    _kind: Option<String>,
    name: Option<String>,
}

#[derive(Debug, Default)]
pub(crate) struct Leases {
    held: BTreeMap<String, Lease>,
    pub(crate) registrations: u64,
    pub(crate) releases: u64,
    pub(crate) replacements: u64,
    pub(crate) reaped: u64,
    pub(crate) dead_reaped: u64,
}

pub(crate) enum Input<'a> {
    Register {
        id: String,
        pid: Option<i64>,
        kind: Option<String>,
        name: Option<String>,
        now: u64,
    },
    Touch {
        id: &'a str,
        now: u64,
    },
    Release(&'a str),
    Reap {
        now: u64,
        alive: &'a dyn Fn(i64) -> bool,
    },
}

#[derive(Debug, Default)]
pub(crate) struct Effects {
    pub(crate) unknown: bool,
    pub(crate) removed: Vec<String>,
}

impl Leases {
    pub(crate) fn contains(&self, id: &str) -> bool {
        self.held.contains_key(id)
    }

    pub(crate) fn named(&self, id: &str, now: u64) -> bool {
        self.held.get(id).is_some_and(|lease| {
            lease.name.is_some()
                && (lease.pid.is_some() || now.saturating_sub(lease.last_seen) <= LEASE_TTL_MS)
        })
    }

    pub(crate) fn owner(&self, id: &str, now: u64) -> Option<String> {
        self.held
            .get(id)
            .filter(|lease| {
                lease.pid.is_some() || now.saturating_sub(lease.last_seen) <= LEASE_TTL_MS
            })?
            .name
            .clone()
    }

    pub(crate) fn len(&self) -> usize {
        self.held.len()
    }

    pub(crate) fn step(&mut self, input: Input<'_>) -> Effects {
        let mut effects = Effects::default();
        match input {
            Input::Register {
                id,
                pid,
                kind,
                name,
                now,
            } => {
                if let Some(pid) = pid {
                    self.held.retain(|id, lease| {
                        if lease.pid == Some(pid) {
                            effects.removed.push(id.clone());
                            false
                        } else {
                            true
                        }
                    });
                }
                self.replacements += effects.removed.len() as u64;
                self.registrations += 1;
                self.held.insert(
                    id,
                    Lease {
                        pid,
                        last_seen: now,
                        _kind: kind,
                        name,
                    },
                );
            }
            Input::Touch { id, now } => {
                if let Some(lease) = self.held.get_mut(id) {
                    let age = now.saturating_sub(lease.last_seen);
                    if (lease.pid.is_some() || age <= LEASE_TTL_MS) && age > LEASE_TOUCH_MS {
                        lease.last_seen = now;
                    }
                } else {
                    effects.unknown = true;
                }
            }
            Input::Release(id) => {
                if self.held.remove(id).is_some() {
                    effects.removed.push(id.to_owned());
                    self.releases += 1;
                }
            }
            Input::Reap { now, alive } => {
                let mut dead = 0;
                self.held.retain(|id, lease| {
                    let live = lease.pid.map_or_else(
                        || now.saturating_sub(lease.last_seen) <= LEASE_TTL_MS,
                        alive,
                    );
                    if !live {
                        dead += u64::from(lease.pid.is_some());
                        effects.removed.push(id.clone());
                    }
                    live
                });
                self.reaped += effects.removed.len() as u64;
                self.dead_reaped += dead;
            }
        }
        effects
    }
}
