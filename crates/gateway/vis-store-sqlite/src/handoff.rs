//! In-process fences for session and Space handoffs.
//! Pins are synchronous: never hold them across await.

use crate::{Error, Result};
use std::sync::{Arc, Mutex, MutexGuard};

/// A session pin drains synchronous provider and reader handoffs. Never hold
/// it across await. Tree deletion also fences descendants, not just the root.
#[derive(Debug)]
pub struct SessionGate(Arc<Mutex<u64>>);
#[derive(Debug)]
pub struct SessionPin<'a> {
    _tree: std::sync::RwLockReadGuard<'a, ()>,
    epoch: MutexGuard<'a, u64>,
}
#[derive(Clone, Debug)]
pub struct SessionEpoch {
    gate: Arc<Mutex<u64>>,
    epoch: u64,
}
impl SessionGate {
    pub fn open(store: &crate::SqliteStore, id: &str) -> Result<Self> {
        Ok(Self(store.session_gate(id)?))
    }
    pub fn pin<'a>(&'a self, store: &'a crate::SqliteStore) -> Result<SessionPin<'a>> {
        Ok(SessionPin {
            _tree: store.session_tree()?.read().map_err(|_| denied())?,
            epoch: self.0.lock().map_err(|_| denied())?,
        })
    }
    pub fn capture(&self, pin: &SessionPin<'_>) -> SessionEpoch {
        SessionEpoch {
            gate: self.0.clone(),
            epoch: *pin.epoch,
        }
    }
    pub fn current(&self, pin: &SessionPin<'_>, saved: &SessionEpoch) -> bool {
        Arc::ptr_eq(&self.0, &saved.gate) && *pin.epoch == saved.epoch
    }
}
pub struct SessionPins<'a>(Vec<(&'a SessionGate, MutexGuard<'a, u64>)>);

impl std::fmt::Debug for SessionPins<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("SessionPins").finish_non_exhaustive()
    }
}

impl SessionPins<'_> {
    pub fn current(&self, saved: &SessionEpoch) -> bool {
        self.0
            .iter()
            .any(|(gate, epoch)| Arc::ptr_eq(&gate.0, &saved.gate) && **epoch == saved.epoch)
    }
}

/// Pin one synchronous handoff across sessions and stores. Take each tree once
/// before any session lock; a waiting tree writer can block recursive reads.
/// Tree addresses are stable for these live stores, then session IDs order each
/// tree's gates. Duplicates (including shared store handles) only lock once.
pub fn with_session_pins<T>(
    sessions: &[(&crate::SqliteStore, &str)],
    work: impl FnOnce(&SessionPins<'_>) -> T,
) -> Result<T> {
    let mut entries = Vec::with_capacity(sessions.len());
    for (store, id) in sessions.iter().copied() {
        let tree = std::ptr::from_ref(store.session_tree()?);
        entries.push((tree, id, store));
    }
    entries.sort_unstable_by_key(|&(tree, id, _)| (tree, id));
    entries.dedup_by_key(|entry| (entry.0, entry.1));

    let mut trees = Vec::new();
    let mut last = None;
    for &(tree, _, store) in &entries {
        if last != Some(tree) {
            trees.push(store.session_tree()?.read().map_err(|_| denied())?);
            last = Some(tree);
        }
    }
    let gates = entries
        .into_iter()
        .map(|(_, id, store)| SessionGate::open(store, id))
        .collect::<Result<Vec<_>>>()?;
    let epochs = gates
        .iter()
        .map(|gate| Ok((gate, gate.0.lock().map_err(|_| denied())?)))
        .collect::<Result<Vec<_>>>()?;
    let result = work(&SessionPins(epochs));
    drop(trees);
    Ok(result)
}

/// Live selections do not survive restart. Lifecycle writes drain the current
/// handoff before opening the write transaction.
#[derive(Default, Debug)]
pub(crate) struct SpaceGate(Mutex<Arc<()>>);
impl SpaceGate {
    pub(crate) fn pin(&self) -> Result<SpacePin<'_>> {
        Ok(SpacePin {
            epoch: self.0.lock().map_err(|_| denied())?,
        })
    }
}
#[derive(Debug)]
pub struct SpaceLease {
    gate: Arc<SpaceGate>,
    epoch: std::sync::Weak<()>,
}
#[derive(Debug)]
pub struct SpacePin<'a> {
    epoch: MutexGuard<'a, Arc<()>>,
}
impl SpacePin<'_> {
    /// Retire before commit, so even an uncertain commit fails closed.
    pub(crate) fn retire(&mut self) {
        *self.epoch = Arc::new(());
    }
}
impl SpaceLease {
    pub fn capture(store: &crate::SqliteStore, id: &str) -> Result<Self> {
        let gate = store.space_gate(id)?;
        let epoch = Arc::downgrade(&*gate.0.lock().map_err(|_| denied())?);
        Ok(Self { gate, epoch })
    }
    /// A negative check for policies that may already hold a pin. Handoffs still pin.
    pub fn retired(&self) -> bool {
        self.gate.0.is_poisoned() || self.epoch.strong_count() == 0
    }
    pub fn pin(&self) -> Result<SpacePin<'_>> {
        let pin = self.gate.pin()?;
        if self.retired() {
            return Err(denied());
        }
        Ok(pin)
    }
}
pub(crate) fn changing(gate: &Mutex<u64>) -> Result<MutexGuard<'_, u64>> {
    let mut guard = gate.lock().map_err(|_| denied())?;
    *guard = guard.checked_add(1).ok_or_else(denied)?;
    Ok(guard)
}

fn denied() -> Error {
    Error::Invalid("Handoff unavailable")
}

#[cfg(test)]
mod tests;
