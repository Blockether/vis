//! One host-owned budget per provider export. All callers and approval slots
//! share it across reapproval and grant changes. No persistent or remote replay.
use super::{Limits, denied};
use std::{
    collections::BTreeMap,
    io,
    sync::{Arc, Mutex},
    time::Instant,
};

#[derive(Default)]
pub(super) struct Budget(Mutex<State>);

/// The same key as dispatch::Target. Do not reset spent calls when the last
/// approval is dropped, the package changes or a new caller arrives.
pub(super) fn for_export(permit: &super::Permit) -> io::Result<Arc<Budget>> {
    type Export = ((String, String), String);
    static EXPORTS: Mutex<BTreeMap<Export, Arc<Budget>>> = Mutex::new(BTreeMap::new());
    let mut exports = EXPORTS.lock().map_err(|_| denied())?;
    Ok(exports
        .entry((permit.provider.clone(), permit.export.clone()))
        .or_default()
        .clone())
}

#[derive(Default)]
struct State {
    next: u64,
    spent: u64,
    active: BTreeMap<u64, Slot>,
}

enum Slot {
    Pending(Instant),
    Started,
}

pub(super) struct Reservation {
    budget: Arc<Budget>,
    id: u64,
}

impl Budget {
    pub(super) fn reserve(
        self: &Arc<Self>,
        limits: Limits,
        deadline: Instant,
    ) -> io::Result<Reservation> {
        let mut state = self.0.lock().map_err(|_| denied())?;
        let now = Instant::now();
        // An expired queue ticket cannot start, even if its owner keeps it.
        state
            .active
            .retain(|_, slot| !matches!(slot,Slot::Pending(end) if now>=*end));
        let pending = state
            .active
            .values()
            .filter(|slot| matches!(slot, Slot::Pending(_)))
            .count() as u64;
        if now >= deadline
            || state.active.len() as u64 >= limits.concurrent_calls.get()
            || state.spent.saturating_add(pending) >= limits.calls.get()
        {
            return Err(denied());
        }
        let id = state.next.checked_add(1).ok_or_else(denied)?;
        state.next = id;
        state.active.insert(id, Slot::Pending(deadline));
        Ok(Reservation {
            budget: self.clone(),
            id,
        })
    }

    #[cfg(test)]
    pub(super) fn counts(&self) -> (u64, usize) {
        let state = self.0.lock().unwrap();
        (state.spent, state.active.len())
    }
}

impl Reservation {
    /// Charge immediately before OS launch. Even a failed spawn can have run
    /// user code. No refund, rollback or automatic retry after this transition.
    pub(super) fn start(&self) -> io::Result<()> {
        let mut state = self.budget.0.lock().map_err(|_| denied())?;
        let Some(slot @ Slot::Pending(_)) = state.active.get_mut(&self.id) else {
            return Err(denied());
        };
        if matches!(slot,Slot::Pending(end) if Instant::now()>=*end) {
            return Err(denied());
        }
        *slot = Slot::Started;
        state.spent = state.spent.saturating_add(1);
        Ok(())
    }
}

impl Drop for Reservation {
    fn drop(&mut self) {
        self.budget
            .0
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .active
            .remove(&self.id);
    }
}

// Worker shutdown is asynchronous. Keep the reservation through the actual
// process drop (kill and wait), not just until the call future completes.
#[cfg(all(
    any(target_os = "macos", target_os = "linux"),
    any(target_arch = "aarch64", target_arch = "x86_64")
))]
pub(super) fn track(
    child: Box<dyn super::WorkerProcess>,
    slot: Arc<Reservation>,
) -> Box<dyn super::WorkerProcess> {
    use std::process::ExitStatus;
    use vis_tools::worker::host::{ControlPipes, StopScope, WorkerProcess};
    struct Tracked {
        child: Box<dyn WorkerProcess>,
        _slot: Arc<Reservation>,
    }
    impl std::fmt::Debug for Tracked {
        fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
            f.write_str("Tracked")
        }
    }
    impl WorkerProcess for Tracked {
        fn reaped(&self) -> bool {
            self.child.reaped()
        }
        fn id(&self) -> u32 {
            self.child.id()
        }
        fn take_control(&mut self) -> Option<ControlPipes> {
            self.child.take_control()
        }
        fn try_wait(&mut self) -> io::Result<Option<ExitStatus>> {
            self.child.try_wait()
        }
        fn capture_descendants(&mut self, scope: StopScope) -> io::Result<()> {
            self.child.capture_descendants(scope)
        }
        fn signal(&mut self, scope: StopScope, force: bool) -> io::Result<()> {
            self.child.signal(scope, force)
        }
        fn wait(&mut self) -> io::Result<ExitStatus> {
            self.child.wait()
        }
    }
    Box::new(Tracked { child, _slot: slot })
}

#[cfg(test)]
mod tests;
