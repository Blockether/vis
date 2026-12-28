//! A generation belongs to one session, not to the person or to the path text.
use std::{collections::BTreeMap, sync::PoisonError, time::Duration};
use vis_codec::lock::Lock;
use vis_gateway_core::store::{Binding, SessionFacts};

pub(super) static HAND_OVER: std::sync::RwLock<()> = std::sync::RwLock::new(());

pub(crate) fn hand_over<T>(work: impl FnOnce() -> T) -> T {
    let _shared = HAND_OVER.read().unwrap_or_else(PoisonError::into_inner);
    work()
}

// Even generations are open. Odd generations belong only to cleanup.
static GENERATIONS: Lock<BTreeMap<String, u64>> = Lock::new(BTreeMap::new());

static CHANGED: tokio::sync::Notify = tokio::sync::Notify::const_new();

pub(crate) async fn changed(sid: &str, epoch: u64) {
    loop {
        let notice = CHANGED.notified();
        if !accepts(sid, epoch) {
            return;
        }
        notice.await;
    }
}

pub(crate) fn generation(sid: &str) -> u64 {
    GENERATIONS.lock().get(sid).copied().unwrap_or_default()
}

pub(crate) fn accepts(sid: &str, epoch: u64) -> bool {
    epoch.is_multiple_of(2) && generation(sid) == epoch
}

pub(crate) fn current(facts: &SessionFacts) -> bool {
    is_bound(facts.binding())
}

pub(super) fn is_bound(session: Binding<'_>) -> bool {
    accepts(session.id, session.project_epoch)
}

static DIRECT_BLOCKS: Lock<BTreeMap<String, usize>> = Lock::new(BTreeMap::new());
static DIRECT_BLOCKS_DRAINED: tokio::sync::Notify = tokio::sync::Notify::const_new();

/// Held until pending block work and its worker have been dropped.
pub(super) struct DirectBlock(String);

impl DirectBlock {
    pub(super) fn begin(facts: &SessionFacts) -> Option<Self> {
        hand_over(|| {
            if !current(facts) {
                return None;
            }
            let sid = facts.session.id.clone();
            let mut blocks = DIRECT_BLOCKS.lock();
            let count = blocks.entry(sid.clone()).or_default();
            *count = count.saturating_add(1);
            Some(Self(sid))
        })
    }
}

impl Drop for DirectBlock {
    fn drop(&mut self) {
        let mut blocks = DIRECT_BLOCKS.lock();
        let Some(count) = blocks.get_mut(&self.0) else {
            return;
        };
        *count = count.saturating_sub(1);
        if *count == 0 {
            blocks.remove(&self.0);
            drop(blocks);
            DIRECT_BLOCKS_DRAINED.notify_waiters();
        }
    }
}

/// Held from before cancellation through the write on the store thread.
pub(crate) struct Fence(pub(crate) Vec<String>, Option<String>);

// A project may have no sessions. Its file grants still need their own generation.
static PROJECTS: Lock<BTreeMap<String, u64>> = Lock::new(BTreeMap::new());

#[cfg(all(unix, feature = "identity-bootstrap"))]
pub(crate) fn file_epoch(project: &str) -> Option<u64> {
    let epoch = PROJECTS.lock().get(project).copied().unwrap_or_default();
    epoch.is_multiple_of(2).then_some(epoch)
}

impl Fence {
    pub(crate) async fn drain_direct_blocks(&self) -> Result<(), tokio::time::error::Elapsed> {
        tokio::time::timeout(Duration::from_secs(10), self.direct_blocks_end()).await
    }

    async fn direct_blocks_end(&self) {
        loop {
            let drained = DIRECT_BLOCKS_DRAINED.notified();
            if !self.has_direct_blocks() {
                return;
            }
            drained.await;
        }
    }

    fn has_direct_blocks(&self) -> bool {
        let blocks = DIRECT_BLOCKS.lock();
        self.0.iter().any(|id| blocks.contains_key(id))
    }

    #[cfg(test)]
    pub(crate) fn close(ids: Vec<String>) -> Option<Self> {
        Self::close_project(ids, None)
    }

    pub(crate) fn close_project(ids: Vec<String>, project: Option<String>) -> Option<Self> {
        let _alone = HAND_OVER.write().unwrap_or_else(PoisonError::into_inner);
        let mut rows = GENERATIONS.lock();
        if ids
            .iter()
            .any(|id| rows.get(id).is_some_and(|n| !n.is_multiple_of(2)))
        {
            return None;
        }
        if let Some(id) = &project {
            let mut projects = PROJECTS.lock();
            let epoch = projects.entry(id.clone()).or_default();
            if !epoch.is_multiple_of(2) {
                return None;
            }
            *epoch = epoch.saturating_add(1);
        }
        for id in &ids {
            let epoch = rows.entry(id.clone()).or_default();
            *epoch = epoch.saturating_add(1);
        }
        drop(rows);
        CHANGED.notify_waiters();
        Some(Self(ids, project))
    }
}

impl Drop for Fence {
    fn drop(&mut self) {
        let mut rows = GENERATIONS.lock();
        if let Some(id) = &self.1
            && let Some(epoch) = PROJECTS.lock().get_mut(id)
        {
            *epoch = epoch.saturating_add(1);
        }
        for id in &self.0 {
            if let Some(epoch) = rows.get_mut(id) {
                *epoch = epoch.saturating_add(1);
            }
        }
    }
}
