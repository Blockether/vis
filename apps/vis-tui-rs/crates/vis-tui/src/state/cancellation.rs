//! A local worker can stop without changing the gateway turn status.

use std::sync::{Arc, Mutex};
use tokio::sync::watch;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum CancelReason {
    User,
    Watchdog,
    Shutdown,
    Superseded,
}

#[derive(Clone, Debug)]
pub struct Cancellation {
    inner: Arc<Inner>,
}

#[derive(Debug)]
struct Inner {
    changed: watch::Sender<Option<CancelReason>>,
    worker: Mutex<Option<tokio::task::AbortHandle>>,
}

impl Default for Cancellation {
    fn default() -> Self {
        let (changed, _) = watch::channel(None);
        Self {
            inner: Arc::new(Inner {
                changed,
                worker: Mutex::new(None),
            }),
        }
    }
}

impl Cancellation {
    pub fn reason(&self) -> Option<CancelReason> {
        *self.inner.changed.borrow()
    }

    /// First reason wins. Registration and cancellation use the same lock.
    pub fn cancel(&self, reason: CancelReason) -> bool {
        let mut worker = self.inner.worker.lock().unwrap();
        if !self.inner.changed.send_if_modified(|stamp| {
            if stamp.is_some() {
                return false;
            }
            *stamp = Some(reason);
            true
        }) {
            return false;
        }
        if let Some(worker) = worker.take() {
            worker.abort();
        }
        true
    }

    pub fn set_worker(&self, abort: tokio::task::AbortHandle) {
        let mut worker = self.inner.worker.lock().unwrap();
        if self.reason().is_some() {
            abort.abort();
        } else {
            *worker = Some(abort);
        }
    }

    pub async fn cancelled(&self) -> CancelReason {
        let mut changed = self.inner.changed.subscribe();
        loop {
            if let Some(reason) = *changed.borrow_and_update() {
                return reason;
            }
            // Holding self keeps the sender alive.
            changed
                .changed()
                .await
                .expect("cancellation sender is alive");
        }
    }
}
