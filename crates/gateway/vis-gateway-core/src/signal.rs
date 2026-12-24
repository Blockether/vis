//! A count of changes that wakes its readers.

use crate::ports::Clock;
use std::{
    collections::BTreeMap,
    future::{Future, poll_fn},
    pin::Pin,
    task::{Context, Poll, Waker},
};
use vis_codec::lock::Lock;

/// A writer changes its state first and then calls `notify`. A reader takes
/// `serial`, looks at the state, and waits with `changed`. A change between
/// these steps ends the wait at once.
#[derive(Debug, Default)]
pub(crate) struct Signal(Lock<State>);

#[derive(Debug, Default)]
struct State {
    serial: u64,
    next_waiter: u64,
    waiters: BTreeMap<u64, Waker>,
}

impl Signal {
    pub(crate) fn serial(&self) -> u64 {
        self.0.lock().serial
    }

    pub(crate) fn notify(&self) {
        let mut state = self.0.lock();
        state.serial = state.serial.wrapping_add(1);
        let waiters = std::mem::take(&mut state.waiters);
        drop(state);
        waiters.into_values().for_each(Waker::wake);
    }

    pub(crate) fn changed(&self, since: u64) -> Changed<'_> {
        Changed {
            signal: self,
            since,
            waiter: None,
        }
    }

    /// Wait for a change after `since`, but not longer than `ms`.
    pub(crate) async fn wait(&self, since: u64, clock: &dyn Clock, ms: u64) {
        let mut change = self.changed(since);
        let mut sleep = clock.sleep(ms);
        poll_fn(|cx| {
            if Pin::new(&mut change).poll(cx).is_ready() {
                return Poll::Ready(());
            }
            sleep.as_mut().poll(cx)
        })
        .await;
    }
}

#[derive(Debug)]
pub(crate) struct Changed<'a> {
    signal: &'a Signal,
    since: u64,
    waiter: Option<u64>,
}

impl Future for Changed<'_> {
    type Output = ();

    fn poll(mut self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<()> {
        let mut state = self.signal.0.lock();
        if state.serial != self.since {
            return Poll::Ready(());
        }
        let waiter = self.waiter.unwrap_or(state.next_waiter);
        if self.waiter.is_none() {
            state.next_waiter = state.next_waiter.wrapping_add(1);
        }
        state.waiters.insert(waiter, cx.waker().clone());
        drop(state);
        self.waiter = Some(waiter);
        Poll::Pending
    }
}

impl Drop for Changed<'_> {
    fn drop(&mut self) {
        if let Some(waiter) = self.waiter {
            self.signal.0.lock().waiters.remove(&waiter);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::testing::{block_on, race};

    #[test]
    fn a_change_always_wakes_its_reader() {
        race(
            Signal::default,
            |signal| block_on(signal.changed(0)),
            |signal| signal.notify(),
            |signal| assert_eq!(signal.serial(), 1),
        );
    }

    #[test]
    fn a_dropped_wait_leaves_no_waker() {
        let signal = Signal::default();
        let mut change = Box::pin(signal.changed(0));
        let mut cx = Context::from_waker(Waker::noop());
        assert!(change.as_mut().poll(&mut cx).is_pending());
        assert_eq!(signal.0.lock().waiters.len(), 1);
        drop(change);
        assert_eq!(signal.0.lock().waiters.len(), 0);
    }
}
