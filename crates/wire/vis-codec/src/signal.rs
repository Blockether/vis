//! A switch that turns on once and wakes all that wait for it.
//!
//! Use it in place of a flag that a loop reads again and again. Async code awaits
//! [`Signal::wait`]. A thread gives the same future to [`crate::future::wait_at_most`].

use crate::lock::Lock;
use std::{
    collections::BTreeMap,
    fmt,
    future::{Future, poll_fn},
    mem,
    pin::Pin,
    sync::{
        Arc, Weak,
        atomic::{AtomicBool, Ordering},
    },
    task::{Context, Poll, Waker},
};

#[derive(Default)]
struct State {
    is_set: AtomicBool,
    waiting: Lock<Waiting>,
}

#[derive(Default)]
struct Waiting {
    next: u64,
    wakers: BTreeMap<u64, Waker>,
}

impl State {
    fn wake(&self) {
        let wakers = mem::take(&mut self.waiting.lock().wakers);
        wakers.into_values().for_each(Waker::wake);
    }
}

impl Drop for State {
    fn drop(&mut self) {
        self.wake();
    }
}

/// The switch. All clones share it.
#[derive(Clone, Default)]
pub struct Signal(Arc<State>);

impl Signal {
    /// Turn it on. It stays on.
    pub fn set(&self) {
        if !self.0.is_set.swap(true, Ordering::AcqRel) {
            self.0.wake();
        }
    }

    pub fn is_set(&self) -> bool {
        self.0.is_set.load(Ordering::Acquire)
    }

    /// Ends when the switch is on, or when its last owner is gone.
    pub fn wait(&self) -> Wait {
        self.downgrade().wait()
    }

    pub fn downgrade(&self) -> WeakSignal {
        WeakSignal(Arc::downgrade(&self.0))
    }
}

impl fmt::Debug for Signal {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_tuple("Signal").field(&self.is_set()).finish()
    }
}

/// A view of a [`Signal`] that does not keep it alive. A signal without an owner counts as on.
#[derive(Clone, Default)]
pub struct WeakSignal(Weak<State>);

impl WeakSignal {
    pub fn is_set(&self) -> bool {
        self.0
            .upgrade()
            .is_none_or(|state| state.is_set.load(Ordering::Acquire))
    }

    /// Ends when the switch is on, or when its last owner is gone.
    pub fn wait(&self) -> Wait {
        Wait {
            state: self.0.clone(),
            id: None,
        }
    }
}

impl fmt::Debug for WeakSignal {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_tuple("WeakSignal").field(&self.is_set()).finish()
    }
}

/// The wait for a [`Signal`].
#[derive(Debug)]
#[must_use = "a wait does nothing until it is polled"]
pub struct Wait {
    state: Weak<State>,
    id: Option<u64>,
}

impl Future for Wait {
    type Output = ();

    fn poll(mut self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<()> {
        let Some(state) = self.state.upgrade() else {
            return Poll::Ready(());
        };
        let mut waiting = state.waiting.lock();
        // `set` turns the flag on before it takes the lock, so no wake is lost.
        if state.is_set.load(Ordering::Acquire) {
            return Poll::Ready(());
        }
        let id = self.id.unwrap_or(waiting.next);
        if self.id.is_none() {
            waiting.next = waiting.next.wrapping_add(1);
            self.id = Some(id);
        }
        waiting.wakers.insert(id, cx.waker().clone());
        Poll::Pending
    }
}

impl Drop for Wait {
    fn drop(&mut self) {
        if let (Some(id), Some(state)) = (self.id, self.state.upgrade()) {
            let waker = state.waiting.lock().wakers.remove(&id);
            drop(waker);
        }
    }
}

/// Ends with the first of the waits. Without a wait it never ends.
pub async fn first(mut waits: impl AsMut<[Wait]>) {
    poll_fn(|cx| {
        let mut waits = waits.as_mut().iter_mut();
        if waits.any(|wait| Pin::new(wait).poll(cx).is_ready()) {
            Poll::Ready(())
        } else {
            Poll::Pending
        }
    })
    .await;
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::future::wait_at_most;
    use std::{thread, time::Duration};

    const LONG: Duration = Duration::from_secs(60);

    #[test]
    fn a_set_wakes_each_thread_that_waits() {
        let signal = Signal::default();
        let threads: Vec<_> = (0..4)
            .map(|_| {
                let wait = signal.wait();
                thread::spawn(move || wait_at_most(wait, LONG))
            })
            .collect();
        assert!(!signal.is_set());
        signal.set();
        for thread in threads {
            assert_eq!(thread.join().unwrap(), Some(()));
        }
        assert_eq!(wait_at_most(signal.wait(), Duration::ZERO), Some(()));
    }

    #[test]
    fn a_wait_ends_with_the_last_owner() {
        let signal = Signal::default();
        let weak = signal.downgrade();
        let wait = weak.wait();
        let thread = thread::spawn(move || wait_at_most(wait, LONG));
        assert!(!weak.is_set());
        drop(signal);
        assert_eq!(thread.join().unwrap(), Some(()));
        assert!(weak.is_set());
    }

    #[test]
    fn a_thread_waits_for_the_first_of_two() {
        let (cancel, exit) = (Signal::default(), Signal::default());
        let waits = first([cancel.wait(), exit.wait()]);
        let thread = thread::spawn(move || wait_at_most(waits, Duration::MAX));
        exit.set();
        assert_eq!(thread.join().unwrap(), Some(()));
        assert!(!cancel.is_set());
    }

    #[test]
    fn a_wait_ends_with_its_time_and_leaves_nothing_behind() {
        let signal = Signal::default();
        assert_eq!(wait_at_most(signal.wait(), Duration::from_millis(1)), None);
        assert!(signal.0.waiting.lock().wakers.is_empty());
        assert!(!signal.is_set());
    }
}
