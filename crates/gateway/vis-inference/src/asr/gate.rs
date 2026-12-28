//! Turns at the state of the decoder that reads whole windows. One reading runs at a time. The words of a speaker go
//! before the next window of a file, and equal work goes in the order it came.

use std::{
    collections::BTreeSet,
    sync::{Condvar, Mutex, MutexGuard, PoisonError},
};

/// A final has at most 30 seconds of speech and some padding.
const LONGEST_FINAL: usize = 32 * super::SECOND;

/// The first kind goes first.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub(super) enum Work {
    Speaker,
    File,
}

impl Work {
    pub(super) fn of(samples: usize) -> Self {
        if samples > LONGEST_FINAL {
            Self::File
        } else {
            Self::Speaker
        }
    }
}

#[derive(Default)]
struct Queue {
    busy: bool,
    last: u64,
    waiting: BTreeSet<(Work, u64)>,
}

#[derive(Default)]
pub(super) struct Gate {
    queue: Mutex<Queue>,
    freed: Condvar,
}

/// The right to read. It ends when it is dropped.
pub(super) struct Turn<'a>(&'a Gate);

impl Gate {
    fn queue(&self) -> MutexGuard<'_, Queue> {
        self.queue.lock().unwrap_or_else(PoisonError::into_inner)
    }

    pub(super) fn take(&self, work: Work) -> Turn<'_> {
        let mut queue = self.queue();
        queue.last = queue.last.wrapping_add(1);
        let place = (work, queue.last);
        queue.waiting.insert(place);
        while queue.busy || queue.waiting.first() != Some(&place) {
            queue = self
                .freed
                .wait(queue)
                .unwrap_or_else(PoisonError::into_inner);
        }
        queue.waiting.remove(&place);
        queue.busy = true;
        Turn(self)
    }

    /// `None` when someone reads or waits.
    pub(super) fn try_take(&self) -> Option<Turn<'_>> {
        let mut queue = self.queue();
        if queue.busy || !queue.waiting.is_empty() {
            return None;
        }
        queue.busy = true;
        Some(Turn(self))
    }
}

impl Drop for Turn<'_> {
    fn drop(&mut self) {
        self.0.queue().busy = false;
        self.0.freed.notify_all();
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_speaker_goes_before_files_that_wait_longer() {
        let gate = Gate::default();
        let order = Mutex::new(Vec::new());
        let first = gate.take(Work::File);
        assert!(gate.try_take().is_none());
        std::thread::scope(|scope| {
            let works = [
                (Work::File, "file 1"),
                (Work::File, "file 2"),
                (Work::Speaker, "speaker 1"),
                (Work::Speaker, "speaker 2"),
            ];
            for (count, (work, name)) in works.into_iter().enumerate() {
                let (gate, order) = (&gate, &order);
                scope.spawn(move || {
                    let _turn = gate.take(work);
                    order.lock().unwrap().push(name);
                });
                while gate.queue().waiting.len() <= count {
                    std::thread::yield_now();
                }
            }
            drop(first);
        });
        let order = order.into_inner().unwrap();
        assert_eq!(order, ["speaker 1", "speaker 2", "file 1", "file 2"]);
        assert!(gate.try_take().is_some());
    }
}
