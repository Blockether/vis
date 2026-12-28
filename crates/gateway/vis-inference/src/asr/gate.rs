//! Turns at reading whole windows. The words of a speaker do not wait for a file: they are read at once, one speaker
//! after another, and no window of a file starts meanwhile. Equal work goes in the order it came.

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
    /// The words of a speaker are read now.
    speaker: bool,
    /// Windows of files that are read now.
    files: usize,
    last: u64,
    waiting: BTreeSet<(Work, u64)>,
}

pub(super) struct Gate {
    queue: Mutex<Queue>,
    changed: Condvar,
    /// How many windows of files are read beside each other.
    most: usize,
}

/// The right to read. It ends when it is dropped.
pub(super) struct Turn<'a>(&'a Gate, Work);

impl Queue {
    fn start(&mut self, work: Work) {
        match work {
            Work::Speaker => self.speaker = true,
            Work::File => self.files = self.files.saturating_add(1),
        }
    }
}

impl Gate {
    pub(super) fn new(most: usize) -> Self {
        Self {
            queue: Mutex::default(),
            changed: Condvar::new(),
            most,
        }
    }

    fn queue(&self) -> MutexGuard<'_, Queue> {
        self.queue.lock().unwrap_or_else(PoisonError::into_inner)
    }

    pub(super) fn take(&self, work: Work) -> Turn<'_> {
        let mut queue = self.queue();
        queue.last = queue.last.wrapping_add(1);
        let place = (work, queue.last);
        queue.waiting.insert(place);
        while queue.speaker
            || (work == Work::File && queue.files >= self.most)
            || queue.waiting.first() != Some(&place)
        {
            queue = self
                .changed
                .wait(queue)
                .unwrap_or_else(PoisonError::into_inner);
        }
        queue.waiting.remove(&place);
        queue.start(work);
        // The next one in the line may have room beside this one.
        self.changed.notify_all();
        Turn(self, work)
    }

    /// The turn of a speaker, or `None` when someone reads or waits.
    pub(super) fn try_take(&self) -> Option<Turn<'_>> {
        let mut queue = self.queue();
        if queue.speaker || queue.files > 0 || !queue.waiting.is_empty() {
            return None;
        }
        queue.start(Work::Speaker);
        Some(Turn(self, Work::Speaker))
    }
}

impl Drop for Turn<'_> {
    fn drop(&mut self) {
        let mut queue = self.0.queue();
        match self.1 {
            Work::Speaker => queue.speaker = false,
            Work::File => queue.files = queue.files.saturating_sub(1),
        }
        drop(queue);
        self.0.changed.notify_all();
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Waits until `count` turns are in the line.
    fn line(gate: &Gate, count: usize) {
        while gate.queue().waiting.len() < count {
            std::thread::yield_now();
        }
    }

    #[test]
    fn a_speaker_goes_before_files_that_wait_longer() {
        let gate = Gate::new(1);
        let order = Mutex::new(Vec::new());
        let first = gate.take(Work::Speaker);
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
                line(gate, count + 1);
            }
            drop(first);
        });
        let order = order.into_inner().unwrap();
        assert_eq!(order, ["speaker 1", "speaker 2", "file 1", "file 2"]);
        assert!(gate.try_take().is_some());
    }

    #[test]
    fn a_speaker_reads_beside_files_and_holds_back_their_next_windows() {
        let gate = Gate::new(2);
        let files = [gate.take(Work::File), gate.take(Work::File)];
        assert!(gate.try_take().is_none());
        // This would wait forever behind a file.
        let speaker = gate.take(Work::Speaker);
        drop(files);
        let together = std::sync::Barrier::new(2);
        std::thread::scope(|scope| {
            for _ in 0..2 {
                scope.spawn(|| {
                    let _turn = gate.take(Work::File);
                    assert!(!gate.queue().speaker);
                    // Both windows of the file start, although the speaker frees the gate only once.
                    together.wait();
                });
            }
            line(&gate, 2);
            assert_eq!(gate.queue().files, 0);
            drop(speaker);
        });
        assert!(gate.try_take().is_some());
    }
}
