//! One budget of fast cores for all readings that speak at the same time.
//!
//! A voice holds its cores for one piece of sound and asks again for the next piece. So a new
//! reading, or a person who talks, waits for one piece and not for a sentence.

use std::{
    collections::BTreeSet,
    sync::{Condvar, Mutex, MutexGuard, PoisonError},
};

/// More readings wait in line. Up to this number each one stays faster than its playback.
const READINGS: usize = 6;

/// The first kind goes first.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub(crate) enum Need {
    /// A person waits for the first sound.
    First,
    /// The sound that is ready ends soon.
    Low,
    Ahead,
}

#[derive(Debug, Default)]
struct State {
    /// Slots in use.
    busy: usize,
    /// Recognizers that read the words of a person now.
    listeners: usize,
    readings: usize,
    last: u64,
    turns: BTreeSet<(Need, u64)>,
    line: BTreeSet<u64>,
}

impl State {
    fn ticket(&mut self) -> u64 {
        self.last = self.last.wrapping_add(1);
        self.last
    }
}

#[derive(Debug)]
pub(crate) struct SpeechCores {
    slots: usize,
    state: Mutex<State>,
    changed: Condvar,
}

/// The right to use some slots. It ends when it is dropped.
pub(crate) struct Turn<'a>(&'a SpeechCores, usize);

/// A reading that may speak. It ends when it is dropped.
pub(crate) struct Reading<'a>(&'a SpeechCores);

/// A person talks. Until it is dropped, no voice gets a new turn.
pub(crate) struct Listener<'a>(&'a SpeechCores);

impl SpeechCores {
    pub(crate) fn new(slots: usize) -> Self {
        Self {
            slots: slots.max(1),
            state: Mutex::default(),
            changed: Condvar::new(),
        }
    }

    fn state(&self) -> MutexGuard<'_, State> {
        self.state.lock().unwrap_or_else(PoisonError::into_inner)
    }

    fn wait<'a>(&self, state: MutexGuard<'a, State>) -> MutexGuard<'a, State> {
        self.changed
            .wait(state)
            .unwrap_or_else(PoisonError::into_inner)
    }

    pub(crate) fn slots(&self) -> usize {
        self.slots
    }

    /// Slots for each reading when all of them share alike.
    pub(crate) fn share(&self) -> usize {
        (self.slots / self.state().readings.max(1)).max(1)
    }

    /// Wait in line until this reading may speak. `None` when it was cancelled.
    pub(crate) fn read(&self, cancelled: &dyn Fn() -> bool) -> Option<Reading<'_>> {
        let mut state = self.state();
        let ticket = state.ticket();
        state.line.insert(ticket);
        loop {
            let is_cancelled = cancelled();
            if is_cancelled || (state.readings < READINGS && state.line.first() == Some(&ticket)) {
                state.line.remove(&ticket);
                if !is_cancelled {
                    state.readings += 1;
                }
                drop(state);
                self.changed.notify_all();
                // Only a reading that was let in may give its place back.
                return (!is_cancelled).then(|| Reading(self));
            }
            state = self.wait(state);
        }
    }

    /// Wait for `slots` slots. `None` when the reading was cancelled.
    pub(crate) fn take(
        &self,
        need: Need,
        slots: usize,
        cancelled: &dyn Fn() -> bool,
    ) -> Option<Turn<'_>> {
        let slots = slots.clamp(1, self.slots);
        let mut state = self.state();
        let place = (need, state.ticket());
        state.turns.insert(place);
        loop {
            let is_cancelled = cancelled();
            let is_next = state.listeners == 0
                && state.busy + slots <= self.slots
                && state.turns.first() == Some(&place);
            if is_cancelled || is_next {
                state.turns.remove(&place);
                if !is_cancelled {
                    state.busy += slots;
                }
                drop(state);
                // The next one in line may fit too.
                self.changed.notify_all();
                return (!is_cancelled).then(|| Turn(self, slots));
            }
            state = self.wait(state);
        }
    }

    pub(crate) fn listen(&self) -> Listener<'_> {
        self.state().listeners += 1;
        Listener(self)
    }
}

impl Drop for Turn<'_> {
    fn drop(&mut self) {
        self.0.state().busy -= self.1;
        self.0.changed.notify_all();
    }
}

impl Drop for Reading<'_> {
    fn drop(&mut self) {
        self.0.state().readings -= 1;
        self.0.changed.notify_all();
    }
}

impl Drop for Listener<'_> {
    fn drop(&mut self) {
        self.0.state().listeners -= 1;
        self.0.changed.notify_all();
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::atomic::{AtomicBool, Ordering};

    fn until(ready: impl Fn() -> bool) {
        while !ready() {
            std::thread::yield_now();
        }
    }

    #[test]
    fn a_first_sound_goes_before_sentences_ahead_and_a_person_before_both() {
        let cores = SpeechCores::new(2);
        let order = Mutex::new(Vec::new());
        let all = cores.take(Need::Ahead, 2, &|| false).unwrap();
        let person = cores.listen();
        std::thread::scope(|scope| {
            for (count, need) in [Need::Ahead, Need::Low, Need::First]
                .into_iter()
                .enumerate()
            {
                let (cores, order) = (&cores, &order);
                scope.spawn(move || {
                    let _turn = cores.take(need, 2, &|| false).unwrap();
                    order.lock().unwrap().push(need);
                });
                until(|| cores.state().turns.len() > count);
            }
            drop(all);
            assert!(order.lock().unwrap().is_empty());
            drop(person);
        });
        assert_eq!(
            order.into_inner().unwrap(),
            [Need::First, Need::Low, Need::Ahead]
        );
        assert_eq!(cores.state().busy, 0);
    }

    #[test]
    fn a_cancelled_reading_leaves_the_line_and_the_next_one_speaks() {
        let cores = SpeechCores::new(1);
        let mut readings: Vec<_> = (0..READINGS)
            .map(|_| cores.read(&|| false).unwrap())
            .collect();
        let gone = AtomicBool::new(false);
        std::thread::scope(|scope| {
            let cancelled = scope.spawn(|| cores.read(&|| gone.load(Ordering::Acquire)).is_none());
            until(|| cores.state().line.len() == 1);
            let next = scope.spawn(|| cores.read(&|| false).is_some());
            until(|| cores.state().line.len() == 2);
            gone.store(true, Ordering::Release);
            readings.pop();
            assert!(cancelled.join().unwrap());
            assert!(next.join().unwrap());
        });
        drop(readings);
        assert_eq!(cores.state().readings, 0);
        assert!(cores.state().line.is_empty());
    }

    #[test]
    fn a_cancelled_turn_gives_back_no_cores_that_it_did_not_have() {
        let cores = SpeechCores::new(2);
        let held = cores.take(Need::First, 1, &|| false).unwrap();
        assert!(cores.take(Need::Ahead, 1, &|| true).is_none());
        assert_eq!(cores.state().busy, 1);
        drop(held);
        assert_eq!(cores.state().busy, 0);
        assert!(cores.state().turns.is_empty());
    }
}
