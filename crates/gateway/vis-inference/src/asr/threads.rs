//! How many threads the speech engine uses on this computer.

use std::num::NonZero;
use std::sync::LazyLock;

use vis_inference_c::Cores;

/// Threads for the chunks of a live stream: short work, many times a second while someone speaks.
pub(super) fn live() -> usize {
    CORES.live(logical())
}

/// Threads for a whole utterance: read once, after the speech ends.
pub(crate) fn full() -> usize {
    CORES.full(logical())
}

/// Speakers that work beside each other, and the threads of each. On 10 fast cores 4 speakers with
/// 3 threads each made 18 seconds of speech in a second, and one speaker with 6 threads made 10.
pub(crate) fn beside() -> (usize, usize) {
    CORES.beside(logical())
}

static CORES: LazyLock<Counts> = LazyLock::new(|| Counts(vis_inference_c::cores()));

/// The logical CPUs that this process may use. It also knows the CPU limit of a container.
fn logical() -> usize {
    std::thread::available_parallelism().map_or(1, NonZero::get)
}

/// Counts physical cores: a second thread of a core and a slow core add little.
struct Counts(Cores);

impl Counts {
    fn few(&self, logical: usize) -> usize {
        let all = if self.0.all == 0 { logical } else { self.0.all };
        all.min(logical).min(4)
    }

    /// The cores of an Apple chip share its matrix unit: there 4 threads save 18 % of the time for half as much CPU
    /// time again.
    fn live(&self, logical: usize) -> usize {
        let few = self.few(logical);
        if self.0.matrix { few.min(2) } else { few }
    }

    /// More than 8 threads gave no speed on 10 fast cores and only took time from other programs.
    fn full(&self, logical: usize) -> usize {
        self.0.fast.min(logical).min(8).max(self.few(logical))
    }

    fn beside(&self, logical: usize) -> (usize, usize) {
        let fast = self.0.fast.min(logical).min(12).max(self.few(logical));
        let speakers = (fast / 2).clamp(1, 4);
        (speakers, fast.div_ceil(speakers))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn speakers_share_the_fast_cores() {
        let of = |fast, all, logical| {
            let matrix = false;
            Counts(Cores { fast, all, matrix }).beside(logical)
        };
        assert_eq!(of(10, 14, 14), (4, 3), "M4 Max");
        assert_eq!(of(4, 8, 8), (2, 2), "M1");
        assert_eq!(of(8, 8, 16), (4, 2), "8 cores with 2 threads each");
        assert_eq!(of(2, 2, 4), (1, 2), "2 cores with 2 threads each");
        assert_eq!(of(1, 1, 1), (1, 1), "1 core");
    }

    #[test]
    fn threads_follow_the_fast_cores() {
        let of = |fast, all, matrix, logical| {
            let counts = Counts(Cores { fast, all, matrix });
            (counts.live(logical), counts.full(logical))
        };
        assert_eq!(of(10, 14, true, 14), (2, 8), "M4 Max");
        assert_eq!(of(4, 8, false, 8), (4, 4), "M1");
        assert_eq!(of(8, 8, false, 16), (4, 8), "8 cores with 2 threads each");
        assert_eq!(of(2, 10, false, 12), (4, 4), "2 fast and 8 slow cores");
        assert_eq!(of(2, 2, false, 4), (2, 2), "2 cores with 2 threads each");
        assert_eq!(of(16, 16, false, 2), (2, 2), "a container with 2 CPUs");
        assert_eq!(of(0, 0, false, 6), (4, 4), "a system that does not tell");
    }
}
