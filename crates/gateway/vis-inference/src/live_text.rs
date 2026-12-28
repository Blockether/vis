//! Live text while someone speaks. The decoder commits text in wide chunks. Between them this module reads the
//! unfinished chunk on a copy, and shows a word once two readings in a row agree on it.

use std::sync::{Arc, Mutex};
use std::time::{Duration, Instant};

use crate::asr::{LIVE_CHUNK, LIVE_CHUNK_MS, SECOND};

/// New audio before the next reading.
const HOP: usize = SECOND * 80 / 1000;
/// A piece is silence at 40 dB below the loudest piece so far. A fixed level would drop quiet speakers.
const QUIET: f32 = 1e-4;

/// Streams for the copy that a reading throws away. Each is half of the memory of a phrase, so the phrases share them:
/// one for each reading that runs at the same time.
#[derive(Default)]
pub(crate) struct Spares(Mutex<Vec<vis_inference_c::Stream>>);

impl Spares {
    /// Kept while nobody reads.
    const KEPT: usize = 2;

    fn all(&self) -> std::sync::MutexGuard<'_, Vec<vis_inference_c::Stream>> {
        self.0
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
    }

    fn put(&self, spare: vis_inference_c::Stream) {
        let mut all = self.all();
        if all.len() < Self::KEPT {
            all.push(spare);
        }
    }
}

pub(crate) struct LiveText {
    model: vis_inference_c::Model,
    threads: usize,
    stream: vis_inference_c::Stream,
    spares: Arc<Spares>,
    settled: Settled,
    /// Samples since the last reading, and their energy.
    fresh: usize,
    energy: f32,
    /// Mean square of the loudest piece.
    loudest: f32,
    /// Silent pieces in a row.
    quiet: usize,
    hop: usize,
}

impl LiveText {
    pub(crate) fn new(
        model: &vis_inference_c::Model,
        language: Option<&str>,
        threads: usize,
        spares: &Arc<Spares>,
    ) -> Result<Self, vis_inference_c::Error> {
        let mut stream = model.stream_in(language, LIVE_CHUNK_MS, threads)?;
        // Half a chunk of silence. Without it the first sound can sit on the edge of a chunk.
        stream.feed(&vec![0.0; LIVE_CHUNK / 2])?;
        Ok(Self {
            model: model.clone(),
            threads,
            stream,
            spares: Arc::clone(spares),
            settled: Settled::default(),
            fresh: 0,
            energy: 0.0,
            loudest: 0.0,
            quiet: 0,
            hop: HOP,
        })
    }

    /// Feeds audio and returns the text to show. Audio that waited is read once, up to its newest sample.
    pub(crate) fn feed(&mut self, samples: &[f32]) -> Result<&str, vis_inference_c::Error> {
        self.stream.feed(samples)?;
        self.fresh = self.fresh.saturating_add(samples.len());
        self.energy += samples.iter().map(|v| v * v).sum::<f32>();
        if self.fresh < self.hop {
            return Ok(&self.settled.text);
        }
        let level = self.energy / self.fresh as f32;
        self.loudest = self.loudest.max(level);
        let silent = level <= QUIET * self.loudest;
        self.quiet = if silent {
            self.quiet.saturating_add(1)
        } else {
            0
        };
        self.fresh = 0;
        self.energy = 0.0;
        // Two silent pieces have already settled the last word.
        if self.quiet <= 2 {
            let start = Instant::now();
            // The copy brings its language along.
            let spare = self.spares.all().pop();
            let mut spare = match spare {
                Some(spare) => spare,
                None => self.model.stream_in(None, LIVE_CHUNK_MS, self.threads)?,
            };
            let reading = self.stream.preview(&mut spare)?;
            self.spares.put(spare);
            self.hop = hop(start.elapsed());
            self.settled.push(self.stream.text(), &reading);
        }
        Ok(&self.settled.text)
    }
}

/// A slow computer reads less often. It spends at most half of the time on readings.
fn hop(cost: Duration) -> usize {
    usize::try_from(cost.as_millis())
        .unwrap_or(usize::MAX)
        .saturating_mul(2 * SECOND / 1000)
        .clamp(HOP, SECOND)
}

/// The words on screen.
#[derive(Default)]
struct Settled {
    last: Vec<String>,
    shown: Vec<String>,
    text: String,
}

/// Case and punctuation often change between readings. They do not make a different word.
fn key(word: &str) -> String {
    word.chars()
        .filter(|c| c.is_alphanumeric())
        .flat_map(char::to_lowercase)
        .collect()
}

fn common(a: &[String], b: &[String]) -> usize {
    a.iter().zip(b).take_while(|(a, b)| a == b).count()
}

impl Settled {
    /// `committed` is the part of `reading` that no longer changes.
    fn push(&mut self, committed: &str, reading: &str) {
        let words: Vec<&str> = reading.split_whitespace().collect();
        let keys: Vec<String> = words.iter().map(|w| key(w)).collect();
        let sure: Vec<String> = committed.split_whitespace().map(key).collect();
        // The last committed word can still grow.
        let sure = common(&sure, &keys);
        let count = common(&self.last, &keys).max(sure);
        let same = common(&self.shown, &keys);
        self.last = keys;
        // A shown word goes only when two readings agree on another one in its place. New
        // punctuation alone waits for the committed text.
        if count <= same && (count < self.shown.len() || sure < count) {
            return;
        }
        self.shown = self.last.iter().take(count).cloned().collect();
        self.text = words.get(..count).unwrap_or_default().join(" ");
        // A reading ends its last word like a sentence, even in the middle of one.
        if count == words.len() && count > sure {
            let end = self
                .text
                .trim_end_matches(|c: char| c.is_ascii_punctuation() || c == '…')
                .len();
            self.text.truncate(end);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_word_shows_after_two_readings_agree() {
        let mut settled = Settled::default();
        for (committed, reading, shown) in [
            ("", "Podróż.", ""),
            ("", "Podróżni z", ""),
            ("", "Podróżni zwiedzają.", "Podróżni"),
            ("", "Podróżni zwiedzający państwa.", "Podróżni"),
            (
                "",
                "Podróżni, zwiedzający państwa.",
                "Podróżni, zwiedzający państwa",
            ),
            // One shorter or different reading changes nothing. The second one does.
            (
                "Podróżni",
                "Podróżni zwiedzający",
                "Podróżni, zwiedzający państwa",
            ),
            (
                "Podróżni",
                "Podróżni zwierząt i",
                "Podróżni, zwiedzający państwa",
            ),
            ("Podróżni", "Podróżni zwierząt", "Podróżni zwierząt"),
        ] {
            settled.push(committed, reading);
            assert_eq!(settled.text, shown, "{reading}");
        }
    }

    #[test]
    fn committed_words_show_at_once() {
        let mut settled = Settled::default();
        settled.push("Many people", "Many people don't.");
        assert_eq!(settled.text, "Many people");
        settled.push("Many people don't think.", "Many people don't think.");
        assert_eq!(settled.text, "Many people don't think.");
    }

    #[test]
    fn a_slow_reading_lowers_the_rate() {
        assert_eq!(hop(Duration::from_millis(16)), HOP);
        assert_eq!(hop(Duration::from_millis(100)), 3200);
        assert_eq!(hop(Duration::from_secs(9)), SECOND);
    }
}
