//! Live synthesis speaks one sentence at a time.

use crate::pokka;
use vis_gateway_core::ports::SpeechWork;

/// Splits after `.`, `!`, `?` or `…` followed by space, and at line breaks; drops empty parts.
pub(crate) fn sentences(text: &str) -> Vec<&str> {
    let mut parts = Vec::new();
    let mut start = 0;
    let mut prev_end = false;
    for (at, ch) in text.char_indices() {
        let cut = ch == '\n' || (prev_end && ch.is_whitespace());
        if cut {
            parts.push(text.get(start..at).unwrap_or_default());
            start = at;
        }
        prev_end = matches!(ch, '.' | '!' | '?' | '…');
    }
    parts.push(text.get(start..).unwrap_or_default());
    parts
        .into_iter()
        .map(str::trim)
        .filter(|part| !part.is_empty())
        .collect()
}

impl crate::speech::Worker {
    pub(crate) fn live_tts(&self) -> Result<(), String> {
        self.warm_pokka()
    }

    /// Speaks live text sentence by sentence at `pokka::RATE`.
    pub(crate) fn tts_stream(
        &self,
        text: &str,
        cancelled: &dyn Fn() -> bool,
        sink: &mut dyn FnMut(&[f32]) -> bool,
    ) -> Result<(), String> {
        let work = SpeechWork {
            engine: pokka::ENGINE.into(),
            voice: None,
            text: text.into(),
            seed: None,
            language: None,
        };
        let mut spoken = Vec::new();
        self.pokka_speak(&work, true, cancelled, &mut |sentence, pcm, is_end| {
            if !sink(pcm) {
                return false;
            }
            spoken.extend_from_slice(pcm);
            if is_end {
                if !cancelled() {
                    self.listen_back(sentence, &spoken, pokka::RATE);
                }
                spoken.clear();
            }
            true
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn sentences_split_at_ends_and_lines() {
        assert_eq!(
            sentences("Dzień dobry! Jest 14:30. Co dalej?\nNic…  koniec"),
            ["Dzień dobry!", "Jest 14:30.", "Co dalej?", "Nic…", "koniec"]
        );
    }
}
