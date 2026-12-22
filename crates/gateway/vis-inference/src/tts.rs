//! Live synthesis speaks one sentence at a time.

/// Splits after `.`, `!`, `?` or `…` followed by space, and at line breaks; drops empty parts.
fn sentences(text: &str) -> Vec<&str> {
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
    pub(crate) fn live_tts(&self) -> Result<String, String> {
        if crate::vox::selected() {
            return Ok(crate::vox::BARITONE.into());
        }
        self.with_zonos(|_| Ok(()))?;
        self.default_zonos_voice()
    }

    /// Speaks live text sentence by sentence at `target` Hz.
    pub(crate) fn tts_stream(
        &self,
        use_vox: bool,
        voice: Option<&str>,
        text: &str,
        target: u32,
        cancelled: &dyn Fn() -> bool,
        sink: &mut dyn FnMut(&[f32]) -> bool,
    ) -> Result<(), String> {
        if use_vox {
            let speaker = crate::vox::validate(voice)?;
            for sentence in sentences(text) {
                if cancelled() {
                    break;
                }
                let mut stopped = false;
                self.vox.speak(
                    &self.lexicon.spelling(sentence),
                    4200,
                    speaker,
                    None,
                    cancelled,
                    &mut |chunk| {
                        stopped = !sink(&crate::asr::resample_borrowed(
                            chunk,
                            crate::vox::RATE,
                            target,
                        ));
                        !stopped
                    },
                )?;
                if stopped {
                    break;
                }
            }
            return Ok(());
        }
        self.with_zonos(|_| Ok(()))?;
        let model = self.default_zonos_voice()?;
        for sentence in sentences(text) {
            if cancelled() {
                return Ok(());
            }
            let spelling = self.lexicon.spelling(sentence);
            let sentence = spelling.as_ref();
            let samples = self.zonos_speak(&model, sentence, 7)?;
            let pcm = crate::asr::resample_borrowed(&samples, crate::zonos::RATE, target);
            if !sink(&pcm) {
                return Ok(());
            }
            if !cancelled() {
                self.listen_back(sentence, &pcm, target);
            }
        }
        Ok(())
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

    #[test]
    fn numbers_and_abbreviations_without_space_stay_whole() {
        assert_eq!(sentences("Wersja 2.5 działa."), ["Wersja 2.5 działa."]);
        assert!(sentences("  \n ").is_empty());
    }
}
