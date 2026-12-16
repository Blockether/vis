//! Speech synthesis with Supertonic 3 in the C engine (`vis-inference-c`).
//!
//! Ten preset voices speak 31 languages. Live speech speaks one sentence at a time, so the first audio
//! comes after the first sentence, not after the whole reply.

use serde_json::{Value, json};
use std::path::Path;
use vis_gateway_core::ports::{Audio, SpeechWork};

pub(crate) const ENGINE: &str = "supertonic-local";
pub(crate) const ASSET: &str = "supertonic-3";
pub(crate) const FILE: &str = "supertonic3.tstt";
pub(crate) const RATE: u32 = vis_inference_c::TTS_RATE;
pub(crate) const DEFAULT_VOICE: &str = "M1";
/// Preset voices of the open weights: id and label.
pub(crate) const VOICES: [(&str, &str); 10] = [
    ("M1", "Male 1"),
    ("M2", "Male 2"),
    ("M3", "Male 3"),
    ("M4", "Male 4"),
    ("M5", "Male 5"),
    ("F1", "Female 1"),
    ("F2", "Female 2"),
    ("F3", "Female 3"),
    ("F4", "Female 4"),
    ("F5", "Female 5"),
];

#[derive(Clone)]
pub(crate) struct Model(vis_inference_c::Model);

impl std::fmt::Debug for Model {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("tts::Model")
    }
}

impl Model {
    pub(crate) fn open(dir: &Path) -> Result<Self, String> {
        // Supertonic sets up its own thread pool when the model loads.
        vis_inference_c::Model::open(&dir.join(FILE))
            .map(Self)
            .map_err(|err| err.to_string())
    }

    fn speak_live(
        &self,
        text: &str,
        language: &crate::LiveLanguage,
        voice: Option<&str>,
    ) -> Result<vis_inference_c::Samples, String> {
        self.speak(text, &language.for_sentence(text), voice)
    }

    /// Speaks `text` at `RATE`.
    pub(crate) fn speak(
        &self,
        text: &str,
        language: &str,
        voice: Option<&str>,
    ) -> Result<vis_inference_c::Samples, String> {
        let voice = voice.unwrap_or(DEFAULT_VOICE);
        if !VOICES.iter().any(|(id, _)| *id == voice) {
            return Err(format!("No Supertonic voice has the name {voice}"));
        }
        self.0
            .speak(text, language, voice)
            .map_err(|err| err.to_string())
    }
}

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

/// The primary subtag of a BCP 47 tag, or `na`: Supertonic reads unknown languages neutrally.
/// A wrong language costs more than none: English read as `pl` dropped the date in a test.
fn model_language(tag: Option<&str>) -> String {
    tag.and_then(|tag| tag.split('-').next())
        .filter(|primary| !primary.is_empty())
        .unwrap_or("na")
        .to_owned()
}

pub(crate) enum LiveTts {
    Supertonic(Model),
    Zonos(String),
}

impl crate::speech::Worker {
    pub(crate) fn live_tts(&self) -> Result<LiveTts, String> {
        match self.live_readiness().tts {
            Some(ENGINE) => self.tts_model().map(LiveTts::Supertonic),
            Some(crate::zonos::ENGINE) => {
                // Live voice IDs belong to Supertonic. Use the batch default for ZONOS3.
                self.with_zonos(|_| Ok(()))?;
                self.default_zonos_voice().map(LiveTts::Zonos)
            }
            _ => Err("No live speech model is installed".into()),
        }
    }

    /// The loaded model; opens it on first use and keeps it.
    pub(crate) fn tts_model(&self) -> Result<Model, String> {
        if !self.assets.installed(self.assets.entry(ASSET)) {
            return Err("The Supertonic voice model is not installed".into());
        }
        let dir = self.assets.dir(self.assets.entry(ASSET));
        self.models.with(
            ASSET,
            self.limits(),
            || Ok((Model::open(&dir)?, crate::speech::model_bytes(&dir))),
            |model| Ok(model.clone()),
        )
    }

    /// Speaks live text sentence by sentence at `target` Hz.
    pub(crate) fn tts_stream(
        &self,
        voice: Option<&str>,
        language: &crate::LiveLanguage,
        text: &str,
        target: u32,
        cancelled: &dyn Fn() -> bool,
        sink: &mut dyn FnMut(&[f32]) -> bool,
    ) -> Result<(), String> {
        let model = self.live_tts()?;
        for sentence in sentences(text) {
            if cancelled() {
                return Ok(());
            }
            let spelling = self.lexicon.spelling(sentence);
            let sentence = spelling.as_ref();
            let (supertonic, zonos);
            let (samples, rate): (&[f32], _) = match &model {
                LiveTts::Supertonic(model) => {
                    supertonic = model.speak_live(sentence, language, voice)?;
                    (&supertonic, RATE)
                }
                LiveTts::Zonos(preset) => {
                    zonos = self.zonos_speak(preset, sentence, 7)?;
                    (&zonos, crate::zonos::RATE)
                }
            };
            let pcm = crate::asr::resample_borrowed(samples, rate, target);
            if !sink(&pcm) {
                return Ok(());
            }
            if !cancelled() {
                self.listen_back(sentence, &pcm, target);
            }
        }
        Ok(())
    }

    /// Speaks one batch request in its language; without one the model reads language-neutral.
    pub(crate) fn tts_synthesize(&self, work: &SpeechWork) -> Result<(u32, Audio), String> {
        let model = self.tts_model()?;
        let pcm = model.speak(
            &self.lexicon.spelling(&work.text),
            &model_language(work.language.as_deref()),
            work.voice.as_deref(),
        )?;
        self.listen_back(&work.text, &pcm, RATE);
        Ok((RATE, crate::speech::wav(RATE, &pcm)?))
    }

    pub(crate) fn tts_sample(&self, id: &str) -> Result<Option<Audio>, String> {
        if !VOICES.iter().any(|(voice, _)| *voice == id)
            || !self.assets.installed(self.assets.entry(ASSET))
        {
            return Ok(None);
        }
        let model = self.tts_model()?;
        let pcm = model.speak("This is how I sound at an ordinary pace.", "en", Some(id))?;
        crate::speech::wav(RATE, &pcm).map(Some)
    }

    /// The preset voices as catalog rows.
    pub(crate) fn tts_voices(&self) -> Vec<Value> {
        let state = self.assets.state(&[self.assets.entry(ASSET)], false);
        VOICES
            .iter()
            .map(|(id, label)| {
                json!({"id": id, "label": label, "license": "OpenRAIL-M",
                    "source_url": "https://huggingface.co/Supertone/supertonic-3",
                    "model": state, "is_sample_preparable": true})
            })
            .collect()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn live_supertonic_matches_explicit_language_audio() {
        let Some(path) = crate::env_path("VIS_INFER_TTS_MODEL") else {
            return;
        };
        let model = Model(vis_inference_c::Model::open(&path).unwrap());
        let language = crate::LiveLanguage::default();
        for (tag, text) in [
            ("pl", "Dzień dobry, jak mogę ci dzisiaj pomóc?"),
            ("en", "How can I help you today?"),
        ] {
            let audio = model.speak_live(text, &language, Some("F1")).unwrap();
            assert!(audio.iter().any(|sample| sample.abs() > 0.001));
            assert!(
                audio == model.speak(text, tag, Some("F1")).unwrap(),
                "{tag}"
            );
        }
    }

    #[test]
    fn batch_speech_uses_the_primary_language_or_none() {
        assert_eq!(model_language(Some("pl")), "pl");
        assert_eq!(model_language(Some("pt-br")), "pt");
        assert_eq!(model_language(None), "na");
    }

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
