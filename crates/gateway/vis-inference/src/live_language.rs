//! Spoken replies and dictation keep independent language histories.

use fasttext_pure_rs::FastText;
use std::sync::{Arc, LazyLock, Mutex};
use vis_gateway_core::ports::DictationSession;

static MODEL: LazyLock<Option<FastText>> =
    LazyLock::new(|| FastText::load_from_reader(&include_bytes!("lid.176.ftz")[..]).ok());

pub(crate) fn detect(text: &str) -> Option<String> {
    prediction(text).map(|(code, _)| code)
}

// fastText scores the decoded text, not the audio. Demand stronger evidence
// to bias another recording than to pick a playback voice.
pub(crate) fn confident(text: &str) -> Option<String> {
    prediction(text).and_then(|(code, score)| (score >= 0.90).then_some(code))
}

fn prediction(text: &str) -> Option<(String, f32)> {
    let sample: String = text.chars().take(100).collect();
    // Initials, numbers and short acknowledgements give little evidence for a switch.
    if sample.chars().filter(|c| c.is_alphabetic()).count() < 4 {
        return None;
    }
    let predictions = MODEL.as_ref()?.predict(&sample, 1, 0.65).ok()?;
    let best = predictions.first()?;
    Some((
        best.label.strip_prefix("__label__")?.to_owned(),
        best.probability,
    ))
}

/// Only keep language codes, never the text or audio of earlier dictations.
#[derive(Default)]
pub(crate) struct DictationLanguages(std::collections::VecDeque<(String, String)>);

impl DictationLanguages {
    pub(crate) fn hint(&self, session: &DictationSession) -> Option<String> {
        self.0
            .iter()
            .find(|(id, _)| id == &session.id)
            .map(|(_, code)| code.clone())
            .or_else(|| confident(session.title.as_deref()?))
            .filter(|code| vis_gateway_core::ports::ASR_LANGUAGES.contains(&code.as_str()))
    }

    pub(crate) fn observe(&mut self, session: &DictationSession, text: &str) {
        if let Some(code) = confident(text) {
            self.0.retain(|(id, _)| id != &session.id);
            self.0.push_front((session.id.clone(), code));
            self.0.truncate(64);
        }
    }
}

/// One playback session. Only the read-only fastText model is shared across sessions.
#[derive(Clone, Debug, Default)]
pub struct LiveLanguage(Arc<Mutex<Option<String>>>);

impl LiveLanguage {
    pub fn new(hint: Option<String>) -> Self {
        Self(Arc::new(Mutex::new(hint)))
    }

    pub(crate) fn for_sentence(&self, text: &str) -> String {
        let detected = detect(text);
        let mut last = self.0.lock().unwrap_or_else(|err| err.into_inner());
        if detected.is_some() {
            *last = detected;
        }
        last.as_deref().unwrap_or("na").to_owned()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn dictation_uses_the_title_until_clear_speech_and_keeps_sessions_apart() {
        let session = DictationSession {
            id: "a".into(),
            title: Some("Panel domowej szklarni w Visie".into()),
        };
        let other = DictationSession {
            id: "b".into(),
            title: None,
        };
        let mut languages = DictationLanguages::default();
        assert_eq!(languages.hint(&session).as_deref(), Some("pl"));
        languages.observe(&session, "Now I will tell you the same story in English.");
        languages.observe(&session, "OK");
        assert_eq!(languages.hint(&session).as_deref(), Some("en"));
        assert_eq!(languages.hint(&other), None);
    }

    #[test]
    fn live_language_tracks_the_reply_not_the_microphone() {
        let language = LiveLanguage::new(Some("en".into()));
        assert_eq!(language.for_sentence("OK."), "en");
        assert_eq!(
            language.for_sentence("Dzień dobry, jak mogę ci dzisiaj pomóc?"),
            "pl"
        );
        assert_eq!(language.clone().for_sentence("42."), "pl");
        assert_eq!(
            language.for_sentence("Oggi ti racconto una storia molto interessante."),
            "it"
        );
        assert_eq!(
            language.for_sentence("Now I will tell you the same story in English."),
            "en"
        );
        assert_eq!(LiveLanguage::default().for_sentence("OK."), "na");
    }
}
