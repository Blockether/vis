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

/// Called on a speech worker, outside the decoder lock.
pub trait DictationLanguageStore: Send + Sync {
    fn load_language(&self, session: &str) -> Option<String>;
    fn save_language(&self, session: &str, language: &str);
}

#[derive(Default)]
pub(crate) struct DictationLanguages(std::sync::OnceLock<Box<dyn DictationLanguageStore>>);

fn supported(code: &str) -> bool {
    vis_gateway_core::ports::ASR_LANGUAGES.contains(&code)
}

impl DictationLanguages {
    pub(crate) fn bind(&self, store: impl DictationLanguageStore + 'static) {
        let _ = self.0.set(Box::new(store));
    }

    pub(crate) fn hint(&self, session: &DictationSession) -> Option<String> {
        self.0
            .get()
            .and_then(|store| store.load_language(&session.id))
            .filter(|code| supported(code))
            .or_else(|| confident(session.title.as_deref()?).filter(|code| supported(code)))
    }

    pub(crate) fn observe(&self, session: &DictationSession, row: &serde_json::Value) {
        if let Some(store) = self.0.get()
            && let Some(text) = row["text"].as_str()
            && let Some(code) = confident(text).filter(|code| supported(code))
        {
            store.save_language(&session.id, &code);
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
        #[derive(Default)]
        struct Memory(Mutex<std::collections::HashMap<String, String>>);
        impl DictationLanguageStore for Memory {
            fn load_language(&self, session: &str) -> Option<String> {
                self.0.lock().unwrap().get(session).cloned()
            }
            fn save_language(&self, session: &str, language: &str) {
                self.0
                    .lock()
                    .unwrap()
                    .insert(session.into(), language.into());
            }
        }
        let languages = DictationLanguages::default();
        languages.bind(Memory::default());
        assert_eq!(languages.hint(&session).as_deref(), Some("pl"));
        languages.observe(
            &session,
            &serde_json::json!({"text":"Now I will tell you the same story in English."}),
        );
        languages.observe(&session, &serde_json::json!({"text":"OK"}));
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
