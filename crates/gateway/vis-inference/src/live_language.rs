//! Detect transcript language and keep a hint per dictation session.

use fasttext_pure_rs::FastText;
use std::sync::LazyLock;
use vis_gateway_core::ports::DictationSession;

static MODEL: LazyLock<Option<FastText>> = LazyLock::new(|| {
    let bytes =
        vis_codec::compression::decompress(include_bytes!("lid.176.ftz.zst"), 938_013).ok()?;
    FastText::load_from_reader(&bytes[..]).ok()
});

pub(crate) fn detect(text: &str) -> Option<String> {
    prediction(text).map(|(code, _)| code)
}

// fastText scores the decoded text, not the audio. Demand stronger evidence
// before using a prediction to bias another recording.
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

    pub(crate) fn observe(&self, session: &DictationSession, text: &str) {
        if let Some(store) = self.0.get()
            && let Some(code) = confident(text).filter(|code| supported(code))
        {
            store.save_language(&session.id, &code);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::Mutex;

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
        languages.observe(&session, "Now I will tell you the same story in English.");
        languages.observe(&session, "OK");
        assert_eq!(languages.hint(&session).as_deref(), Some("en"));
        assert_eq!(languages.hint(&other), None);
    }
}
